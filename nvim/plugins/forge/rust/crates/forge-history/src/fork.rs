//! Select visible history before a native fork and commit only successful children.
use crate::ensure;
use crate::{Context, Result};
use crate::{
    fork_lineage,
    identity::row_id,
    session::{
        SessionParent,
        row::{self as session, SessionConfiguration, SessionRow},
    },
};
use rusqlite::{Connection, OptionalExtension, Row, params};
use serde::{Serialize, de::DeserializeOwned};

/// Select the source boundary the child will inherit.
pub enum Boundary<'target> {
    /// Copy the current native conversation, pinning only finished history for display.
    Live,
    /// Copy the most recent usable local or inherited checkpoint.
    Latest { stops_at_compaction: bool },
    /// Open a fresh discussion with no copied context.
    Fresh,
    /// Copy a usable checkpoint when available, otherwise open a fresh discussion.
    LatestCommitted { stops_at_compaction: bool },
    /// Copy the final turn of one visible finished exchange.
    FinishedExchange {
        exchange_id: &'target str,
        turn_id: &'target str,
        stops_at_compaction: bool,
    },
    /// The authoritative live owner already retained its most recent closed exchange pin.
    Checkpoint(&'target ForkCheckpoint),
    /// Inherit transcript history while opening a fresh conversation with another provider.
    CrossProvider,
}

/// A complete exchange and its final native checkpoint retained by its current owner.
#[derive(Clone, Debug)]
pub struct ForkCheckpoint {
    pub exchange_id: i64,
    pub turn_id: i64,
    pub native: NativeBoundary,
}

/// Store the source conversation and checkpoint passed to the provider.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct NativeBoundary {
    pub provider_session_id: String,
    /// Absent when the provider chooses the current position.
    pub checkpoint_id: Option<String>,
}

/// Hold the chosen lineage and a fully configured target before persisting it.
#[derive(Clone)]
pub struct SelectedFork<Task, Settings> {
    pub child: SessionRow<Task, Settings>,
    pub native: Option<NativeBoundary>,
    /// Exchange that ends at this pin, if the presentation can reuse its complete rendering.
    pub rendered_boundary: Option<i64>,
    /// The selected pin carries the parent's entire inherited prefix.
    pub keep_inherited_prefix: bool,
}

impl<Task, Settings> SelectedFork<Task, Settings> {
    /// Read the lineage for a child whose session row has not been committed.
    pub fn lineage(
        &self,
        notice: Option<fork_lineage::ForkNotice>,
    ) -> Option<fork_lineage::ForkLineage> {
        if notice.is_none() && self.child.source_turn_id.is_none() {
            return None;
        }
        Some(fork_lineage::ForkLineage {
            parent_id: self.child.parent.history_source()?.to_owned(),
            source_turn_id: self.child.source_turn_id,
            created_at_ms: self.child.created_at_ms,
            notice,
        })
    }

    /// Get the last reusable exchange and whether its prefix includes all inherited history.
    pub fn rendered_boundary(&self) -> Option<(i64, bool)> {
        self.rendered_boundary
            .map(|exchange| (exchange, self.keep_inherited_prefix))
    }
}

#[derive(Clone, Copy)]
enum TurnHistory {
    Completed,
    WithCheckpoint,
}

struct SelectedTurn {
    id: i64,
    finished_at_ms: i64,
    provider_boundary_id: Option<String>,
    rendered_boundary: Option<i64>,
}

/// Resolve an exact checkpoint against the requested parent's own native conversation.
pub fn select_fork<Task: DeserializeOwned, Settings: SessionConfiguration + DeserializeOwned>(
    connection: &Connection,
    source_id: &str,
    mut child: SessionRow<Task, Settings>,
    boundary: Boundary<'_>,
) -> Result<SelectedFork<Task, Settings>> {
    let source = session::get::<Task, Settings>(connection, source_id)?
        .context("fork source is unavailable")?;
    ensure!(
        source.workspace_path == child.workspace_path
            && child.parent.history_source() == Some(source_id),
        "fork child and source disagree on ownership or workspace"
    );
    ensure!(
        !child.deleted && child.source_turn_id.is_none(),
        "fork child already has a boundary"
    );
    if matches!(boundary, Boundary::CrossProvider) {
        ensure!(
            matches!(
                source.parent,
                SessionParent::Chat | SessionParent::Fork(_)
            ),
            "only a root chat or a fork can fork to another provider"
        );
        ensure!(
            source.provider != child.provider,
            "a continued chat must use a different provider"
        );
    } else {
        ensure!(
            source.provider == child.provider,
            "fork child and source disagree on provider"
        );
    }

    // Pin inherited turns against the immediate source's copy of that checkpoint.
    let (pin, native, rendered_boundary) = match boundary {
        Boundary::Live => {
            let turn = latest_finished_turn(connection, source_id, TurnHistory::Completed)?;
            let pin = turn.as_ref().map(|turn| turn.id).or(source.source_turn_id);
            ensure!(
                pin.is_some()
                    || matches!(
                        source.parent,
                        SessionParent::Fork(_) | SessionParent::Aside(_)
                    )
                    || source_has_open_exchange(connection, source_id)?,
                "cannot fork an empty conversation"
            );
            let native = NativeBoundary {
                provider_session_id: source
                    .provider_thread_id
                    .clone()
                    .context("fork source has no native conversation")?,
                checkpoint_id: None,
            };
            (
                pin,
                Some(native),
                turn.and_then(|turn| turn.rendered_boundary),
            )
        }
        Boundary::Fresh => (None, None, None),
        Boundary::Checkpoint(checkpoint) => {
            ensure!(
                source.provider_thread_id.as_deref()
                    == Some(checkpoint.native.provider_session_id.as_str()),
                "source native conversation changed after its checkpoint was captured"
            );
            (
                Some(checkpoint.turn_id),
                Some(checkpoint.native.clone()),
                Some(checkpoint.exchange_id),
            )
        }
        Boundary::CrossProvider => (
            latest_finished_turn(connection, source_id, TurnHistory::Completed)?
                .map(|turn| turn.id)
                .or(source.source_turn_id),
            None,
            None,
        ),
        Boundary::Latest {
            stops_at_compaction,
        } => {
            let turn =
                match latest_finished_turn(connection, source_id, TurnHistory::WithCheckpoint)? {
                    Some(turn) => Some(turn),
                    None => inherited_tip(connection, source_id, source.source_turn_id)?,
                }
                .context("cannot fork until this chat has a completed native checkpoint")?;
            let pin = turn.id;
            let rendered_boundary = turn.rendered_boundary;
            let native = select(connection, &source, turn, stops_at_compaction)?;
            (Some(pin), Some(native), rendered_boundary)
        }
        Boundary::LatestCommitted {
            stops_at_compaction,
        } => {
            let turn = latest_finished_turn(connection, source_id, TurnHistory::WithCheckpoint)?;
            match (turn, source.provider_thread_id.as_ref()) {
                (Some(turn), Some(_))
                    if !stops_at_compaction
                        || !compacted_after(connection, source_id, turn.finished_at_ms)? =>
                {
                    let pin = turn.id;
                    (
                        Some(pin),
                        Some(select(connection, &source, turn, false)?),
                        None,
                    )
                }
                _ => (None, None, None),
            }
        }
        Boundary::FinishedExchange {
            exchange_id,
            turn_id,
            stops_at_compaction,
        } => {
            let exchange = row_id(exchange_id)?;
            let inherited = fork_lineage::inherited_exchanges(connection, source_id)?
                .into_iter()
                .find(|(_, id)| *id == exchange);
            let ancestor_session = inherited
                .as_ref()
                .map_or(source_id, |(ancestor_session, _)| ancestor_session.as_str());
            ensure!(
                fork_lineage::checkpoint_source(connection, source_id, ancestor_session)? == source_id,
                "this exchange has no checkpoint in the source provider conversation"
            );
            let turn = connection
                .query_row(
                    "SELECT turn.id, turn.finished_at_ms, turn.provider_boundary_id, exchange.id
                 FROM turn JOIN exchange ON exchange.id = turn.exchange_id
                 WHERE turn.id = ?1 AND exchange.id = ?2 AND exchange.session_id = ?3
                   AND turn.agent_id IS NULL AND turn.finished_at_ms IS NOT NULL
                   AND exchange.closed_at_ms IS NOT NULL AND exchange.retracted_at_ms IS NULL
                   AND (exchange.history_disposition = 0 OR ?4)
                   AND turn.id = (
                       SELECT last.id FROM turn AS last WHERE last.exchange_id = exchange.id
                         AND last.agent_id IS NULL
                       ORDER BY last.requested_at_ms DESC, last.id DESC LIMIT 1
                   )",
                    params![row_id(turn_id)?, exchange, ancestor_session, inherited.is_some()],
                    read_turn,
                )
                .optional()?;
            let turn = match turn {
                Some(turn) => turn,
                None => invalid_historical_boundary(connection, ancestor_session, exchange)?,
            };
            let pin = turn.id;
            let rendered_boundary = turn.rendered_boundary;
            (
                Some(pin),
                Some(select(connection, &source, turn, stops_at_compaction)?),
                rendered_boundary,
            )
        }
    };
    let keep_inherited_prefix = pin.is_some() && pin == source.source_turn_id;
    child.source_turn_id = pin;
    child.repository_id = source.repository_id;
    child.task = None;
    child.provider_thread_id = None;
    child.settings.inherit(source.settings.overrides());
    Ok(SelectedFork {
        child,
        native,
        rendered_boundary,
        keep_inherited_prefix,
    })
}

fn invalid_historical_boundary(
    connection: &Connection,
    ancestor_session: &str,
    exchange_id: i64,
) -> Result<SelectedTurn> {
    let stored_session_id = connection
        .query_row(
            "SELECT session_id FROM exchange WHERE id = ?1",
            [exchange_id],
            |row| row.get::<_, String>(0),
        )
        .optional()?;
    ensure!(
        stored_session_id.as_deref() == Some(ancestor_session),
        "selected exchange is outside session history"
    );
    crate::bail!(
        "historical fork requires the final completed turn of a finished exchange in visible history"
    )
}

/// Persist the target only after any requested native copy has succeeded.
pub fn commit<Task: Serialize, Settings: SessionConfiguration>(
    transaction: &Connection,
    mut fork: SelectedFork<Task, Settings>,
    native_id: Option<&str>,
) -> Result<SessionRow<Task, Settings>> {
    ensure!(
        fork.native.is_some() == native_id.is_some()
            && native_id.is_none_or(|id| !id.trim().is_empty()),
        "fork result disagrees with its selected boundary"
    );
    let parent = fork
        .child
        .parent
        .history_source()
        .context("fork parent is missing")?;
    let native_source = fork
        .native
        .as_ref()
        .map(|native| native.provider_session_id.as_str());
    let native_checkpoint = fork
        .native
        .as_ref()
        .and_then(|native| native.checkpoint_id.as_deref());
    let source_current = transaction.query_row(
        "SELECT EXISTS(SELECT 1 FROM session WHERE id = ?1 AND deleted = 0 AND workspace_path = ?2
            AND (?3 IS NULL OR (provider = ?4 AND provider_thread_id = ?3))
            AND (?6 IS NULL OR EXISTS (
                SELECT 1 FROM turn JOIN exchange ON exchange.id = turn.exchange_id
                WHERE turn.id = ?6 AND turn.agent_id IS NULL AND turn.finished_at_ms IS NOT NULL
                  AND exchange.retracted_at_ms IS NULL
                  AND (exchange.session_id <> session.id OR exchange.history_disposition = 0)
                  AND (?5 IS NULL OR turn.provider_boundary_id = ?5)
            )))",
        params![
            parent,
            fork.child.workspace_path,
            native_source,
            fork.child.provider,
            native_checkpoint,
            fork.child.source_turn_id
        ],
        |row| row.get::<_, bool>(0),
    )?;
    ensure!(
        source_current,
        "source conversation changed while its history was copied"
    );
    fork.child.provider_thread_id = native_id.map(str::to_owned);
    session::insert(
        transaction,
        &fork.child,
        fork.child.repository_id.as_deref(),
    )?;
    Ok(fork.child)
}

/// Get the last compaction that could invalidate a native checkpoint.
pub fn newest_compaction(connection: &Connection, session_id: &str) -> Result<Option<i64>> {
    Ok(connection
        .prepare_cached(
            "SELECT max(COALESCE(started_at_ms, completed_at_ms, display_at_ms))
             FROM compaction WHERE session_id = ?1 AND state IN (1, 3)",
        )?
        .query_row([session_id], |row| row.get(0))?)
}

/// Verify that an inherited pin remains a usable checkpoint in the source's native history.
fn inherited_tip(
    connection: &Connection,
    source: &str,
    pin: Option<i64>,
) -> Result<Option<SelectedTurn>> {
    let Some(pin) = pin else {
        return Ok(None);
    };
    let pinned = connection.query_row(
        "SELECT turn.id, turn.finished_at_ms, turn.provider_boundary_id,
                    CASE WHEN exchange.closed_at_ms IS NOT NULL AND NOT EXISTS (
                        SELECT 1 FROM turn AS later WHERE later.exchange_id = exchange.id AND later.agent_id IS NULL
                            AND (later.requested_at_ms, later.id) > (turn.requested_at_ms, turn.id)
                    ) THEN exchange.id END,
                    exchange.session_id
         FROM turn JOIN exchange ON exchange.id = turn.exchange_id
         WHERE turn.id = ?1 AND turn.agent_id IS NULL AND turn.finished_at_ms IS NOT NULL
           AND turn.provider_boundary_id IS NOT NULL AND exchange.retracted_at_ms IS NULL",
        [pin],
        |row| Ok((read_turn(row)?, row.get::<_, String>(4)?)),
    ).optional()?;
    let Some((turn, ancestor_session)) = pinned else {
        return Ok(None);
    };
    Ok((fork_lineage::checkpoint_source(connection, source, &ancestor_session)? == source).then_some(turn))
}

/// Find the newest finished turn in visible history, optionally requiring a native checkpoint.
///
/// A later turn may still be running; it never delays or changes the selection.
fn latest_finished_turn(
    connection: &Connection,
    session_id: &str,
    history: TurnHistory,
) -> Result<Option<SelectedTurn>> {
    let checkpoint = matches!(history, TurnHistory::WithCheckpoint);
    Ok(connection
        .prepare_cached(
            "SELECT turn.id, turn.finished_at_ms, turn.provider_boundary_id,
                    CASE WHEN exchange.closed_at_ms IS NOT NULL AND NOT EXISTS (
                        SELECT 1 FROM turn AS later WHERE later.exchange_id = exchange.id AND later.agent_id IS NULL
                            AND (later.requested_at_ms, later.id) > (turn.requested_at_ms, turn.id)
                    ) THEN exchange.id END
             FROM exchange JOIN turn ON turn.exchange_id = exchange.id
             WHERE exchange.session_id = ?1 AND exchange.history_disposition = 0
               AND exchange.retracted_at_ms IS NULL AND turn.finished_at_ms IS NOT NULL
               AND turn.agent_id IS NULL
               AND (?2 = 0 OR turn.provider_boundary_id IS NOT NULL)
             ORDER BY exchange.opened_at_ms DESC, exchange.id DESC,
                      turn.requested_at_ms DESC, turn.id DESC LIMIT 1",
        )?
        .query_row(params![session_id, checkpoint], read_turn)
        .optional()?)
}

fn read_turn(row: &Row<'_>) -> rusqlite::Result<SelectedTurn> {
    Ok(SelectedTurn {
        id: row.get(0)?,
        finished_at_ms: row.get(1)?,
        provider_boundary_id: row.get(2)?,
        rendered_boundary: row.get(3)?,
    })
}

fn select<Task, Settings>(
    connection: &Connection,
    source: &SessionRow<Task, Settings>,
    turn: SelectedTurn,
    stops_at_compaction: bool,
) -> Result<NativeBoundary> {
    ensure!(
        !stops_at_compaction || !compacted_after(connection, &source.id, turn.finished_at_ms)?,
        "The provider cannot fork before its context was compacted"
    );
    Ok(NativeBoundary {
        provider_session_id: source
            .provider_thread_id
            .clone()
            .context("fork source has no native conversation")?,
        checkpoint_id: Some(
            turn.provider_boundary_id
                .context("selected turn has no usable native checkpoint")?,
        ),
    })
}

fn compacted_after(connection: &Connection, session_id: &str, at_ms: i64) -> Result<bool> {
    Ok(newest_compaction(connection, session_id)?.is_some_and(|time| time >= at_ms))
}

/// Check whether the source has an exchange that has not closed.
pub fn source_has_open_exchange(transaction: &Connection, source_id: &str) -> Result<bool> {
    Ok(transaction.query_row(
        "SELECT EXISTS (
             SELECT 1 FROM exchange
             WHERE session_id = ?1 AND closed_at_ms IS NULL AND retracted_at_ms IS NULL
         )",
        [source_id],
        |row| row.get(0),
    )?)
}

/// Check whether any of the source's checks is still pending, running, or collecting.
pub fn source_has_active_check(transaction: &Connection, source_id: &str) -> Result<bool> {
    Ok(transaction.query_row(
        "SELECT EXISTS (
             SELECT 1 FROM \"check\" AS run JOIN exchange ON exchange.id = run.exchange_id
             WHERE exchange.session_id = ?1 AND run.state IN (0, 1, 11)
         )",
        [source_id],
        |row| row.get(0),
    )?)
}
