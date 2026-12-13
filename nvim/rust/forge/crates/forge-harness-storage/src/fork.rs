//! Resolve and store the exact fork boundary under the admitting transaction.
use crate::{
    fork_lineage, identity as admission,
    session::{
        SessionParent,
        row::{
            self as session, ForkLineage, ForkState, ProviderForkPoint, SessionConfiguration,
            SessionRow,
        },
    },
};
use crate::{Context, Result};
use crate::ensure;
use rusqlite::{Connection, OptionalExtension, Row, params};
use serde::{Serialize, de::DeserializeOwned};

/// Select the source's last completed turn or the final turn of a finished exchange.
pub enum Boundary<'target> {
    /// The newest finished turn with a native checkpoint, even while a later turn still runs.
    /// A fork without a local checkpoint can reuse the turn pinned by its parent link.
    Latest {
        stops_at_compaction: bool,
    },
    Fresh,
    LatestCommitted {
        stops_at_compaction: bool,
    },
    FinishedExchange {
        exchange_id: &'target str,
        turn_id: &'target str,
        stops_at_compaction: bool,
    },
    /// Continue the source on a different provider without a native copy. The source's last
    /// completed turn bounds the history its handoff and transcript inherit.
    Continuation,
}

enum TurnHistory {
    Completed,
    WithCheckpoint,
}

struct SelectedTurn {
    id: i64,
    finished_at_ms: Option<i64>,
    provider_boundary_id: Option<String>,
}

/// Admit a child from the source's addressed turn in the caller's write transaction.
///
/// The caller checks provider capability and reserves the source's idle conversation
/// only when a native copy has no usable checkpoint. Admission never waits for a turn.
pub fn admit<
    Task: DeserializeOwned + Serialize,
    Settings: SessionConfiguration + DeserializeOwned,
>(
    transaction: &Connection,
    source_id: &str,
    mut child: SessionRow<Task, Settings>,
    boundary: Boundary<'_>,
) -> Result<SessionRow<Task, Settings>> {
    ensure!(
        !transaction.is_autocommit(),
        "fork admission requires a write transaction"
    );
    let mut source = session::get::<Task, Settings>(transaction, source_id)?
        .context("fork source is unavailable")?;
    ensure!(
        source.workspace_path == child.workspace_path,
        "fork child and source disagree on workspace"
    );
    if matches!(boundary, Boundary::Continuation) {
        // Only a user's own root chat or an ordinary fork of one can be continued elsewhere.
        ensure!(
            matches!(
                source.parent,
                SessionParent::Conversation | SessionParent::Fork(_)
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
    ensure!(
        !child.deleted && child.fork.is_none(),
        "fork child already has a history boundary"
    );

    let ordinary_fork = matches!(child.parent, SessionParent::Fork(_));
    let (source_turn_id, state) = match boundary {
        Boundary::Fresh => (None, None),
        // A continuation copies no native history, so its fork is Ready with only its bound.
        Boundary::Continuation => (
            latest_finished_turn(transaction, source_id, TurnHistory::Completed)?
                .map(|turn| turn.id),
            None,
        ),
        Boundary::Latest {
            stops_at_compaction,
        } => match latest_finished_turn(transaction, source_id, TurnHistory::WithCheckpoint)? {
            Some(turn) => {
                let finished_at_ms = turn
                    .finished_at_ms
                    .context("committed turn has no finish time")?;
                ensure!(
                    !stops_at_compaction
                        || !compacted_after(transaction, source_id, finished_at_ms)?,
                    "cannot fork at the last completed turn because the provider compacted its context after it; wait for the current turn to finish"
                );
                select(transaction, &source, turn, false)?
            }
            None => {
                if ordinary_fork
                    && let Some((owner, turn)) =
                        inherited_tip(transaction, &source, stops_at_compaction)?
                {
                    source = owner;
                    select(transaction, &source, turn, false)?
                } else if source
                    .fork
                    .as_ref()
                    .is_some_and(|fork| fork.copied_native_history)
                {
                    let point = native_point(source.provider_thread_id.as_deref(), None)?;
                    (None, Some(ForkState::Preparing { point }))
                } else {
                    (None, None)
                }
            }
        },
        Boundary::LatestCommitted {
            stops_at_compaction,
        } => {
            let turn = latest_finished_turn(transaction, source_id, TurnHistory::WithCheckpoint)?;
            match (turn, source.provider_thread_id.as_deref()) {
                (Some(turn), Some(_)) => {
                    let finished_at_ms = turn
                        .finished_at_ms
                        .context("committed turn has no finish time")?;
                    if stops_at_compaction
                        && compacted_after(transaction, source_id, finished_at_ms)?
                    {
                        (None, None)
                    } else {
                        select(transaction, &source, turn, false)?
                    }
                }
                (None, _) | (Some(_), None) => (None, None),
            }
        }
        Boundary::FinishedExchange {
            exchange_id,
            turn_id,
            stops_at_compaction,
        } => {
            let exchange = admission::row_id(exchange_id)?;
            let mut exchange_owner = source.id.clone();
            if ordinary_fork
                && source.fork.is_some()
                && let Some((owner, _)) = fork_lineage::inherited_exchanges(transaction, source_id)?
                    .into_iter()
                    .find(|(_, id)| *id == exchange)
            {
                let native = fork_lineage::checkpoint_source(transaction, source_id, &owner)?;
                if native != source_id {
                    source = session::get::<Task, Settings>(transaction, native)?
                        .context("the session that owns this exchange is unavailable")?;
                }
                exchange_owner = owner;
                ensure!(
                    source.provider == child.provider,
                    "this exchange uses a different provider"
                );
                ensure!(
                    source.workspace_path == child.workspace_path,
                    "fork workspace mismatch"
                );
            }
            let (turn, closed, final_turn) = transaction
                .prepare_cached(
                    "SELECT turn.id, turn.finished_at_ms, turn.provider_boundary_id,
                            exchange.closed_at_ms IS NOT NULL,
                            turn.id = (
                                SELECT last.id FROM turn AS last WHERE last.exchange_id = exchange.id
                                ORDER BY last.requested_at_ms DESC, last.id DESC LIMIT 1
                            )
                     FROM turn JOIN exchange ON exchange.id = turn.exchange_id
                     WHERE turn.id = ?1 AND exchange.id = ?2 AND exchange.session_id = ?3
                       AND (exchange.history_disposition = 0 OR ?4) AND exchange.retracted_at_ms IS NULL",
                )?
                .query_row(
                    params![
                        admission::row_id(turn_id)?,
                        exchange,
                        exchange_owner,
                        exchange_owner != source.id
                    ],
                    |row| Ok((read_turn(row)?, row.get::<_, bool>(3)?, row.get::<_, bool>(4)?)),
                )
                .optional()?
                .with_context(|| {
                    format!("turn {turn_id} is outside session {source_id}'s visible history for exchange {exchange_id}")
                })?;
            ensure!(closed, "historical fork requires a finished exchange");
            ensure!(
                final_turn && turn.finished_at_ms.is_some(),
                "historical fork requires the exchange's final completed turn"
            );
            select(transaction, &source, turn, stops_at_compaction)?
        }
    };
    ensure!(
        source.fork.as_ref().is_none_or(|fork| fork.state.is_none()),
        "fork source is still preparing"
    );
    if source.id != source_id {
        child.parent = SessionParent::Fork(source.id.clone());
    }
    child.fork = Some(ForkLineage {
        parent_id: source.id,
        source_turn_id,
        copied_native_history: false,
        state,
    });
    child.task = None;
    child.provider_thread_id = None;
    session::create_with_settings_source(transaction, &child, Some(source_id))?;
    Ok(child)
}

/// Advance an admitted child after the exact pinned turn commits.
///
/// A later source turn never supplies the checkpoint. Provider execution begins
/// after this transaction commits.
pub fn advance_waiting<Task: DeserializeOwned, Settings: DeserializeOwned>(
    transaction: &Connection,
    child_id: &str,
    now_ms: i64,
    stops_at_compaction: bool,
) -> Result<SessionRow<Task, Settings>> {
    ensure!(
        !transaction.is_autocommit(),
        "fork advancement requires a write transaction"
    );
    let child = session::get::<Task, Settings>(transaction, child_id)?
        .context("fork child is unavailable")?;
    let Some(ForkLineage {
        parent_id,
        source_turn_id: Some(pinned),
        state: Some(ForkState::WaitingForTurn { .. }),
        ..
    }) = &child.fork
    else {
        return Ok(child);
    };

    // An admitted child keeps its pin even if the source session is subsequently tombstoned.
    let (turn, source_thread): (SelectedTurn, Option<String>) = transaction
        .prepare_cached(
            "SELECT turn.id, turn.finished_at_ms, turn.provider_boundary_id, session.provider_thread_id
             FROM turn JOIN exchange ON exchange.id = turn.exchange_id
             JOIN session ON session.id = exchange.session_id
             WHERE turn.id = ?1 AND session.id = ?2",
        )?
        .query_row(params![pinned, parent_id], |row| Ok((read_turn(row)?, row.get(3)?)))
        .context("pending fork's selected turn is not owned by its source")?;
    let Some(finished_at_ms) = turn.finished_at_ms else {
        return Ok(child);
    };
    let failure = match (turn.provider_boundary_id.as_ref(), source_thread.as_ref()) {
        (None, _) => Some("selected turn settled without a usable native checkpoint"),
        (_, None) => Some("fork source has no available native conversation"),
        (Some(_), Some(_))
            if stops_at_compaction && compacted_after(transaction, parent_id, finished_at_ms)? =>
        {
            Some("The provider cannot fork before its context was compacted")
        }
        (Some(_), Some(_)) => None,
    };
    if let Some(failure) = failure {
        session::fail_pending_fork(transaction, child_id, *pinned, failure.to_owned(), now_ms)?;
    } else {
        let point = native_point(source_thread.as_deref(), turn.provider_boundary_id)?;
        session::publish_fork_boundary(transaction, child_id, *pinned, point, now_ms)?;
    }
    session::get::<Task, Settings>(transaction, child_id)?
        .context("advanced fork child is unavailable")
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

/// Read the original checkpoint on the same snapshot as its pinned session lineage.
pub fn inherited_agent_checkpoint<Task: DeserializeOwned, Settings: DeserializeOwned>(
    connection: &Connection,
    session_id: &str,
    stops_at_compaction: bool,
) -> Result<Option<(String, String)>> {
    let source = session::get::<Task, Settings>(connection, session_id)?
        .context("missing parent session for child fork")?;
    let Some((owner, turn)) = inherited_tip(connection, &source, stops_at_compaction)? else {
        return Ok(None);
    };
    Ok(owner.provider_thread_id.zip(turn.provider_boundary_id))
}
/// Find the original native checkpoint without following the parent's newer work.
///
/// A pin can fall inside an open exchange. Only the turn must have finished. If the
/// owner lost this checkpoint, a ready, idle fork can still copy its own conversation.
fn inherited_tip<Task: DeserializeOwned, Settings: DeserializeOwned>(
    connection: &Connection,
    source: &SessionRow<Task, Settings>,
    stops_at_compaction: bool,
) -> Result<Option<(SessionRow<Task, Settings>, SelectedTurn)>> {
    let mut current = source;
    let mut ancestor;
    let mut seen = std::collections::HashSet::new();
    while let SessionParent::Fork(parent) = &current.parent {
        ensure!(seen.insert(current.id.clone()), "fork lineage has a cycle");
        let fork = current.fork.as_ref().context("missing fork lineage")?;
        let Some(owner) = session::get::<Task, Settings>(connection, parent)? else {
            break;
        };
        ensure!(
            owner.workspace_path == source.workspace_path,
            "fork workspace mismatch"
        );
        if owner.provider != source.provider {
            break;
        }
        let Some(pin) = fork.source_turn_id else {
            if !fork.copied_native_history {
                break;
            }
            ancestor = owner;
            current = &ancestor;
            continue;
        };
        // An indirect pin names a turn copied into the parent. Admission validates
        // membership in that copy even if the original chat has since rolled back.
        let turn = connection
            .prepare_cached(
                "SELECT turn.id, turn.finished_at_ms, turn.provider_boundary_id
                 FROM turn JOIN exchange ON exchange.id = turn.exchange_id
                 WHERE turn.id = ?1 AND (exchange.session_id <> ?2 OR exchange.history_disposition = 0)
                   AND exchange.retracted_at_ms IS NULL
                   AND turn.finished_at_ms IS NOT NULL AND turn.provider_boundary_id IS NOT NULL",
            )?
            .query_row(params![pin, parent], read_turn)
            .optional()?;
        let Some(turn) = turn else {
            break;
        };
        let finished = turn.finished_at_ms.context("missing finish time")?;
        if owner.provider_thread_id.is_none()
            || (stops_at_compaction && compacted_after(connection, parent, finished)?)
        {
            break;
        }
        return Ok(Some((owner, turn)));
    }
    Ok(None)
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
            "SELECT turn.id, turn.finished_at_ms, turn.provider_boundary_id
             FROM exchange JOIN turn ON turn.exchange_id = exchange.id
             WHERE exchange.session_id = ?1 AND exchange.history_disposition = 0
               AND exchange.retracted_at_ms IS NULL AND turn.finished_at_ms IS NOT NULL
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
    })
}

fn select<Task, Settings>(
    connection: &Connection,
    source: &SessionRow<Task, Settings>,
    turn: SelectedTurn,
    stops_at_compaction: bool,
) -> Result<(Option<i64>, Option<ForkState>)> {
    let SelectedTurn {
        id,
        finished_at_ms,
        provider_boundary_id,
    } = turn;
    let finished_at_ms = finished_at_ms.context("fork requires a completed turn")?;
    ensure!(
        !stops_at_compaction || !compacted_after(connection, &source.id, finished_at_ms)?,
        "The provider cannot fork before its context was compacted"
    );
    let boundary = provider_boundary_id.context("selected turn has no usable native checkpoint")?;
    let point = native_point(source.provider_thread_id.as_deref(), Some(boundary))?;
    Ok((Some(id), Some(ForkState::Preparing { point })))
}

fn native_point(
    source_thread_id: Option<&str>,
    checkpoint_id: Option<String>,
) -> Result<ProviderForkPoint> {
    let source_thread_id = source_thread_id.context("fork source has no native conversation")?;
    Ok(ProviderForkPoint {
        provider_session_id: Some(source_thread_id.to_owned()),
        checkpoint_id,
    })
}

fn compacted_after(connection: &Connection, session_id: &str, at_ms: i64) -> Result<bool> {
    Ok(newest_compaction(connection, session_id)?.is_some_and(|time| time >= at_ms))
}
