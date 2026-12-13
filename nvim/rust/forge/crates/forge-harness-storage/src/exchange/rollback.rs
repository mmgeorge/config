//! Validate a saved exchange tree and compare the committed rollback boundary.
use crate::{
    identity::{read_id, row_id},
    state_code::StateCode,
};
use crate::{Context, Result};
use crate::ensure;
use forge_exchange::{ExchangeOutcome, ExchangeState, HistoryDisposition};
use rusqlite::{Connection, OptionalExtension, params};
use serde::Serialize;

/// Name the unresolved obligation that keeps a delegated exchange tree unsettled.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum DescendantObligation {
    /// No stored exchange matches the delegation reference.
    Missing,
    /// The delegation names a different child agent than the stored exchange's owner.
    OwnerMismatch,
    /// The exchange has not reached a terminal outcome.
    Unfinished,
    /// The exchange is terminal but still records a running native turn.
    RunningTurn,
}

impl std::fmt::Display for DescendantObligation {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter.write_str(match self {
            Self::Missing => "its stored state is missing",
            Self::OwnerMismatch => "its delegation names a different child owner",
            Self::Unfinished => "it has not reached a terminal outcome",
            Self::RunningTurn => "it still records a running native turn",
        })
    }
}

/// Identify the first exchange in a delegation tree that has not settled.
///
/// The caller adds its operation, such as checkpoint save or rollback, as context; the fields
/// identify the work without carrying prompts or provider output.
#[derive(Clone, Debug, Eq, PartialEq, thiserror::Error)]
#[error(
    "exchange {exchange_id} owned by {agent_id} (delegated by {}) is unsettled: {obligation}; state {}",
    parent_exchange_id.as_deref().unwrap_or("the requested scope"),
    state.map_or_else(|| "unknown".to_owned(), |state| format!("{state:?}"))
)]
pub struct DescendantUnsettled {
    pub parent_exchange_id: Option<String>,
    pub agent_id: String,
    pub exchange_id: String,
    pub state: Option<ExchangeState>,
    pub obligation: DescendantObligation,
}

/// Verify saved descendant settlement from the owned exchange and turn rows.
pub fn require_saved_descendants(
    connection: &rusqlite::Connection,
    session_id: &str,
    parent_id: i64,
) -> Result<()> {
    let pending = connection
        .query_row(
            "WITH RECURSIVE tree(id, session_id, assigning_exchange_id, state) AS (
             SELECT id, session_id, assigning_exchange_id, state FROM exchange
             WHERE id = ?1 AND session_id = ?2
             UNION
             SELECT child.id, child.session_id, child.assigning_exchange_id, child.state
             FROM tree JOIN exchange AS child ON child.assigning_exchange_id = tree.id
                  AND child.assigning_session_id = tree.session_id
         )
         SELECT child.assigning_exchange_id, child.session_id, child.id, child.state,
             EXISTS (SELECT 1 FROM turn WHERE turn.exchange_id = child.id AND turn.state IN (0, 1))
                AS has_open_turn
         FROM tree AS child
         WHERE child.id <> ?1 AND (child.state IN (0, 1, 2) OR has_open_turn)
         ORDER BY child.id LIMIT 1",
            params![parent_id, session_id],
            |row| {
                Ok((
                    read_id(row, 0)?,
                    row.get::<_, String>(1)?,
                    read_id(row, 2)?,
                    row.get::<_, StateCode<ExchangeState>>(3)?.0,
                    row.get::<_, bool>(4)?,
                ))
            },
        )
        .optional()?;
    if let Some((parent_id, child_session, exchange_id, state, has_open_turn)) = pending {
        return Err(DescendantUnsettled {
            parent_exchange_id: Some(parent_id),
            agent_id: forge_thread_identity::primary_agent_id(&child_session),
            exchange_id,
            state: Some(state),
            obligation: if has_open_turn {
                DescendantObligation::RunningTurn
            } else {
                DescendantObligation::Unfinished
            },
        }
        .into());
    }
    Ok(())
}

/// Freeze the owning exchange and row facts that can invalidate a prepared rollback.
#[derive(Debug, Serialize)]
pub struct RollbackExchange {
    pub session_id: String,
    pub id: String,
    pub root: usize,
    pub created_at_ms: i64,
    pub disposition: HistoryDisposition,
    frontier: String,
}

pub fn indexed_checkpoint_owner(
    connection: &Connection,
    session: &str,
    selected: &str,
) -> Result<String> {
    connection
        .query_row(
            "WITH RECURSIVE ancestry(id) AS (
                 SELECT ?2 UNION
                 SELECT child.assigning_exchange_id FROM exchange AS child JOIN ancestry
                   ON child.id = ancestry.id
                 WHERE child.assigning_exchange_id IS NOT NULL
             )
             SELECT exchange.id FROM ancestry JOIN exchange ON exchange.id = ancestry.id
             WHERE exchange.session_id = ?1
               AND exchange.assigning_exchange_id IS NULL",
            params![session, row_id(selected)?],
            |row| read_id(row, 0),
        )
        .optional()?
        .context("selected exchange has no checkpoint owner in this session")
}

/// Validate local roots and every managed child before a native rewind.
pub fn indexed_rollback_scope(
    connection: &Connection,
    session_id: &str,
    roots: &[String],
) -> Result<Vec<RollbackExchange>> {
    let mut statement = connection.prepare_cached(
            "WITH RECURSIVE tree(id, root) AS (
                 SELECT value, CAST(key AS INTEGER) FROM json_each(?1)
                 UNION
                 SELECT child.id, tree.root
                 FROM tree JOIN exchange AS child ON child.assigning_exchange_id = tree.id
             ), unique_scope AS (SELECT id, min(root) AS root FROM tree GROUP BY id)
             SELECT scope.id, scope.root, work.session_id, work.state, work.opened_at_ms,
                    work.history_disposition,
                    json_array(
                        work.closed_at_ms, work.close_cause, work.close_intent_json,
                        work.retracted_at_ms, work.baseline_checkpoint_id, work.closing_checkpoint_id,
                        (SELECT json_group_array(json_array(id, state, finished_at_ms, provider_boundary_id,
                                                           interruption_cause, input_tokens, output_tokens)
                                                 ORDER BY id)
                         FROM turn WHERE exchange_id = work.id),
                        (SELECT json_group_array(json_array(id, outcome, input_text, file_changes_json)
                                                 ORDER BY id)
                         FROM tool_call WHERE exchange_id = work.id),
                        (SELECT json_group_array(json_array(id, kind, stream_id, text_end_byte) ORDER BY id)
                         FROM exchange_text WHERE exchange_id = work.id),
                        (SELECT json_group_array(json_array(id, state, result_artifact_id) ORDER BY id)
                         FROM \"check\" WHERE exchange_id = work.id),
                        (SELECT json_group_array(json_array(id, state, revision) ORDER BY id)
                         FROM question WHERE exchange_id = work.id),
                        (SELECT json_group_array(json_array(id, kind, artifact_id, retired_at_ms) ORDER BY id)
                         FROM notice WHERE exchange_id = work.id)
                    ),
                    EXISTS (SELECT 1 FROM turn
                            WHERE exchange_id = work.id AND finished_at_ms IS NULL)
             FROM unique_scope AS scope LEFT JOIN exchange AS work ON work.id = scope.id
             ORDER BY scope.root, work.opened_at_ms, scope.id",
        )?;
    let root_rows = roots
        .iter()
        .map(|id| row_id(id))
        .collect::<Result<Vec<_>>>()?;
    let mut rows = statement.query([serde_json::to_string(&root_rows)?])?;
    let mut scope = Vec::new();
    while let Some(row) = rows.next()? {
        let id = read_id(row, 0)?;
        let root = usize::try_from(row.get::<_, i64>(1)?)?;
        let owner: Option<String> = row.get(2)?;
        let state = row
            .get::<_, Option<StateCode<ExchangeState>>>(3)?
            .map(|code| code.0);
        let obligation = match (&owner, state, row.get::<_, bool>(7)?) {
            (None, _, _) => Some(DescendantObligation::Missing),
            (Some(owner), _, _) if roots[root] == id && owner != session_id => {
                Some(DescendantObligation::OwnerMismatch)
            }
            (_, Some(state), _) if ExchangeOutcome::try_from(state).is_err() => {
                Some(DescendantObligation::Unfinished)
            }
            (_, _, true) => Some(DescendantObligation::RunningTurn),
            _ => None,
        };
        if let Some(obligation) = obligation {
            return Err(DescendantUnsettled {
                parent_exchange_id: (roots[root] != id).then(|| roots[root].clone()),
                agent_id: forge_thread_identity::primary_agent_id(
                    owner.as_deref().unwrap_or(session_id),
                ),
                exchange_id: id,
                state,
                obligation,
            }
            .into());
        }
        let owner = owner.context("rollback exchange has no owner")?;
        scope.push(RollbackExchange {
            session_id: owner,
            id,
            root,
            created_at_ms: row.get(4)?,
            disposition: row.get::<_, StateCode<HistoryDisposition>>(5)?.0,
            frontier: row.get(6)?,
        });
    }
    for root in roots {
        ensure!(
            scope
                .iter()
                .any(|entry| &entry.id == root && entry.session_id == session_id),
            "rollback root belongs to another session"
        );
    }
    Ok(scope)
}

pub fn snapshot(
    connection: &Connection,
    session_id: &str,
    scope: &[RollbackExchange],
) -> Result<String> {
    let session: Option<String> = connection.query_row(
        "SELECT json_array(id, workspace_path, name, session_type, provider, provider_thread_id, parent_id,
                (SELECT json_array(state, source_turn_id, provider_session_id, provider_checkpoint_id, error)
                 FROM fork WHERE session_id = ?1),
                task, settings, deleted, created_at_ms, updated_at_ms,
                question_revision, provider_resume_json, auto_compaction_attempt_turn_id,
                (SELECT json_group_array(json_array(id, state, history_disposition, retracted_at_ms,
                                                    baseline_checkpoint_id, closing_checkpoint_id)
                                         ORDER BY id)
                 FROM exchange WHERE session_id = ?1),
                (SELECT json_group_array(json_array(turn.id, turn.state, turn.provider_boundary_id)
                                         ORDER BY turn.id)
                 FROM exchange JOIN turn ON turn.exchange_id = exchange.id
                 WHERE exchange.session_id = ?1 AND exchange.history_disposition = 0),
                (SELECT json_group_array(json_array(id, state, started_at_ms, completed_at_ms)
                                         ORDER BY id)
                 FROM compaction WHERE session_id = ?1))
         FROM session WHERE id = ?1 AND deleted = 0",
        [session_id], |row| row.get(0),
    ).optional()?;
    Ok(forge_protocol::codec::to_string(&(
        session.context("rollback session is unavailable")?,
        scope,
    ))?)
}

/// Keep the native owner fixed while advancing the committed rollback time.
pub fn record_rewind(
    connection: &Connection,
    session_id: &str,
    provider: &str,
    provider_session_id: Option<&str>,
    now: i64,
) -> Result<()> {
    let updated = connection.execute(
        "UPDATE session SET updated_at_ms = max(updated_at_ms,?4)
             WHERE id = ?1 AND deleted = 0 AND provider = ?2 AND provider_thread_id IS ?3",
        params![session_id, provider, provider_session_id, now],
    )?;
    ensure!(
        updated == 1,
        "rollback cannot replace the native conversation owner"
    );
    Ok(())
}
