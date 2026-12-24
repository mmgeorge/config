//! Validate a saved exchange tree and compare the committed rollback boundary.
use crate::ensure;
use crate::{Context, Result};
use crate::{
    identity::{read_id, row_id},
    state_code::StateCode,
};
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
pub struct UnsettledChildError {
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
            "SELECT e.id, a.id, e.id, e.state,
                    EXISTS (SELECT 1 FROM turn t WHERE t.exchange_id = a.exchange_id
                            AND t.agent_id = a.id AND t.state IN (0, 1)) AS has_open_turn
             FROM exchange e JOIN agent a ON a.exchange_id = e.id
             WHERE e.id = ?1 AND e.session_id = ?2 AND a.state = 'active'
             ORDER BY a.id LIMIT 1",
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
    if let Some((parent_id, agent_id, exchange_id, state, has_open_turn)) = pending {
        return Err(UnsettledChildError {
            parent_exchange_id: Some(parent_id),
            agent_id,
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

pub fn checkpoint_exchange_id(
    connection: &Connection,
    session: &str,
    selected: &str,
) -> Result<String> {
    connection
        .query_row(
            "SELECT id FROM exchange WHERE session_id = ?1 AND id = ?2",
            params![session, row_id(selected)?],
            |row| read_id(row, 0),
        )
        .optional()?
        .context("selected exchange has no checkpoint owner in this session")
}

/// Validate local roots and their observed activity before a native rewind.
pub fn indexed_rollback_scope(
    connection: &Connection,
    session_id: &str,
    roots: &[String],
) -> Result<Vec<RollbackExchange>> {
    let mut statement = connection.prepare_cached(
            "WITH unique_scope AS (
                 SELECT value AS id, min(CAST(key AS INTEGER)) AS root FROM json_each(?1) GROUP BY value
             )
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
                            WHERE exchange_id = work.id AND agent_id IS NULL AND finished_at_ms IS NULL)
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
        let child_session: Option<String> = row.get(2)?;
        let state = row
            .get::<_, Option<StateCode<ExchangeState>>>(3)?
            .map(|code| code.0);
        let obligation = match (&child_session, state, row.get::<_, bool>(7)?) {
            (None, _, _) => Some(DescendantObligation::Missing),
            (Some(child_session), _, _) if roots[root] == id && child_session != session_id => {
                Some(DescendantObligation::OwnerMismatch)
            }
            (_, Some(state), _) if ExchangeOutcome::try_from(state).is_err() => {
                Some(DescendantObligation::Unfinished)
            }
            (_, _, true) => Some(DescendantObligation::RunningTurn),
            _ => None,
        };
        if let Some(obligation) = obligation {
            return Err(UnsettledChildError {
                parent_exchange_id: (roots[root] != id).then(|| roots[root].clone()),
                agent_id: forge_thread_identity::primary_agent_id(
                    child_session.as_deref().unwrap_or(session_id),
                ),
                exchange_id: id,
                state,
                obligation,
            }
            .into());
        }
        let child_session = child_session.context("rollback exchange has no owner")?;
        scope.push(RollbackExchange {
            session_id: child_session,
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
                source_turn_id,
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
