//! Durable fork preparation and subagent ancestry.
use std::collections::HashSet;

use super::{ForkState, SessionParent, SessionType, row::ProviderForkPoint};
use crate::state_code::StateCode;
use crate::{Context, Result};
use crate::ensure;
use rusqlite::{Connection, OptionalExtension, params};
/// Keep the selected source turn and any native preparation required to materialize it.
#[derive(Clone, Debug, Eq, PartialEq)]
pub enum ForkRecord {
    /// Needs no native preparation. A chat continued on another provider keeps the source turn
    /// that bounds its inherited history.
    Ready {
        source_turn_id: Option<i64>,
    },
    ReadyCopied {
        source_turn_id: Option<i64>,
    },
    WaitingForTurn {
        source_turn_id: i64,
    },
    TurnUnavailable {
        source_turn_id: i64,
        error: String,
    },
    Preparing {
        source_turn_id: Option<i64>,
        point: ProviderForkPoint,
    },
    Failed {
        source_turn_id: Option<i64>,
        point: ProviderForkPoint,
        error: String,
    },
}

/// Update a derived name and return the row's current name for the resident owner.
pub fn change_automatic_name(
    connection: &Connection,
    id: &str,
    expected_name: &str,
    name: &str,
    now_ms: i64,
) -> Result<(String, i64)> {
    connection
        .query_row(
            "UPDATE session SET
             name = CASE WHEN name = ?2 AND session_type <> ?5 THEN ?3 ELSE name END,
             updated_at_ms = CASE WHEN name = ?2 AND session_type <> ?5
                                  THEN max(updated_at_ms, ?4) ELSE updated_at_ms END
         WHERE id = ?1 AND deleted = 0 RETURNING name, updated_at_ms",
            params![
                id,
                expected_name,
                name,
                now_ms,
                StateCode(SessionType::Subagent)
            ],
            |row| Ok((row.get(0)?, row.get(1)?)),
        )
        .optional()?
        .context("session is unavailable")
}

impl ForkRecord {
    /// Decode one fork row and reject payloads that cannot belong to its state.
    pub fn decode(row: &rusqlite::Row<'_>) -> Result<Self> {
        use ForkState::{Failed, Preparing, Ready, ReadyCopied, TurnUnavailable, WaitingForTurn};

        let StateCode(state) = row.get::<_, StateCode<ForkState>>(0)?;
        let source_turn_id = row.get(1)?;
        let provider_session_id: Option<String> = row.get(2)?;
        let checkpoint_id: Option<String> = row.get(3)?;
        let error = row.get(4)?;
        let record = match (
            state,
            source_turn_id,
            provider_session_id,
            checkpoint_id,
            error,
        ) {
            (Ready, source_turn_id, None, None, None) => Self::Ready { source_turn_id },
            (ReadyCopied, source_turn_id, None, None, None) => Self::ReadyCopied { source_turn_id },
            (WaitingForTurn, Some(source_turn_id), None, None, None) => {
                Self::WaitingForTurn { source_turn_id }
            }
            (TurnUnavailable, Some(source_turn_id), None, None, Some(error)) => {
                Self::TurnUnavailable {
                    source_turn_id,
                    error,
                }
            }
            (Preparing, source_turn_id, Some(provider_session_id), checkpoint_id, None) => {
                Self::Preparing {
                    source_turn_id,
                    point: ProviderForkPoint {
                        provider_session_id: Some(provider_session_id),
                        checkpoint_id,
                    },
                }
            }
            (Failed, source_turn_id, Some(provider_session_id), checkpoint_id, Some(error)) => {
                Self::Failed {
                    source_turn_id,
                    point: ProviderForkPoint {
                        provider_session_id: Some(provider_session_id),
                        checkpoint_id,
                    },
                    error,
                }
            }
            _ => crate::bail!("fork state disagrees with its stored boundary or preparation"),
        };
        record.validate()?;
        Ok(record)
    }

    /// Get the source turn retained by the fork, including after native success.
    pub fn source_turn(&self) -> Option<i64> {
        match self {
            Self::WaitingForTurn { source_turn_id }
            | Self::TurnUnavailable { source_turn_id, .. } => Some(*source_turn_id),
            Self::Ready { source_turn_id }
            | Self::ReadyCopied { source_turn_id }
            | Self::Preparing { source_turn_id, .. }
            | Self::Failed { source_turn_id, .. } => *source_turn_id,
        }
    }

    fn validate(&self) -> Result<()> {
        ensure!(
            self.source_turn().is_none_or(|id| id > 0),
            "invalid selected source turn"
        );
        if let Self::Preparing {
            point,
            source_turn_id,
        }
        | Self::Failed {
            point,
            source_turn_id,
            ..
        } = self
        {
            ensure!(
                point
                    .provider_session_id
                    .as_deref()
                    .is_some_and(|id| !id.trim().is_empty())
                    && point
                        .checkpoint_id
                        .as_deref()
                        .is_none_or(|id| !id.trim().is_empty()),
                "invalid native fork point"
            );
            ensure!(
                source_turn_id.is_some() == point.checkpoint_id.is_some(),
                "native checkpoint and selected turn disagree"
            );
        }
        Ok(())
    }

    fn preparation(&self) -> (ForkState, Option<&ProviderForkPoint>, Option<&str>) {
        match self {
            Self::Ready { .. } => (ForkState::Ready, None, None),
            Self::ReadyCopied { .. } => (ForkState::ReadyCopied, None, None),
            Self::WaitingForTurn { .. } => (ForkState::WaitingForTurn, None, None),
            Self::TurnUnavailable { error, .. } => (ForkState::TurnUnavailable, None, Some(error)),
            Self::Preparing { point, .. } => (ForkState::Preparing, Some(point), None),
            Self::Failed { point, error, .. } => (ForkState::Failed, Some(point), Some(error)),
        }
    }
}

/// Find the first non-subagent ancestor, preserving ordinary forks and asides as roots.
pub fn subagent_root(connection: &Connection, session: &str) -> Result<String> {
    let mut seen = HashSet::new();
    let mut current = session.to_owned();
    loop {
        ensure!(
            seen.insert(current.clone()),
            "subagent ancestry cycle at {current}"
        );
        let (parent, _) = session_parent(connection, &current)?;
        match parent {
            SessionParent::Subagent(parent) => current = parent,
            SessionParent::Conversation
            | SessionParent::Aside(_)
            | SessionParent::Background
            | SessionParent::InlineDiscussion(_)
            | SessionParent::Fork(_) => return Ok(current),
        }
    }
}

/// Get active descendants reached through subagent ownership edges.
pub fn subagent_tree(connection: &Connection, root: &str) -> Result<Vec<String>> {
    let mut statement = connection.prepare_cached(
        "WITH RECURSIVE member(id) AS (
             SELECT id FROM session WHERE id = ?1
             UNION
             SELECT child.id FROM session AS child JOIN member ON child.parent_id = member.id
             WHERE child.session_type = ?2
         )
         SELECT session.id FROM member JOIN session USING (id)
         WHERE session.id <> ?1 AND session.deleted = 0
         ORDER BY session.created_at_ms, session.id",
    )?;
    Ok(statement
        .query_map(params![root, StateCode(SessionType::Subagent)], |row| {
            row.get(0)
        })?
        .collect::<rusqlite::Result<_>>()?)
}

/// Get the fork state and source turn without reading operational events.
pub fn fork(connection: &Connection, session: &str) -> Result<Option<ForkRecord>> {
    let mut statement = connection.prepare_cached(
        "SELECT state, source_turn_id, provider_session_id, provider_checkpoint_id, error
         FROM fork WHERE session_id = ?1",
    )?;
    let mut rows = statement.query([session])?;
    rows.next()?.map(ForkRecord::decode).transpose()
}

/// Insert a fork owned by a newly created history-inheriting session.
///
/// The caller resolves the selected turn in the source's visible history under this transaction.
pub fn create_fork(transaction: &Connection, session: &str, record: &ForkRecord) -> Result<()> {
    ensure!(
        !transaction.is_autocommit(),
        "fork creation requires a transaction"
    );
    let (parent, _) = session_parent(transaction, session)?;
    ensure!(
        parent.history_source().is_some(),
        "session {session} has no history source"
    );
    ensure!(
        matches!(
            record,
            ForkRecord::Ready { .. }
                | ForkRecord::WaitingForTurn { .. }
                | ForkRecord::Preparing { .. }
        ),
        "invalid initial fork state"
    );
    record.validate()?;
    let (state, point, error) = record.preparation();
    transaction.execute(
        "INSERT INTO fork (session_id, state, source_turn_id, provider_session_id, provider_checkpoint_id, error)
         VALUES (?1, ?2, ?3, ?4, ?5, ?6)",
        params![session, StateCode(state), record.source_turn(),
            point.and_then(|point| point.provider_session_id.as_deref()),
            point.and_then(|point| point.checkpoint_id.as_deref()), error],
    )?;
    Ok(())
}

/// Save a new state for the same selected turn in the owning session transaction.
pub fn update_fork(transaction: &Connection, session: &str, record: &ForkRecord) -> Result<()> {
    ensure!(
        !transaction.is_autocommit(),
        "fork transition requires a transaction"
    );
    record.validate()?;
    let current = fork(transaction, session)?.context("fork is unavailable")?;
    ensure!(
        current.source_turn() == record.source_turn(),
        "fork for session {session} does not own the selected turn"
    );
    match (&current, record) {
        (ForkRecord::WaitingForTurn { .. }, ForkRecord::TurnUnavailable { .. })
        | (
            ForkRecord::WaitingForTurn { .. } | ForkRecord::TurnUnavailable { .. },
            ForkRecord::Preparing { .. },
        )
        | (
            ForkRecord::Preparing { .. } | ForkRecord::Failed { .. },
            ForkRecord::ReadyCopied { .. },
        ) => {}
        (
            ForkRecord::Preparing { point, .. } | ForkRecord::Failed { point, .. },
            ForkRecord::Failed { point: next, .. },
        ) if point == next => {}
        _ => crate::bail!("invalid fork state transition for session {session}"),
    }
    let (state, point, error) = record.preparation();
    let changed = transaction.execute(
        "UPDATE fork SET state = ?2, provider_session_id = ?4, provider_checkpoint_id = ?5,
                         error = ?6
         WHERE session_id = ?1 AND source_turn_id IS ?3",
        params![
            session,
            StateCode(state),
            current.source_turn(),
            point.and_then(|point| point.provider_session_id.as_deref()),
            point.and_then(|point| point.checkpoint_id.as_deref()),
            error
        ],
    )?;
    ensure!(
        changed == 1,
        "fork for session {session} does not own the selected turn"
    );
    Ok(())
}

pub fn session_parent(connection: &Connection, session: &str) -> Result<(SessionParent, String)> {
    let mut statement = connection
        .prepare_cached("SELECT session_type, parent_id, name FROM session WHERE id = ?1")?;
    let mut rows = statement.query([session])?;
    let row = rows
        .next()?
        .with_context(|| format!("session ancestor {session} is missing"))?;
    Ok((SessionParent::decode(row, 0, 1)?, row.get(2)?))
}
