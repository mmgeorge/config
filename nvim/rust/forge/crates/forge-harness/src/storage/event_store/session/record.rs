use std::collections::HashSet;

use anyhow::{Context, Result, ensure};
use forge_provider_api::ServiceTier;
use rusqlite::{Connection, OptionalExtension, params};

use crate::session::{AsideOrigin, AutoCompaction, ProviderForkPoint};

use super::super::state_code::{StateCode, StoredState, UnknownStateCode};
use super::{SessionSettings, read_json};

/// Identify how a session was created and retain its immediate source or spawning session.
#[derive(Clone, Debug, Eq, PartialEq)]
pub(in crate::storage::event_store) enum SessionParent {
    Conversation,
    Aside(String),
    Background,
    PlanViewThread(String),
    Subagent(String),
    Fork(String),
}

/// Resolve the inherited runtime context separately from the session's creation type.
#[derive(Default)]
pub(in crate::storage::event_store) struct InheritedContext {
    pub(super) aside: Option<AsideOrigin>,
    pub(super) background: bool,
}

/// Keep the selected source turn and any native preparation required to materialize it.
#[derive(Clone, Debug, Eq, PartialEq)]
pub(in crate::storage::event_store) enum ForkRecord {
    Ready {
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
        source_turn_id: i64,
        point: ProviderForkPoint,
    },
    Failed {
        source_turn_id: i64,
        point: ProviderForkPoint,
        error: String,
    },
}

/// Identify the immediate history source and the turn inherited from its visible history.
pub(in crate::storage::event_store) struct HistoryEdge {
    pub(in crate::storage::event_store) source_session_id: String,
    pub(in crate::storage::event_store) source_turn_id: Option<i64>,
}

/// Read the spawn-time selection used by historical Agents rows.
#[derive(Clone, Debug, Eq, PartialEq)]
pub(in crate::storage::event_store) struct SubagentSelection {
    pub(in crate::storage::event_store) profile: String,
    pub(in crate::storage::event_store) model_id: String,
    pub(in crate::storage::event_store) service_tier: ServiceTier,
}

/// Describe a saved Background conversation using only its session row.
#[derive(Clone, serde::Serialize)]
pub(crate) struct BackgroundSession {
    pub(crate) id: String,
    pub(crate) workspace: String,
    pub(crate) name: String,
    pub(crate) provider: String,
    pub(crate) model: String,
    pub(crate) auto_compaction: AutoCompaction,
    pub(crate) updated_at_ms: i64,
}

#[derive(Clone, Copy)]
enum SessionType {
    Conversation,
    Aside,
    Background,
    PlanViewThread,
    Subagent,
    Fork,
}

/// Identify a persisted fork lifecycle state without decoding its preparation.
#[derive(Clone, Copy)]
pub(in crate::storage::event_store) enum ForkState {
    Ready,
    WaitingForTurn,
    TurnUnavailable,
    Preparing,
    Failed,
}

impl SessionParent {
    /// Decode the persisted creation type and validate its parent relationship.
    pub(super) fn decode(
        row: &rusqlite::Row<'_>,
        kind_column: usize,
        parent_column: usize,
    ) -> rusqlite::Result<Self> {
        let StateCode(kind) = row.get::<_, StateCode<SessionType>>(kind_column)?;
        let parent = row.get(parent_column)?;
        match (kind, parent) {
            (SessionType::Conversation, None) => Ok(Self::Conversation),
            (SessionType::Background, None) => Ok(Self::Background),
            (SessionType::Aside, Some(parent)) => Ok(Self::Aside(parent)),
            (SessionType::PlanViewThread, Some(parent)) => Ok(Self::PlanViewThread(parent)),
            (SessionType::Subagent, Some(parent)) => Ok(Self::Subagent(parent)),
            (SessionType::Fork, Some(parent)) => Ok(Self::Fork(parent)),
            _ => Err(rusqlite::Error::FromSqlConversionFailure(
                parent_column,
                rusqlite::types::Type::Text,
                std::io::Error::new(
                    std::io::ErrorKind::InvalidData,
                    "session creation type disagrees with its stored parent",
                )
                .into(),
            )),
        }
    }

    /// Get the persisted type code and immediate parent for session insertion.
    pub(super) fn columns(&self) -> (i64, Option<&str>) {
        let (kind, parent) = match self {
            Self::Conversation => (SessionType::Conversation, None),
            Self::Aside(parent) => (SessionType::Aside, Some(parent.as_str())),
            Self::Background => (SessionType::Background, None),
            Self::PlanViewThread(parent) => (SessionType::PlanViewThread, Some(parent.as_str())),
            Self::Subagent(parent) => (SessionType::Subagent, Some(parent.as_str())),
            Self::Fork(parent) => (SessionType::Fork, Some(parent.as_str())),
        };
        (kind.storage_code(), parent)
    }

    /// Get the immediate history source for a creation type that inherits a timeline.
    pub(super) fn history_source(&self) -> Option<&str> {
        match self {
            Self::Aside(parent) | Self::PlanViewThread(parent) | Self::Fork(parent) => Some(parent),
            Self::Conversation | Self::Background | Self::Subagent(_) => None,
        }
    }
}

impl ForkRecord {
    /// Decode one fork row and reject payloads that cannot belong to its state.
    pub(super) fn decode(row: &rusqlite::Row<'_>) -> Result<Self> {
        use ForkState::{Failed, Preparing, Ready, TurnUnavailable, WaitingForTurn};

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
            (WaitingForTurn, Some(source_turn_id), None, None, None) => {
                Self::WaitingForTurn { source_turn_id }
            }
            (TurnUnavailable, Some(source_turn_id), None, None, Some(error)) => {
                Self::TurnUnavailable {
                    source_turn_id,
                    error,
                }
            }
            (Preparing, Some(source_turn_id), Some(provider_session_id), checkpoint_id, None) => {
                Self::Preparing {
                    source_turn_id,
                    point: ProviderForkPoint {
                        provider_session_id: Some(provider_session_id),
                        checkpoint_id,
                    },
                }
            }
            (
                Failed,
                Some(source_turn_id),
                Some(provider_session_id),
                checkpoint_id,
                Some(error),
            ) => Self::Failed {
                source_turn_id,
                point: ProviderForkPoint {
                    provider_session_id: Some(provider_session_id),
                    checkpoint_id,
                },
                error,
            },
            _ => anyhow::bail!("fork state disagrees with its stored boundary or preparation"),
        };
        record.validate()?;
        Ok(record)
    }

    /// Get the retained source turn, including after native preparation succeeds.
    pub(super) fn source_turn(&self) -> Option<i64> {
        match self {
            Self::Ready { source_turn_id } => *source_turn_id,
            Self::WaitingForTurn { source_turn_id }
            | Self::TurnUnavailable { source_turn_id, .. }
            | Self::Preparing { source_turn_id, .. }
            | Self::Failed { source_turn_id, .. } => Some(*source_turn_id),
        }
    }

    /// Get the turn whose snapshot is visible through the fork.
    pub(in crate::storage::event_store) fn inherited_turn(&self) -> Option<i64> {
        match self {
            Self::Ready { source_turn_id } => *source_turn_id,
            Self::Preparing { source_turn_id, .. } | Self::Failed { source_turn_id, .. } => {
                Some(*source_turn_id)
            }
            Self::WaitingForTurn { .. } | Self::TurnUnavailable { .. } => None,
        }
    }

    fn validate(&self) -> Result<()> {
        ensure!(
            self.source_turn().is_none_or(|id| id > 0),
            "invalid selected source turn"
        );
        if let Self::Preparing { point, .. } | Self::Failed { point, .. } = self {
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
        }
        Ok(())
    }

    fn preparation(&self) -> (ForkState, Option<&ProviderForkPoint>, Option<&str>) {
        match self {
            Self::Ready { .. } => (ForkState::Ready, None, None),
            Self::WaitingForTurn { .. } => (ForkState::WaitingForTurn, None, None),
            Self::TurnUnavailable { error, .. } => (ForkState::TurnUnavailable, None, Some(error)),
            Self::Preparing { point, .. } => (ForkState::Preparing, Some(point), None),
            Self::Failed { point, error, .. } => (ForkState::Failed, Some(point), Some(error)),
        }
    }
}

/// Resolve aside and Background context through the history-source links.
pub(super) fn inherited_context(
    connection: &Connection,
    session: &str,
) -> Result<InheritedContext> {
    let mut seen = HashSet::new();
    let mut current = session.to_owned();
    let mut context = InheritedContext::default();
    let mut resolve_aside = true;
    loop {
        ensure!(
            seen.insert(current.clone()),
            "session ancestry cycle at {current}"
        );
        let (parent, _) = session_parent(connection, &current)?;
        match parent {
            SessionParent::Background => {
                context.background = true;
                return Ok(context);
            }
            SessionParent::Aside(parent) => {
                if resolve_aside {
                    let (_, session_name) = session_parent(connection, &parent)?;
                    context.aside = Some(AsideOrigin {
                        session_id: parent.clone(),
                        session_name,
                    });
                    resolve_aside = false;
                }
                current = parent;
            }
            SessionParent::Fork(parent) => current = parent,
            SessionParent::PlanViewThread(parent) => {
                resolve_aside = false;
                current = parent;
            }
            SessionParent::Conversation | SessionParent::Subagent(_) => return Ok(context),
        }
    }
}

/// Find the first non-subagent ancestor, preserving ordinary forks and asides as roots.
pub(in crate::storage::event_store) fn subagent_root(
    connection: &Connection,
    session: &str,
) -> Result<String> {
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
            | SessionParent::PlanViewThread(_)
            | SessionParent::Fork(_) => return Ok(current),
        }
    }
}

/// Get active descendants reached through subagent ownership edges.
pub(in crate::storage::event_store) fn subagent_tree(
    connection: &Connection,
    root: &str,
) -> Result<Vec<String>> {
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

/// List the active Background conversations saved in the workspace, newest activity first.
pub(super) fn background_catalog(
    connection: &Connection,
    workspace: &str,
) -> Result<Vec<BackgroundSession>> {
    let mut statement = connection.prepare_cached(
        "SELECT id, workspace_path, name, provider, settings, updated_at_ms
         FROM session WHERE workspace_path = ?1 AND session_type = ?2 AND deleted = 0
         ORDER BY updated_at_ms DESC, id DESC",
    )?;
    let sessions = statement.query_map(
        params![workspace, StateCode(SessionType::Background)],
        |row| {
            let settings: SessionSettings = read_json(4, &row.get::<_, String>(4)?)?;
            Ok(BackgroundSession {
                id: row.get(0)?,
                workspace: row.get(1)?,
                name: row.get(2)?,
                provider: row.get(3)?,
                model: settings.applied.model,
                auto_compaction: settings.applied.auto_compaction,
                updated_at_ms: row.get(5)?,
            })
        },
    )?;
    Ok(sessions.collect::<rusqlite::Result<_>>()?)
}

/// Get the fork state and source turn without reading operational events.
pub(in crate::storage::event_store) fn fork(
    connection: &Connection,
    session: &str,
) -> Result<Option<ForkRecord>> {
    let mut statement = connection.prepare_cached(
        "SELECT state, source_turn_id, provider_session_id, provider_checkpoint_id, error
         FROM fork WHERE session_id = ?1",
    )?;
    let mut rows = statement.query([session])?;
    rows.next()?.map(ForkRecord::decode).transpose()
}

/// Read the fork edge for a history-inheriting session.
pub(in crate::storage::event_store) fn history_edge(
    connection: &Connection,
    session: &str,
) -> Result<Option<HistoryEdge>> {
    let (parent, _) = session_parent(connection, session)?;
    let Some(source_session_id) = parent.history_source() else {
        return Ok(None);
    };
    let boundary = fork(connection, session)?.context("session has no required fork record")?;
    Ok(Some(HistoryEdge {
        source_session_id: source_session_id.to_owned(),
        source_turn_id: boundary.inherited_turn(),
    }))
}

/// Insert a fork owned by a newly created history-inheriting session.
///
/// The caller resolves the selected turn in the source's visible history under this transaction.
pub(super) fn create_fork(
    transaction: &Connection,
    session: &str,
    record: &ForkRecord,
) -> Result<()> {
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
            ForkRecord::Ready {
                source_turn_id: None
            } | ForkRecord::WaitingForTurn { .. }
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
pub(super) fn update_fork(
    transaction: &Connection,
    session: &str,
    record: &ForkRecord,
) -> Result<()> {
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
        | (ForkRecord::Preparing { .. } | ForkRecord::Failed { .. }, ForkRecord::Ready { .. }) => {}
        (
            ForkRecord::Preparing { point, .. } | ForkRecord::Failed { point, .. },
            ForkRecord::Failed { point: next, .. },
        ) if point == next => {}
        _ => anyhow::bail!("invalid fork state transition for session {session}"),
    }
    let (state, point, error) = record.preparation();
    let changed = transaction.execute(
        "UPDATE fork SET state = ?2, provider_session_id = ?4, provider_checkpoint_id = ?5, error = ?6
         WHERE session_id = ?1 AND source_turn_id IS ?3",
        params![session, StateCode(state), record.source_turn(),
            point.and_then(|point| point.provider_session_id.as_deref()),
            point.and_then(|point| point.checkpoint_id.as_deref()), error],
    )?;
    ensure!(
        changed == 1,
        "fork for session {session} does not own the selected turn"
    );
    Ok(())
}

/// Persist the display selection in the transaction that creates its subagent session.
pub(in crate::storage::event_store) fn create_subagent(
    transaction: &Connection,
    session: &str,
    selection: &SubagentSelection,
) -> Result<()> {
    ensure!(
        !transaction.is_autocommit(),
        "subagent creation requires a transaction"
    );
    let (parent, _) = session_parent(transaction, session)?;
    ensure!(
        matches!(parent, SessionParent::Subagent(_)),
        "session {session} is not a subagent"
    );
    transaction.execute(
        "INSERT INTO subagent (session_id, profile, model_id, service_tier) VALUES (?1, ?2, ?3, ?4)",
        params![session, selection.profile, selection.model_id, StateCode(selection.service_tier)],
    )?;
    Ok(())
}

/// Get the selected profile, model, and tier from the saved subagent row.
pub(in crate::storage::event_store) fn subagent(
    connection: &Connection,
    session: &str,
) -> Result<Option<SubagentSelection>> {
    Ok(connection
        .query_row(
            "SELECT profile, model_id, service_tier FROM subagent WHERE session_id = ?1",
            [session],
            |row| {
                let StateCode(service_tier) = row.get(2)?;
                Ok(SubagentSelection {
                    profile: row.get(0)?,
                    model_id: row.get(1)?,
                    service_tier,
                })
            },
        )
        .optional()?)
}

fn session_parent(connection: &Connection, session: &str) -> Result<(SessionParent, String)> {
    let mut statement = connection
        .prepare_cached("SELECT session_type, parent_id, name FROM session WHERE id = ?1")?;
    let mut rows = statement.query([session])?;
    let row = rows
        .next()?
        .with_context(|| format!("session ancestor {session} is missing"))?;
    Ok((SessionParent::decode(row, 0, 1)?, row.get(2)?))
}

impl StoredState for SessionType {
    fn storage_code(self) -> i64 {
        match self {
            Self::Conversation => 0,
            Self::Aside => 1,
            Self::Background => 2,
            Self::PlanViewThread => 3,
            Self::Subagent => 4,
            Self::Fork => 5,
        }
    }

    fn decode_storage_code(code: i64) -> Result<Self, UnknownStateCode> {
        match code {
            0 => Ok(Self::Conversation),
            1 => Ok(Self::Aside),
            2 => Ok(Self::Background),
            3 => Ok(Self::PlanViewThread),
            4 => Ok(Self::Subagent),
            5 => Ok(Self::Fork),
            _ => Err(UnknownStateCode::new("SessionType", code)),
        }
    }
}

impl StoredState for ForkState {
    fn storage_code(self) -> i64 {
        match self {
            Self::Ready => 0,
            Self::WaitingForTurn => 1,
            Self::TurnUnavailable => 2,
            Self::Preparing => 3,
            Self::Failed => 4,
        }
    }

    fn decode_storage_code(code: i64) -> Result<Self, UnknownStateCode> {
        match code {
            0 => Ok(Self::Ready),
            1 => Ok(Self::WaitingForTurn),
            2 => Ok(Self::TurnUnavailable),
            3 => Ok(Self::Preparing),
            4 => Ok(Self::Failed),
            _ => Err(UnknownStateCode::new("ForkState", code)),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn database() -> Result<Connection> {
        let connection = Connection::open_in_memory()?;
        connection.pragma_update(None, "foreign_keys", true)?;
        connection.execute_batch(include_str!("../schema_v109.sql"))?;
        Ok(connection)
    }

    fn insert_session(connection: &Connection, id: &str, parent: SessionParent) -> Result<()> {
        let (kind, parent) = parent.columns();
        connection.execute(
            "INSERT INTO session (id, workspace_path, name, session_type, parent_id, provider,
                                  settings, deleted, created_at_ms, updated_at_ms)
             VALUES (?1, '.', ?1, ?2, ?3, 'mock', '{}', 0, 0, 0)",
            params![id, kind, parent],
        )?;
        Ok(())
    }

    #[test]
    fn aside_context_uses_current_origin_and_plan_view_clears_it() -> Result<()> {
        let connection = database()?;
        insert_session(&connection, "workspace", SessionParent::Background)?;
        insert_session(
            &connection,
            "aside",
            SessionParent::Aside("workspace".into()),
        )?;
        insert_session(&connection, "fork", SessionParent::Fork("aside".into()))?;
        insert_session(&connection, "nested", SessionParent::Aside("fork".into()))?;
        insert_session(
            &connection,
            "review",
            SessionParent::PlanViewThread("fork".into()),
        )?;
        connection.execute(
            "UPDATE session SET name = 'renamed' WHERE id = 'workspace'",
            [],
        )?;

        let fork_context = inherited_context(&connection, "fork")?;
        assert!(fork_context.background);
        assert_eq!(
            fork_context.aside,
            Some(AsideOrigin {
                session_id: "workspace".into(),
                session_name: "renamed".into(),
            })
        );
        let nested_context = inherited_context(&connection, "nested")?;
        assert!(nested_context.background);
        assert_eq!(
            nested_context
                .aside
                .context("missing nested origin")?
                .session_id,
            "fork"
        );
        let review_context = inherited_context(&connection, "review")?;
        assert!(review_context.background);
        assert!(review_context.aside.is_none());
        Ok(())
    }

    #[test]
    fn nested_subagent_stops_at_the_first_non_subagent() -> Result<()> {
        let mut connection = database()?;
        let transaction = connection.transaction()?;
        insert_session(&transaction, "source", SessionParent::Conversation)?;
        insert_session(&transaction, "fork", SessionParent::Fork("source".into()))?;
        insert_session(
            &transaction,
            "first",
            SessionParent::Subagent("fork".into()),
        )?;
        insert_session(
            &transaction,
            "nested",
            SessionParent::Subagent("first".into()),
        )?;
        transaction.execute("UPDATE session SET deleted = 1 WHERE id = 'first'", [])?;
        let selection = SubagentSelection {
            profile: "worker".into(),
            model_id: "mock".into(),
            service_tier: ServiceTier::Fast,
        };
        create_subagent(&transaction, "nested", &selection)?;
        transaction.commit()?;

        assert_eq!(subagent_root(&connection, "nested")?, "fork");
        assert_eq!(subagent_tree(&connection, "fork")?, ["nested"]);
        assert!(subagent_tree(&connection, "source")?.is_empty());
        assert_eq!(subagent(&connection, "nested")?, Some(selection));
        assert!(history_edge(&connection, "nested")?.is_none());
        Ok(())
    }

    #[test]
    fn background_catalog_selects_active_workspace_conversations_by_activity() -> Result<()> {
        let connection = database()?;
        insert_session(&connection, "first", SessionParent::Background)?;
        insert_session(&connection, "newest", SessionParent::Background)?;
        insert_session(&connection, "another-workspace", SessionParent::Background)?;
        insert_session(&connection, "deleted", SessionParent::Background)?;
        insert_session(&connection, "fork", SessionParent::Fork("first".into()))?;
        let session = crate::storage::test::session("first", ".");
        let settings = serde_json::to_string(&SessionSettings::from(&session))?;
        connection.execute("UPDATE session SET settings = ?1", [&settings])?;
        connection.execute_batch(
            "UPDATE session SET updated_at_ms = 5 WHERE id = 'newest';
             UPDATE session SET workspace_path = 'other' WHERE id = 'another-workspace';
             UPDATE session SET deleted = 1 WHERE id = 'deleted';",
        )?;

        let catalog = background_catalog(&connection, ".")?;
        let ids = catalog
            .iter()
            .map(|session| session.id.as_str())
            .collect::<Vec<_>>();
        assert_eq!(ids, ["newest", "first"]);
        assert_eq!(catalog[0].model, session.model);
        Ok(())
    }

    #[test]
    fn fork_retains_its_selected_turn_after_failure_and_success() -> Result<()> {
        let mut connection = database()?;
        let transaction = connection.transaction()?;
        insert_session(&transaction, "source", SessionParent::Conversation)?;
        insert_session(&transaction, "fork", SessionParent::Fork("source".into()))?;
        transaction.execute_batch(
            "INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind)
             VALUES (1, 'source', 1, 0, 0);
             INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms)
             VALUES (7, 1, 'mock', 0, 0);",
        )?;
        let waiting = ForkRecord::WaitingForTurn { source_turn_id: 7 };
        create_fork(&transaction, "fork", &waiting)?;
        assert_eq!(fork(&transaction, "fork")?, Some(waiting));
        let point = ProviderForkPoint {
            provider_session_id: Some("native-thread".into()),
            checkpoint_id: Some("native-checkpoint".into()),
        };
        let preparing = ForkRecord::Preparing {
            source_turn_id: 7,
            point: point.clone(),
        };
        update_fork(&transaction, "fork", &preparing)?;
        let failed = ForkRecord::Failed {
            source_turn_id: 7,
            point,
            error: "provider refused".into(),
        };
        update_fork(&transaction, "fork", &failed)?;
        assert_eq!(fork(&transaction, "fork")?, Some(failed));
        assert!(
            update_fork(
                &transaction,
                "fork",
                &ForkRecord::Ready {
                    source_turn_id: None
                }
            )
            .is_err()
        );
        update_fork(
            &transaction,
            "fork",
            &ForkRecord::Ready {
                source_turn_id: Some(7),
            },
        )?;
        transaction.commit()?;
        assert_eq!(
            fork(&connection, "fork")?,
            Some(ForkRecord::Ready {
                source_turn_id: Some(7)
            })
        );
        let edge = history_edge(&connection, "fork")?.context("fork lost its history edge")?;
        assert_eq!(edge.source_session_id, "source");
        assert_eq!(edge.source_turn_id, Some(7));
        Ok(())
    }
}
