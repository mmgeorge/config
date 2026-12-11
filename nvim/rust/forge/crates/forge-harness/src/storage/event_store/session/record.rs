use std::collections::HashSet;

use anyhow::{Context, Result, ensure};
use forge_provider_api::{ProviderId, ServiceTier};
use rusqlite::{Connection, OptionalExtension, Row, params};
use serde::{Deserialize, Serialize, de::value::StrDeserializer};

use crate::{
    agent::{AgentSelection, AgentSource},
    session::{AccessPolicy, AsideOrigin, AutoCompaction, ProviderForkPoint},
};

use super::super::state_code::{StateCode, StoredState, UnknownStateCode};
use super::{SessionRow, SessionSettings, read_json};

/// Identify how a session was created and retain its immediate source or spawning session.
#[derive(Clone, Debug, Eq, PartialEq)]
pub(in crate::storage) enum SessionParent {
    Conversation,
    Aside(String),
    Background,
    Subagent(String),
    Fork(String),
    InlineDiscussion(Option<String>),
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

/// Capture the child's identity and invocation defaults at spawn.
#[derive(Clone, Debug)]
pub(in crate::storage::event_store) struct SubagentSelection {
    /// Optional label for the resolved child profile.
    pub(in crate::storage::event_store) nickname: Option<String>,
    /// Origin of the managed conversation.
    pub(in crate::storage::event_store) source: AgentSource,
    /// Provider controls and access ceiling captured before the first assignment.
    pub(in crate::storage::event_store) selection: AgentSelection,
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
    Subagent,
    Fork,
    InlineDiscussion,
}

/// Update a derived name and return the row's current name for the resident owner.
pub(super) fn change_automatic_name(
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

/// Identify a persisted fork lifecycle state without decoding its preparation.
#[derive(Clone, Copy)]
pub(in crate::storage::event_store) enum ForkState {
    Ready,
    WaitingForTurn,
    TurnUnavailable,
    Preparing,
    Failed,
    ReadyCopied,
}

impl SessionParent {
    /// Decode the persisted creation type and validate its parent relationship.
    pub(in crate::storage::event_store) fn decode(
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
            (SessionType::Subagent, Some(parent)) => Ok(Self::Subagent(parent)),
            (SessionType::Fork, Some(parent)) => Ok(Self::Fork(parent)),
            (SessionType::InlineDiscussion, parent) => Ok(Self::InlineDiscussion(parent)),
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
    pub(in crate::storage) fn columns(&self) -> (i64, Option<&str>) {
        let (kind, parent) = match self {
            Self::Conversation => (SessionType::Conversation, None),
            Self::Aside(parent) => (SessionType::Aside, Some(parent.as_str())),
            Self::Background => (SessionType::Background, None),
            Self::Subagent(parent) => (SessionType::Subagent, Some(parent.as_str())),
            Self::Fork(parent) => (SessionType::Fork, Some(parent.as_str())),
            Self::InlineDiscussion(parent) => (SessionType::InlineDiscussion, parent.as_deref()),
        };
        (kind.storage_code(), parent)
    }

    /// Get the immediate history source for a creation type that inherits a timeline.
    pub(super) fn history_source(&self) -> Option<&str> {
        match self {
            Self::Aside(parent) | Self::Fork(parent) => Some(parent),
            Self::InlineDiscussion(parent) => parent.as_deref(),
            Self::Conversation | Self::Background | Self::Subagent(_) => None,
        }
    }
}

impl ForkRecord {
    /// Decode one fork row and reject payloads that cannot belong to its state.
    pub(in crate::storage::event_store) fn decode(row: &rusqlite::Row<'_>) -> Result<Self> {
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
            _ => anyhow::bail!("fork state disagrees with its stored boundary or preparation"),
        };
        record.validate()?;
        Ok(record)
    }

    /// Get the source turn retained by the fork, including after native success.
    pub(super) fn source_turn(&self) -> Option<i64> {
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
            SessionParent::InlineDiscussion(Some(parent)) => {
                resolve_aside = false;
                current = parent;
            }
            SessionParent::Conversation
            | SessionParent::Subagent(_)
            | SessionParent::InlineDiscussion(None) => return Ok(context),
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
            | SessionParent::InlineDiscussion(_)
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
            ForkRecord::Ready { .. } | ForkRecord::WaitingForTurn { .. } | ForkRecord::Preparing { .. }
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
        | (
            ForkRecord::Preparing { .. } | ForkRecord::Failed { .. },
            ForkRecord::ReadyCopied { .. },
        ) => {}
        (
            ForkRecord::Preparing { point, .. } | ForkRecord::Failed { point, .. },
            ForkRecord::Failed { point: next, .. },
        ) if point == next => {}
        _ => anyhow::bail!("invalid fork state transition for session {session}"),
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

/// Persist the captured profile in the transaction that creates its subagent session.
pub(in crate::storage::event_store) fn create_subagent(
    transaction: &Connection,
    session: &SessionRow,
    captured: &SubagentSelection,
) -> Result<()> {
    ensure!(
        !transaction.is_autocommit(),
        "subagent creation requires a transaction"
    );
    ensure!(
        matches!(session.parent, SessionParent::Subagent(_)),
        "session {} is not a subagent",
        session.id
    );
    let selection = &captured.selection;
    ensure!(
        session.provider == selection.provider.as_str(),
        "session {} has a different provider from its captured profile",
        session.id
    );
    transaction.execute(
        "INSERT INTO subagent (session_id, profile, model_id, service_tier, nickname, source,
                               instructions, builtin_agent_id, forked, reasoning_effort,
                               context_window, approval_mode, write_access)
         VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8, ?9, ?10, ?11, ?12, ?13)",
        params![
            session.id,
            selection.profile,
            selection.model,
            StateCode(selection.service_tier),
            captured.nickname,
            scalar_encode(captured.source)?,
            selection.instructions,
            selection.builtin.map(scalar_encode).transpose()?,
            selection.forked,
            selection.reasoning_effort,
            selection.context_window,
            scalar_encode(selection.approval_mode)?,
            scalar_encode(selection.access.write_access)?,
        ],
    )?;
    Ok(())
}

/// Get the captured profile from the subagent row and its owning session.
pub(in crate::storage::event_store) fn subagent(
    connection: &Connection,
    session: &str,
) -> Result<Option<SubagentSelection>> {
    let mut statement = connection.prepare_cached(
        "SELECT subagent.*, child.provider FROM subagent
         JOIN session AS child ON child.id = subagent.session_id WHERE child.id = ?1",
    )?;
    let mut rows = statement.query([session])?;
    rows.next()?.map(decode_subagent).transpose()
}

/// Decode a captured profile with its child provider identity.
///
/// Only the stored write ceiling constrains the current root access policy.
pub(in crate::storage::event_store) fn decode_subagent(row: &Row<'_>) -> Result<SubagentSelection> {
    let StateCode(service_tier) = row.get::<_, StateCode<ServiceTier>>("service_tier")?;
    let builtin: Option<String> = row.get("builtin_agent_id")?;
    Ok(SubagentSelection {
        nickname: row.get("nickname")?,
        source: scalar_decode(row.get_ref("source")?.as_str()?)?,
        selection: AgentSelection {
            profile: row.get("profile")?,
            instructions: row.get("instructions")?,
            builtin: builtin.as_deref().map(scalar_decode).transpose()?,
            provider: ProviderId::new(row.get::<_, String>("provider")?)?,
            forked: row.get("forked")?,
            model: row.get("model_id")?,
            reasoning_effort: row.get("reasoning_effort")?,
            context_window: row.get("context_window")?,
            service_tier,
            access: AccessPolicy {
                write_access: scalar_decode(row.get_ref("write_access")?.as_str()?)?,
                ..AccessPolicy::default()
            },
            approval_mode: scalar_decode(row.get_ref("approval_mode")?.as_str()?)?,
        },
    })
}

fn scalar_encode(value: impl Serialize) -> Result<String> {
    match serde_json::to_value(value)? {
        serde_json::Value::String(value) => Ok(value),
        _ => anyhow::bail!("captured subagent setting is not a string"),
    }
}

fn scalar_decode<'value, Value: Deserialize<'value>>(value: &'value str) -> Result<Value> {
    Ok(Value::deserialize(StrDeserializer::<
        serde::de::value::Error,
    >::new(value))?)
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
            Self::Subagent => 4,
            Self::Fork => 5,
            Self::InlineDiscussion => 6,
        }
    }

    fn decode_storage_code(code: i64) -> Result<Self, UnknownStateCode> {
        match code {
            0 => Ok(Self::Conversation),
            1 => Ok(Self::Aside),
            2 => Ok(Self::Background),
            4 => Ok(Self::Subagent),
            5 => Ok(Self::Fork),
            6 => Ok(Self::InlineDiscussion),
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
            Self::ReadyCopied => 5,
        }
    }

    fn decode_storage_code(code: i64) -> Result<Self, UnknownStateCode> {
        match code {
            0 => Ok(Self::Ready),
            1 => Ok(Self::WaitingForTurn),
            2 => Ok(Self::TurnUnavailable),
            3 => Ok(Self::Preparing),
            4 => Ok(Self::Failed),
            5 => Ok(Self::ReadyCopied),
            _ => Err(UnknownStateCode::new("ForkState", code)),
        }
    }
}

#[cfg(test)]
pub(in crate::storage::event_store) mod tests {
    use super::*;

    /// Build a captured profile for a fixture child session.
    pub(in crate::storage::event_store) fn captured_profile(
        provider: &str,
    ) -> Result<SubagentSelection> {
        Ok(SubagentSelection {
            nickname: None,
            source: AgentSource::Model,
            selection: AgentSelection {
                profile: "worker".into(),
                model: "mock".into(),
                service_tier: ServiceTier::Standard,
                builtin: None,
                instructions: "Inspect the workspace.".into(),
                provider: ProviderId::new(provider)?,
                forked: false,
                reasoning_effort: "low".into(),
                context_window: None,
                access: AccessPolicy::default(),
                approval_mode: crate::session::ApprovalMode::Ask,
            },
        })
    }

    fn database() -> Result<Connection> {
        let connection = Connection::open_in_memory()?;
        connection.pragma_update(None, "foreign_keys", true)?;
        connection.execute_batch(include_str!("../schema.sql"))?;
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
            SessionParent::InlineDiscussion(Some("fork".into())),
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
        let mut child =
            SessionRow::from_session(&crate::storage::test::session("nested", "."), None);
        child.parent = SessionParent::Subagent("first".into());
        super::super::create(&transaction, &child)?;
        transaction.execute("UPDATE session SET deleted = 1 WHERE id = 'first'", [])?;
        let captured = captured_profile(&child.provider)?;
        create_subagent(&transaction, &child, &captured)?;
        transaction.commit()?;

        assert_eq!(subagent_root(&connection, "nested")?, "fork");
        assert_eq!(subagent_tree(&connection, "fork")?, ["nested"]);
        assert!(subagent_tree(&connection, "source")?.is_empty());
        let loaded = subagent(&connection, "nested")?.context("nested profile was lost")?;
        assert_eq!(loaded.selection.profile, captured.selection.profile);
        assert!(
            session_parent(&connection, "nested")?
                .0
                .history_source()
                .is_none()
        );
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

    /// Keep a completed fork's source turn across a persisted state transition.
    #[test]
    fn fork_record_keeps_the_selected_turn_after_native_success() -> Result<()> {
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
            source_turn_id: Some(7),
            point: point.clone(),
        };
        update_fork(&transaction, "fork", &preparing)?;
        let failed = ForkRecord::Failed {
            source_turn_id: Some(7),
            point,
            error: "provider refused".into(),
        };
        update_fork(&transaction, "fork", &failed)?;
        assert_eq!(fork(&transaction, "fork")?, Some(failed));
        assert!(update_fork(&transaction, "fork", &ForkRecord::Ready { source_turn_id: None }).is_err());
        assert!(
            update_fork(
                &transaction,
                "fork",
                &ForkRecord::ReadyCopied {
                    source_turn_id: None
                },
            )
            .is_err()
        );
        let copied = ForkRecord::ReadyCopied {
            source_turn_id: Some(7),
        };
        update_fork(&transaction, "fork", &copied)?;
        transaction.commit()?;
        assert_eq!(fork(&connection, "fork")?, Some(copied));
        assert_eq!(
            session_parent(&connection, "fork")?.0.history_source(),
            Some("source")
        );
        Ok(())
    }

    /// Read completed forks that never saved a source turn or previously cleared it.
    #[test]
    fn copied_fork_without_a_saved_turn_stays_readable() -> Result<()> {
        let connection = database()?;
        insert_session(&connection, "source", SessionParent::Conversation)?;
        insert_session(&connection, "fork", SessionParent::Fork("source".into()))?;
        connection.execute(
            "INSERT INTO fork (session_id, state) VALUES ('fork', 5)",
            [],
        )?;
        assert_eq!(
            fork(&connection, "fork")?,
            Some(ForkRecord::ReadyCopied {
                source_turn_id: None
            })
        );
        Ok(())
    }
}
