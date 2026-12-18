//! Store session metadata and fork preparation in the caller’s transaction.
use crate::ensure;
use crate::{Context, Result};
use rusqlite::{Connection, OptionalExtension, Row, params};
use serde::{Deserialize, Serialize, de::DeserializeOwned};
use std::path::Path;

use super::{SessionParent, record, record::ForkRecord};
const COLUMNS: &str = "id, workspace_path, name, session_type, parent_id,
    task, provider, provider_thread_id, settings, deleted, created_at_ms, updated_at_ms, repository_id";

/// Captures the provider-owned boundary used to materialize one fork.
#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
pub struct ProviderForkPoint {
    #[serde(alias = "backend_session_id")]
    pub provider_session_id: Option<String>,
    pub checkpoint_id: Option<String>,
}

/// Project a pending turn selection or its native preparation for operational callers.
#[derive(Clone, Debug, Eq, PartialEq)]
pub enum ForkState {
    WaitingForTurn {
        turn_id: String,
    },
    TurnUnavailable {
        turn_id: String,
        message: String,
    },
    Preparing {
        point: ProviderForkPoint,
    },
    Failed {
        point: ProviderForkPoint,
        message: String,
    },
}

/// Retain the immediate parent, native turn pin, and preparation state.
#[derive(Clone, Debug)]
pub struct ForkLineage {
    pub parent_id: String,
    pub source_turn_id: Option<i64>,
    pub copied_native_history: bool,
    pub state: Option<ForkState>,
}

/// Session metadata for resume, selectors, and lineage reads.
#[derive(Clone, Debug)]
pub struct SessionRow<Task, Settings> {
    pub id: String,
    pub workspace_path: String,
    /// Hex-encoded Git common directory, absent for untracked or older sessions.
    pub repository_id: Option<String>,
    pub name: String,
    pub parent: SessionParent,
    pub fork: Option<ForkLineage>,
    pub task: Option<Task>,
    pub provider: String,
    pub provider_thread_id: Option<String>,
    pub settings: Settings,
    pub deleted: bool,
    pub created_at_ms: i64,
    pub updated_at_ms: i64,
}

/// Supply owner-local state and observations obtained outside the session row.
#[derive(Default)]
pub struct SessionObservations {
    pub lease_owner: Option<String>,
    pub provider_checkpoint_id: Option<String>,
    pub last_compaction_turn: Option<String>,
}

/// Commit the outcome of a provider-native fork.
pub enum NativeForkOutcome<'outcome> {
    Ready { provider_thread_id: &'outcome str },
    Failed { message: String },
}

/// The owner supplies the typed settings used for native session configuration.
pub trait SessionConfiguration: Clone + Serialize {
    type Overrides: DeserializeOwned;
    type Applied: Serialize;
    fn applied(&self) -> &Self::Applied;
    fn inherit(&mut self, overrides: Option<Self::Overrides>);
}

/// Get the hex-encoded Git common directory for an existing workspace.
///
/// Linked worktrees share an ID. Missing and non-Git workspaces have no ID.
/// Git discovery errors other than a missing repository are returned to the caller.
pub fn repository_id(workspace: &str) -> Result<Option<String>> {
    let path = Path::new(workspace);
    if !path.try_exists()? {
        return Ok(None);
    }
    Ok(forge_git::discover_identity(path)?
        .map(|identity| hex::encode(identity.common_directory.to_string_lossy().as_bytes())))
}

/// Insert an active session in the transaction that selected its fork boundary.
///
/// A new fork starts without a task or native identity. A rejected insert leaves its parent
/// and the parent's events untouched. The caller authorizes the write and canonicalizes its
/// workspace before admission.
pub fn create<Task: Serialize, Settings: SessionConfiguration>(
    transaction: &Connection,
    session: &SessionRow<Task, Settings>,
) -> Result<()> {
    create_with_settings_source(transaction, session, session.parent.history_source())
}

/// Inherit explicit settings from the issuing chat even when an ancestor owns the checkpoint.
pub fn create_with_settings_source<Task: Serialize, Settings: SessionConfiguration>(
    transaction: &Connection,
    session: &SessionRow<Task, Settings>,
    settings_source: Option<&str>,
) -> Result<()> {
    ensure!(
        !transaction.is_autocommit(),
        "session creation requires a write transaction"
    );
    ensure!(!session.deleted, "cannot create a deleted session");
    let mut settings = session.settings.clone();
    let (session_type, parent_id) = session.parent.columns();
    if let Some(parent_id) = parent_id {
        let active: bool = transaction.query_row(
            "SELECT EXISTS(SELECT 1 FROM session WHERE id = ?1 AND deleted = 0)",
            [parent_id],
            |row| row.get(0),
        )?;
        ensure!(active, "parent session {parent_id} is unavailable");
    }
    let fork_record = if let Some(fork) = &session.fork {
        ensure!(
            session.parent.history_source() == Some(fork.parent_id.as_str()),
            "fork lineage disagrees with session history source"
        );
        ensure!(session.task.is_none(), "new fork cannot carry a task");
        ensure!(
            session.provider_thread_id.is_none(),
            "new fork cannot carry a native identity"
        );
        settings.inherit(settings_overrides(
            transaction,
            settings_source.context("fork has no settings source")?,
        )?);
        Some(match (&fork.state, fork.source_turn_id) {
            (Some(ForkState::WaitingForTurn { turn_id }), Some(source_turn_id)) => {
                ensure!(
                    crate::identity::row_id(turn_id)? == source_turn_id,
                    "waiting fork has mismatched turn identities"
                );
                validate_turn_owner(transaction, &fork.parent_id, source_turn_id)?;
                ForkRecord::WaitingForTurn { source_turn_id }
            }
            (Some(ForkState::Preparing { point }), source_turn_id) => {
                validate_native_point(point)?;
                if let Some(source_turn_id) = source_turn_id {
                    validate_checkpoint(transaction, &fork.parent_id, source_turn_id)?;
                }
                ForkRecord::Preparing {
                    source_turn_id,
                    point: point.clone(),
                }
            }
            (None, source_turn_id) => {
                if let Some(source_turn_id) = source_turn_id {
                    validate_turn_owner(transaction, &fork.parent_id, source_turn_id)?;
                }
                ForkRecord::Ready { source_turn_id }
            }
            _ => crate::bail!("invalid initial fork boundary"),
        })
    } else {
        ensure!(
            session.parent.history_source().is_none(),
            "history-inheriting session requires a fork record"
        );
        None
    };
    let repository_id = match &session.repository_id {
        Some(id) => Some(id.clone()),
        None => repository_id(&session.workspace_path)?,
    };
    let sql = format!(
        "INSERT INTO session ({COLUMNS})
         VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8, ?9, 0, ?10, ?11, ?12)"
    );
    transaction
        .execute(
            &sql,
            params![
                session.id,
                session.workspace_path,
                session.name,
                session_type,
                parent_id,
                session
                    .task
                    .as_ref()
                    .map(serde_json::to_string)
                    .transpose()?,
                session.provider,
                session.provider_thread_id,
                serde_json::to_string(&settings)?,
                session.created_at_ms,
                session.updated_at_ms,
                repository_id,
            ],
        )
        .with_context(|| format!("create session {}", session.id))?;
    if let Some(fork_record) = fork_record {
        record::create_fork(transaction, &session.id, &fork_record)?;
    }
    Ok(())
}

/// Get active session metadata by ID. A tombstone is invisible to callers reopening sessions.
pub fn get<Task: DeserializeOwned, Settings: DeserializeOwned>(
    connection: &Connection,
    id: &str,
) -> Result<Option<SessionRow<Task, Settings>>> {
    let sql = format!("SELECT {COLUMNS} FROM session WHERE id = ?1 AND deleted = 0");
    let row = connection.query_row(&sql, [id], read_row).optional()?;
    row.map(|row| with_fork(connection, row)).transpose()
}

/// List active rows by most recent activity, optionally scoped to a canonical workspace.
pub fn list<Task: DeserializeOwned, Settings: DeserializeOwned>(
    connection: &Connection,
    workspace: Option<&str>,
) -> Result<Vec<SessionRow<Task, Settings>>> {
    let scope = if workspace.is_some() {
        " AND workspace_path = ?1"
    } else {
        ""
    };
    let sql = format!(
        "SELECT {COLUMNS} FROM session WHERE deleted = 0{scope} ORDER BY updated_at_ms DESC, id"
    );
    let mut statement = connection.prepare_cached(&sql)?;
    let rows = statement.query_map(rusqlite::params_from_iter(workspace), read_row)?;
    rows.map(|row| with_fork(connection, row?)).collect()
}

/// Save an automatic name only for the still-current opening of an unnamed session.
/// An explicit rename releases the opening's claim even when the text stays the same.
pub fn rename(
    connection: &Connection,
    id: &str,
    name: &str,
    opening_exchange_id: Option<&str>,
    now_ms: i64,
) -> Result<()> {
    let opening = opening_exchange_id
        .map(crate::identity::row_id)
        .transpose()?;
    let updated = connection.execute(
        "UPDATE session SET name = ?2, updated_at_ms = max(updated_at_ms, ?3),
            settings = CASE WHEN ?4 IS NULL THEN json_remove(settings, '$.automatic_name_exchange_id')
                            ELSE json_set(settings, '$.automatic_name_exchange_id', ?4) END
         WHERE id = ?1 AND deleted = 0 AND (?4 IS NULL OR (name = '' AND ?4 = (
             SELECT id FROM exchange WHERE session_id = ?1 AND assigning_exchange_id IS NULL
               AND history_disposition = ?5 AND retracted_at_ms IS NULL
             ORDER BY opened_at_ms, id LIMIT 1
         )))",
        params![
            id,
            name,
            now_ms,
            opening,
            crate::state_code::StateCode(forge_exchange::HistoryDisposition::Current),
        ],
    )?;
    ensure!(
        opening.is_none() || updated == 1,
        "Session name or opening exchange changed during generation"
    );
    ensure!(updated == 1, "session {id} is unavailable");
    Ok(())
}

/// Save or clear the selected workflow in the transaction committing its related records.
pub fn set_task<Task: Serialize>(
    transaction: &Connection,
    id: &str,
    task: Option<&Task>,
    now_ms: i64,
) -> Result<()> {
    ensure!(
        !transaction.is_autocommit(),
        "task updates require a write transaction"
    );
    let updated = transaction.execute(
        "UPDATE session SET task = ?2, updated_at_ms = max(updated_at_ms, ?3)
         WHERE id = ?1 AND deleted = 0",
        params![id, task.map(serde_json::to_string).transpose()?, now_ms],
    )?;
    ensure!(updated == 1, "session {id} is unavailable");
    Ok(())
}

/// Publish applied settings after provider reconfiguration, preserving an established conversation.
///
/// Before native turn resolution, a provisional conversation can be replaced. A fork with a
/// selected source turn or copied native history already has established history.
pub fn set_settings(
    connection: &Connection,
    id: &str,
    settings: &impl SessionConfiguration,
    provider_thread_id: Option<&str>,
    now_ms: i64,
) -> Result<()> {
    if let Some(thread_id) = provider_thread_id {
        ensure!(
            !thread_id.trim().is_empty(),
            "native conversation identity is empty"
        );
    }
    let updated = connection.execute(
        "UPDATE session SET settings = json_set(settings, '$.applied', json(?2)), provider_thread_id = ?3,
             updated_at_ms = max(updated_at_ms, ?4)
         WHERE id = ?1 AND deleted = 0
           AND (provider_thread_id IS ?3 OR NOT EXISTS (SELECT 1 FROM fork WHERE session_id = ?1 AND state <> 0))
           AND (provider_thread_id IS ?3 OR provider_thread_id IS NULL OR (
               NOT EXISTS (SELECT 1 FROM fork WHERE session_id = ?1
                   AND ((source_turn_id IS NOT NULL AND state <> ?6) OR state = ?5))
               AND NOT EXISTS (
                   SELECT 1 FROM exchange JOIN turn ON turn.exchange_id = exchange.id
                   WHERE exchange.session_id = ?1
                     AND (turn.native_turn_id IS NOT NULL OR turn.provider_boundary_id IS NOT NULL)
               )
           ))",
        params![
            id,
            serde_json::to_string(settings.applied())?,
            provider_thread_id,
            now_ms,
            crate::state_code::StateCode(super::ForkState::ReadyCopied),
            // A continued chat's source turn bounds displayed history, not a native copy.
            crate::state_code::StateCode(super::ForkState::Ready),
        ],
    )?;
    ensure!(
        updated == 1,
        "session {id} is unavailable or the configuration changed its established native conversation"
    );
    Ok(())
}

/// Read the explicit portable layer. None means that the session has no saved layer.
pub fn settings_overrides<PortableSettings: DeserializeOwned>(
    connection: &Connection,
    id: &str,
) -> Result<Option<PortableSettings>> {
    read_settings_member(connection, id, "$.overrides")
}

/// Replace the portable layer without changing provider settings or application evidence.
pub fn set_settings_overrides(
    transaction: &Connection,
    id: &str,
    overrides: &impl Serialize,
) -> Result<()> {
    write_settings_member(transaction, id, "$.overrides", overrides)
}

/// Read the last accepted or confirmed application for a session.
pub fn settings_application<SettingsApplication: DeserializeOwned>(
    connection: &Connection,
    id: &str,
) -> Result<Option<SettingsApplication>> {
    read_settings_member(connection, id, "$.application")
}

/// Save application evidence without overwriting concurrent settings writers' members.
pub fn set_settings_application(
    transaction: &Connection,
    id: &str,
    application: &impl Serialize,
) -> Result<()> {
    write_settings_member(transaction, id, "$.application", application)
}

fn read_settings_member<T: DeserializeOwned>(
    connection: &Connection,
    id: &str,
    path: &str,
) -> Result<Option<T>> {
    Ok(connection
        .query_row(
            "SELECT json_extract(settings, ?2) FROM session WHERE id = ?1 AND deleted = 0",
            params![id, path],
            |row| read_optional_json(row, 0),
        )
        .optional()?
        .flatten())
}

fn write_settings_member(
    transaction: &Connection,
    id: &str,
    path: &str,
    value: &impl Serialize,
) -> Result<()> {
    ensure!(
        !transaction.is_autocommit(),
        "settings updates require a write transaction"
    );
    let updated = transaction.execute(
        "UPDATE session SET settings = json_set(settings, ?2, json(?3))
         WHERE id = ?1 AND deleted = 0",
        params![id, path, serde_json::to_string(value)?],
    )?;
    ensure!(updated == 1, "session {id} is unavailable");
    Ok(())
}

/// Hide an active session while retaining its lineage and owned history for cleanup.
///
/// The caller holds the session lock until the tombstone commits. Repeating a committed
/// deletion or naming a missing session has no effect.
pub fn mark_deleted(connection: &Connection, id: &str, now_ms: i64) -> Result<bool> {
    Ok(connection.execute(
        "UPDATE session SET deleted = 1, updated_at_ms = max(updated_at_ms, ?2)
         WHERE id = ?1 AND deleted = 0",
        params![id, now_ms],
    )? == 1)
}

/// Publish the native point read from the child's pinned turn in this transaction.
pub fn publish_fork_boundary(
    transaction: &Connection,
    id: &str,
    source_turn_id: i64,
    point: ProviderForkPoint,
    now_ms: i64,
) -> Result<()> {
    ensure!(
        !transaction.is_autocommit(),
        "fork publication requires a write transaction"
    );
    waiting_fork(transaction, id, source_turn_id)?;
    validate_native_point(&point)?;
    record::update_fork(
        transaction,
        id,
        &ForkRecord::Preparing {
            source_turn_id: Some(source_turn_id),
            point,
        },
    )?;
    touch_fork(transaction, id, now_ms)
}

/// Record why a pinned turn could not supply a native boundary, preserving its selection.
pub fn fail_pending_fork(
    transaction: &Connection,
    id: &str,
    source_turn_id: i64,
    message: String,
    now_ms: i64,
) -> Result<()> {
    ensure!(
        !transaction.is_autocommit(),
        "fork failure requires a write transaction"
    );
    waiting_fork(transaction, id, source_turn_id)?;
    record::update_fork(
        transaction,
        id,
        &ForkRecord::TurnUnavailable {
            source_turn_id,
            error: message,
        },
    )?;
    touch_fork(transaction, id, now_ms)
}

/// Commit a matching native result, keeping a failed preparation available for retry.
///
/// Success publishes the native identity and clears preparation without releasing the source turn.
/// A result for another point, a deleted child, or an already completed fork is rejected.
pub fn settle_native_fork(
    transaction: &Connection,
    id: &str,
    expected: &ProviderForkPoint,
    outcome: NativeForkOutcome<'_>,
    now_ms: i64,
) -> Result<()> {
    ensure!(
        !transaction.is_autocommit(),
        "native fork settlement requires a write transaction"
    );
    let record = record::fork(transaction, id)?.context("fork preparation is unavailable")?;
    let source_turn_id = match &record {
        ForkRecord::Preparing {
            source_turn_id,
            point,
        }
        | ForkRecord::Failed {
            source_turn_id,
            point,
            ..
        } if point == expected => *source_turn_id,
        _ => crate::bail!("session {id} has no matching native fork preparation"),
    };
    let (provider_thread_id, next) = match outcome {
        NativeForkOutcome::Ready { provider_thread_id } => {
            ensure!(
                !provider_thread_id.trim().is_empty(),
                "native conversation identity is empty"
            );
            (
                Some(provider_thread_id),
                ForkRecord::ReadyCopied { source_turn_id },
            )
        }
        NativeForkOutcome::Failed { message } => (
            None,
            ForkRecord::Failed {
                source_turn_id,
                point: expected.clone(),
                error: message,
            },
        ),
    };
    let updated = transaction.execute(
        "UPDATE session SET provider_thread_id = ?2, updated_at_ms = max(updated_at_ms, ?3)
         WHERE id = ?1 AND deleted = 0",
        params![id, provider_thread_id, now_ms],
    )?;
    ensure!(updated == 1, "session {id} is unavailable");
    record::update_fork(transaction, id, &next)
}

fn touch_fork(transaction: &Connection, id: &str, now_ms: i64) -> Result<()> {
    let updated = transaction.execute(
        "UPDATE session SET updated_at_ms = max(updated_at_ms, ?2) WHERE id = ?1 AND deleted = 0",
        params![id, now_ms],
    )?;
    ensure!(updated == 1, "session {id} is unavailable");
    Ok(())
}

fn waiting_fork(transaction: &Connection, id: &str, source_turn_id: i64) -> Result<()> {
    let record = record::fork(transaction, id)?.context("session has no fork preparation")?;
    let pinned = match record {
        ForkRecord::WaitingForTurn { source_turn_id }
        | ForkRecord::TurnUnavailable { source_turn_id, .. } => Some(source_turn_id),
        ForkRecord::Ready { .. }
        | ForkRecord::ReadyCopied { .. }
        | ForkRecord::Preparing { .. }
        | ForkRecord::Failed { .. } => None,
    };
    ensure!(
        pinned == Some(source_turn_id),
        "session {id} is not waiting for pinned turn {source_turn_id}",
    );
    Ok(())
}

fn validate_checkpoint(connection: &Connection, session: &str, turn_id: i64) -> Result<()> {
    let (owner, exchange): (String, i64) = connection.query_row(
        "SELECT exchange.session_id, exchange.id FROM turn JOIN exchange ON exchange.id = turn.exchange_id
         WHERE turn.id = ?1",
        [turn_id],
        |row| Ok((row.get(0)?, row.get(1)?)),
    )?;
    if owner == session {
        return validate_turn_owner(connection, session, turn_id);
    }
    ensure!(
        crate::fork_lineage::inherited_exchange_ids(connection, session)?.contains(&exchange)
            && crate::fork_lineage::checkpoint_source(connection, session, &owner)? == session,
        "turn {turn_id} is outside session {session}'s native history"
    );
    Ok(())
}

fn validate_turn_owner(connection: &Connection, session: &str, turn_id: i64) -> Result<()> {
    let owned = connection.query_row(
        "SELECT EXISTS (SELECT 1 FROM turn JOIN exchange ON exchange.id = turn.exchange_id
         WHERE turn.id = ?1 AND exchange.session_id = ?2
           AND exchange.history_disposition = 0 AND exchange.retracted_at_ms IS NULL)",
        params![turn_id, session],
        |row| row.get::<_, bool>(0),
    )?;
    ensure!(
        owned,
        "turn {turn_id} is outside session {session}'s visible history"
    );
    Ok(())
}

fn validate_native_point(point: &ProviderForkPoint) -> Result<()> {
    ensure!(
        point
            .provider_session_id
            .as_ref()
            .is_some_and(|id| !id.trim().is_empty())
            && point
                .checkpoint_id
                .as_ref()
                .is_none_or(|id| !id.trim().is_empty()),
        "invalid native fork point",
    );
    Ok(())
}

fn read_row<Task: DeserializeOwned, Settings: DeserializeOwned>(
    row: &Row<'_>,
) -> rusqlite::Result<SessionRow<Task, Settings>> {
    Ok(SessionRow {
        id: row.get(0)?,
        workspace_path: row.get(1)?,
        repository_id: row.get(12)?,
        name: row.get(2)?,
        parent: SessionParent::decode(row, 3, 4)?,
        fork: None,
        task: read_optional_json(row, 5)?,
        provider: row.get(6)?,
        provider_thread_id: row.get(7)?,
        settings: read_json(8, &row.get::<_, String>(8)?)?,
        deleted: row.get(9)?,
        created_at_ms: row.get(10)?,
        updated_at_ms: row.get(11)?,
    })
}

fn with_fork<Task, Settings>(
    connection: &Connection,
    mut session: SessionRow<Task, Settings>,
) -> Result<SessionRow<Task, Settings>> {
    let Some(parent_id) = session.parent.history_source() else {
        return Ok(session);
    };
    let fork =
        record::fork(connection, &session.id)?.context("session has no required fork record")?;
    let source_turn_id = fork.source_turn();
    let copied_native_history = matches!(fork, ForkRecord::ReadyCopied { .. });
    let state = match fork {
        ForkRecord::Ready { .. } | ForkRecord::ReadyCopied { .. } => None,
        ForkRecord::WaitingForTurn { source_turn_id } => Some(ForkState::WaitingForTurn {
            turn_id: source_turn_id.to_string(),
        }),
        ForkRecord::TurnUnavailable {
            source_turn_id,
            error,
        } => Some(ForkState::TurnUnavailable {
            turn_id: source_turn_id.to_string(),
            message: error,
        }),
        ForkRecord::Preparing { point, .. } => Some(ForkState::Preparing { point }),
        ForkRecord::Failed { point, error, .. } => Some(ForkState::Failed {
            point,
            message: error,
        }),
    };
    session.fork = Some(ForkLineage {
        parent_id: parent_id.to_owned(),
        source_turn_id,
        copied_native_history,
        state,
    });
    Ok(session)
}

fn read_optional_json<T: DeserializeOwned>(
    row: &Row<'_>,
    column: usize,
) -> rusqlite::Result<Option<T>> {
    row.get::<_, Option<String>>(column)?
        .as_deref()
        .map(|value| read_json(column, value))
        .transpose()
}

pub fn read_json<T: DeserializeOwned>(column: usize, value: &str) -> rusqlite::Result<T> {
    serde_json::from_str(value).map_err(|error| {
        rusqlite::Error::FromSqlConversionFailure(
            column,
            rusqlite::types::Type::Text,
            Box::new(error),
        )
    })
}
