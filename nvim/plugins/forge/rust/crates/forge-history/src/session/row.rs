//! Store session metadata and completed lineage in the caller’s transaction.
use crate::ensure;
use crate::{Context, Result};
use rusqlite::{Connection, OptionalExtension, Row, params};
use serde::{Serialize, de::DeserializeOwned};
use std::path::Path;

use super::SessionParent;
const WRITE_COLUMNS: &str = "id, workspace_path, name, session_type, parent_id,
    task, provider, provider_thread_id, settings, deleted, created_at_ms, updated_at_ms, repository_id, source_turn_id";
const OBSERVATION_COLUMNS: &str = "provider_resume_json";

/// Session metadata for resume, selectors, and lineage reads.
#[derive(Clone, Debug)]
pub struct SessionRow<Task, Settings> {
    pub id: String,
    pub workspace_path: String,
    /// Hex-encoded Git common directory, absent for untracked or older sessions.
    pub repository_id: Option<String>,
    pub name: String,
    pub parent: SessionParent,
    /// Last inherited root turn selected from the parent conversation.
    pub source_turn_id: Option<i64>,
    pub provider_resume_json: Option<String>,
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
}

/// The owner supplies the typed settings used for native session configuration.
pub trait SessionConfiguration: Clone + Serialize {
    type Overrides: DeserializeOwned;
    type Applied: Serialize;
    fn applied(&self) -> &Self::Applied;
    fn overrides(&self) -> Option<Self::Overrides>;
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

/// Insert an active session with its resolved settings and completed lineage.
pub fn create<Task: Serialize, Settings: SessionConfiguration>(
    transaction: &Connection,
    session: &SessionRow<Task, Settings>,
) -> Result<()> {
    let (_, parent_id) = session.parent.columns();
    if let Some(parent_id) = parent_id {
        let active: bool = transaction.query_row(
            "SELECT EXISTS(SELECT 1 FROM session WHERE id = ?1 AND deleted = 0)",
            [parent_id],
            |row| row.get(0),
        )?;
        ensure!(active, "parent session {parent_id} is unavailable");
    }
    let repository_id = match &session.repository_id {
        Some(id) => Some(id.clone()),
        None => repository_id(&session.workspace_path)?,
    };
    insert(transaction, session, repository_id.as_deref())
}

/// Insert a session whose ancestry and repository are already validated by its owner.
pub(crate) fn insert<Task: Serialize, Settings: SessionConfiguration>(
    transaction: &Connection,
    session: &SessionRow<Task, Settings>,
    repository_id: Option<&str>,
) -> Result<()> {
    ensure!(
        !transaction.is_autocommit(),
        "session creation requires a write transaction"
    );
    ensure!(!session.deleted, "cannot create a deleted session");
    ensure!(
        session.source_turn_id.is_none() || session.parent.history_source().is_some(),
        "a pinned session requires a history source"
    );
    let (session_type, parent_id) = session.parent.columns();
    let sql = format!(
        "INSERT INTO session ({WRITE_COLUMNS})
         VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8, ?9, 0, ?10, ?11, ?12, ?13)"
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
                serde_json::to_string(&session.settings)?,
                session.created_at_ms,
                session.updated_at_ms,
                repository_id,
                session.source_turn_id,
            ],
        )
        .with_context(|| format!("create session {}", session.id))?;
    Ok(())
}

/// Get active session metadata by ID. A tombstone is invisible to callers reopening sessions.
pub fn get<Task: DeserializeOwned, Settings: DeserializeOwned>(
    connection: &Connection,
    id: &str,
) -> Result<Option<SessionRow<Task, Settings>>> {
    let sql = format!(
        "SELECT {WRITE_COLUMNS}, {OBSERVATION_COLUMNS} FROM session WHERE id = ?1 AND deleted = 0"
    );
    Ok(connection
        .prepare_cached(&sql)?
        .query_row([id], read_row)
        .optional()?)
}

/// A selected session, pending configuration guard and question revision from one read.
pub type OpeningRow<Task, Settings> = (SessionRow<Task, Settings>, bool, u64);

/// Read the recovery guard with the selected row under the session lease.
pub fn for_open<Task: DeserializeOwned, Settings: DeserializeOwned>(
    connection: &Connection,
    id: &str,
) -> Result<Option<OpeningRow<Task, Settings>>> {
    let sql = format!("SELECT {WRITE_COLUMNS}, {OBSERVATION_COLUMNS},
        configuration_operation_json IS NOT NULL, question_revision FROM session WHERE id = ?1 AND deleted = 0");
    Ok(connection
        .prepare_cached(&sql)?
        .query_row([id], |row| Ok((read_row(row)?, row.get(15)?, row.get(16)?)))
        .optional()?)
}

/// Fetch the winning row in the same snapshot that determines eligibility.
pub fn latest_session<Task: DeserializeOwned, Settings: DeserializeOwned>(
    connection: &Connection,
    workspace: &str,
    provider: &str,
) -> Result<Option<OpeningRow<Task, Settings>>> {
    let sql = format!(
        "SELECT {WRITE_COLUMNS}, {OBSERVATION_COLUMNS},
        configuration_operation_json IS NOT NULL, question_revision FROM session WHERE id = (
         SELECT id FROM session AS candidate
         WHERE workspace_path = ?1 AND deleted = 0 AND session_type IN (0, 1, 5)
           AND provider = ?2
           AND (session_type = 0 OR NOT EXISTS (
               WITH RECURSIVE ancestry(id, session_type, parent_id) AS (
                   SELECT candidate.id, candidate.session_type, candidate.parent_id
                   UNION
                   SELECT parent.id, parent.session_type, parent.parent_id
                   FROM session AS parent JOIN ancestry ON parent.id = ancestry.parent_id
               )
               SELECT 1 FROM ancestry WHERE session_type = 2
           ))
         ORDER BY updated_at_ms DESC, id LIMIT 1)"
    );
    Ok(connection
        .prepare_cached(&sql)?
        .query_row(params![workspace, provider], |row| {
            Ok((read_row(row)?, row.get(15)?, row.get(16)?))
        })
        .optional()?)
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
        "SELECT {WRITE_COLUMNS}, {OBSERVATION_COLUMNS} FROM session WHERE deleted = 0{scope} ORDER BY updated_at_ms DESC, id"
    );
    let mut statement = connection.prepare_cached(&sql)?;
    let rows = statement.query_map(rusqlite::params_from_iter(workspace), read_row)?;
    Ok(rows.collect::<rusqlite::Result<_>>()?)
}

/// Name an unnamed session or replace the expected name for the current opening.
/// An explicit rename releases the opening's claim even when the text stays the same.
pub fn rename(
    connection: &Connection,
    id: &str,
    name: &str,
    expected_name: Option<&str>,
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
         WHERE id = ?1 AND deleted = 0 AND (?4 IS NULL OR (
             (name = '' OR name = ?6) AND ?4 = (
             SELECT id FROM exchange WHERE session_id = ?1
               AND history_disposition = ?5 AND retracted_at_ms IS NULL
             ORDER BY opened_at_ms, id LIMIT 1
         )))",
        params![
            id,
            name,
            now_ms,
            opening,
            crate::state_code::StateCode(forge_exchange::HistoryDisposition::Current),
            expected_name,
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
           AND (provider_thread_id IS ?3 OR provider_thread_id IS NULL OR (
               NOT EXISTS (SELECT 1 FROM session AS parent WHERE parent.id = session.parent_id
                   AND parent.provider = session.provider AND session.source_turn_id IS NOT NULL)
               AND NOT EXISTS (
                   SELECT 1 FROM exchange JOIN turn ON turn.exchange_id = exchange.id
                   WHERE exchange.session_id = ?1 AND turn.agent_id IS NULL
                     AND (turn.native_turn_id IS NOT NULL OR turn.provider_boundary_id IS NOT NULL)
               )
           ))",
        params![
            id,
            serde_json::to_string(settings.applied())?,
            provider_thread_id,
            now_ms,
        ],
    )?;
    ensure!(
        updated == 1,
        "session {id} is unavailable or the configuration changed its established native conversation"
    );
    Ok(())
}

/// Save a workspace move with the destination settings in the owner's transaction.
///
/// Preserve the previous workspace until the provider receives its next workspace notice.
pub fn move_workspace(
    transaction: &Connection,
    id: &str,
    workspace: &str,
    repository: Option<&str>,
    settings: &impl SessionConfiguration,
) -> Result<()> {
    ensure!(
        !transaction.is_autocommit(),
        "workspace moves require a write transaction"
    );
    let updated = transaction.execute(
        "UPDATE session SET workspace_path = ?2, repository_id = ?3,
         settings = json_set(?4, '$.previous_workspace',
            coalesce(json_extract(settings, '$.previous_workspace'), workspace_path))
         WHERE id = ?1 AND deleted = 0",
        params![id, workspace, repository, serde_json::to_string(settings)?],
    )?;
    ensure!(updated == 1, "session unavailable during resume");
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

fn read_row<Task: DeserializeOwned, Settings: DeserializeOwned>(
    row: &Row<'_>,
) -> rusqlite::Result<SessionRow<Task, Settings>> {
    Ok(SessionRow {
        id: row.get(0)?,
        workspace_path: row.get(1)?,
        repository_id: row.get(12)?,
        name: row.get(2)?,
        parent: SessionParent::decode(row, 3, 4)?,
        source_turn_id: row.get(13)?,
        provider_resume_json: row.get(14)?,
        task: read_optional_json(row, 5)?,
        provider: row.get(6)?,
        provider_thread_id: row.get(7)?,
        settings: read_json(8, &row.get::<_, String>(8)?)?,
        deleted: row.get(9)?,
        created_at_ms: row.get(10)?,
        updated_at_ms: row.get(11)?,
    })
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
