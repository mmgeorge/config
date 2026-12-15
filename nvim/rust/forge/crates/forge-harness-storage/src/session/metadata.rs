//! Retained session metadata read and written under the caller's ownership checks.
use crate::ensure;
use crate::{Context, Result};
use rusqlite::{Connection, OptionalExtension, params};

/// Reuse the prepared activity query across all members of the session list.
pub struct ConversationActivity<'connection>(rusqlite::CachedStatement<'connection>);

impl<'connection> ConversationActivity<'connection> {
    pub fn prepare(connection: &'connection Connection) -> Result<Self> {
        Ok(Self(connection.prepare_cached(
                "SELECT EXISTS(SELECT 1 FROM exchange
                               WHERE session_id = ?1 AND history_disposition = 0 AND retracted_at_ms IS NULL),
                  (SELECT max(closed_at_ms) FROM exchange WHERE session_id = ?1)",
        )?))
    }

    pub fn get(&mut self, id: &str) -> Result<(bool, Option<i64>)> {
        Ok(self
            .0
            .query_row([id], |row| Ok((row.get(0)?, row.get(1)?)))?)
    }
}

pub fn provider_binding(connection: &Connection, id: &str) -> Result<Option<(String, bool)>> {
    Ok(connection
        .prepare_cached(
            "SELECT provider, provider_thread_id IS NOT NULL FROM session
                 WHERE id = ?1 AND deleted = 0",
        )?
        .query_row([id], |row| {
            Ok((row.get::<_, String>(0)?, row.get::<_, bool>(1)?))
        })
        .optional()?)
}

pub fn inherited_history(connection: &Connection, id: &str) -> Result<bool> {
    Ok(connection.query_row(
        "SELECT EXISTS(SELECT 1 FROM session JOIN fork ON fork.session_id = session.id
                WHERE session.id = ?1 AND session.deleted = 0 AND fork.state = ?2)",
        rusqlite::params![
            id,
            super::super::state_code::StateCode(super::ForkState::ReadyCopied)
        ],
        |row| row.get(0),
    )?)
}

pub fn tombstones(connection: &Connection) -> Result<Vec<String>> {
    let mut statement =
        connection.prepare("SELECT id FROM session WHERE deleted = 1 ORDER BY id")?;
    Ok(statement
        .query_map([], |row| row.get(0))?
        .collect::<rusqlite::Result<_>>()?)
}

pub fn save_resolved_model(
    connection: &Connection,
    id: &str,
    model: Option<&str>,
    now_ms: i64,
) -> Result<()> {
    let updated = connection.execute(
        "UPDATE session SET settings = json_set(settings, '$.applied.resolved_model', ?2),
                                updated_at_ms = max(updated_at_ms, ?3)
             WHERE id = ?1 AND deleted = 0 AND configuration_operation_json IS NULL",
        params![id, model, now_ms],
    )?;
    ensure!(
        updated == 1,
        "session {id} is unavailable or requires configuration recovery"
    );
    Ok(())
}

pub fn save_native_capabilities(
    connection: &Connection,
    id: &str,
    capability: &forge_provider_api::ProviderCapability,
    now_ms: i64,
) -> Result<(String, i64)> {
    connection
        .query_row(
            "UPDATE session SET settings = json_set(settings,
                         '$.applied.native_fork', json(?2), '$.applied.native_compact', json(?3)),
                         updated_at_ms = max(updated_at_ms, ?4)
                     WHERE id = ?1 AND deleted = 0 AND configuration_operation_json IS NULL
                     RETURNING name, updated_at_ms",
            params![
                id,
                capability.native_fork.to_string(),
                capability.native_compact.to_string(),
                now_ms
            ],
            |row| Ok((row.get(0)?, row.get(1)?)),
        )
        .optional()?
        .context("session is unavailable or requires configuration recovery")
}

pub fn save_completion(
    connection: &Connection,
    id: &str,
    provider_label: &str,
    approval_timeout: &str,
    now_ms: i64,
) -> Result<(String, i64)> {
    connection
        .query_row(
            "UPDATE session SET settings = json_set(settings,
                         '$.applied.provider_label', ?2, '$.applied.approval_timeout', json(?3)),
                         updated_at_ms = max(updated_at_ms, ?4)
                     WHERE id = ?1 AND deleted = 0 AND configuration_operation_json IS NULL
                     RETURNING name, updated_at_ms",
            params![id, provider_label, approval_timeout, now_ms],
            |row| Ok((row.get(0)?, row.get(1)?)),
        )
        .optional()?
        .context("session is unavailable or requires configuration recovery")
}

pub fn bind_initial(
    connection: &Connection,
    id: &str,
    native: &forge_provider_api::ProviderSessionId,
    now_ms: i64,
) -> Result<()> {
    let changed = connection.execute(
        "UPDATE session SET provider_thread_id = ?2, updated_at_ms = max(updated_at_ms, ?3)
             WHERE id = ?1 AND deleted = 0 AND configuration_operation_json IS NULL
               AND (provider_thread_id IS NULL OR provider_thread_id = ?2)",
        params![id, native.as_str(), now_ms],
    )?;
    ensure!(
        changed == 1,
        "session {id} is unavailable or has a different native conversation"
    );
    Ok(())
}

pub fn fork_names(
    connection: &Connection,
    workspace: &str,
) -> Result<std::collections::HashSet<String>> {
    let mut statement = connection
        .prepare_cached("SELECT name FROM session WHERE workspace_path = ?1 AND deleted = 0")?;
    Ok(statement
        .query_map([workspace], |row| row.get(0))?
        .collect::<rusqlite::Result<_>>()?)
}

pub fn has_managed_work(transaction: &Connection, source_id: &str) -> Result<bool> {
    Ok(transaction.query_row(
        "SELECT EXISTS (
                     SELECT 1 FROM exchange AS parent
                     JOIN exchange AS child ON child.assigning_exchange_id = parent.id
                     WHERE parent.session_id = ?1 AND child.state IN (0, 1, 2)
                 )",
        [source_id],
        |row| row.get(0),
    )?)
}
