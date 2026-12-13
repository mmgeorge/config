//! Retain the latest reported operations and their measured display fields.
use super::ToolOwner;
use crate::identity::row_id;
use anyhow::Result;
use forge_provider_api::ProviderChangeSet;
use rusqlite::{Connection, OptionalExtension, params};

pub struct ChangeFacts {
    pub files: Option<u64>,
    pub additions: Option<u64>,
    pub deletions: Option<u64>,
}

/// Read the operations pinned to a visible tool.
pub fn saved(connection: &Connection, session: &str, id: i64) -> Result<ProviderChangeSet> {
    let body: Option<String> = connection.query_row(
        "SELECT file_changes_json FROM tool_call WHERE session_id = ?1 AND id = ?2",
        params![session, id],
        |row| row.get(0),
    )?;
    read_changes(body.as_deref())
}

/// Record a display summary and the final reported operations.
pub(super) fn record(
    connection: &Connection,
    owner: ToolOwner<'_>,
    _occurred_at_ms: i64,
    changes: &ProviderChangeSet,
) -> Result<i64> {
    let body = (!changes.is_empty())
        .then(|| serde_json::to_string(changes))
        .transpose()?;
    let ChangeFacts {
        files,
        additions,
        deletions,
    } = (owner.display.changes)(changes)?;
    let paths = forge_exchange::change::reported_paths(changes);
    let paths = (!paths.is_empty())
        .then(|| forge_protocol::codec::to_string(&paths))
        .transpose()?;
    Ok(connection.query_row(
        "UPDATE tool_call SET file_changes_json = ?4, file_changed_count = ?5,
           file_added_line_count = ?6, file_deleted_line_count = ?7, file_paths_json = ?8
         WHERE exchange_id = ?1 AND turn_id = ?2 AND item_id = ?3 RETURNING id",
        params![
            row_id(owner.turn.exchange_id)?,
            row_id(owner.turn.turn_id)?,
            owner.item_id,
            body,
            files,
            additions,
            deletions,
            paths,
        ],
        |row| row.get(0),
    )?)
}

/// Read the latest native changes under their original owner.
pub fn current(
    connection: &Connection,
    owner: ToolOwner<'_>,
) -> Result<Option<(i64, ProviderChangeSet)>> {
    let changed: Option<(i64, String)> = connection
        .prepare_cached(
            "SELECT display_at_ms, file_changes_json FROM tool_call
             WHERE session_id = ?1 AND exchange_id = ?2 AND turn_id = ?3 AND item_id = ?4
               AND file_changes_json IS NOT NULL",
        )?
        .query_row(
            params![
                owner.turn.session_id,
                row_id(owner.turn.exchange_id)?,
                row_id(owner.turn.turn_id)?,
                owner.item_id,
            ],
            |row| Ok((row.get(0)?, row.get(1)?)),
        )
        .optional()?;
    changed
        .map(|(occurred_at_ms, body)| Ok((occurred_at_ms, read_changes(Some(&body))?)))
        .transpose()
}

/// Read the retained changes selected by one saved tool row.
pub(super) fn read_changes(body: Option<&str>) -> Result<ProviderChangeSet> {
    let Some(body) = body else {
        return Ok(ProviderChangeSet::default());
    };
    Ok(serde_json::from_str(body)?)
}
