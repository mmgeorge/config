//! Retain the latest reported operations and their measured display fields.
use super::ToolKey;
use crate::{Result, activity::FileChangeCount};
use forge_exchange::change::{ProviderDiffBuilder, reported_paths};
use forge_provider_api::ProviderChangeSet;
use rusqlite::{Connection, OptionalExtension, params};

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
    tool_key: ToolKey<'_>,
    changes: &ProviderChangeSet,
) -> Result<i64> {
    let body = (!changes.is_empty())
        .then(|| serde_json::to_string(changes))
        .transpose()?;
    let count = ProviderDiffBuilder::display_stats(changes)
        .map(|stats| -> Result<_> {
            Ok(FileChangeCount {
                files: u64::try_from(stats.file_count)?,
                added_lines: u64::try_from(stats.additions)?,
                deleted_lines: u64::try_from(stats.deletions)?,
            })
        })
        .transpose()?;
    let paths = reported_paths(changes);
    let paths = (!paths.is_empty())
        .then(|| forge_protocol::codec::to_string(&paths))
        .transpose()?;
    let turn_rows = tool_key.turn_rows()?;
    Ok(connection.query_row(
        "UPDATE tool_call SET file_changes_json = ?4, file_changed_count = ?5,
           file_added_line_count = ?6, file_deleted_line_count = ?7, file_paths_json = ?8
         WHERE exchange_id = ?1 AND turn_id = ?2 AND item_id = ?3 RETURNING id",
        params![
            turn_rows.exchange_id,
            turn_rows.turn_id,
            tool_key.item_id,
            body,
            count.map(|count| count.files),
            count.map(|count| count.added_lines),
            count.map(|count| count.deleted_lines),
            paths,
        ],
        |row| row.get(0),
    )?)
}

/// Read the latest native changes under their original tool opening.
pub fn current(
    connection: &Connection,
    tool_key: ToolKey<'_>,
) -> Result<Option<(i64, ProviderChangeSet)>> {
    let mut statement = connection.prepare_cached(
        "SELECT display_at_ms, file_changes_json FROM tool_call
             WHERE session_id = ?1 AND exchange_id = ?2 AND turn_id = ?3 AND item_id = ?4
               AND file_changes_json IS NOT NULL",
    )?;
    let turn_rows = tool_key.turn_rows()?;
    let changed: Option<(i64, String)> = statement
        .query_row(
            params![
                tool_key.turn.session_id,
                turn_rows.exchange_id,
                turn_rows.turn_id,
                tool_key.item_id,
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
