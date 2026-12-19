//! Read session ancestry and update automatic names.
use super::SessionParent;
use crate::{Context, Result};
use rusqlite::{Connection, OptionalExtension, params};

/// Withdraw a title only when the discarded exchange still owns it.
pub fn release_automatic_name(
    connection: &Connection,
    id: &str,
    opening_exchange_id: &str,
    now_ms: i64,
) -> Result<Option<i64>> {
    connection
        .query_row(
            "UPDATE session SET name = '', updated_at_ms = max(updated_at_ms, ?3),
                 settings = json_remove(settings, '$.automatic_name_exchange_id')
             WHERE id = ?1 AND deleted = 0
               AND json_extract(settings, '$.automatic_name_exchange_id') = ?2
             RETURNING updated_at_ms",
            params![id, crate::identity::row_id(opening_exchange_id)?, now_ms],
            |row| row.get(0),
        )
        .optional()
        .context("release automatic session name")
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
