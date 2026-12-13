use std::path::Path;

use anyhow::{Context, Result};
use rusqlite::{Connection, params};

use forge_exchange::Exchange;

use super::{
    exchange::hydrate,
    identity::{read_id, row_id},
};

/// Visit saved exchanges owned by the selected local session.
pub fn exchanges(
    connection: &Connection,
    root: &Path,
    session: &str,
    mut visit: impl FnMut(&Exchange) -> Result<()>,
) -> Result<()> {
    let mut statement = connection.prepare_cached(
        "SELECT id FROM exchange WHERE session_id = ?1 AND retracted_at_ms IS NULL
         ORDER BY opened_at_ms, id",
    )?;
    for id in statement.query_map([session], |row| read_id(row, 0))? {
        let exchange = hydrate::load(connection, &id?, Some(root), true)?
            .context("visible saved exchange is missing")?;
        visit(&exchange)?;
    }
    Ok(())
}

/// Read an addressed exchange if it belongs to the selected local session.
pub fn exchange(
    connection: &Connection,
    root: &Path,
    session: &str,
    exchange: &str,
) -> Result<Option<Exchange>> {
    if !owned(connection, session, exchange)? {
        return Ok(None);
    }
    hydrate::load(connection, exchange, Some(root), true)
}

fn owned(connection: &Connection, session: &str, exchange: &str) -> Result<bool> {
    let Ok(exchange_id) = row_id(exchange) else {
        return Ok(false);
    };
    Ok(connection.query_row(
        "SELECT EXISTS(SELECT 1 FROM exchange
         WHERE id = ?1 AND session_id = ?2 AND retracted_at_ms IS NULL)",
        params![exchange_id, session],
        |row| row.get(0),
    )?)
}
