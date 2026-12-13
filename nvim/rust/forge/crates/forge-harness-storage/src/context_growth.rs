//! Persist the per-turn context measurements a resident exchange collected.

use crate::{Result};
use crate::ensure;
use rusqlite::{Connection, params};

use super::identity::row_id;
use forge_exchange::Exchange;

/// Save each measured turn's context in the exchange's close transaction.
///
/// The writes address turn rows by key and read nothing, so the resident close keeps
/// issuing no SQL selects. Turns that reported no context keep their empty columns.
pub fn write_resident(connection: &Connection, exchange: &Exchange) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "context measurements require the close transaction"
    );
    let exchange_id = row_id(&exchange.id)?;
    let mut statement = connection.prepare_cached(
        "UPDATE turn SET context_before = ?3, context_after = ?4, context_compacted = ?5
         WHERE id = ?1 AND exchange_id = ?2",
    )?;
    for (turn_id, context) in exchange.metrics.context.turns() {
        let changed = statement.execute(params![
            row_id(turn_id)?,
            exchange_id,
            context.before.map(i64::try_from).transpose()?,
            context.after.map(i64::try_from).transpose()?,
            context.compacted.map(i64::try_from).transpose()?,
        ])?;
        ensure!(changed == 1, "context measurement lost its admitted turn");
    }
    Ok(())
}
