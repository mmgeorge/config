//! Persist display observations in the same transaction as their operational evidence.

use anyhow::{Result, ensure};
use rusqlite::{Connection, params};

/// Address the exchange and turn that own a display observation.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(in crate::storage::event_store) struct TurnOwner {
    pub(in crate::storage::event_store) exchange_id: i64,
    pub(in crate::storage::event_store) turn_id: i64,
}

/// Mark completed manual compactions whose owning exchange has started another turn.
pub(in crate::storage::event_store) fn mark_restarted_compactions(
    connection: &Connection,
    exchange_id: i64,
    started_at_ms: i64,
) -> Result<()> {
    require_transaction(connection)?;
    connection.execute(
        "UPDATE compaction SET turn_restarted = 1
         WHERE exchange_id = ?1 AND manual = 1 AND state = 1 AND started_at_ms <= ?2
           AND turn_restarted = 0",
        params![exchange_id, started_at_ms],
    )?;
    Ok(())
}

fn require_transaction(connection: &Connection) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "activity writes require an owner transaction"
    );
    Ok(())
}
