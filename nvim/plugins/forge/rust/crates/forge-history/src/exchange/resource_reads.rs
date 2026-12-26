//! Persist the instruction files that turns read.

use crate::{Result, ensure, identity::row_id};
use forge_exchange::{Exchange, ExchangeNode};
use rusqlite::{Connection, params};

/// Save an exchange's instruction reads under the turns that made them.
pub fn save(tx: &Connection, exchange: &Exchange, exchange_row_id: i64) -> Result<()> {
    ensure!(
        !tx.is_autocommit(),
        "saving reads requires a settlement transaction"
    );
    for node in &exchange.node_list {
        let ExchangeNode::InstructionRead { turn_id, read, .. } = node else {
            continue;
        };
        let Some(turn) = exchange.turn_by_id(turn_id) else {
            continue;
        };
        let turn_row_id = row_id(turn.provider().scope.turn_id.as_str())?;
        let display_at_ms = turn.started_at_ms();
        tx.execute(
            "INSERT INTO instruction_read (exchange_id, turn_id, display_at_ms, path, file_name)
                     VALUES (?1, ?2, ?3, ?4, ?5) ON CONFLICT (turn_id, path) DO NOTHING",
            params![
                exchange_row_id,
                turn_row_id,
                display_at_ms,
                read.path,
                read.file_name,
            ],
        )?;
    }
    Ok(())
}
