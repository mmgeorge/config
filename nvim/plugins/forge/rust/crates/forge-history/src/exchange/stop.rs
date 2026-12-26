//! Settle stored work remaining after the exchange's in-memory turns have been saved.

use crate::{
    Result,
    identity::row_id,
    message,
    tool::entity as tool,
    turn::{InterruptionCause, record},
};
use rusqlite::Connection;

/// Interrupt requested turns and unfinished tools after saving the stopped exchange.
///
/// Run inside the same transaction that saved the exchange's in-memory work.
/// Stop also ends background tool records owned by this exchange.
pub fn settle_stopped_exchange(
    connection: &Connection,
    exchange_id: &str,
    stopped_at_ms: i64,
) -> Result<()> {
    let exchange_id = row_id(exchange_id)?;
    let cause = Some(InterruptionCause::Stopped);
    record::interrupt_requested_for_exchange(connection, exchange_id, stopped_at_ms, cause)?;
    tool::settle_unfinished_for_exchange(connection, exchange_id, stopped_at_ms, cause)
}

/// Interrupt unresolved turn tools after saving a paused or failed invocation.
///
/// Run inside the same transaction that saved the exchange's in-memory work.
/// Background tool rows remain open for the owner's callbacks.
pub fn settle_unfinished_turn_tools(
    connection: &Connection,
    exchange_id: &str,
    occurred_at_ms: i64,
) -> Result<()> {
    let exchange_id = row_id(exchange_id)?;
    record::interrupt_requested_for_exchange(connection, exchange_id, occurred_at_ms, None)?;
    message::interrupt_detached_for_exchange(connection, exchange_id, occurred_at_ms)?;
    tool::settle_unfinished_turn_tools(connection, exchange_id, occurred_at_ms, None)
}
