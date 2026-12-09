//! Commit exact tool facts under the admitted turn and native item.

use anyhow::{Result, ensure};
use rusqlite::{Connection, params};

use super::super::{activity::ToolOutcome, state_code::StateCode, turn::InterruptionCause};

/// Mark running tools whose previous owner disappeared.
pub(in crate::storage::event_store) fn interrupt_detached(
    connection: &Connection,
    tool_call_id: i64,
    occurred_at_ms: i64,
    cause: InterruptionCause,
) -> Result<()> {
    settle_detached(
        connection,
        "id",
        tool_call_id,
        occurred_at_ms,
        Some(cause),
        false,
    )
}

/// Interrupt unresolved tools belonging to an exchange whose owner exited.
pub(in crate::storage::event_store) fn interrupt_detached_for_exchange(
    connection: &Connection,
    exchange_id: i64,
    occurred_at_ms: i64,
    cause: InterruptionCause,
) -> Result<()> {
    settle_unfinished_for_exchange(connection, exchange_id, occurred_at_ms, Some(cause))
}

/// Interrupt still-open tool rows in the exchange being closed by its owner.
pub(in crate::storage::event_store) fn settle_unfinished_for_exchange(
    connection: &Connection,
    exchange_id: i64,
    occurred_at_ms: i64,
    cause: Option<InterruptionCause>,
) -> Result<()> {
    settle_detached(
        connection,
        "exchange_id",
        exchange_id,
        occurred_at_ms,
        cause,
        false,
    )
}

/// Interrupt foreground rows while their owner remains available for background callbacks.
pub(in crate::storage::event_store) fn settle_unfinished_foreground(
    connection: &Connection,
    exchange_id: i64,
    occurred_at_ms: i64,
    cause: Option<InterruptionCause>,
) -> Result<()> {
    settle_detached(
        connection,
        "exchange_id",
        exchange_id,
        occurred_at_ms,
        cause,
        true,
    )
}

fn settle_detached(
    connection: &Connection,
    owner_column: &str,
    owner_id: i64,
    occurred_at_ms: i64,
    cause: Option<InterruptionCause>,
    foreground_only: bool,
) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "tool settlement requires a write transaction"
    );
    connection
        .prepare_cached(&format!(
            "UPDATE tool_call SET outcome = ?2, interruption_cause = ?3,
               completed_at_ms = max(coalesce(started_at_ms, ?4), ?4), native_outcome_json = ?5
             WHERE {owner_column} = ?1 AND outcome IS NULL AND (NOT ?6 OR background = 0)"
        ))?
        .execute(params![
            owner_id,
            StateCode(ToolOutcome::Interrupted),
            cause.map(interruption_cause),
            occurred_at_ms,
            crate::codec::to_string(&forge_provider_api::ToolOutcome::Interrupted)?,
            foreground_only,
        ])?;
    Ok(())
}

/// Get the durable encoding of the tool interruption cause.
pub(super) fn interruption_cause(cause: InterruptionCause) -> &'static str {
    match cause {
        InterruptionCause::OwnerLost => "owner_lost",
        InterruptionCause::Stopped => "stopped",
    }
}
