//! Commit exact tool facts under the admitted turn and native item.

use crate::Result;
use crate::ensure;
use rusqlite::{Connection, params};

use super::super::{activity::ToolOutcome, state_code::StateCode, turn::InterruptionCause};

/// Interrupt still-open tool rows in the exchange being closed by its owner.
pub(crate) fn settle_unfinished_for_exchange(
    connection: &Connection,
    exchange_id: i64,
    occurred_at_ms: i64,
    cause: Option<InterruptionCause>,
) -> Result<()> {
    settle_unfinished(connection, exchange_id, occurred_at_ms, cause, false)
}

/// Interrupt tools bound to the turn while keeping background callbacks available.
pub(crate) fn settle_unfinished_turn_tools(
    connection: &Connection,
    exchange_id: i64,
    occurred_at_ms: i64,
    cause: Option<InterruptionCause>,
) -> Result<()> {
    settle_unfinished(connection, exchange_id, occurred_at_ms, cause, true)
}

fn settle_unfinished(
    connection: &Connection,
    exchange_id: i64,
    occurred_at_ms: i64,
    cause: Option<InterruptionCause>,
    turn_tools_only: bool,
) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "tool settlement requires a write transaction"
    );
    connection
        .prepare_cached(
            "UPDATE tool_call SET outcome = ?2, interruption_cause = ?3,
               completed_at_ms = max(coalesce(started_at_ms, ?4), ?4), native_outcome_json = ?5
             WHERE exchange_id = ?1 AND outcome IS NULL AND (NOT ?6 OR background = 0)",
        )?
        .execute(params![
            exchange_id,
            StateCode(ToolOutcome::Interrupted),
            cause.map(interruption_cause),
            occurred_at_ms,
            forge_protocol::codec::to_string(&forge_provider_api::ToolOutcome::Interrupted)?,
            turn_tools_only,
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
