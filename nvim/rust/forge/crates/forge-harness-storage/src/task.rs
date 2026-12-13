//! Check committed task boundaries in the caller's snapshot.
use crate::{identity::row_id, state_code::StateCode};
use anyhow::{Context, Result};
use forge_exchange::{Exchange, ExchangeState, task::TaskTurnId};
use rusqlite::{Connection, OptionalExtension, params};

/// Confirm that a previously attempted foreground close committed as proposed.
pub fn close_retained(connection: &Connection, exchange: &Exchange) -> Result<bool> {
    let retained = connection
        .query_row(
            "SELECT state, closed_at_ms, closing_checkpoint_id FROM exchange
             WHERE id = ?1 AND session_id = ?2",
            params![row_id(&exchange.id)?, exchange.session_id],
            |row| {
                Ok((
                    row.get::<_, StateCode<ExchangeState>>(0)?,
                    row.get::<_, Option<i64>>(1)?,
                    row.get::<_, Option<String>>(2)?,
                ))
            },
        )
        .optional()?;
    Ok(
        retained.is_some_and(|(StateCode(state), closed_at, checkpoint)| {
            state == exchange.state()
                && closed_at == exchange.completed_at_ms()
                && checkpoint == exchange.checkpoint_after
        }),
    )
}

/// Verify that the continuation is pinned to the last admitted turn of the completed exchange.
pub fn continuation_source_complete(
    connection: &Connection,
    session_id: &str,
    turn: &TaskTurnId,
) -> Result<bool> {
    connection
        .query_row(
            "SELECT EXISTS(
                    SELECT 1 FROM exchange AS work
                    WHERE work.session_id = ?1 AND work.id = ?2 AND work.state = ?4
                      AND work.retracted_at_ms IS NULL AND work.history_disposition = 0
                      AND ?3 = (
                        SELECT count(*) FROM turn
                        WHERE turn.exchange_id = work.id AND turn.started_at_ms IS NOT NULL
                      )
                )",
            params![
                session_id,
                i64::try_from(turn.exchange_ordinal)?,
                i64::try_from(turn.turn_ordinal)?,
                StateCode(ExchangeState::Complete)
            ],
            |row| row.get(0),
        )
        .context("read indexed task continuation source boundary")
}
