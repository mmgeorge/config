//! Preserve close decisions and recovered execution boundaries in the owning transaction.
use super::ExchangeOwner;
use crate::{
    identity::{read_id, row_id},
    state_code::StateCode,
    turn::InterruptionCause,
};
use crate::{Context, Result};
use crate::ensure;
use forge_exchange::{Exchange, ExchangeOutcome, ExchangeState};
use rusqlite::{Connection, params};
use serde::{Deserialize, Serialize};

/// Pin the intended terminal outcome before capturing workspace evidence.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct ExchangeCloseIntent {
    /// Outcome that the closing checkpoint and summary will commit with.
    pub outcome: ExchangeOutcome,
    /// Time of the terminal decision, independent of checkpoint capture latency.
    pub occurred_at_ms: i64,
}

impl ExchangeCloseIntent {
    /// Preserve the intended outcome when projecting or settling a detached exchange.
    pub fn detached_outcome(saved: Option<Self>, stopped: bool) -> ExchangeOutcome {
        let detached = if stopped {
            ExchangeOutcome::Cancelled
        } else {
            ExchangeOutcome::Interrupted
        };
        saved.map_or(detached, |intent| intent.outcome)
    }
}

/// Keep the terminal decision available while its checkpoint is captured.
pub fn write_close_intent(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    intent: &ExchangeCloseIntent,
) -> Result<()> {
    super::require_transaction(connection)?;
    let updated = connection.execute(
        "UPDATE exchange SET close_intent_json = ?3
         WHERE id = ?1 AND session_id = ?2 AND state IN (?4, ?5)
           AND (close_intent_json IS NULL
                OR json_extract(close_intent_json, '$.outcome') = json_extract(?3, '$.outcome')
                OR ?6 = ?7
                OR (?6 = ?8 AND close_cause = 'stopped'))",
        params![
            row_id(owner.exchange_id)?,
            owner.session_id,
            serde_json::to_string(intent)?,
            StateCode(ExchangeState::Queued),
            StateCode(ExchangeState::Running),
            StateCode(intent.outcome),
            StateCode(ExchangeOutcome::Failed),
            StateCode(ExchangeOutcome::Cancelled),
        ],
    )?;
    ensure!(updated == 1, "exchange has no compatible closing boundary");
    Ok(())
}

/// Set the accepted Stop or owner-loss cause on the open exchange it applies to.
pub fn write_close_cause(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    cause: InterruptionCause,
) -> Result<()> {
    super::require_transaction(connection)?;
    let cause = match cause {
        InterruptionCause::OwnerLost => "owner_lost",
        InterruptionCause::Stopped => "stopped",
    };
    let updated = connection.execute(
        "UPDATE exchange SET close_cause = ?3
         WHERE id = ?1 AND session_id = ?2 AND state IN (?4, ?5)
           AND (close_cause IS NULL OR close_cause = ?3)",
        params![
            row_id(owner.exchange_id)?,
            owner.session_id,
            cause,
            StateCode(ExchangeState::Queued),
            StateCode(ExchangeState::Running),
        ],
    )?;
    ensure!(
        updated == 1,
        "exchange has no compatible interruption cause"
    );
    Ok(())
}

/// Commit the terminal exchange row after its related facts have been staged.
pub fn write_close(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    intent: &ExchangeCloseIntent,
    closing_checkpoint_id: Option<&str>,
) -> Result<()> {
    super::require_transaction(connection)?;
    let outcome = match intent.outcome {
        ExchangeOutcome::Complete => "complete",
        ExchangeOutcome::Failed => "failed",
        ExchangeOutcome::Cancelled => "cancelled",
        ExchangeOutcome::Interrupted => "interrupted",
    };
    let updated = connection.execute(
        "UPDATE exchange SET state = ?3, closed_at_ms = ?4, closing_checkpoint_id = ?5,
            close_intent_json = NULL
         WHERE id = ?1 AND session_id = ?2 AND state IN (?6, ?7)
           AND (json_extract(close_intent_json, '$.outcome') = ?8
                OR (close_intent_json IS NULL AND ?5 IS NULL))",
        params![
            row_id(owner.exchange_id)?,
            owner.session_id,
            StateCode(intent.outcome),
            intent.occurred_at_ms,
            closing_checkpoint_id,
            StateCode(ExchangeState::Queued),
            StateCode(ExchangeState::Running),
            outcome,
        ],
    )?;
    ensure!(updated == 1, "exchange has no matching close decision");
    Ok(())
}

pub fn clear_restart_intent(transaction: &Connection, owner: ExchangeOwner<'_>) -> Result<()> {
    transaction.execute(
        "UPDATE exchange SET close_intent_json = NULL
                    WHERE id = ?1 AND session_id = ?2 AND state = ?3 AND close_cause IS NULL",
        params![
            row_id(owner.exchange_id)?,
            owner.session_id,
            StateCode(ExchangeState::Running)
        ],
    )?;
    Ok(())
}

/// Persist the setup hint together with its opening or clarification decision.
pub fn write_event_check_setup(connection: &Connection, exchange: &Exchange) -> Result<()> {
    use forge_exchange::checks::CheckSetupState;

    let setup = match exchange.check_setup {
        Some(CheckSetupState::Discovery) => "discovery",
        Some(CheckSetupState::Reviewed) => "reviewed",
        None => return Ok(()),
    };
    super::require_transaction(connection)?;
    let changed = connection.execute(
            "UPDATE exchange SET check_setup = ?3
             WHERE session_id = ?1 AND id = ?2 AND retracted_at_ms IS NULL
               AND (check_setup IS NULL OR check_setup = ?3 OR (check_setup = 'discovery' AND ?3 = 'reviewed'))",
            params![exchange.session_id, row_id(&exchange.id)?, setup],
        )?;
    ensure!(changed == 1, "check setup lost its exchange predecessor");
    Ok(())
}

/// Write the committed terminal state and its final timing observations.
pub fn close_resident(connection: &Connection, exchange: &Exchange) -> Result<()> {
    let owner = ExchangeOwner {
        session_id: &exchange.session_id,
        exchange_id: &exchange.id,
    };
    let outcome = ExchangeOutcome::try_from(exchange.state())?;
    let completed_at_ms = exchange
        .completed_at_ms()
        .context("exchange close has no completion time")?;
    ensure!(
        exchange.turn.iter().all(|turn| matches!(
            turn.state(),
            forge_exchange::turn::TurnState::Finished { .. }
        )),
        "exchange {} has an unsettled resident turn",
        owner.exchange_id,
    );
    let intent = ExchangeCloseIntent {
        outcome,
        occurred_at_ms: completed_at_ms,
    };
    if outcome == ExchangeOutcome::Cancelled && exchange.cancellation_requested {
        write_close_cause(connection, owner, InterruptionCause::Stopped)?;
    }
    if outcome == ExchangeOutcome::Failed
        || (outcome == ExchangeOutcome::Cancelled && exchange.cancellation_requested)
    {
        write_close_intent(connection, owner, &intent)?;
    }
    write_close(
        connection,
        owner,
        &intent,
        exchange.checkpoint_after.as_deref(),
    )?;
    connection.execute(
            "UPDATE exchange SET observed_elapsed_ms = ?3, close_diagnostic = COALESCE(?4, close_diagnostic)
             WHERE id = ?1 AND session_id = ?2",
            params![
                row_id(owner.exchange_id)?,
                owner.session_id,
                i64::try_from(exchange.elapsed(completed_at_ms))?,
                exchange.finalization_error,
            ],
        )?;
    Ok(())
}

pub fn write_finalization(connection: &Connection, exchange: &Exchange, now_ms: i64) -> Result<()> {
    let outcome = exchange
        .finalization_outcome()
        .context("finalization has no outcome")?;
    let owner = ExchangeOwner {
        session_id: &exchange.session_id,
        exchange_id: &exchange.id,
    };
    write_close_intent(
        connection,
        owner,
        &ExchangeCloseIntent {
            outcome,
            occurred_at_ms: now_ms,
        },
    )
}

/// Retain elapsed time in the transaction that commits the owning activity.
pub fn retain_observed_elapsed(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    elapsed_ms: u64,
) -> Result<()> {
    super::require_transaction(connection)?;
    let updated = connection.execute(
        "UPDATE exchange SET observed_elapsed_ms = max(observed_elapsed_ms, ?3)
         WHERE id = ?1 AND session_id = ?2",
        params![
            row_id(owner.exchange_id)?,
            owner.session_id,
            i64::try_from(elapsed_ms)?
        ],
    )?;
    ensure!(updated == 1, "elapsed observation lost its exchange owner");
    Ok(())
}

pub fn waiting_exchanges(connection: &Connection, session: &str) -> Result<Vec<String>> {
    let mut statement = connection.prepare_cached(
                "SELECT question.exchange_id FROM exchange
                 JOIN question ON question.exchange_id = exchange.id
                 WHERE exchange.session_id = ?1 AND question.delivery IS NOT NULL
                   AND question.state = 0 AND question.requirement = ?2
                 ORDER BY question.display_at_ms, question.question_set_id, question.ordinal, question.id",
            )?;
    let rows = statement.query_map(
        params![
            session,
            StateCode(forge_exchange::question::QuestionRequirement::Required)
        ],
        |row| read_id(row, 0),
    )?;
    Ok(rows.collect::<rusqlite::Result<_>>()?)
}

/// Retract an exchange and remove its saved summary in the caller’s transaction.
pub fn retract_rows(connection: &Connection, exchange: &Exchange, now_ms: i64) -> Result<()> {
    use forge_exchange::HistoryDisposition;

    let id = row_id(&exchange.id)?;
    let updated = connection.execute(
        "UPDATE exchange
         SET retracted_at_ms = COALESCE(retracted_at_ms, ?3),
             state = CASE WHEN state IN (?5, ?6) THEN ?7 ELSE state END,
             close_cause = CASE WHEN state IN (?5, ?6) THEN 'stopped' ELSE close_cause END,
             closed_at_ms = COALESCE(closed_at_ms, ?3), close_intent_json = NULL
         WHERE session_id = ?1 AND id = ?2 AND history_disposition = ?4",
        params![
            exchange.session_id,
            id,
            now_ms,
            StateCode(HistoryDisposition::Current),
            StateCode(ExchangeState::Queued),
            StateCode(ExchangeState::Running),
            StateCode(ExchangeState::Cancelled),
        ],
    )?;
    ensure!(
        updated == 1,
        "the resident exchange is no longer retractable"
    );
    connection.execute("DELETE FROM exchange_summary WHERE exchange_id = ?1", [id])?;
    Ok(())
}
