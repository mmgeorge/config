//! Maintain the scalar turn row alongside the observations that establish its facts.

use crate::{
    Context, Result, ensure,
    notice::{self, NoticeLocation, StatusNotice},
};
use forge_exchange::{
    Exchange,
    turn::{Turn, TurnState},
};
use forge_provider_api::{CheckpointId, CompletedTurn, TurnId, turn::TurnOutcome};
use rusqlite::{Connection, OptionalExtension, params};

use super::{
    super::{
        identity::row_id,
        state_code::{StateCode, StoredState, UnknownStateCodeError},
    },
    InterruptionCause, TurnFinish, TurnKey,
};

/// The current recorded lifecycle of an allocated turn.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Lifecycle {
    /// Forge committed the request before provider handoff.
    Requested,
    /// The provider confirmed native execution started.
    Running,
    /// The provider returned a normal terminal outcome.
    Completed,
    /// The provider reported a failure.
    Failed,
    /// Forge settled the turn after interruption.
    Interrupted,
    Unknown,
}

impl From<TurnOutcome> for Lifecycle {
    fn from(outcome: TurnOutcome) -> Self {
        match outcome {
            TurnOutcome::Completed { .. } => Self::Completed,
            TurnOutcome::Failed { .. } => Self::Failed,
            TurnOutcome::Interrupted => Self::Interrupted,
            TurnOutcome::Unknown => Self::Unknown,
        }
    }
}

impl StoredState for Lifecycle {
    fn storage_code(self) -> i64 {
        match self {
            Self::Requested => 0,
            Self::Running => 1,
            Self::Completed => 2,
            Self::Failed => 3,
            Self::Interrupted => 4,
            Self::Unknown => 5,
        }
    }

    fn decode_storage_code(code: i64) -> Result<Self, UnknownStateCodeError> {
        match code {
            0 => Ok(Self::Requested),
            1 => Ok(Self::Running),
            2 => Ok(Self::Completed),
            3 => Ok(Self::Failed),
            4 => Ok(Self::Interrupted),
            5 => Ok(Self::Unknown),
            code => Err(UnknownStateCodeError::new("turn lifecycle", code)),
        }
    }
}

/// Commit native start under the exact admitted turn without reading its predecessor.
pub fn start(
    connection: &Connection,
    turn_key: TurnKey<'_>,
    started_at_ms: i64,
    native_turn_id: Option<&TurnId>,
    access_label: Option<&str>,
) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "turn start requires a transaction"
    );
    let changed = connection.execute(
        "UPDATE turn SET native_turn_id = COALESCE(?3, native_turn_id), started_at_ms = ?4,
                         access_label = ?5, state = ?6
         WHERE id = ?1 AND exchange_id = ?2 AND state = ?7
           AND (?3 IS NULL OR native_turn_id IS NULL OR native_turn_id = ?3)",
        params![
            row_id(turn_key.turn_id)?,
            row_id(turn_key.exchange_id)?,
            native_turn_id.map(TurnId::as_str),
            started_at_ms,
            access_label,
            StateCode(Lifecycle::Running),
            StateCode(Lifecycle::Requested),
        ],
    )?;
    ensure!(changed == 1, "native start lost its admitted turn");
    Ok(())
}

/// Settle an admitted turn and pin its confirmed native boundary.
///
/// An already terminal or absent row stays untouched. Reconcile an uncertain
/// commit by reading the addressed terminal row before retrying.
pub fn settle(
    connection: &Connection,
    turn_key: TurnKey<'_>,
    occurred_at_ms: i64,
    completed_turn: Option<&CompletedTurn>,
    finish: &TurnFinish,
) -> Result<bool> {
    ensure!(
        !connection.is_autocommit(),
        "turn settlement requires a transaction"
    );
    ensure!(
        finish.cause.is_none() || finish.outcome == TurnOutcome::Interrupted,
        "turn interruption cause requires an interrupted outcome"
    );
    let (state, reason, failure) = terminal_values(finish.outcome)?;
    let cause = finish.cause.map(|cause| match cause {
        InterruptionCause::OwnerLost => "owner_lost",
        InterruptionCause::Stopped => "stopped",
    });
    let changed = connection.execute(
        "UPDATE turn SET state = ?3, finished_at_ms = ?4, provider_boundary_id = ?5,
                         native_completed_at_ms = ?13, native_completion_digest = ?14,
                         interruption_cause = ?6, completion_reason = ?7, failure_json = ?8,
                         observed_duration_ms = COALESCE(?9, observed_duration_ms),
                         reported_duration_ms = ?10
         WHERE id = ?1 AND exchange_id = ?2 AND state IN (?11, ?12)",
        params![
            row_id(turn_key.turn_id)?,
            row_id(turn_key.exchange_id)?,
            StateCode(state),
            occurred_at_ms,
            finish.checkpoint_id.as_ref().map(CheckpointId::as_str),
            cause,
            reason,
            failure,
            finish.elapsed_ms.map(i64::try_from).transpose()?,
            finish.reported_duration_ms.map(i64::try_from).transpose()?,
            StateCode(Lifecycle::Requested),
            StateCode(Lifecycle::Running),
            completed_turn.map(|turn| turn.result().completed_at_ms()),
            completed_turn
                .map(forge_plan::digest_serialized_bytes)
                .transpose()?,
        ],
    )?;
    Ok(changed == 1)
}

/// Save one in-memory root turn and its diagnostics during batched exchange settlement.
/// Leave its row identity and the first saved timestamp intact on retries.
pub fn save(
    tx: &Connection,
    exchange: &Exchange,
    turn: &Turn,
    turn_rows: crate::activity::write::TurnRowIds,
    now_ms: i64,
) -> Result<Option<i64>> {
    ensure!(!tx.is_autocommit(), "turn settlement requires a transaction");
    ensure!(
        turn.provider().scope.exchange_id.as_str() == exchange.id,
        "turn belongs to another exchange"
    );
    let native_turn_id = (turn.provider().turn_id != turn.provider().scope.turn_id)
        .then_some(turn.provider().turn_id.as_str());
    let resolved_model = turn.resolved_model();
    let resolved_model_json = resolved_model.map(serde_json::to_string).transpose()?;
    let diagnostics_json = serde_json::to_string(turn.errors())?;
    let native_model_active_ms = turn
        .native_model_active_spans
        .as_deref()
        .map(|spans| forge_exchange::metrics::timing::duration_ms(spans.iter().copied()));
    let (lifecycle, finish_reason, failure_json, finished_at_ms) = match turn.state() {
        TurnState::Running => (Lifecycle::Running, None, None, None),
        TurnState::Finished { outcome } => {
            let (state, reason, failure) = terminal_values(outcome)?;
            let finished = turn.completed_at_ms().unwrap_or(now_ms).max(turn.started_at_ms());
            (state, reason, failure, Some(finished))
        }
    };
    let elapsed_ms = finished_at_ms.and_then(|finished| finished.checked_sub(turn.started_at_ms()));
    let reported_duration_ms = turn.duration_ms().map(i64::try_from).transpose()?;
    let provider_boundary_id = turn.provider_boundary().map(CheckpointId::as_str);
    let native_result = finished_at_ms.and_then(|_| turn.completed());
    let native_completed_at_ms = native_result.map(|result| result.result().completed_at_ms());
    let result_digest = native_result
        .map(forge_plan::digest_serialized_bytes)
        .transpose()?;
    let interruption_cause = (lifecycle == Lifecycle::Interrupted
        && native_result.is_none()
        && exchange.cancellation_requested)
        .then_some("stopped");
    tx.execute(
        "UPDATE turn
         SET native_turn_id = COALESCE(?3, native_turn_id),
             started_at_ms = COALESCE(started_at_ms, ?4),
             access_label = COALESCE(?5, access_label),
             model_id = COALESCE(?6, model_id),
             resolved_model_json = COALESCE(?7, resolved_model_json),
             diagnostics_json = CASE
                 WHEN json_array_length(diagnostics_json) < json_array_length(?8)
                 THEN ?8 ELSE diagnostics_json END,
             estimated_model_active_ms = CASE
                 WHEN ?9 > estimated_model_active_ms THEN ?9 ELSE estimated_model_active_ms END,
             native_model_active_ms = COALESCE(?10, native_model_active_ms),
             state = ?11,
             finished_at_ms = COALESCE(finished_at_ms, ?12),
             observed_duration_ms = COALESCE(?13, observed_duration_ms),
             reported_duration_ms = COALESCE(?14, reported_duration_ms),
             provider_boundary_id = COALESCE(?15, provider_boundary_id),
             native_completed_at_ms = COALESCE(native_completed_at_ms, ?16),
             native_completion_digest = COALESCE(native_completion_digest, ?17),
             interruption_cause = COALESCE(interruption_cause, ?18),
             completion_reason = COALESCE(?19, completion_reason),
             failure_json = COALESCE(?20, failure_json)
         WHERE id = ?1 AND exchange_id = ?2",
        params![
            turn_rows.turn_id,
            turn_rows.exchange_id,
            native_turn_id,
            turn.started_at_ms(),
            turn.access_label(),
            resolved_model.map(|m| m.model_id.as_str()),
            resolved_model_json,
            diagnostics_json,
            turn.estimated_model_active_ms,
            native_model_active_ms,
            StateCode(lifecycle),
            finished_at_ms,
            elapsed_ms,
            reported_duration_ms,
            provider_boundary_id,
            native_completed_at_ms,
            result_digest,
            interruption_cause,
            finish_reason,
            failure_json,
        ],
    )?;

    for (position, error) in turn.errors().iter().enumerate() {
        notice::record_turn_status_row(
            tx,
            NoticeLocation::Exchange {
                session_id: &exchange.session_id,
                exchange_id: turn_rows.exchange_id,
                turn_id: Some(turn_rows.turn_id),
            },
            &format!("turn:{}:diagnostic:{position}", turn_rows.turn_id),
            finished_at_ms.unwrap_or(now_ms),
            StatusNotice::TurnDiagnostic,
            &format!("Provider turn error: {error}"),
        )?;
    }
    Ok(finished_at_ms)
}

/// Interrupt a committed request that has no positive native start to publish.
///
/// The active owner processes its live turn separately. This keyed update
/// covers the handoff gap before a requested turn enters the exchange.
pub fn interrupt_requested_for_exchange(
    connection: &Connection,
    exchange_id: i64,
    occurred_at_ms: i64,
    cause: Option<InterruptionCause>,
) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "turn settlement requires a transaction"
    );
    let cause = cause.map(|cause| match cause {
        InterruptionCause::OwnerLost => "owner_lost",
        InterruptionCause::Stopped => "stopped",
    });
    connection.execute(
        "UPDATE turn SET state = ?3, finished_at_ms = max(requested_at_ms, ?4), interruption_cause = ?5
         WHERE exchange_id = ?1 AND state = ?2",
        params![
            exchange_id,
            StateCode(Lifecycle::Requested),
            StateCode(Lifecycle::Interrupted),
            occurred_at_ms,
            cause,
        ],
    )?;
    Ok(())
}

/// Retain the native checkpoint returned after Stop closed the addressed turn.
///
/// Use the session's write transaction. Preserve a boundary already recorded by the provider.
pub fn save_stop_boundary(
    connection: &Connection,
    exchange_id: i64,
    turn_id: i64,
    checkpoint_id: &CheckpointId,
) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "stopped turn checkpoint requires a transaction"
    );
    connection.execute(
        "UPDATE turn
         SET provider_boundary_id = COALESCE(provider_boundary_id, ?3)
         WHERE id = ?1 AND exchange_id = ?2",
        params![turn_id, exchange_id, checkpoint_id.as_str()],
    )?;
    Ok(())
}

/// Read the original terminal facts for detached or late settlement.
pub fn retained_finish(
    connection: &Connection,
    turn_key: TurnKey<'_>,
) -> Result<Option<(i64, TurnFinish)>> {
    let row = connection
        .query_row(
            "SELECT state, finished_at_ms, provider_boundary_id, interruption_cause,
                completion_reason, failure_json, observed_duration_ms, reported_duration_ms
         FROM turn WHERE id = ?1 AND exchange_id = ?2 AND finished_at_ms IS NOT NULL",
            params![row_id(turn_key.turn_id)?, row_id(turn_key.exchange_id)?],
            |row| {
                Ok((
                    row.get::<_, StateCode<Lifecycle>>(0)?.0,
                    row.get(1)?,
                    row.get::<_, Option<String>>(2)?,
                    row.get::<_, Option<String>>(3)?,
                    row.get::<_, Option<String>>(4)?,
                    row.get::<_, Option<String>>(5)?,
                    row.get(6)?,
                    row.get(7)?,
                ))
            },
        )
        .optional()?;
    let Some((state, timestamp, boundary, cause, reason, failure, elapsed, reported)) = row else {
        return Ok(None);
    };
    let outcome = match state {
        Lifecycle::Completed => TurnOutcome::Completed {
            stop_reason: serde_json::from_str(
                reason
                    .as_deref()
                    .context("completed turn has no stop reason")?,
            )?,
        },
        Lifecycle::Failed => {
            let (error, retry) = serde_json::from_str(
                failure
                    .as_deref()
                    .context("failed turn has no failure evidence")?,
            )?;
            TurnOutcome::Failed { error, retry }
        }
        Lifecycle::Interrupted => TurnOutcome::Interrupted,
        Lifecycle::Unknown => TurnOutcome::Unknown,
        Lifecycle::Requested | Lifecycle::Running => crate::bail!("open turn has a terminal time"),
    };
    let cause = match cause.as_deref() {
        None => None,
        Some("owner_lost") => Some(InterruptionCause::OwnerLost),
        Some("stopped") => Some(InterruptionCause::Stopped),
        Some(cause) => crate::bail!("unknown turn interruption cause {cause}"),
    };
    Ok(Some((
        timestamp,
        TurnFinish {
            outcome,
            checkpoint_id: boundary.map(CheckpointId::new).transpose()?,
            elapsed_ms: elapsed,
            reported_duration_ms: reported,
            cause,
        },
    )))
}

fn terminal_values(outcome: TurnOutcome) -> Result<(Lifecycle, Option<String>, Option<String>)> {
    let (reason, failure) = match outcome {
        TurnOutcome::Completed { stop_reason } => (Some(serde_json::to_string(&stop_reason)?), None),
        TurnOutcome::Failed { error, retry } => (None, Some(serde_json::to_string(&(error, retry))?)),
        TurnOutcome::Interrupted | TurnOutcome::Unknown => (None, None),
    };
    Ok((Lifecycle::from(outcome), reason, failure))
}
