//! Maintain the scalar turn row alongside the observations that establish its facts.

use anyhow::{Result, ensure};
use forge_provider_api::{ModelId, TurnId, turn::TurnOutcome};
use rusqlite::{Connection, params};

use super::{
    super::{
        admission::row_id,
        state_code::{StateCode, StoredState, UnknownStateCode},
    },
    TurnFinish, TurnOwner, TurnTiming,
};

/// The current recorded lifecycle of an allocated turn.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(in crate::storage::event_store) enum Lifecycle {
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
}

impl StoredState for Lifecycle {
    fn storage_code(self) -> i64 {
        match self {
            Self::Requested => 0,
            Self::Running => 1,
            Self::Completed => 2,
            Self::Failed => 3,
            Self::Interrupted => 4,
        }
    }

    fn decode_storage_code(code: i64) -> Result<Self, UnknownStateCode> {
        match code {
            0 => Ok(Self::Requested),
            1 => Ok(Self::Running),
            2 => Ok(Self::Completed),
            3 => Ok(Self::Failed),
            4 => Ok(Self::Interrupted),
            code => Err(UnknownStateCode::new("turn lifecycle", code)),
        }
    }
}

/// Persist the native correlation of the addressed turn.
pub(super) fn resolve_native(
    connection: &Connection,
    owner: TurnOwner<'_>,
    native_turn_id: &TurnId,
) -> Result<()> {
    let changed = connection.execute(
        "UPDATE turn SET native_turn_id = ?3 WHERE id = ?1 AND exchange_id = ?2
         AND (native_turn_id IS NULL OR native_turn_id = ?3)",
        params![
            row_id(owner.turn_id)?,
            row_id(owner.exchange_id)?,
            native_turn_id.as_str()
        ],
    )?;
    ensure!(
        changed == 1,
        "native turn identity changed its admitted owner"
    );
    Ok(())
}

/// Persist the last provider-confirmed model of the addressed turn.
pub(super) fn resolve_model(
    connection: &Connection,
    owner: TurnOwner<'_>,
    model: &ModelId,
) -> Result<()> {
    let changed = connection.execute(
        "UPDATE turn SET model_id = ?3 WHERE id = ?1 AND exchange_id = ?2",
        params![
            row_id(owner.turn_id)?,
            row_id(owner.exchange_id)?,
            model.as_str()
        ],
    )?;
    ensure!(changed == 1, "model resolution lost its admitted turn");
    Ok(())
}

/// Persist timing and advance to Running once a native start is confirmed.
pub(super) fn observe_timing(
    connection: &Connection,
    owner: TurnOwner<'_>,
    timing: &TurnTiming,
) -> Result<()> {
    let changed = connection.execute(
        "UPDATE turn SET started_at_ms = ?3, observed_duration_ms = ?4,
            state = CASE WHEN ?3 IS NOT NULL THEN ?6 ELSE state END
         WHERE id = ?1 AND exchange_id = ?2 AND state IN (?5, ?6)",
        params![
            row_id(owner.turn_id)?,
            row_id(owner.exchange_id)?,
            timing.native_started_at_ms,
            timing.observed_duration_ms.map(i64::try_from).transpose()?,
            StateCode(Lifecycle::Requested),
            StateCode(Lifecycle::Running),
        ],
    )?;
    ensure!(changed == 1, "turn timing has no executing row");
    Ok(())
}

/// Seal the turn using its terminal event's time, including when replay repeats the finish.
pub(super) fn finish(
    connection: &Connection,
    owner: TurnOwner<'_>,
    finish_event_id: i64,
    finish: &TurnFinish,
) -> Result<()> {
    let state = match finish.outcome {
        TurnOutcome::Completed { .. } => Lifecycle::Completed,
        TurnOutcome::Failed { .. } => Lifecycle::Failed,
        TurnOutcome::Interrupted => Lifecycle::Interrupted,
    };
    let changed = connection.execute(
        "UPDATE turn SET state = ?3,
            finished_at_ms = (SELECT occurred_at_ms FROM session_event WHERE event_id = ?4),
            observed_duration_ms = COALESCE(?5, observed_duration_ms),
            reported_duration_ms = ?6
         WHERE id = ?1 AND exchange_id = ?2 AND state IN (?3, ?7, ?8)",
        params![
            row_id(owner.turn_id)?,
            row_id(owner.exchange_id)?,
            StateCode(state),
            finish_event_id,
            finish.observed_duration_ms.map(i64::try_from).transpose()?,
            finish.reported_duration_ms.map(i64::try_from).transpose()?,
            StateCode(Lifecycle::Requested),
            StateCode(Lifecycle::Running),
        ],
    )?;
    ensure!(changed == 1, "turn finish has no compatible admitted row");
    Ok(())
}
