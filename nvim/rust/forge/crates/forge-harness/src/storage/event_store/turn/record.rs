//! Maintain the scalar turn row alongside the observations that establish its facts.

use anyhow::{Context, Result, ensure};
use forge_provider_api::{CheckpointId, CompletedTurn, TurnId, turn::TurnOutcome};
use rusqlite::{Connection, OptionalExtension, params};
use sha2::{Digest, Sha256};

use super::{
    super::{
        admission::row_id,
        state_code::{StateCode, StoredState, UnknownStateCode},
    },
    InterruptionCause, TurnFinish, TurnOwner,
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

/// Commit native start under the exact admitted turn without reading its predecessor.
pub(in crate::storage::event_store) fn start(
    connection: &Connection,
    owner: TurnOwner<'_>,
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
            row_id(owner.turn_id)?,
            row_id(owner.exchange_id)?,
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
pub(in crate::storage::event_store) fn settle(
    connection: &Connection,
    owner: TurnOwner<'_>,
    occurred_at_ms: i64,
    native_completion: Option<&CompletedTurn>,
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
            row_id(owner.turn_id)?,
            row_id(owner.exchange_id)?,
            StateCode(state),
            occurred_at_ms,
            finish.checkpoint_id.as_ref().map(CheckpointId::as_str),
            cause,
            reason,
            failure,
            finish.observed_duration_ms.map(i64::try_from).transpose()?,
            finish.reported_duration_ms.map(i64::try_from).transpose()?,
            StateCode(Lifecycle::Requested),
            StateCode(Lifecycle::Running),
            native_completion.map(|completion| completion.result().completed_at_ms()),
            native_completion.map(completion_digest).transpose()?,
        ],
    )?;
    Ok(changed == 1)
}

/// Get the native completion time independently of when Forge sealed the turn.
pub(in crate::storage::event_store) fn native_completed_at(
    connection: &Connection,
    owner: TurnOwner<'_>,
) -> Result<Option<i64>> {
    Ok(connection
        .query_row(
            "SELECT native_completed_at_ms FROM turn WHERE id = ?1 AND exchange_id = ?2",
            params![row_id(owner.turn_id)?, row_id(owner.exchange_id)?],
            |row| row.get::<_, Option<i64>>(0),
        )
        .optional()?
        .flatten())
}

/// Verify an already collected native receipt after its original owner has been evicted.
pub(in crate::storage::event_store) fn completion_matches(
    connection: &Connection,
    owner: TurnOwner<'_>,
    received: &CompletedTurn,
) -> Result<bool> {
    let digest = connection
        .query_row(
            "SELECT turn.native_completion_digest FROM turn
         JOIN exchange ON exchange.id = turn.exchange_id
         WHERE turn.id = ?1 AND exchange.id = ?2 AND exchange.session_id = ?3",
            params![
                row_id(owner.turn_id)?,
                row_id(owner.exchange_id)?,
                owner.session_id
            ],
            |row| row.get::<_, Option<Vec<u8>>>(0),
        )
        .optional()?
        .flatten();
    let Some(digest) = digest else {
        return Ok(false);
    };
    ensure!(
        digest == completion_digest(received)?,
        "collected turn result cannot change"
    );
    Ok(true)
}

fn completion_digest(completed: &CompletedTurn) -> Result<Vec<u8>> {
    Ok(Sha256::digest(serde_json::to_vec(completed)?).to_vec())
}

/// Merge the first late native completion into an already settled turn.
pub(in crate::storage::event_store) fn retain_late_completion(
    connection: &Connection,
    owner: TurnOwner<'_>,
    completion: &crate::turn::TurnCompletion,
) -> Result<bool> {
    ensure!(
        !connection.is_autocommit(),
        "late turn settlement requires a transaction"
    );
    let result = completion.completed.result();
    let (state, reason, failure) = terminal_values(result.outcome())?;
    let changed = connection.execute(
        "UPDATE turn SET native_completed_at_ms = ?3, native_completion_digest = ?12,
                         provider_boundary_id = COALESCE(provider_boundary_id, ?4),
                         reported_duration_ms = ?5
         WHERE id = ?1 AND exchange_id = ?2
           AND started_at_ms = ?6 AND finished_at_ms = ?7 AND state = ?8
           AND completion_reason IS ?9 AND failure_json IS ?10
           AND native_completed_at_ms IS NULL
           AND (provider_boundary_id IS NULL OR provider_boundary_id = ?4)
           AND reported_duration_ms IS ?11",
        params![
            row_id(owner.turn_id)?,
            row_id(owner.exchange_id)?,
            result.completed_at_ms(),
            result.checkpoint_id().map(CheckpointId::as_str),
            completion
                .reported_duration_ms
                .map(i64::try_from)
                .transpose()?,
            completion.started_at_ms,
            completion.previous_completed_at_ms,
            StateCode(state),
            reason,
            failure,
            completion
                .previous_settled_reported_duration_ms
                .map(i64::try_from)
                .transpose()?,
            completion_digest(&completion.completed)?,
        ],
    )?;
    Ok(changed == 1)
}

fn terminal_values(outcome: TurnOutcome) -> Result<(Lifecycle, Option<String>, Option<String>)> {
    Ok(match outcome {
        TurnOutcome::Completed { stop_reason } => (
            Lifecycle::Completed,
            Some(serde_json::to_string(&stop_reason)?),
            None,
        ),
        TurnOutcome::Failed { error, retry } => (
            Lifecycle::Failed,
            None,
            Some(serde_json::to_string(&(error, retry))?),
        ),
        TurnOutcome::Interrupted => (Lifecycle::Interrupted, None, None),
    })
}

/// Interrupt a committed request that has no positive native start to publish.
///
/// The active owner processes its resident turn separately. This keyed update
/// covers the handoff gap before a requested turn enters the resident exchange.
pub(in crate::storage::event_store) fn interrupt_requested_for_exchange(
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

/// Read the original terminal facts for detached or late settlement.
pub(in crate::storage::event_store) fn retained_finish(
    connection: &Connection,
    owner: TurnOwner<'_>,
) -> Result<Option<(i64, TurnFinish)>> {
    let row = connection
        .query_row(
            "SELECT state, finished_at_ms, provider_boundary_id, interruption_cause,
                completion_reason, failure_json, observed_duration_ms, reported_duration_ms
         FROM turn WHERE id = ?1 AND exchange_id = ?2 AND finished_at_ms IS NOT NULL",
            params![row_id(owner.turn_id)?, row_id(owner.exchange_id)?],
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
    let Some((state, timestamp, boundary, cause, reason, failure, observed, reported)) = row else {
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
        Lifecycle::Requested | Lifecycle::Running => anyhow::bail!("open turn has a terminal time"),
    };
    let cause = match cause.as_deref() {
        None => None,
        Some("owner_lost") => Some(InterruptionCause::OwnerLost),
        Some("stopped") => Some(InterruptionCause::Stopped),
        Some(cause) => anyhow::bail!("unknown turn interruption cause {cause}"),
    };
    Ok(Some((
        timestamp,
        TurnFinish {
            outcome,
            checkpoint_id: boundary.map(CheckpointId::new).transpose()?,
            observed_duration_ms: observed,
            reported_duration_ms: reported,
            cause,
        },
    )))
}
