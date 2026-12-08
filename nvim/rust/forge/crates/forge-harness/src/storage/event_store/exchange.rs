use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, params};
use serde::{Deserialize, Serialize};

use super::{
    admission::{self, ExchangeAdmission, read_id, row_id},
    checkpoint,
    delivery::PendingDelivery,
    exchange_summary,
    state_code::StateCode,
    turn::InterruptionCause,
};
use crate::exchange::{
    Exchange, ExchangeOutcome, ExchangePhase, ExchangeState, HistoryDisposition,
};
use crate::session::ApprovalMode;

mod adoption;
pub(in crate::storage) mod host_effect;
pub(super) mod hydrate;
pub(super) mod read;
pub(in crate::storage) mod report;
pub(super) mod restart_access;
pub(super) mod resume;
mod rollback;
pub(super) mod runtime;
pub(super) mod source;
pub(super) mod stop;
mod task_start;
pub(super) mod wait;

/// Address an exchange owned by this exact session.
///
/// Lifecycle writes require an active transaction or savepoint. Roll back the
/// enclosing operation on error so an incomplete lifecycle change cannot commit.
#[derive(Clone, Copy, Debug)]
pub(super) struct ExchangeOwner<'exchange> {
    pub(super) session_id: &'exchange str,
    pub(super) exchange_id: &'exchange str,
}

/// Facts fixed at exchange admission, independent of later execution state.
#[derive(Debug, Deserialize, Eq, PartialEq, Serialize)]
pub(super) struct Opening {
    pub(super) ordinal: u64,
    pub(super) state: ExchangeState,
    pub(super) prompt_id: Option<String>,
    pub(super) approval_mode: Option<ApprovalMode>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(super) access_label: Option<String>,
    pub(super) input: OpeningInput,
}

/// Retain the cause of admission while the opening stream holds authored text.
#[derive(Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub(super) enum OpeningInput {
    UserText,
    Generated {
        content: crate::input::UserInputContent,
    },
    TaskStarted {
        start: crate::exchange::TaskStart,
    },
    TaskContinuation {
        reason: String,
    },
}

/// Initial transcript text retained at admission.
pub(super) enum OpeningText<'text> {
    /// Reuse the immutable text of the opening's saved prompt.
    AuthoredPrompt,
    /// Retain the dispatched text when a draft changed or no composer prompt exists.
    Dispatched(&'text str),
}

/// Record the terminal outcome and the work outstanding at the close boundary.
#[derive(Debug, Deserialize, Eq, PartialEq, Serialize)]
pub(super) struct ExchangeClose {
    /// Terminal execution outcome stored in the exchange state.
    pub(super) outcome: ExchangeOutcome,
    /// Observed reason for an interrupted outcome.
    pub(super) cause: Option<InterruptionCause>,
    /// Failure reported by the work that ended finalization.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(super) finalization_error: Option<String>,
    /// Event that captured the closing checkpoint in this exchange, when present.
    pub(super) closing_checkpoint_event_id: Option<i64>,
    /// Local IDs of background tools, including tools from earlier exchanges.
    pub(super) pending_tool_ids: Vec<String>,
    /// Local IDs of open questions, regardless of their originating exchange.
    pub(super) pending_question_ids: Vec<String>,
    /// Unsettled deliveries, including inbox entries and reattached entries.
    pub(super) pending_deliveries: Vec<PendingDelivery>,
}

/// Snapshot the session owner's outstanding work at the close write boundary.
#[derive(Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
pub(super) struct PendingWork {
    /// Local IDs of background tools, including tools from earlier exchanges.
    pub(super) pending_tool_ids: Vec<String>,
    /// Local IDs of open questions, regardless of their originating exchange.
    pub(super) pending_question_ids: Vec<String>,
    /// Unsettled deliveries, including inbox entries and reattached entries.
    pub(super) pending_deliveries: Vec<PendingDelivery>,
}

impl PendingWork {
    fn canonicalize(&mut self) -> Result<()> {
        self.pending_tool_ids.sort_unstable();
        self.pending_tool_ids.dedup();
        self.pending_question_ids.sort_unstable();
        self.pending_question_ids.dedup();
        self.pending_deliveries.sort_unstable_by(|left, right| {
            (&left.delivery_id, left.opening_event_id)
                .cmp(&(&right.delivery_id, right.opening_event_id))
        });
        self.pending_deliveries.dedup();
        ensure!(
            self.pending_deliveries
                .windows(2)
                .all(|pair| pair[0].delivery_id != pair[1].delivery_id),
            "pending delivery has conflicting opening event IDs"
        );
        Ok(())
    }
}

/// Identify a local close in event order.
#[derive(Debug, Eq, PartialEq)]
pub(super) struct LocalClose {
    pub(super) event_id: i64,
    pub(super) exchange_id: String,
    pub(super) details: ExchangeClose,
}

/// Identify a local exchange whose state still permits lifecycle changes.
#[derive(Debug, Eq, PartialEq)]
pub(super) struct UnfinishedExchange {
    pub(super) exchange_id: String,
    pub(super) state: ExchangeState,
}

#[derive(Deserialize, Serialize)]
struct Finalization {
    outcome: ExchangeOutcome,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    cause: Option<InterruptionCause>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    finalization_error: Option<String>,
}

impl ExchangeOwner<'_> {
    /// Insert a queued or running exchange and record its opening in the caller's transaction.
    pub(super) fn open(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        state: ExchangeState,
    ) -> Result<i64> {
        self.open_with_prompt(
            connection,
            occurred_at_ms,
            &Opening {
                ordinal: next_opening_ordinal(connection, self.session_id)?,
                state,
                prompt_id: None,
                approval_mode: None,
                access_label: None,
                input: OpeningInput::UserText,
            },
            None,
        )
    }

    /// Admit an exchange and its optional first prompt at the same history position.
    ///
    /// A named prompt must already belong to this session. Reuse its authored stream when
    /// dispatch preserved its text. Roll back the transaction if any part fails.
    pub(super) fn open_with_prompt(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        opening: &Opening,
        text: Option<OpeningText<'_>>,
    ) -> Result<i64> {
        let allocated = admission::allocate_exchange(
            connection,
            ExchangeAdmission {
                session_id: self.session_id,
                opened_at_ms: occurred_at_ms,
                opening,
                text,
                input_id: None,
                question_id: None,
                assigning_exchange_id: None,
            },
        )?;
        ensure!(
            allocated.as_str() == self.exchange_id,
            "allocated exchange {allocated} did not match expected {}",
            self.exchange_id
        );
        Ok(connection.query_row(
            "SELECT opening_source_event_id FROM exchange WHERE id = ?1",
            [row_id(self.exchange_id)?],
            |row| row.get(0),
        )?)
    }

    /// Transition a queued exchange to running in the caller's transaction.
    pub(super) fn start(self, connection: &Connection, occurred_at_ms: i64) -> Result<i64> {
        require_transaction(connection)?;
        self.transition(
            connection,
            ExchangeState::Queued,
            ExchangeState::Running,
            None,
        )?;
        self.append(connection, "exchange_started", occurred_at_ms, None, None)
    }

    /// Record a new execution cycle under an already authorized terminal exchange.
    pub(super) fn continue_completed(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        decision: &str,
    ) -> Result<()> {
        require_transaction(connection)?;
        self.transition(
            connection,
            ExchangeState::Complete,
            ExchangeState::Running,
            None,
        )?;
        self.append(
            connection,
            "exchange_started",
            occurred_at_ms,
            Some(decision),
            None,
        )?;
        Ok(())
    }

    /// Seek the explicit continuation that opened the cycle visible through this cutoff.
    pub(super) fn continuation_start(
        self,
        connection: &Connection,
        cutoff: i64,
    ) -> Result<Option<i64>> {
        Ok(connection
            .query_row(
                "SELECT event_id FROM session_event
             WHERE exchange_id = ?1 AND session_id = ?2 AND event_id <= ?3
               AND kind IN ('exchange_started', 'exchange_finalizing', 'exchange_closed')
               AND kind = 'exchange_started' AND details IS NOT NULL
             ORDER BY event_id DESC LIMIT 1",
                params![self.exchange_id, self.session_id, cutoff],
                |row| row.get(0),
            )
            .optional()?)
    }

    /// Record the intended outcome before finalization work in the caller's transaction.
    ///
    /// Replay the same intention without another event. Finalization can replace an
    /// earlier intention with failure when settlement itself fails.
    pub(super) fn begin_finalization(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        outcome: ExchangeOutcome,
    ) -> Result<i64> {
        self.record_finalization(
            connection,
            occurred_at_ms,
            Finalization {
                outcome,
                cause: None,
                finalization_error: None,
            },
        )
    }

    /// Keep the interruption cause across a restart during workspace finalization.
    pub(super) fn begin_interrupted_finalization(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        cause: InterruptionCause,
    ) -> Result<i64> {
        self.record_finalization(
            connection,
            occurred_at_ms,
            Finalization {
                outcome: ExchangeOutcome::Interrupted,
                cause: Some(cause),
                finalization_error: None,
            },
        )
    }

    /// Replace an unfinished finalization with the detached recovery outcome.
    pub(super) fn interrupt_finalization(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
    ) -> Result<()> {
        require_transaction(connection)?;
        ensure!(self.state(connection)? == ExchangeState::Finalizing, "exchange is not finalizing");
        let next = Finalization {
            outcome: ExchangeOutcome::Interrupted,
            cause: Some(InterruptionCause::OwnerLost),
            finalization_error: None,
        };
        if self.finalization(connection)?.is_some_and(|(_, previous)| {
            previous.outcome == next.outcome && previous.cause == next.cause
        }) {
            return Ok(());
        }
        self.append(connection, "exchange_finalizing", occurred_at_ms,
            Some(&serde_json::to_string(&next)?), None)?;
        Ok(())
    }

    /// Return the cause associated with the current finalization outcome.
    pub(super) fn finalization_cause(
        self,
        connection: &Connection,
    ) -> Result<Option<InterruptionCause>> {
        Ok(self
            .finalization(connection)?
            .and_then(|(_, finalizing)| finalizing.cause))
    }

    /// Return the outcome recorded before finalization resumes under a replacement owner.
    pub(super) fn finalization_outcome(
        self,
        connection: &Connection,
    ) -> Result<Option<ExchangeOutcome>> {
        Ok(self
            .finalization(connection)?
            .map(|(_, finalizing)| finalizing.outcome))
    }

    fn record_finalization(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        mut next: Finalization,
    ) -> Result<i64> {
        require_transaction(connection)?;
        let state = self.state(connection)?;
        match state {
            ExchangeState::Running => {
                self.transition(connection, state, ExchangeState::Finalizing, None)?;
            }
            ExchangeState::Finalizing => {
                let (event_id, previous) = self
                    .finalization(connection)?
                    .context("finalizing exchange has no durable intention")?;
                if previous.outcome == next.outcome {
                    ensure!(
                        next.cause.is_none() || previous.cause == next.cause,
                        "interruption cause changed"
                    );
                    if next
                        .finalization_error
                        .as_ref()
                        .is_none_or(|error| previous.finalization_error.as_ref() == Some(error))
                    {
                        return Ok(event_id);
                    }
                    next.cause = next.cause.or(previous.cause);
                } else {
                    ensure!(
                        next.outcome == ExchangeOutcome::Failed,
                        "finalization cannot change the recorded outcome"
                    );
                }
            }
            ExchangeState::Queued
            | ExchangeState::Complete
            | ExchangeState::Failed
            | ExchangeState::Cancelled
            | ExchangeState::Interrupted => {
                anyhow::bail!("only a running or finalizing exchange can finalize");
            }
        }
        let details = serde_json::to_string(&next)?;
        self.append(
            connection,
            "exchange_finalizing",
            occurred_at_ms,
            Some(&details),
            None,
        )
    }

    fn finalization(self, connection: &Connection) -> Result<Option<(i64, Finalization)>> {
        let row: Option<(i64, String)> = connection
            .query_row(
                "SELECT event_id, details FROM session_event
             WHERE session_id = ?1 AND exchange_id = ?2 AND kind = 'exchange_finalizing'
             ORDER BY event_id DESC LIMIT 1",
                params![self.session_id, self.exchange_id],
                |row| Ok((row.get(0)?, row.get(1)?)),
            )
            .optional()?;
        row.map(|(id, details)| Ok((id, serde_json::from_str(&details)?)))
            .transpose()
    }

    /// Close an unfinished exchange and persist the pending work in the same transaction.
    ///
    /// Capture `pending` from the session owner's live state at this write boundary.
    /// Settle or explicitly retire this exchange's checks and delegation obligations
    /// before closing. A replay with the same outcome and cause reuses the original
    /// close event even after pending work changes. Roll back the caller's transaction
    /// on error.
    pub(super) fn close(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        outcome: ExchangeOutcome,
        cause: Option<InterruptionCause>,
        pending: PendingWork,
    ) -> Result<i64> {
        self.close_with_finalization(
            connection,
            occurred_at_ms,
            Finalization {
                outcome,
                cause,
                finalization_error: None,
            },
            pending,
            None,
        )
    }

    fn close_with_finalization(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        finalization: Finalization,
        pending: PendingWork,
        live: Option<&Exchange>,
    ) -> Result<i64> {
        self.commit_close(
            connection,
            occurred_at_ms,
            finalization,
            pending,
            None,
            live,
        )
    }

    /// Close the host row for a just-admitted, independent manual child assignment.
    ///
    /// The caller creates the parent and assignment in this transaction without starting a parent
    /// turn. The exact queued user assignment owes no report to the host admission itself.
    pub(super) fn close_manual_admission(
        self,
        connection: &Connection,
        child_exchange_id: &str,
        occurred_at_ms: i64,
        pending: PendingWork,
    ) -> Result<i64> {
        require_transaction(connection)?;
        let manual: bool = connection.query_row(
            "SELECT EXISTS (
                SELECT 1 FROM exchange AS child
                JOIN session_event AS admitted ON admitted.session_id = ?1
                    AND admitted.exchange_id = child.assigning_exchange_id
                    AND admitted.item_id = CAST(child.id AS TEXT) AND admitted.kind = 'delegation'
                WHERE child.assigning_exchange_id = ?2 AND child.id = ?3
                    AND child.state = 0
                    AND json_extract(admitted.details, '$.source') = 'user'
                    AND NOT EXISTS (
                        SELECT 1 FROM session_event AS requested
                        WHERE requested.session_id = ?1 AND requested.exchange_id = ?2
                            AND requested.kind = 'turn_requested'
                    )
            )",
            params![self.session_id, self.exchange_id, child_exchange_id],
            |row| row.get(0),
        )?;
        ensure!(manual, "manual admission has no independent queued child");
        self.commit_close(
            connection,
            occurred_at_ms,
            Finalization {
                outcome: ExchangeOutcome::Complete,
                cause: None,
                finalization_error: None,
            },
            pending,
            Some(child_exchange_id),
            None,
        )
    }

    fn commit_close(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        finalization: Finalization,
        mut pending: PendingWork,
        independent_child: Option<&str>,
        live: Option<&Exchange>,
    ) -> Result<i64> {
        require_transaction(connection)?;
        let Finalization {
            outcome,
            cause,
            finalization_error,
        } = finalization;
        ensure!(
            cause.is_none() || outcome == ExchangeOutcome::Interrupted,
            "exchange interruption cause requires an interrupted outcome"
        );
        let state = self.state(connection)?;
        if let Ok(previous_outcome) = ExchangeOutcome::try_from(state) {
            let close = connection.query_row(
                "SELECT event_id, exchange_id, details FROM session_event
                 WHERE session_id = ?1 AND exchange_id = ?2 AND kind = 'exchange_closed'
                 ORDER BY event_id DESC LIMIT 1",
                params![self.session_id, self.exchange_id],
                read_close,
            )?;
            ensure!(
                previous_outcome == outcome
                    && close.details.outcome == outcome
                    && close.details.cause == cause,
                "completed exchange outcome cannot change"
            );
            ensure!(
                finalization_error.as_ref().is_none_or(|error| close
                    .details
                    .finalization_error
                    .as_ref()
                    == Some(error)),
                "completed exchange failure reason cannot change"
            );
            return Ok(close.event_id);
        }
        self.require_settled_obligations(connection, independent_child)?;
        super::recovery_packet::release(connection, self)?;
        pending.canonicalize()?;
        let closing_checkpoint_event_id = checkpoint::closing_in_cycle(connection, self, i64::MAX)?
            .map(|checkpoint| checkpoint.event_id);
        let details = serde_json::to_string(&ExchangeClose {
            outcome,
            cause,
            finalization_error,
            closing_checkpoint_event_id,
            pending_tool_ids: pending.pending_tool_ids,
            pending_question_ids: pending.pending_question_ids,
            pending_deliveries: pending.pending_deliveries,
        })?;
        self.transition(connection, state, outcome.state(), Some(occurred_at_ms))?;
        let closing_event_id = self.append(
            connection,
            "exchange_closed",
            occurred_at_ms,
            Some(&details),
            None,
        )?;
        exchange_summary::write_closed(connection, self, closing_event_id, live)?;
        Ok(closing_event_id)
    }

    /// Read the state of the exact local exchange in the supplied snapshot.
    pub(super) fn state(self, connection: &Connection) -> Result<ExchangeState> {
        connection
            .query_row(
                "SELECT state FROM exchange WHERE session_id = ?1 AND id = ?2",
                params![self.session_id, self.exchange_id],
                |row| read_state(row, 0),
            )
            .with_context(|| {
                format!(
                    "read exchange {} owned by {}",
                    self.exchange_id, self.session_id
                )
            })
    }

    /// Seek the exchange phase visible at the selected transcript cutoff.
    pub(super) fn phase_through(
        self,
        connection: &Connection,
        cutoff: i64,
        opening: &Opening,
    ) -> Result<ExchangePhase> {
        let latest = connection
            .query_row(
                "SELECT kind, occurred_at_ms, details FROM session_event
             WHERE session_id = ?1 AND exchange_id = ?2 AND event_id <= ?3
               AND kind IN ('exchange_started', 'exchange_finalizing', 'exchange_closed')
             ORDER BY event_id DESC LIMIT 1",
                params![self.session_id, self.exchange_id, cutoff],
                |row| {
                    Ok((
                        row.get::<_, String>(0)?,
                        row.get::<_, i64>(1)?,
                        row.get::<_, Option<String>>(2)?,
                    ))
                },
            )
            .optional()?;
        let Some((kind, timestamp, details)) = latest else {
            return match opening.state {
                ExchangeState::Queued => Ok(ExchangePhase::Queued),
                ExchangeState::Running => Ok(ExchangePhase::Running),
                _ => anyhow::bail!("exchange opening has an invalid initial phase"),
            };
        };
        match kind.as_str() {
            "exchange_started" => Ok(ExchangePhase::Running),
            "exchange_finalizing" => {
                let finalization: Finalization = serde_json::from_str(
                    details
                        .as_deref()
                        .context("finalizing exchange has no outcome")?,
                )?;
                Ok(ExchangePhase::Finalizing(finalization.outcome))
            }
            "exchange_closed" => {
                let close: ExchangeClose = serde_json::from_str(
                    details
                        .as_deref()
                        .context("closed exchange has no outcome")?,
                )?;
                let mut phase = ExchangePhase::Running;
                phase.complete(close.outcome, timestamp);
                Ok(phase)
            }
            _ => anyhow::bail!("unexpected exchange phase event {kind}"),
        }
    }

    /// Retain the history disposition after a successful rollback, without changing the outcome.
    ///
    /// Commit this event with the rollback's other domain changes. A repeated disposition reuses
    /// the original event.
    pub(super) fn record_rollback(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        disposition: HistoryDisposition,
    ) -> Result<i64> {
        require_transaction(connection)?;
        ExchangeOutcome::try_from(self.state(connection)?)
            .context("rollback requires a terminal exchange")?;
        ensure!(
            disposition != HistoryDisposition::Current,
            "rollback must retire history"
        );
        let details = serde_json::to_string(&disposition)?;
        if let Some((event_id, previous)) = self.rollback_at(connection, i64::MAX)? {
            ensure!(
                previous == disposition,
                "exchange rollback disposition changed"
            );
            return Ok(event_id);
        }
        let event_id = self.append(
            connection,
            "exchange_rolled_back",
            occurred_at_ms,
            Some(&details),
            None,
        )?;
        connection.execute(
            "UPDATE exchange SET history_disposition = ?3
             WHERE session_id = ?1 AND id = ?2",
            params![
                self.session_id,
                row_id(self.exchange_id)?,
                StateCode(disposition)
            ],
        )?;
        exchange_summary::refresh_closed(connection, self)?;
        Ok(event_id)
    }

    /// Read the disposition that was visible at the caller's history cutoff.
    pub(super) fn disposition(
        self,
        connection: &Connection,
        cutoff: i64,
    ) -> Result<HistoryDisposition> {
        if cutoff == i64::MAX {
            return Ok(connection.query_row(
                "SELECT history_disposition FROM exchange WHERE session_id = ?1 AND id = ?2",
                params![self.session_id, row_id(self.exchange_id)?],
                |row| Ok(row.get::<_, StateCode<HistoryDisposition>>(0)?.0),
            )?);
        }
        Ok(self
            .rollback_at(connection, cutoff)?
            .map(|(_, disposition)| disposition)
            .unwrap_or_default())
    }

    fn rollback_at(
        self,
        connection: &Connection,
        cutoff: i64,
    ) -> Result<Option<(i64, HistoryDisposition)>> {
        let row: Option<(i64, String)> = connection
            .query_row(
                "SELECT event_id, details FROM session_event
             WHERE session_id = ?1 AND exchange_id = ?2 AND kind = 'exchange_rolled_back'
               AND event_id <= ?3",
                params![self.session_id, self.exchange_id, cutoff],
                |row| Ok((row.get(0)?, row.get(1)?)),
            )
            .optional()?;
        row.map(|(event_id, details)| Ok((event_id, serde_json::from_str(&details)?)))
            .transpose()
    }

    fn transition(
        self,
        connection: &Connection,
        previous: ExchangeState,
        next: ExchangeState,
        closed_at_ms: Option<i64>,
    ) -> Result<()> {
        let changed = connection.execute(
            "UPDATE exchange SET state = ?4, closed_at_ms = ?5
             WHERE session_id = ?1 AND id = ?2 AND state = ?3",
            params![
                self.session_id,
                row_id(self.exchange_id)?,
                StateCode(previous),
                StateCode(next),
                closed_at_ms,
            ],
        )?;
        ensure!(
            changed == 1,
            "exchange {} cannot transition from {previous:?} to {next:?}",
            self.exchange_id
        );
        Ok(())
    }

    fn append(
        self,
        connection: &Connection,
        kind: &str,
        occurred_at_ms: i64,
        details: Option<&str>,
        stream_id: Option<&str>,
    ) -> Result<i64> {
        Ok(connection.query_row(
            "INSERT INTO session_event (session_id, exchange_id, kind, occurred_at_ms, details, stream_id)
             VALUES (?1, ?2, ?3, ?4, ?5, ?6) RETURNING event_id",
            params![
                self.session_id,
                row_id(self.exchange_id)?,
                kind,
                occurred_at_ms,
                details,
                stream_id,
            ],
            |row| row.get(0),
        )?)
    }

    fn require_settled_obligations(
        self,
        connection: &Connection,
        independent_child: Option<&str>,
    ) -> Result<()> {
        ensure!(
            super::check::outstanding(connection, self)?.is_empty(),
            "exchange {} has outstanding checks",
            self.exchange_id
        );
        ensure!(
            super::check::pending_result_ids(connection, self)?.is_empty(),
            "exchange {} has outstanding check results",
            self.exchange_id
        );
        ensure!(
            !super::delivery::child_report::has_open(connection, self, independent_child)?,
            "exchange {} has outstanding delegation obligations",
            self.exchange_id
        );
        Ok(())
    }
}

/// Allocate the next session-local exchange address from the latest opening.
pub(super) fn next_opening_ordinal(connection: &Connection, session_id: &str) -> Result<u64> {
    let previous: Option<i64> = connection
        .query_row(
            "SELECT json_extract(details, '$.ordinal') FROM session_event
         WHERE session_id = ?1 AND kind = 'exchange_opened' ORDER BY event_id DESC LIMIT 1",
            [session_id],
            |row| row.get(0),
        )
        .optional()?;
    u64::try_from(previous.unwrap_or(0))?
        .checked_add(1)
        .context("exchange ordinal exhausted")
}

/// Read the latest close written by `session_id` in the supplied snapshot.
pub(super) fn latest_local_close(
    connection: &Connection,
    session_id: &str,
) -> Result<Option<LocalClose>> {
    Ok(connection
        .query_row(
            "SELECT event_id, exchange_id, details FROM session_event
         WHERE session_id = ?1 AND kind = 'exchange_closed' ORDER BY event_id DESC LIMIT 1",
            [session_id],
            read_close,
        )
        .optional()?)
}

/// Read the queued, running, and finalizing exchanges owned by this session.
pub(super) fn unfinished_exchanges(
    connection: &Connection,
    session_id: &str,
) -> Result<Vec<UnfinishedExchange>> {
    let mut statement = connection.prepare_cached(
        "SELECT id, state FROM exchange
         WHERE session_id = ?1 AND retracted_at_ms IS NULL AND state IN (0, 1, 2)
         ORDER BY opening_source_event_id",
    )?;
    Ok(statement
        .query_map([session_id], |row| {
            Ok(UnfinishedExchange {
                exchange_id: read_id(row, 0)?,
                state: read_state(row, 1)?,
            })
        })?
        .collect::<rusqlite::Result<_>>()?)
}

fn require_transaction(connection: &Connection) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "exchange write requires a transaction"
    );
    Ok(())
}

/// Decode the stable integer exchange state.
pub(in crate::storage) fn read_state(
    row: &rusqlite::Row<'_>,
    column: usize,
) -> rusqlite::Result<ExchangeState> {
    Ok(row.get::<_, StateCode<ExchangeState>>(column)?.0)
}

fn read_close(row: &rusqlite::Row<'_>) -> rusqlite::Result<LocalClose> {
    let details = serde_json::from_str(&row.get::<_, String>(2)?).map_err(|error| {
        rusqlite::Error::FromSqlConversionFailure(2, rusqlite::types::Type::Text, Box::new(error))
    })?;
    Ok(LocalClose {
        event_id: row.get(0)?,
        exchange_id: read_id(row, 1)?,
        details,
    })
}

#[cfg(test)]
mod tests {
    use super::super::delivery::{Opening, RecipientDelivery, Source, Transition};
    use super::*;

    #[test]
    fn exchange_close_preserves_pending_work_and_rejects_conflicting_replay() -> Result<()> {
        let mut connection = Connection::open_in_memory()?;
        super::super::schema::initialize_current(&mut connection)?;
        connection.execute_batch(
            "INSERT INTO session (id, workspace_path, name, session_type, provider, settings, deleted, created_at_ms, updated_at_ms)
             VALUES ('source', '/workspace', 'Source', 0, 'codex', '{}', 0, 1, 1),
                    ('other', '/workspace', 'Other', 0, 'codex', '{}', 0, 1, 1);",
        )?;
        let owner = ExchangeOwner {
            session_id: "source",
            exchange_id: "2",
        };
        let other = ExchangeOwner {
            session_id: "other",
            exchange_id: "2",
        };
        assert!(owner.open(&connection, 1, ExchangeState::Queued).is_err());
        let transaction = connection.transaction()?;
        let earlier = ExchangeOwner {
            session_id: "source",
            exchange_id: "1",
        };
        earlier.open(&transaction, 1, ExchangeState::Running)?;
        let delivery = RecipientDelivery {
            session_id: "source",
            delivery_id: "delivery",
        };
        let delivery_event = delivery.open(
            &transaction,
            2,
            None,
            &Opening {
                operation_id: "operation".to_owned(),
                source: Source::Continuation,
            },
            None,
        )?;
        let mut pending = PendingWork {
            pending_tool_ids: vec!["detached".to_owned()],
            pending_question_ids: vec!["question".to_owned()],
            pending_deliveries: vec![PendingDelivery {
                delivery_id: "delivery".to_owned(),
                opening_event_id: delivery_event,
            }],
        };
        earlier.close(
            &transaction,
            3,
            ExchangeOutcome::Complete,
            None,
            PendingWork {
                pending_tool_ids: pending.pending_tool_ids.clone(),
                pending_question_ids: pending.pending_question_ids.clone(),
                pending_deliveries: pending.pending_deliveries.clone(),
            },
        )?;
        let opened = owner.open(&transaction, 4, ExchangeState::Queued)?;
        assert!(other.start(&transaction, 2).is_err());
        assert!(owner.start(&transaction, 5)? > opened);
        let attached =
            delivery.transition(&transaction, 6, delivery_event, Transition::Attach("2"))?;
        delivery.transition(&transaction, 7, attached, Transition::Return)?;

        let finalizing = owner.begin_finalization(&transaction, 8, ExchangeOutcome::Interrupted)?;
        assert_eq!(
            owner.begin_finalization(&transaction, 9, ExchangeOutcome::Interrupted)?,
            finalizing
        );
        assert!(
            owner
                .begin_finalization(&transaction, 9, ExchangeOutcome::Cancelled)
                .is_err()
        );
        assert_eq!(
            unfinished_exchanges(&transaction, "source")?,
            [UnfinishedExchange {
                exchange_id: "2".to_owned(),
                state: ExchangeState::Finalizing
            }]
        );
        transaction.execute_batch(
            "INSERT INTO artifact VALUES (1, 'object', 'checkpoint', 0);
             INSERT INTO checkpoint VALUES ('closing', 1);",
        )?;
        let checkpoint = checkpoint::capture(
            &transaction,
            owner,
            checkpoint::Role::Closing,
            "closing",
            10,
        )?;
        pending
            .pending_tool_ids
            .extend(["another".to_owned(), "detached".to_owned()]);
        transaction.execute_batch(
            "CREATE TEMP TRIGGER reject_summary BEFORE INSERT ON exchange_summary
             BEGIN SELECT RAISE(ABORT, 'rejected summary'); END;
             SAVEPOINT summary_write;",
        )?;
        let error = owner
            .close(
                &transaction,
                11,
                ExchangeOutcome::Interrupted,
                Some(InterruptionCause::OwnerLost),
                PendingWork::default(),
            )
            .unwrap_err();
        assert!(error.to_string().contains("rejected summary"));
        transaction.execute_batch(
            "ROLLBACK TO summary_write;
             RELEASE summary_write;
             DROP TRIGGER reject_summary;",
        )?;
        assert_eq!(owner.state(&transaction)?, ExchangeState::Finalizing);
        assert_eq!(
            latest_local_close(&transaction, "source")?
                .map(|close| close.exchange_id)
                .as_deref(),
            Some("1"),
        );
        assert!(exchange_summary::read_one(&transaction, "source", "2")?.is_none());

        let close = owner.close(
            &transaction,
            11,
            ExchangeOutcome::Interrupted,
            Some(InterruptionCause::OwnerLost),
            pending,
        )?;
        assert!(unfinished_exchanges(&transaction, "source")?.is_empty());
        assert!(
            other
                .close(
                    &transaction,
                    12,
                    ExchangeOutcome::Interrupted,
                    Some(InterruptionCause::OwnerLost),
                    PendingWork::default()
                )
                .is_err()
        );
        assert!(
            owner
                .close(
                    &transaction,
                    12,
                    ExchangeOutcome::Complete,
                    None,
                    PendingWork::default()
                )
                .is_err()
        );
        assert_eq!(
            owner.close(
                &transaction,
                12,
                ExchangeOutcome::Interrupted,
                Some(InterruptionCause::OwnerLost),
                PendingWork::default()
            )?,
            close
        );

        transaction.commit()?;
        let summaries = exchange_summary::read_local(&connection, "source")?;
        assert_eq!(summaries.len(), 2);
        assert_eq!(summaries[0].exchange_id, 1);
        assert_eq!(summaries[1].exchange_id, 2);
        assert_eq!(summaries[1].exchange_outcome, ExchangeOutcome::Interrupted);
        let closed_at_ms: i64 = connection.query_row(
            "SELECT closed_at_ms FROM exchange WHERE id = 2",
            [],
            |row| row.get(0),
        )?;
        assert_eq!(closed_at_ms, 11);
        assert!(exchange_summary::read_local(&connection, "other")?.is_empty());
        assert_eq!(owner.state(&connection)?, ExchangeState::Interrupted);
        assert_eq!(latest_local_close(&connection, "other")?, None);
        assert_eq!(
            latest_local_close(&connection, "source")?,
            Some(LocalClose {
                event_id: close,
                exchange_id: "2".to_owned(),
                details: ExchangeClose {
                    outcome: ExchangeOutcome::Interrupted,
                    cause: Some(InterruptionCause::OwnerLost),
                    finalization_error: None,
                    closing_checkpoint_event_id: Some(checkpoint),
                    pending_tool_ids: vec!["another".to_owned(), "detached".to_owned()],
                    pending_question_ids: vec!["question".to_owned()],
                    pending_deliveries: vec![PendingDelivery {
                        delivery_id: "delivery".to_owned(),
                        opening_event_id: delivery_event,
                    }],
                },
            })
        );
        Ok(())
    }

    #[test]
    fn exchange_close_rejects_outstanding_checks_and_delegation() -> Result<()> {
        let mut connection = Connection::open_in_memory()?;
        super::super::schema::initialize_current(&mut connection)?;
        let transaction = connection.transaction()?;
        transaction.execute_batch(
            "INSERT INTO session (id, workspace_path, name, session_type, provider, settings, deleted, created_at_ms, updated_at_ms)
             VALUES ('source', '/workspace', 'Source', 0, 'codex', '{}', 0, 1, 1);",
        )?;
        let owner = ExchangeOwner {
            session_id: "source",
            exchange_id: "1",
        };
        let child = ExchangeOwner {
            session_id: "source",
            exchange_id: "2",
        };
        owner.open(&transaction, 1, ExchangeState::Running)?;
        child.open(&transaction, 2, ExchangeState::Running)?;
        transaction.execute_batch(
            "INSERT INTO \"check\" (id, exchange_id, name, state, admitted_at_ms)
             VALUES ('check', 1, 'Check', 11, 0);
             UPDATE exchange SET assigning_exchange_id = 1 WHERE id = 2;",
        )?;
        let close = || {
            owner.close(
                &transaction,
                3,
                ExchangeOutcome::Cancelled,
                None,
                PendingWork::default(),
            )
        };
        assert!(
            close()
                .unwrap_err()
                .to_string()
                .contains("outstanding checks")
        );
        transaction.execute("UPDATE \"check\" SET state = 10 WHERE id = 'check'", [])?;
        assert!(
            close()
                .unwrap_err()
                .to_string()
                .contains("outstanding delegation")
        );
        assert_eq!(owner.state(&transaction)?, ExchangeState::Running);
        assert_eq!(latest_local_close(&transaction, "source")?, None);
        transaction.execute(
            "UPDATE exchange SET state = 5, closed_at_ms = 3 WHERE id = 2",
            [],
        )?;
        close()?;
        assert_eq!(owner.state(&transaction)?, ExchangeState::Cancelled);
        transaction.commit()?;
        Ok(())
    }
}
