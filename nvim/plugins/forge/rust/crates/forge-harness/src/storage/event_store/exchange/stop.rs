use std::collections::BTreeSet;

use crate::error::{Context, Result, ensure};
use forge_harness_storage::exchange::lifecycle::retract_rows;
use forge_provider_api::turn::TurnOutcome;
use rusqlite::Connection;

use crate::{
    broker::{Clock, SystemClock},
    exchange::{Exchange, ExchangeOutcome, ExchangeState, StopSettlement},
    storage::{
        ExchangeCloseIntent, SettledObservedChild, SqliteStore,
        writer::{HistoryTransaction, HistoryWriter},
    },
    turn::{MessageState, Turn, TurnState},
};

use super::ExchangeOwner;

use super::super::{
    admission::row_id,
    message::MessageOwner,
    turn::{self, InterruptionCause, TurnFinish, TurnOwner},
};

impl SqliteStore {
    /// Retract an owned output-free exchange and settle its rows in one transaction.
    pub(crate) fn retract_resident_exchange(
        &mut self,
        exchange: &mut Exchange,
        now_ms: i64,
        pending_message_ids: &[String],
    ) -> Result<()> {
        self.verify_committed_exchange(exchange)?;
        let writer = self.connection.writer(&self.data_root)?;
        let scope = crate::storage::writer::WriteScope::Session(exchange.session_id.clone());
        if exchange.is_finished() {
            writer.commit_borrowed(scope, |transaction| {
                remove_stopped_inputs(writer, transaction, exchange, pending_message_ids)?;
                retract_rows(transaction, exchange, now_ms)
            })?;
        } else {
            let payload = self.settlement_payload(&exchange.id, &[]);
            exchange.commit_stop(now_ms, |stopped, edits| {
                writer.commit_borrowed(scope, |transaction| {
                    remove_stopped_inputs(writer, transaction, stopped, pending_message_ids)?;
                    super::super::settlement::write_settled_exchange_contents(
                        transaction,
                        &self.objects,
                        stopped,
                        &payload,
                    )
                    .map_err(forge_harness_storage::StorageError::from)?;
                    settle_resident_stop(transaction, stopped, now_ms, edits)?;
                    retract_rows(transaction, stopped, now_ms)
                })
            })?;
        }
        self.clear_deferred_settlement(&exchange.id);
        self.publish_checkpoint_exchange(exchange)
    }

    /// Remove the check results a collected exchange still owes before a new admission
    /// supersedes it, as a Stop removes them with its close.
    pub(crate) fn remove_collected_check_results(
        &mut self,
        session_id: &str,
        exchange_id: &str,
    ) -> Result<()> {
        let writer = self.connection.writer(&self.data_root)?;
        writer
            .commit_borrowed(
                crate::storage::writer::WriteScope::Session(session_id.to_owned()),
                |transaction| {
                    if let Some(inbox) = writer.pending(session_id) {
                        for (row, _) in inbox.pending_check_results(exchange_id) {
                            transaction.remove_pending(session_id, &row.id)?;
                        }
                    }
                    Ok(())
                },
            )
            .map_err(crate::HarnessError::from)
    }

    /// Freeze the stopped foreground before its owner collects the native interrupt.
    pub(crate) fn save_event_stopped_exchange(
        &mut self,
        exchange: &Exchange,
        edits: StopSettlement<'_>,
        pending_message_ids: &[String],
        defer_close: bool,
    ) -> Result<()> {
        self.save_event_stopped_exchange_with_children(
            exchange,
            edits,
            pending_message_ids,
            defer_close,
            &[],
        )
    }

    /// Freeze the stopped foreground together with its in-memory turns, items, and observed children.
    pub(crate) fn save_event_stopped_exchange_with_children(
        &mut self,
        exchange: &Exchange,
        edits: StopSettlement<'_>,
        pending_message_ids: &[String],
        defer_close: bool,
        observed_children: &[SettledObservedChild<'_>],
    ) -> Result<()> {
        ensure!(
            exchange.state() == ExchangeState::Cancelled && exchange.cancellation_requested,
            "exchange has no committed Stop decision"
        );
        let stopped_at = exchange
            .completed_at_ms()
            .context("stopped exchange has no completion time")?;
        self.verify_committed_exchange(exchange)?;
        let writer = self.connection.writer(&self.data_root)?;
        let payload = self.settlement_payload(&exchange.id, observed_children);
        writer.commit_borrowed(
            crate::storage::writer::WriteScope::Session(exchange.session_id.clone()),
            |transaction| {
                super::super::settlement::write_settled_exchange_contents(
                    transaction,
                    &self.objects,
                    exchange,
                    &payload,
                )
                .map_err(forge_harness_storage::StorageError::from)?;
                settle_resident_stop(transaction, exchange, stopped_at, edits)?;
                let owner = ExchangeOwner {
                    session_id: &exchange.session_id,
                    exchange_id: &exchange.id,
                };
                remove_stopped_inputs(writer, transaction, exchange, pending_message_ids)?;
                if defer_close {
                    super::runtime::write_close_cause(
                        transaction,
                        owner,
                        InterruptionCause::Stopped,
                    )?;
                    super::runtime::write_close_intent(
                        transaction,
                        owner,
                        &ExchangeCloseIntent {
                            outcome: ExchangeOutcome::Cancelled,
                            occurred_at_ms: stopped_at,
                        },
                    )?;
                    super::runtime::retain_observed_elapsed(
                        transaction,
                        owner,
                        exchange.elapsed(stopped_at),
                    )?;
                } else {
                    Self::write_event_exchange_close_tail(transaction, &self.data_root, exchange)?;
                }
                Ok(())
            },
        )?;
        self.clear_deferred_settlement(&exchange.id);
        self.publish_checkpoint_exchange(exchange)
    }

    /// Record the native rewind checkpoint returned when a stopped turn's interrupt settles.
    ///
    /// Used only when Stop closed a non-checkpointed exchange immediately before the provider
    /// answered `cancel_exchange` with the interrupted turn's native checkpoint boundary.
    pub(crate) fn save_stopped_turn_boundary(
        &mut self,
        session_id: &str,
        exchange_id: &str,
        turn_id: &str,
        checkpoint_id: &forge_provider_api::CheckpointId,
    ) -> Result<()> {
        let writer = self.connection.writer(&self.data_root)?;
        let turn_row_id = row_id(turn_id)?;
        let exchange_row_id = row_id(exchange_id)?;
        writer.commit_borrowed(
            crate::storage::writer::WriteScope::Session(session_id.to_owned()),
            |transaction| {
                transaction.execute(
                    "UPDATE turn
                     SET provider_boundary_id = COALESCE(provider_boundary_id, ?3)
                     WHERE id = ?1 AND exchange_id = ?2",
                    rusqlite::params![turn_row_id, exchange_row_id, checkpoint_id.as_str()],
                )?;
                Ok(())
            },
        )?;
        Ok(())
    }

    /// Retire the current presentation of an exchange whose owning work was retracted.
    ///
    /// Keep native requests, prompt references, and the preceding historical boundary.
    pub(in crate::storage) fn retract_event_exchange(&mut self, exchange_id: &str) -> Result<()> {
        let Some(mut exchange) = self.load_exchange(exchange_id)? else {
            return Ok(());
        };
        self.retract_resident_exchange(&mut exchange, SystemClock.now_ms(), &[])
    }
}

fn remove_stopped_inputs(
    writer: &HistoryWriter,
    transaction: &HistoryTransaction<'_>,
    exchange: &Exchange,
    prepared: &[String],
) -> Result<()> {
    let mut ids: BTreeSet<_> = prepared.iter().cloned().collect();
    if let Some(inbox) = writer.pending(&exchange.session_id) {
        ids.extend(inbox.pending_steer_ids(&exchange.id));
        ids.extend(
            inbox
                .pending_check_results(&exchange.id)
                .into_iter()
                .map(|(row, _)| row.id.clone()),
        );
    }
    for id in ids {
        transaction.remove_pending(&exchange.session_id, &id)?;
    }
    Ok(())
}

fn settle_resident_stop(
    connection: &Connection,
    exchange: &Exchange,
    stopped_at: i64,
    edits: StopSettlement<'_>,
) -> Result<()> {
    super::super::usage::commit_resident_usage(connection, exchange)?;
    let cause = Some(InterruptionCause::Stopped);
    for (turn, message_ids) in edits.interrupted_turns() {
        let owner = settlement_owner(exchange, turn)?;
        let completed_at = stopped_at.max(turn.started_at_ms());
        if settle_resident_turn(
            connection,
            owner,
            turn,
            completed_at,
            TurnOutcome::Interrupted,
            cause,
        )? {
            for message_id in message_ids {
                let message = turn
                    .message(message_id)
                    .context("stopped message has no owner")?;
                ensure!(
                    (MessageOwner {
                        turn: owner,
                        item_id: message_id
                    })
                    .finish_stopped_entity(
                        connection,
                        completed_at,
                        message
                    )?,
                    "stopped message changed its committed predecessor"
                );
            }
        }
    }
    let exchange_id = row_id(&exchange.id)?;
    turn::record::interrupt_requested_for_exchange(connection, exchange_id, stopped_at, cause)?;
    super::super::tool::entity::settle_unfinished_for_exchange(
        connection,
        exchange_id,
        stopped_at,
        cause,
    )
    .map_err(crate::HarnessError::from)
}

/// Settle this exchange's unresolved turns and their owned work before recording its next phase.
pub(in crate::storage::event_store) fn interrupt_unsettled_execution(
    connection: &Connection,
    exchange: &Exchange,
    interrupted_at: i64,
    cause: Option<InterruptionCause>,
) -> Result<()> {
    settle_unfinished_execution(connection, exchange, interrupted_at, cause, |_| {
        Ok((interrupted_at, TurnOutcome::Interrupted))
    })
}

/// Seal unresolved execution after native collection, preserving any settled live turn outcome.
pub(super) fn settle_failed_execution(
    connection: &Connection,
    exchange: &Exchange,
    now_ms: i64,
) -> Result<()> {
    settle_unfinished_execution(connection, exchange, now_ms, None, |turn| {
        let TurnState::Finished { outcome } = turn.state() else {
            crate::error::bail!("foreground failure still owns a running turn");
        };
        let completed_at = turn
            .completed_at_ms()
            .context("settled turn has no completion time")?;
        Ok((completed_at, outcome))
    })
}

fn settle_unfinished_execution(
    connection: &Connection,
    exchange: &Exchange,
    now_ms: i64,
    cause: Option<InterruptionCause>,
    terminal: impl Fn(&Turn) -> Result<(i64, TurnOutcome)>,
) -> Result<()> {
    let exchange_id = row_id(&exchange.id)?;
    if let Some(turn) = exchange
        .turn
        .last()
        .filter(|turn| turn.completed().is_none())
    {
        let owner = settlement_owner(exchange, turn)?;
        let (completed_at, outcome) = terminal(turn)?;
        let completed_at = completed_at.max(turn.started_at_ms());
        let settled = settle_resident_turn(connection, owner, turn, completed_at, outcome, cause)?;
        if settled {
            for message in turn
                .messages()
                .iter()
                .filter(|message| message.state() == MessageState::Interrupted)
            {
                MessageOwner {
                    turn: owner,
                    item_id: message.id(),
                }
                .finish_stopped_entity(connection, completed_at, message)?;
            }
        }
    }

    // A requested turn may still be between durable admission and positive native start.
    turn::record::interrupt_requested_for_exchange(connection, exchange_id, now_ms, cause)?;
    super::super::message::entity::interrupt_detached_for_exchange(
        connection,
        exchange_id,
        now_ms,
    )?;
    super::super::tool::entity::settle_unfinished_foreground(connection, exchange_id, now_ms, cause)
        .map_err(crate::HarnessError::from)
}

fn settlement_owner<'exchange>(
    exchange: &'exchange Exchange,
    turn: &'exchange Turn,
) -> Result<TurnOwner<'exchange>> {
    let scope = &turn.provider().scope;
    ensure!(
        scope.exchange_id.as_str() == exchange.id,
        "turn belongs to another exchange"
    );
    Ok(TurnOwner {
        session_id: &exchange.session_id,
        exchange_id: &exchange.id,
        turn_id: scope.turn_id.as_str(),
    })
}

fn settle_resident_turn(
    connection: &Connection,
    owner: TurnOwner<'_>,
    turn: &Turn,
    completed_at: i64,
    outcome: TurnOutcome,
    cause: Option<InterruptionCause>,
) -> Result<bool> {
    let observed_duration_ms = completed_at
        .checked_sub(turn.started_at_ms())
        .map(u64::try_from)
        .transpose()?;
    turn::record::settle(
        connection,
        owner,
        completed_at,
        None,
        &TurnFinish {
            outcome,
            checkpoint_id: turn.provider_boundary().cloned(),
            observed_duration_ms,
            reported_duration_ms: turn.duration_ms(),
            cause,
        },
    )
    .map_err(crate::HarnessError::from)
}
