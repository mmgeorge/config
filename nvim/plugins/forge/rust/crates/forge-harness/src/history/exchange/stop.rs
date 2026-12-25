use std::collections::BTreeSet;

use crate::error::{Context, Result, ensure};
use forge_exchange::{Exchange, ExchangeOutcome, ExchangeState};
use forge_history::{
    exchange::{
        agent::AgentRecord,
        lifecycle::{hide_exchange, save_elapsed_time, write_close_cause, write_close_intent},
        stop::settle_stopped_exchange,
    },
    identity::row_id,
    turn::{InterruptionCause, record},
};

use crate::{
    history::{
        ExchangeCloseIntent, HistoryStore,
        writer::{HistoryTransaction, HistoryWriter},
    },
};
use super::ExchangeKey;

impl HistoryStore {
    /// Retract an owned output-free exchange and settle its rows in one transaction.
    pub(crate) fn stop_and_hide_exchange(
        &mut self,
        exchange: &mut Exchange,
        now_ms: i64,
        pending_message_ids: &[String],
    ) -> Result<()> {
        self.verify_committed_exchange(exchange)?;
        let writer = self.writer()?;
        let scope = crate::history::writer::WriteScope::Session(exchange.session_id.clone());
        if exchange.is_finished() {
            writer.commit_borrowed(scope, |transaction| {
                remove_stopped_inputs(writer, transaction, exchange, pending_message_ids)?;
                hide_exchange(transaction, exchange, now_ms)
            })?;
        } else {
            let payload = crate::history::PendingSettlement::payload(
                self.pending_settlements.get(&exchange.id),
                &[],
            );
            exchange.commit_finish(ExchangeOutcome::Cancelled, now_ms, |stopped| {
                writer.commit_borrowed(scope, |transaction| {
                    remove_stopped_inputs(writer, transaction, stopped, pending_message_ids)?;
                    super::super::settlement::write_settled_exchange_contents(
                        transaction,
                        &self.objects,
                        stopped,
                        &payload,
                    )
                    .map_err(forge_history::StorageError::from)?;
                    super::super::usage::commit_turn_usage(transaction, stopped)?;
                    settle_stopped_exchange(transaction, &stopped.id, now_ms)?;
                    hide_exchange(transaction, stopped, now_ms)
                })
            })?;
        }
        self.pending_settlements.remove(&exchange.id);
        self.update_exchange_cache(exchange)
    }

    /// Remove the check results a collected exchange still owes before a new admission
    /// supersedes it, as a Stop removes them with its close.
    pub(crate) fn remove_collected_check_results(
        &mut self,
        session_id: &str,
        exchange_id: &str,
    ) -> Result<()> {
        let writer = self.writer()?;
        writer
            .commit_borrowed(
                crate::history::writer::WriteScope::Session(session_id.to_owned()),
                |transaction| {
                    if let Some(pending_inputs) = writer.pending(session_id) {
                        for (row, _) in pending_inputs.check_results(exchange_id) {
                            transaction.remove_pending(session_id, &row.id)?;
                        }
                    }
                    Ok(())
                },
            )
            .map_err(crate::HarnessError::from)
    }

    /// Save the stopped exchange's turns, items and child agents before interrupt collection.
    pub(crate) fn save_stopped_exchange(
        &mut self,
        exchange: &Exchange,
        pending_message_ids: &[String],
        defer_close: bool,
        children: &[AgentRecord<'_>],
    ) -> Result<()> {
        ensure!(
            exchange.state() == ExchangeState::Cancelled && exchange.cancellation_requested,
            "exchange has no committed Stop decision"
        );
        let stopped_at = exchange
            .completed_at_ms()
            .context("stopped exchange has no completion time")?;
        self.verify_committed_exchange(exchange)?;
        let writer = self.writer()?;
        let payload = crate::history::PendingSettlement::payload(
            self.pending_settlements.get(&exchange.id),
            children,
        );
        writer.commit_borrowed(
            crate::history::writer::WriteScope::Session(exchange.session_id.clone()),
            |transaction| {
                super::super::settlement::write_settled_exchange_contents(
                    transaction,
                    &self.objects,
                    exchange,
                    &payload,
                )
                .map_err(forge_history::StorageError::from)?;
                settle_stopped_exchange(transaction, &exchange.id, stopped_at)?;
                let exchange_key = ExchangeKey {
                    session_id: &exchange.session_id,
                    exchange_id: &exchange.id,
                };
                remove_stopped_inputs(writer, transaction, exchange, pending_message_ids)?;
                if defer_close {
                    super::super::usage::commit_turn_usage(transaction, exchange)?;
                    write_close_cause(transaction, exchange_key, InterruptionCause::Stopped)?;
                    write_close_intent(
                        transaction,
                        exchange_key,
                        &ExchangeCloseIntent {
                            outcome: ExchangeOutcome::Cancelled,
                            occurred_at_ms: stopped_at,
                        },
                    )?;
                    save_elapsed_time(
                        transaction,
                        exchange_key,
                        exchange.elapsed(stopped_at),
                    )?;
                } else {
                    Self::finish_exchange(transaction, &self.session_caches, exchange)?;
                }
                Ok(())
            },
        )?;
        self.pending_settlements.remove(&exchange.id);
        self.update_exchange_cache(exchange)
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
        let writer = self.writer()?;
        let turn_row_id = row_id(turn_id)?;
        let exchange_row_id = row_id(exchange_id)?;
        writer.commit_borrowed(
            crate::history::writer::WriteScope::Session(session_id.to_owned()),
            |transaction| {
                record::save_stop_boundary(transaction, exchange_row_id, turn_row_id, checkpoint_id)
            },
        )
        .map_err(crate::HarnessError::from)
    }
}

fn remove_stopped_inputs(
    writer: &HistoryWriter,
    transaction: &HistoryTransaction<'_>,
    exchange: &Exchange,
    prepared: &[String],
) -> Result<()> {
    let mut ids: BTreeSet<_> = prepared.iter().cloned().collect();
    if let Some(pending_inputs) = writer.pending(&exchange.session_id) {
        ids.extend(pending_inputs.steering_ids(&exchange.id));
        ids.extend(
            pending_inputs
                .check_results(&exchange.id)
                .into_iter()
                .map(|(row, _)| row.id.clone()),
        );
    }
    for id in ids {
        transaction.remove_pending(&exchange.session_id, &id)?;
    }
    Ok(())
}
