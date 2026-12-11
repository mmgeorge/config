use std::collections::BTreeSet;

use anyhow::{Context, Result, ensure};
use forge_provider_api::turn::TurnOutcome;
use rusqlite::{Connection, params};

use crate::{
    broker::{Clock, SystemClock},
    exchange::{Exchange, ExchangeOutcome, ExchangeState, HistoryDisposition, StopSettlement},
    storage::{
        ExchangeCloseIntent, SqliteStore,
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
            exchange.commit_stop(now_ms, |stopped, edits| {
                writer.commit_borrowed(scope, |transaction| {
                    remove_stopped_inputs(writer, transaction, stopped, pending_message_ids)?;
                    settle_resident_stop(transaction, stopped, now_ms, edits)?;
                    retract_rows(transaction, stopped, now_ms)
                })
            })?;
        }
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
        writer.commit_borrowed(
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
    }

    /// Freeze the stopped foreground before its owner collects the native interrupt.
    pub(crate) fn save_event_stopped_exchange(
        &mut self,
        exchange: &Exchange,
        edits: StopSettlement<'_>,
        pending_message_ids: &[String],
        defer_close: bool,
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
        writer.commit_borrowed(
            crate::storage::writer::WriteScope::Session(exchange.session_id.clone()),
            |transaction| {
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
                    Self::write_event_exchange_close(transaction, exchange)?;
                }
                Ok(())
            },
        )?;
        self.publish_checkpoint_exchange(exchange)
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

fn retract_rows(connection: &Connection, exchange: &Exchange, now_ms: i64) -> Result<()> {
    use super::super::state_code::StateCode;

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

fn settle_resident_stop(
    connection: &Connection,
    exchange: &Exchange,
    stopped_at: i64,
    edits: StopSettlement<'_>,
) -> Result<()> {
    super::super::checklist::commit_checklist(connection, exchange)?;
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
    super::super::tool::entity::settle_unfinished_foreground(
        connection,
        exchange_id,
        stopped_at,
        cause,
    )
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
            anyhow::bail!("foreground failure still owns a running turn");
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
}

#[cfg(test)]
mod tests {
    use crate::{
        attachment::PromptDraft,
        session::SessionStore,
        storage::{
            authored_insert,
            test::{running_exchange, session},
        },
    };
    use forge_provider_api::{CheckpointId, turn::TurnCompletionReason};

    use super::super::super::{admission::allocate_turn, admitted_input::AdmittedTurnInput};
    use super::*;

    #[test]
    fn retraction_preserves_the_prompt_reference_and_settles_the_requested_turn() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        store.save_session(&session("session", "workspace"))?;
        let mut kept = running_exchange("kept");
        store.save_allocated_exchange_opening(&mut kept, None, None)?;
        let mut effective_input = AdmittedTurnInput::default();
        let kept_boundary = CheckpointId::new("last-native-boundary")?;
        {
            let transaction = store.connection.transaction()?;
            let turn_id = allocate_turn(
                &transaction,
                &kept.id.as_str().into(),
                "mock",
                None,
                1,
                &effective_input,
            )?;
            let kept_turn = TurnOwner {
                session_id: &kept.session_id,
                exchange_id: &kept.id,
                turn_id: turn_id.as_str(),
            };
            let finish = TurnFinish {
                outcome: TurnOutcome::Completed {
                    stop_reason: TurnCompletionReason::Normal,
                },
                checkpoint_id: Some(kept_boundary.clone()),
                observed_duration_ms: None,
                reported_duration_ms: None,
                cause: None,
            };
            assert!(turn::record::settle(
                &transaction,
                kept_turn,
                2,
                Some(&turn::fixture::collected(&finish, 2)?),
                &finish,
            )?);
            kept.finish(ExchangeOutcome::Complete, 2)?;
            SqliteStore::write_event_exchange_close(&transaction, &kept)?;
            transaction.commit()?;
        }
        let mut exchange = running_exchange("retracted");
        exchange.ordinal = kept.ordinal + 1;
        exchange.input_message_id = Some("original".into());
        let prompt_id = {
            let transaction = store.connection.transaction()?;
            let prompt_id = authored_insert(
                &transaction,
                &exchange.session_id.as_str().into(),
                root.path(),
                &PromptDraft {
                    text: exchange.prompt.clone(),
                    attachments: Vec::new(),
                },
            )?;
            transaction.commit()?;
            prompt_id
        };
        store.save_allocated_exchange_opening(&mut exchange, Some(prompt_id), None)?;
        effective_input.authored_prompt_id = Some(prompt_id);
        effective_input.input_id = Some("original".into());
        let turn_id = {
            let transaction = store.connection.transaction()?;
            let turn_id = allocate_turn(
                &transaction,
                &exchange.id.as_str().into(),
                "mock",
                None,
                2,
                &effective_input,
            )?;
            transaction.commit()?;
            turn_id
        };

        store.delete_exchange(&exchange.id)?;
        store.delete_exchange(&exchange.id)?;
        assert!(!store.has_exchange_summary(&exchange.session_id, &exchange.id)?);
        assert!(store.has_exchange_summary(&kept.session_id, &kept.id)?);

        let current = store.list_exchange(&exchange.session_id)?;
        assert_eq!(
            current
                .iter()
                .map(|exchange| exchange.id.as_str())
                .collect::<Vec<_>>(),
            [kept.id.as_str()]
        );
        assert!(store.load_exchange(&exchange.id)?.is_none());
        let finish =
            super::super::super::lineage::turn_finish(&store.connection, turn_id.as_str())?
                .context("retraction did not settle the requested turn")?;
        assert_eq!(
            (finish.session_id, finish.exchange_id),
            (exchange.session_id.clone(), exchange.id.clone())
        );
        let details = finish.details;
        assert_eq!(details.outcome, TurnOutcome::Interrupted);
        assert!(matches!(details.cause, Some(InterruptionCause::Stopped)));
        let resumed = store
            .load_session(&exchange.session_id)?
            .context("retraction lost its session")?;
        assert_eq!(
            resumed.provider_checkpoint_id.as_deref(),
            Some(kept_boundary.as_str())
        );
        let (reference, recall_eligible): (i64, bool) = store.connection.query_row(
            "SELECT prompt.id, prompt.recall_eligible FROM prompt
             JOIN exchange ON exchange.opening_prompt_id = prompt.id WHERE exchange.id = ?1",
            [&exchange.id],
            |row| Ok((row.get(0)?, row.get(1)?)),
        )?;
        assert_eq!(reference, prompt_id.get());
        assert!(recall_eligible);
        let (state, cause, closed_at, retracted_at): (i64, String, i64, i64) = store.connection.query_row(
            "SELECT state, close_cause, closed_at_ms, retracted_at_ms FROM exchange WHERE id = ?1",
            [&exchange.id], |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?, row.get(3)?)),
        )?;
        assert_eq!(
            (state, cause.as_str(), closed_at),
            (5, "stopped", retracted_at)
        );
        Ok(())
    }
}
