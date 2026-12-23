use crate::error::{Context, Result, ensure};
use crate::session::provider::ScopeOwner;
use crate::session::provider::submission::Submission;
#[cfg(test)]
use crate::session::provider::submission::SubmissionRecord;
use crate::session::{Exchange, ExchangeState, NativeTurnStart};
#[cfg(test)]
use forge_exchange::PreparedInput;
use forge_exchange::turn::TurnState;
use forge_provider_api::SubmissionId;

use super::{SqliteStore, pending_messages::PendingInbox};

impl SqliteStore {
    /// Append an admitted turn to the exact committed exchange predecessor.
    #[cfg(test)]
    pub(crate) fn save_native_turn_start(
        &mut self,
        exchange: &Exchange,
        start: &NativeTurnStart,
        pending_message_ids: &[String],
    ) -> Result<bool> {
        self.commit_native_turn_start(exchange, start, pending_message_ids, None, None)
            .map(|(saved, ..)| saved)
    }

    /// Stage root turn start and its carried input rows in memory without committing to SQLite.
    ///
    /// Turn rows, carried steering rows, and compaction timestamps are flushed in the single
    /// batched settlement transaction when the exchange finishes.
    pub(crate) fn stage_root_native_turn_start(
        &mut self,
        exchange: &mut Exchange,
        start: &NativeTurnStart,
        pending_message_ids: &[String],
        submission: Option<&Submission>,
        pending: Option<&PendingInbox>,
    ) -> Result<(bool, bool)> {
        let collecting = exchange.collection.is_some();
        let continuation = exchange.state() == ExchangeState::Finalizing
            && exchange.finalization_outcome() == Some(crate::session::ExchangeOutcome::Complete);
        if (exchange.state() != ExchangeState::Running && !continuation)
            || start.address.scope.exchange_id.as_str() != exchange.id
        {
            return Ok((false, false));
        }
        let turn = exchange.turn.last().context("native start lost its turn")?;
        ensure!(
            turn.provider() == &start.address
                && turn.state() == TurnState::Running
                && turn.items().is_empty()
                && (if collecting {
                    exchange.cancellation_requested == start.previous_cancellation_requested
                } else {
                    !exchange.cancellation_requested
                })
                && !exchange.stop_unrecorded_provider_work
                && start.address.scope.owner().session_id().as_str() == exchange.session_id
                && start.address.scope.owner().agent_id().as_str() == exchange.agent_id,
            "native start lost its admitted state"
        );
        let record = submission.map(Submission::record).transpose()?;
        let accepted_prelude = super::event_store::prepare_pending_steering(
            exchange,
            &start.address.scope,
            pending,
            pending_message_ids,
            start.observation.started_at_ms,
        )?;
        let receipt = record
            .as_ref()
            .map(|r| r.id.parse::<SubmissionId>())
            .transpose()?;
        let mut adopted = Vec::new();
        let mut confirmed = None;
        let mut dispatched = None;
        let scope = &start.address.scope;
        let started_at_ms = start.observation.started_at_ms;
        if let Some(record) = record.as_ref() {
            let owner = scope.owner();
            ensure!(
                scope.exchange_id.as_str() == exchange.id
                    && owner.session_id().as_str() == exchange.session_id
                    && record.request.owner()? == owner,
                "replacement start crosses original ownership"
            );
            let sub_id = SubmissionId::try_from(record.id.as_str())?;
            let carried = exchange
                .restarted_steering_inputs(&sub_id)
                .map(|prompt| prompt.id.clone())
                .collect::<Vec<_>>();
            for id in &carried {
                let row = exchange
                    .input_node(id)
                    .context("replacement lost its carried steer")?;
                if row.submission_id.is_some() {
                    continue;
                }
                let queued = pending
                    .and_then(|inbox| inbox.get(id))
                    .context("replacement lost its adopted pending steer")?;
                let (input, source) = queued.decode()?.into_input_and_source()?;
                ensure!(
                    matches!(source, super::pending_messages::PendingSource::Steering { exchange_id } if exchange_id == exchange.id),
                    "replacement carries a pending steer from another exchange"
                );
                let prompt = input
                    .authored_prompt_id()
                    .context("adopted steer has no authored prompt")?;
                self.pending_settlements
                    .entry(exchange.id.clone())
                    .or_default()
                    .steers
                    .push(super::event_store::DeferredSteerRow {
                        turn_id: scope.turn_id.as_str().to_owned(),
                        prompt_id: prompt,
                        input_id: id.clone(),
                        submission_id: Some(sub_id.as_str().to_owned()),
                        consumption_observed: true,
                        display_at_ms: started_at_ms,
                    });
                adopted.push(id.clone());
            }
            if !carried.is_empty() {
                confirmed = Some(sub_id.clone());
            }
            if let Some(prompt) = record.authored_prompt()
                && record.steering_target()
                    == Some((
                        scope,
                        crate::session::provider::session_execution::AcceptedInputDelivery::TurnPrompt,
                    ))
                && let Some(input_id) = &record.input_message_id
            {
                let prepared = exchange.prepare_recovered_dispatch(
                    scope,
                    input_id.clone(),
                    sub_id,
                    record.request.input.text(),
                    started_at_ms,
                )?;
                self.pending_settlements.entry(exchange.id.clone()).or_default().steers
                    .push(super::event_store::DeferredSteerRow {
                        turn_id: scope.turn_id.as_str().to_owned(),
                        prompt_id: prompt,
                        input_id: input_id.clone(),
                        submission_id: Some(record.id.clone()),
                        consumption_observed: true,
                        display_at_ms: started_at_ms,
                    });
                dispatched = Some(prepared);
            }
        }
        if let Some(inbox) = pending {
            for id in pending_message_ids {
                if let Some(message) = inbox.get(id) {
                    let payload = message.decode()?;
                    if let super::pending_messages::PendingPayload::Provider(_) = &payload {
                        let (input, source) = payload.into_input_and_source()?;
                        if matches!(
                            source,
                            super::pending_messages::PendingSource::Steering { .. }
                        ) {
                            let prompt = input
                                .authored_prompt_id()
                                .context("pending steer has no authored prompt")?;
                            self.pending_settlements
                                .entry(exchange.id.clone())
                                .or_default()
                                .steers
                                .push(super::event_store::DeferredSteerRow {
                                    turn_id: scope.turn_id.as_str().to_owned(),
                                    prompt_id: prompt,
                                    input_id: id.clone(),
                                    submission_id: receipt.as_ref().map(|r| r.as_str().to_owned()),
                                    consumption_observed: true,
                                    display_at_ms: started_at_ms,
                                });
                        }
                    }
                }
            }
            for id in pending_message_ids.iter().chain(&adopted) {
                inbox.remove(id);
            }
        }
        self.pending_settlements
            .entry(exchange.id.clone())
            .or_default()
            .restarted_compaction_at = Some(started_at_ms);

        let changed = confirmed.is_some_and(|receipt| {
            !exchange
                .confirm_restarted_steering(&receipt, &start.address.scope)
                .is_empty()
        });
        let mut added = dispatched.is_some();
        if let Some(dispatched) = dispatched {
            exchange.apply_prepared_input(dispatched);
        }
        for prepared in accepted_prelude {
            if !exchange.has_input_node(&prepared.prompt(exchange).id) {
                exchange.apply_prepared_input(prepared);
                added = true;
            }
        }
        Ok((true, changed || added))
    }

    #[cfg(test)]
    fn commit_native_turn_start(
        &mut self,
        exchange: &Exchange,
        start: &NativeTurnStart,
        pending_message_ids: &[String],
        submission: Option<&SubmissionRecord>,
        pending: Option<&PendingInbox>,
    ) -> Result<(bool, Option<SubmissionId>, Option<PreparedInput>)> {
        let collecting = exchange.collection.is_some();
        let continuation = exchange.state() == ExchangeState::Finalizing
            && exchange.finalization_outcome() == Some(crate::session::ExchangeOutcome::Complete);
        if (exchange.state() != ExchangeState::Running && !continuation)
            || start.address.scope.exchange_id.as_str() != exchange.id
        {
            return Ok((false, None, None));
        }
        let turn = exchange.turn.last().context("native start lost its turn")?;
        ensure!(
            turn.provider() == &start.address
                && turn.state() == TurnState::Running
                && turn.items().is_empty()
                && (if collecting {
                    exchange.cancellation_requested == start.previous_cancellation_requested
                } else {
                    !exchange.cancellation_requested
                })
                && !exchange.stop_unrecorded_provider_work
                && start.address.scope.owner().session_id().as_str() == exchange.session_id
                && start.address.scope.owner().agent_id().as_str() == exchange.agent_id,
            "native start lost its admitted state"
        );
        let writer = self.writer()?;
        let attached = pending
            .is_none()
            .then(|| writer.pending(&exchange.session_id))
            .flatten();
        let pending = pending.or(attached.as_deref());
        let receipt = submission
            .map(|record| record.id.parse::<SubmissionId>())
            .transpose()?;
        writer
            .commit_borrowed(
                super::writer::WriteScope::Session(exchange.session_id.clone()),
                |transaction| {
                    super::event_store::commit_native_start(
                        transaction,
                        &exchange.session_id,
                        start,
                        turn.access_label(),
                    )?;
                    let (confirmed, dispatched, adopted) = if let Some(submission) = submission {
                        super::event_store::confirm_resumed_steering_at_start(
                            transaction,
                            exchange,
                            &start.address.scope,
                            submission,
                            pending,
                            start.observation.started_at_ms,
                        )?
                    } else {
                        (None, None, Vec::new())
                    };
                    super::event_store::retain_pending_steering(
                        transaction,
                        &start.address.scope,
                        receipt.as_ref(),
                        pending,
                        pending_message_ids,
                        start.observation.started_at_ms,
                    )?;
                    for id in pending_message_ids.iter().chain(&adopted) {
                        transaction.remove_pending(&exchange.session_id, id)?;
                    }
                    Ok((true, confirmed, dispatched))
                },
            )
            .map_err(crate::HarnessError::from)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use forge_provider_api::{ProviderEvent, TurnEvent, turn::TurnStarted};

    fn observe_start(exchange: &mut Exchange, name: &str, now_ms: i64) -> Result<NativeTurnStart> {
        let address = crate::history::test::indexed_turn_address(exchange, name);
        let event = ProviderEvent::Turn {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            event: TurnEvent::Started(TurnStarted::new(now_ms)),
        };
        crate::session::fixture::start(exchange, &address.scope.into(), &event)?
            .context("admitted native start")
    }

    #[test]
    fn native_start_and_pending_acceptance_rollback_together() -> Result<()> {
        use super::super::pending_messages::PendingMessage;

        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        store.save_session(&super::super::test::session("session", "D:/work"))?;
        let mut exchange = super::super::test::running_exchange("1");
        store.save_event_exchange_opening(&exchange)?;
        let address = crate::history::test::indexed_turn_address(&exchange, "1");
        super::super::test::seed_event_turn_request(&store, &address.scope, 30)?;

        let writer = store.writer()?.clone();
        let inbox = writer.attach_pending(&exchange.session_id, Default::default())?;
        let message = PendingMessage::prepare(
            "owed-input".into(),
            exchange.session_id.clone(),
            &crate::session::provider::ProviderInput::from_user_text("continue"),
        )?;
        writer.commit(|transaction| transaction.enqueue_pending(message))?;
        writer.exclusive(|store| {
            store.connection.execute_batch(
                "CREATE TEMP TRIGGER reject_acceptance BEFORE UPDATE OF started_at_ms ON turn
             BEGIN SELECT RAISE(ABORT, 'pending acceptance refused'); END;",
            )
        })??;
        let start = observe_start(&mut exchange, "1", 40)?;
        let pending = ["owed-input".to_owned()];
        let failure = store
            .save_native_turn_start(&exchange, &start, &pending)
            .unwrap_err();
        assert!(
            crate::history::distinct_cause_message(&failure).contains("pending acceptance refused")
        );
        assert!(!store.event_native_start_replay(&exchange.session_id, &start.address, 40)?);
        assert_eq!(inbox.snapshot().len(), 1);

        writer.exclusive(|store| {
            store
                .connection
                .execute_batch("DROP TRIGGER reject_acceptance")
        })??;
        assert!(store.save_native_turn_start(&exchange, &start, &pending)?);
        assert!(store.event_native_start_replay(&exchange.session_id, &start.address, 40)?);
        assert!(inbox.is_empty());
        Ok(())
    }
}
