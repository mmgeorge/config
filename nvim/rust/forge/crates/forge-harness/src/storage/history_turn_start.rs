use crate::exchange::{Exchange, ExchangeState, NativeTurnStart, PreparedInput};
use crate::provider::ScopeOwner;
use crate::provider::submission::{Submission, SubmissionRecord};
use crate::turn::TurnState;
use anyhow::{Context, Result, ensure};
use forge_provider_api::SubmissionId;

use super::{SqliteStore, pending_messages::PendingInbox};

impl SqliteStore {
    /// Append an admitted turn to the exact committed exchange predecessor.
    pub(crate) fn save_native_turn_start(
        &mut self,
        exchange: &Exchange,
        start: &NativeTurnStart,
        pending_message_ids: &[String],
    ) -> Result<bool> {
        self.commit_native_turn_start(exchange, start, pending_message_ids, None, None)
            .map(|(saved, ..)| saved)
    }

    /// Commit root start and its carried input rows before updating the live exchange.
    pub(crate) fn save_root_native_turn_start(
        &mut self,
        exchange: &mut Exchange,
        start: &NativeTurnStart,
        pending_message_ids: &[String],
        submission: Option<&Submission>,
        pending: Option<&PendingInbox>,
    ) -> Result<(bool, bool)> {
        let record = submission.map(Submission::record).transpose()?;
        let accepted_prelude = super::event_store::prepare_pending_steering(
            exchange,
            &start.address.scope,
            pending,
            pending_message_ids,
            start.observation.started_at_ms,
        )?;
        let (saved, confirmed, dispatched) = self.commit_native_turn_start(
            exchange,
            start,
            pending_message_ids,
            record.as_ref(),
            pending,
        )?;
        if !saved {
            return Ok((false, false));
        }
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
            && exchange.finalization_outcome() == Some(crate::exchange::ExchangeOutcome::Complete);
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
        let writer = self.connection.writer(&self.data_root)?;
        let attached = pending
            .is_none()
            .then(|| writer.pending(&exchange.session_id))
            .flatten();
        let pending = pending.or(attached.as_deref());
        let receipt = submission
            .map(|record| record.id.parse::<SubmissionId>())
            .transpose()?;
        writer.commit_borrowed(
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
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::session::SessionStore;
    use forge_provider_api::{ProviderEvent, TurnEvent, turn::TurnStarted};

    fn observe_start(exchange: &mut Exchange, name: &str, now_ms: i64) -> Result<NativeTurnStart> {
        let address = crate::storage::test::indexed_turn_address(exchange, name);
        let event = ProviderEvent::Turn {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            event: TurnEvent::Started(TurnStarted::new(now_ms)),
        };
        exchange
            .observe_provider_evidence(&address.scope.into(), &event, now_ms, Vec::new())?
            .turn_start
            .context("admitted native start")
    }

    #[test]
    fn indexed_start_during_collection_preserves_the_frozen_clock() -> Result<()> {
        use super::super::test::{running_exchange, seed_event_turn_request, session};
        use crate::exchange::ExchangeCollection;

        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        store.save_session(&session("session", "D:/work"))?;
        let mut exchange = running_exchange("1");
        store.save_event_exchange_opening(&exchange)?;
        let address = crate::storage::test::indexed_turn_address(&exchange, "1");
        seed_event_turn_request(&store, &address.scope, 10)?;
        exchange.collection = Some(ExchangeCollection::Pending);
        exchange.cancellation_requested = true;
        exchange.pause(20);
        let frozen_clock = exchange.clock;

        let start = observe_start(&mut exchange, "1", 30)?;
        exchange.cancellation_requested = start.previous_cancellation_requested;
        assert!(store.save_native_turn_start(&exchange, &start, &[])?);
        assert!(store.event_native_start_replay(&exchange.session_id, &start.address, 30)?);
        assert_eq!(exchange.collection, Some(ExchangeCollection::Pending));
        assert!(exchange.cancellation_requested);
        assert_eq!(exchange.clock, frozen_clock);
        Ok(())
    }

    #[test]
    fn native_start_and_pending_acceptance_rollback_together() -> Result<()> {
        use super::super::pending_messages::{PendingMessage, load_for_recipient};

        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        store.save_session(&super::super::test::session("session", "D:/work"))?;
        let mut exchange = super::super::test::running_exchange("1");
        store.save_event_exchange_opening(&exchange)?;
        let address = crate::storage::test::indexed_turn_address(&exchange, "1");
        super::super::test::seed_event_turn_request(&store, &address.scope, 30)?;

        let writer = store.connection.writer(&store.data_root)?.clone();
        let message = PendingMessage::prepare(
            "owed-input".into(),
            exchange.session_id.clone(),
            &crate::provider::ProviderInput::from_user_text("continue"),
        )?;
        writer.commit(|transaction| transaction.enqueue_pending(message))?;
        writer.exclusive(|store| {
            store.connection.execute_batch(
                "CREATE TEMP TRIGGER reject_acceptance BEFORE DELETE ON pending_messages
             BEGIN SELECT RAISE(ABORT, 'pending acceptance refused'); END;",
            )
        })??;
        let start = observe_start(&mut exchange, "1", 40)?;
        let pending = ["owed-input".to_owned()];
        let failure = store
            .save_native_turn_start(&exchange, &start, &pending)
            .unwrap_err();
        assert!(format!("{failure:#}").contains("pending acceptance refused"));
        assert!(!store.event_native_start_replay(&exchange.session_id, &start.address, 40)?);
        assert_eq!(
            load_for_recipient(&store.connection, &exchange.session_id)?.len(),
            1
        );

        writer.exclusive(|store| {
            store
                .connection
                .execute_batch("DROP TRIGGER reject_acceptance")
        })??;
        assert!(store.save_native_turn_start(&exchange, &start, &pending)?);
        assert!(store.event_native_start_replay(&exchange.session_id, &start.address, 40)?);
        assert!(load_for_recipient(&store.connection, &exchange.session_id)?.is_empty());
        Ok(())
    }

    #[test]
    fn addressed_turn_start_requires_the_committed_predecessor() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        store.save_session(&super::super::test::session("session", "D:/work"))?;
        store.save_agent_run(&crate::agent::Agent::primary("session", 0))?;
        let mut exchange = super::super::test::running_exchange("1");

        {
            store.save_event_exchange_opening(&exchange)?;
            let address = crate::storage::test::indexed_turn_address(&exchange, "1");
            super::super::test::seed_event_turn_request(&store, &address.scope, 39)?;
        }
        let first = observe_start(&mut exchange, "1", 40)?;
        {
            assert!(store.save_native_turn_start(&exchange, &first, &[])?);
            let result = forge_provider_api::TurnResult::new(
                crate::turn::TurnOutcome::Completed {
                    stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                },
                45,
                None,
                Vec::new(),
                Vec::new(),
                None,
            )?;
            let completed =
                crate::provider::test_support::completed_turn(first.address.scope.clone(), result)?;
            let terminal = exchange
                .prepare_terminal_turn(&first.address, &completed, 45)?
                .context("preceding terminal evidence")?;
            exchange.apply_terminal_turn(&terminal);

            let second = observe_start(&mut exchange, "2", 50)?;
            let failure = store
                .save_native_turn_start(&exchange, &second, &[])
                .unwrap_err();
            assert!(format!("{failure:#}").contains("native start lost its admitted turn"));
            assert!(!store.event_native_start_replay(&exchange.session_id, &second.address, 50)?);
            exchange.restore_native_turn_start(&second);
            store.save_terminal_turn(&exchange, &terminal, &[])?;
            super::super::test::seed_event_turn_request(&store, &second.address.scope, 49)?;
        }
        let second = observe_start(&mut exchange, "2", 50)?;
        assert!(store.save_native_turn_start(&exchange, &second, &[])?);
        let durable = store
            .load_exchange(&exchange.id)?
            .context("durable exchange")?;
        assert_eq!(durable.turn.len(), 2);
        assert_eq!(durable.turn[0].provider(), &first.address);
        assert_eq!(durable.turn[1].provider(), &second.address);
        Ok(())
    }
}
