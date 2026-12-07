use anyhow::{Context, Result, ensure};
use forge_provider_api::SubmissionId;
use rusqlite::{OptionalExtension, TransactionBehavior, params};

use crate::exchange::{Exchange, ExchangeNode, ExchangeState, NativeTurnStart, PreparedInput};
use crate::provider::session_execution::AcceptedInputDelivery;
use crate::provider::submission::{Submission, SubmissionState};
use crate::provider::{ScopeOwner, TurnAddress};
use crate::turn::TurnState;

use super::{SqliteStore, history_input, history_message, tool_output};

struct StoredPredecessor {
    id: String,
    ordinal: i64,
    settled: bool,
    address: String,
    state: String,
    started_at_ms: i64,
    completed_at_ms: Option<i64>,
}

impl SqliteStore {
    /// Append an admitted turn to the exact committed exchange predecessor.
    pub(crate) fn save_native_turn_start(
        &mut self,
        exchange: &Exchange,
        start: &NativeTurnStart,
    ) -> Result<bool> {
        self.commit_native_turn_start(exchange, start, false, None)
            .map(|(saved, ..)| saved)
    }

    /// Commit root start and its carried input rows before updating the live exchange.
    pub(crate) fn save_root_native_turn_start(
        &mut self,
        exchange: &mut Exchange,
        start: &NativeTurnStart,
        submission: Option<&Submission>,
    ) -> Result<(bool, bool)> {
        let receipt = submission.map(Submission::receipt_id);
        let (saved, confirmed, dispatched) =
            self.commit_native_turn_start(exchange, start, true, receipt)?;
        let changed = confirmed
            .is_some_and(|receipt| !exchange.confirm_restarted_steering(&receipt).is_empty());
        let added = dispatched.is_some();
        if let Some(dispatched) = dispatched {
            exchange.apply_prepared_input(dispatched);
        }
        Ok((saved, changed || added))
    }

    fn commit_native_turn_start(
        &mut self,
        exchange: &Exchange,
        start: &NativeTurnStart,
        confirm_steering: bool,
        receipt: Option<&SubmissionId>,
    ) -> Result<(bool, Option<SubmissionId>, Option<PreparedInput>)> {
        let collecting = exchange.collection.is_some();
        let continuation = exchange.state() == ExchangeState::Finalizing
            && exchange.finalization_outcome() == Some(crate::exchange::ExchangeOutcome::Complete);
        if (exchange.state() != ExchangeState::Running && !continuation)
            || start.address.scope.exchange_id.as_str() != exchange.id
        {
            return Ok((false, None, None));
        }
        let (turn, preceding) = exchange
            .turn
            .split_last()
            .context("native start lost its turn")?;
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
        {
            self.settle_write_behind();
            if let Some(failure) = self.write_behind_failure(&exchange.session_id) {
                return Err(failure.into());
            }
            let transaction = self
                .connection
                .transaction_with_behavior(TransactionBehavior::Immediate)?;
            super::event_store::commit_native_start(
                &transaction,
                &exchange.session_id,
                start,
                turn.access_label(),
            )?;
            Self::write_event_restart_access(
                &transaction,
                exchange,
                preceding.last(),
                turn,
                start.observation.started_at_ms,
            )?;
            // A dispatch can confirm and start after collection has already frozen its clock.
            if !collecting {
                Self::write_event_exchange_clock(
                    &transaction,
                    exchange,
                    start.observation.started_at_ms,
                )?;
            }
            let (confirmed, dispatched) = if confirm_steering {
                super::event_store::confirm_resumed_steering_at_start(
                    &transaction,
                    &self.data_root,
                    exchange,
                    &start.address.scope,
                    start.observation.started_at_ms,
                )?
            } else {
                (None, None)
            };
            transaction.commit()?;
            return Ok((true, confirmed, dispatched));
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::session::SessionStore;
    use forge_provider_api::{ProviderEvent, TurnEvent, turn::TurnStarted};

    fn observe_start(exchange: &mut Exchange, name: &str, now_ms: i64) -> Result<NativeTurnStart> {
        let address = crate::turn::test_support::address(exchange, name);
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
        let mut exchange = running_exchange("turn-start");
        store.save_event_exchange_opening(&exchange)?;
        let address = crate::turn::test_support::address(&exchange, "first");
        seed_event_turn_request(&store, &address.scope, 10)?;
        exchange.collection = Some(ExchangeCollection::Pending);
        exchange.cancellation_requested = true;
        exchange.pause(20);
        store.save_event_exchange_clock(&exchange, 20)?;

        let start = observe_start(&mut exchange, "first", 30)?;
        exchange.cancellation_requested = start.previous_cancellation_requested;
        assert!(store.save_native_turn_start(&exchange, &start)?);
        let saved = store
            .load_exchange(&exchange.id)?
            .context("collecting exchange missing")?;
        assert_eq!(saved.turn[0].started_at_ms(), 30);
        assert_eq!(saved.collection, Some(ExchangeCollection::Pending));
        assert!(saved.cancellation_requested);
        assert_eq!(saved.clock, exchange.clock);
        let clock_at: i64 = store.connection.query_row(
            "SELECT occurred_at_ms FROM session_event WHERE exchange_id = ?1
             AND kind = 'exchange_clock_changed' ORDER BY event_id DESC LIMIT 1",
            [&exchange.id],
            |row| row.get(0),
        )?;
        assert_eq!(clock_at, 20);
        Ok(())
    }

    #[test]
    fn addressed_turn_start_rolls_back_header_address_and_stop_flags() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        store.save_session(&super::super::test::session("session", "D:/work"))?;
        store.save_agent_run(&crate::agent::Agent::primary("session", 0))?;
        let mut exchange = super::super::test::running_exchange("turn-start");

        let clock = exchange.clock;
        exchange.cancellation_requested = true;
        {
            store.save_event_exchange_opening(&exchange)?;
            let address = crate::turn::test_support::address(&exchange, "first");
            super::super::test::seed_event_turn_request(&store, &address.scope, 30)?;
        }

        let start = observe_start(&mut exchange, "first", 40)?;
        store.connection.execute_batch({
            "CREATE TEMP TRIGGER reject_stop_clear BEFORE INSERT ON session_event
             WHEN NEW.kind = 'exchange_clock_changed'
             BEGIN SELECT RAISE(ABORT,'stop clear refused'); END;"
        })?;
        let failure = store.save_native_turn_start(&exchange, &start).unwrap_err();
        assert!(format!("{failure:#}").contains("stop clear refused"));
        store
            .connection
            .execute_batch("DROP TRIGGER reject_stop_clear")?;
        assert!(!store.connection.query_row(
            "SELECT EXISTS(SELECT 1 FROM session_event WHERE exchange_id=?1
             AND kind IN ('turn_timing', 'turn_resolved'))",
            [&exchange.id],
            |row| row.get::<_, bool>(0),
        )?);
        let durable = store
            .load_exchange(&exchange.id)?
            .context("durable exchange")?;
        assert_eq!(durable.clock, clock);
        assert!(durable.turn.is_empty());
        assert!(durable.cancellation_requested);
        assert_eq!(durable.stop_unrecorded_provider_work, !true);
        exchange.restore_native_turn_start(&start);
        assert!(exchange.cancellation_requested);
        assert_eq!(exchange.stop_unrecorded_provider_work, !true);

        let start = observe_start(&mut exchange, "first", 40)?;
        assert!(store.save_native_turn_start(&exchange, &start)?);
        let durable = store
            .load_exchange(&exchange.id)?
            .context("durable exchange")?;
        assert_eq!(durable.clock, clock);
        assert!(!durable.cancellation_requested && !durable.stop_unrecorded_provider_work);
        assert_eq!(durable.turn[0].provider(), &start.address);
        assert_eq!(durable.turn[0].started_at_ms(), 40);
        Ok(())
    }

    #[test]
    fn addressed_turn_start_requires_the_committed_predecessor() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        store.save_session(&super::super::test::session("session", "D:/work"))?;
        store.save_agent_run(&crate::agent::Agent::primary("session", 0))?;
        let mut exchange = super::super::test::running_exchange("turn-tail");

        {
            store.save_event_exchange_opening(&exchange)?;
            let address = crate::turn::test_support::address(&exchange, "first");
            super::super::test::seed_event_turn_request(&store, &address.scope, 39)?;
        }
        let first = observe_start(&mut exchange, "first", 40)?;
        {
            assert!(store.save_native_turn_start(&exchange, &first)?);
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

            let second = observe_start(&mut exchange, "second", 50)?;
            let failure = store
                .save_native_turn_start(&exchange, &second)
                .unwrap_err();
            assert!(format!("{failure:#}").contains("turn timing has no executing owner"));
            assert!(!store.event_native_start_replay(&exchange.session_id, &second.address, 50)?);
            exchange.restore_native_turn_start(&second);
            store.save_terminal_turn(&exchange, &terminal)?;
            super::super::test::seed_event_turn_request(&store, &second.address.scope, 49)?;
        }
        let second = observe_start(&mut exchange, "second", 50)?;
        assert!(store.save_native_turn_start(&exchange, &second)?);
        let durable = store
            .load_exchange(&exchange.id)?
            .context("durable exchange")?;
        assert_eq!(durable.turn.len(), 2);
        assert_eq!(durable.turn[0].provider(), &first.address);
        assert_eq!(durable.turn[1].provider(), &second.address);
        Ok(())
    }
}
