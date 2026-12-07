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
        self.commit_native_turn_start(exchange, start, false, None, None)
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
        let legacy_dispatch = if !self.uses_event_history()
            && let Some(submission) = submission
        {
            let record = submission.record()?;
            if record.steering_target()
                == Some((&start.address.scope, AcceptedInputDelivery::TurnPrompt))
                && record.is_user_input()
                && let Some(id) = record.input_message_id
            {
                ensure!(
                    matches!(
                        record.delivery,
                        SubmissionState::Sending { .. } | SubmissionState::Accepted { .. }
                    ),
                    "resumed steer has no dispatched submission"
                );
                Some(exchange.prepare_recovered_dispatch(
                    &start.address.scope,
                    id,
                    submission.receipt_id().clone(),
                    record.request.input.text(),
                    start.observation.started_at_ms,
                )?)
            } else {
                None
            }
        } else {
            None
        };
        let (saved, confirmed, dispatched) = self.commit_native_turn_start(
            exchange,
            start,
            true,
            receipt,
            legacy_dispatch.as_ref(),
        )?;
        if let Some(dispatch) = legacy_dispatch {
            ensure!(saved, "resumed steer lost its durable turn predecessor");
            exchange.apply_prepared_input(dispatch);
            submission
                .expect("a resumed steer has its submission")
                .mark_input_presented();
            return Ok((true, true));
        }
        if !saved
            && !self.uses_event_history()
            && let Some(receipt) = receipt
            && exchange.restarted_steering_inputs(receipt).next().is_some()
        {
            // The full exchange write also commits the native turn and its steer confirmation.
            exchange.commit_restarted_steering(receipt, |updated| {
                self.commit_exchange_history(updated)
            })?;
            return Ok((true, true));
        }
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
        legacy_dispatch: Option<&PreparedInput>,
    ) -> Result<(bool, Option<SubmissionId>, Option<PreparedInput>)> {
        let indexed = self.uses_event_history();
        let collecting = indexed && exchange.collection.is_some();
        let continuation = indexed
            && exchange.state() == ExchangeState::Finalizing
            && exchange.finalization_outcome() == Some(crate::exchange::ExchangeOutcome::Complete);
        if (exchange.state() != ExchangeState::Running && !continuation)
            || (exchange.collection.is_some() && !collecting)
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
        if indexed {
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
        let ordinal = i64::try_from(preceding.len())?;
        let source_tail = exchange
            .source_node_count()
            .checked_sub(1)
            .and_then(|position| exchange.source_node(position))
            .map(ExchangeNode::id);
        let previous_clock = tool_output::encode_clock_with_cancellation(
            exchange,
            start.previous_cancellation_requested,
        )?;

        self.settle_write_behind();
        if let Some(failure) = self.write_behind_failure(&exchange.session_id) {
            return Err(failure.into());
        }
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let compatible: bool = transaction.query_row(
            "SELECT EXISTS(
                 SELECT 1 FROM exchange_record AS exchange
                 JOIN exchange_tool_timing AS timing ON timing.exchange_id=exchange.id
                 JOIN exchange_source_order AS source ON source.exchange_id=exchange.id
                 WHERE exchange.id=?1 AND exchange.session_id=?2 AND exchange.agent_id=?3
                   AND exchange.ordinal=?4 AND json_extract(exchange.payload,'$.state')='running'
                   AND json_extract(exchange.payload,'$.turn_format')=1
                   AND coalesce(json_extract(exchange.payload,'$.stop_unrecorded_provider_work'),0)=?5
                   AND timing.clock=?6 AND source.last_node IS ?7
             )",
            params![
                exchange.id,
                exchange.session_id,
                exchange.agent_id,
                i64::try_from(exchange.ordinal)?,
                start.previous_stop_unrecorded_provider_work,
                previous_clock,
                source_tail,
            ],
            |row| row.get(0),
        )?;
        if !compatible {
            return Ok((false, None, None));
        }

        let previous = transaction.query_row(
            "SELECT header.turn_id,header.ordinal,owner.settled,json_extract(header.payload,'$.provider'),
                json_extract(header.payload,'$.state'),json_extract(header.payload,'$.started_at_ms'),
                json_extract(header.payload,'$.completed_at_ms')
             FROM exchange_turn_header AS header JOIN exchange_turn_address AS owner USING(exchange_id,turn_id)
             WHERE header.exchange_id=?1 ORDER BY header.ordinal DESC LIMIT 1",
            [&exchange.id],
            |row| Ok(StoredPredecessor {
                id: row.get(0)?,
                ordinal: row.get(1)?,
                settled: row.get(2)?,
                address: row.get(3)?,
                state: row.get(4)?,
                started_at_ms: row.get(5)?,
                completed_at_ms: row.get(6)?,
            }),
        ).optional()?;
        match (preceding.last(), previous) {
            (None, None) => {}
            (Some(turn), Some(previous))
                if previous.id == turn.id()
                    && previous.ordinal == ordinal - 1
                    && previous.settled
                    && turn.state() != TurnState::Running
                    && turn.started_at_ms() == previous.started_at_ms
                    && turn.completed_at_ms() == previous.completed_at_ms =>
            {
                let address: TurnAddress = super::decode(&previous.address)?;
                let state: TurnState = super::decode(&previous.state)?;
                if turn.provider() != &address || turn.state() != state {
                    return Ok((false, None, None));
                }
            }
            _ => return Ok((false, None, None)),
        }

        history_message::insert_turn_address(&transaction, exchange, turn)?;
        let inserted = transaction.execute(
            "INSERT INTO exchange_turn_header(exchange_id,turn_id,ordinal,payload) VALUES(?1,?2,?3,?4)",
            params![exchange.id, turn.id(), ordinal, history_message::encode_header(turn)?],
        )?;
        ensure!(inserted == 1, "accepted turn has no durable header");
        if start.previous_cancellation_requested {
            let changes = transaction.execute(
                "UPDATE exchange_tool_timing SET clock=?2 WHERE exchange_id=?1 AND clock=?3",
                params![
                    exchange.id,
                    tool_output::encode_clock_with_cancellation(exchange, false)?,
                    previous_clock
                ],
            )?;
            ensure!(changes == 1, "accepted start lost its durable clock");
        }
        if start.previous_stop_unrecorded_provider_work {
            let changes = transaction.execute(
                "UPDATE exchange_record SET payload=json_remove(payload,'$.stop_unrecorded_provider_work')
                 WHERE id=?1",
                [&exchange.id],
            )?;
            ensure!(changes == 1, "accepted start lost its exchange owner");
        }
        let confirmed = if let Some(receipt) = receipt
            && history_input::confirm_restarted_inputs(&transaction, exchange, receipt)?
        {
            Some(receipt.clone())
        } else {
            None
        };
        if let Some((receipt, dispatch)) = receipt.zip(legacy_dispatch)
            && let Some(edit) = exchange.accepted_input_source_edit(dispatch)
        {
            history_input::retain_accepted_input(
                &transaction,
                exchange,
                &start.address.scope,
                receipt,
                dispatch.prompt(exchange),
                edit,
            )?;
        }
        transaction.commit()?;
        Ok((true, confirmed, None))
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
        let mut store = SqliteStore::open_event_history(root.path())?;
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
        let indexed = store.uses_event_history();
        let clock = exchange.clock;
        exchange.cancellation_requested = true;
        if indexed {
            store.save_event_exchange_opening(&exchange)?;
            let address = crate::turn::test_support::address(&exchange, "first");
            super::super::test::seed_event_turn_request(&store, &address.scope, 30)?;
        } else {
            exchange.stop_unrecorded_provider_work = true;
            store.save_exchange(&exchange)?;
        }

        let start = observe_start(&mut exchange, "first", 40)?;
        store.connection.execute_batch(if indexed {
            "CREATE TEMP TRIGGER reject_stop_clear BEFORE INSERT ON session_event
             WHEN NEW.kind = 'exchange_clock_changed'
             BEGIN SELECT RAISE(ABORT,'stop clear refused'); END;"
        } else {
            "CREATE TEMP TRIGGER reject_stop_clear BEFORE UPDATE ON exchange_record
             BEGIN SELECT RAISE(ABORT,'stop clear refused'); END;"
        })?;
        let failure = store.save_native_turn_start(&exchange, &start).unwrap_err();
        assert!(format!("{failure:#}").contains("stop clear refused"));
        store
            .connection
            .execute_batch("DROP TRIGGER reject_stop_clear")?;
        assert!(!store.connection.query_row(
            if indexed {
                "SELECT EXISTS(SELECT 1 FROM session_event WHERE exchange_id=?1
                 AND kind IN ('turn_timing', 'turn_resolved'))"
            } else {
                "SELECT EXISTS(SELECT 1 FROM exchange_turn_address WHERE exchange_id=?1)"
            },
            [&exchange.id],
            |row| row.get::<_, bool>(0),
        )?);
        let durable = store
            .load_exchange(&exchange.id)?
            .context("durable exchange")?;
        assert_eq!(durable.clock, clock);
        assert!(durable.turn.is_empty());
        assert!(durable.cancellation_requested);
        assert_eq!(durable.stop_unrecorded_provider_work, !indexed);
        exchange.restore_native_turn_start(&start);
        assert!(exchange.cancellation_requested);
        assert_eq!(exchange.stop_unrecorded_provider_work, !indexed);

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
        let indexed = store.uses_event_history();
        if indexed {
            store.save_event_exchange_opening(&exchange)?;
            let address = crate::turn::test_support::address(&exchange, "first");
            super::super::test::seed_event_turn_request(&store, &address.scope, 39)?;
        }
        let first = observe_start(&mut exchange, "first", 40)?;
        if indexed {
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
        } else {
            store.save_exchange(&exchange)?;
            exchange.observe_event(
                &crate::turn::test_support::completed_event(
                    &first.address,
                    crate::turn::TurnOutcome::Completed {
                        stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                    },
                    45,
                ),
                45,
            )?;

            let second = observe_start(&mut exchange, "second", 50)?;
            assert!(!store.save_native_turn_start(&exchange, &second)?);
            exchange.restore_native_turn_start(&second);
            store.save_exchange(&exchange)?;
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
