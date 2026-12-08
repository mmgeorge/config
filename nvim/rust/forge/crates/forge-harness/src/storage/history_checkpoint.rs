use anyhow::Result;
use rusqlite::{Connection, TransactionBehavior};

use crate::checkpoint::CheckpointRecord;
use crate::exchange::Exchange;

use super::{SqliteStore, tool_output};

enum ExchangeSettlementWrite<'a> {
    Begin,
    Managed,
    Checkpoint {
        previous_before: Option<&'a str>,
        previous_after: Option<&'a str>,
    },
}

impl SqliteStore {
    /// Write the closing checkpoint and exchange through an existing task transaction.
    pub(super) fn write_indexed_foreground_close(
        connection: &Connection,
        objects: &super::objects::ObjectStore,
        exchange: &Exchange,
        checkpoint: Option<&super::ForegroundCloseCheckpoint<'_>>,
    ) -> Result<()> {
        if let Some(closing) = checkpoint {
            let edits = exchange
                .checkpoint_diff_text
                .as_deref()
                .map(super::event_store::checkpoint::EditsSummary::from_patch);
            super::event_store::checkpoint::capture_final(
                connection,
                objects,
                exchange,
                closing.checkpoint,
                closing.previous_before,
                closing.previous_after,
                edits,
            )?;
        }
        Self::write_event_exchange_close(connection, exchange)
    }

    /// Capture the closing workspace boundary and commit the event-backed exchange together.
    pub(crate) fn save_event_final_checkpoint(
        &mut self,
        checkpoint: &CheckpointRecord,
        exchange: &Exchange,
        previous_before: Option<&str>,
        previous_after: Option<&str>,
    ) -> Result<()> {
        self.settle_write_behind();
        if let Some(failure) = self.write_behind_failure(&exchange.session_id) {
            return Err(failure.into());
        }
        let edits = exchange
            .checkpoint_diff_text
            .as_deref()
            .map(super::event_store::checkpoint::EditsSummary::from_patch);
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        super::event_store::checkpoint::capture_final(
            &transaction,
            &self.objects,
            exchange,
            checkpoint,
            previous_before,
            previous_after,
            edits,
        )?;
        Self::write_event_exchange_close(&transaction, exchange)?;
        transaction.commit()?;
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::exchange::ExchangeOutcome;
    use crate::session::SessionStore;
    use anyhow::Context;
    use forge_provider_api::{
        InspectableArguments, ItemEvent, ItemStart, ToolDescriptor, ToolItemEvent,
    };

    #[test]
    fn addressed_finalization_entry_restores_clock_and_phase_on_write_failure() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        {
            return verify_indexed_finalization_entry_rollback(&mut store);
        }
    }

    #[test]
    fn addressed_final_checkpoint_is_atomic_with_background_occupancy_and_inputs() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        {
            return verify_indexed_final_checkpoint_rollback(&mut store);
        }
    }

    fn verify_indexed_finalization_entry_rollback(store: &mut SqliteStore) -> Result<()> {
        use crate::exchange::ExchangeState;
        use crate::storage::test::execute_fixture_sql;

        let (mut exchange, address) = start_indexed_checkpoint_exchange(store)?;
        complete_indexed_checkpoint_turn(store, &mut exchange, &address, 31)?;
        exchange.commit_agent_wait(true, 32, |staged, previous| {
            store.save_agent_wait(staged, previous)
        })?;
        let live_before = crate::codec::to_value(&exchange)?;
        let saved_before = store
            .load_exchange(&exchange.id)?
            .context("missing admitted exchange")?;
        assert_eq!(saved_before.state(), ExchangeState::Running);
        assert_eq!(saved_before.metrics.activity_counts(), (0, 1));
        execute_fixture_sql(
            store,
            "CREATE TEMP TRIGGER freeze_history BEFORE UPDATE ON session_event
             BEGIN SELECT RAISE(ABORT,'finalization rewrote prior events'); END;
             CREATE TEMP TRIGGER refuse_entry BEFORE INSERT ON session_event
             WHEN NEW.kind='exchange_finalizing'
             BEGIN SELECT RAISE(ABORT,'finalization transition refused'); END;",
        )?;

        let error = exchange
            .commit_begin_finalization(ExchangeOutcome::Complete, 35, |staged, _| {
                store.save_event_finalization(staged, 35)
            })
            .expect_err("finalization must fail after staging the clock");
        assert!(format!("{error:#}").contains("finalization transition refused"));
        assert_eq!(crate::codec::to_value(&exchange)?, live_before);
        let unchanged = store
            .load_exchange(&exchange.id)?
            .context("missing original exchange")?;
        assert_eq!(
            crate::codec::to_value(&unchanged)?,
            crate::codec::to_value(&saved_before)?
        );

        execute_fixture_sql(store, "DROP TRIGGER refuse_entry;")?;
        exchange.commit_begin_finalization(ExchangeOutcome::Complete, 35, |staged, _| {
            store.save_event_finalization(staged, 35)
        })?;
        let saved = store
            .load_exchange(&exchange.id)?
            .context("missing finalizing exchange")?;
        assert_eq!(
            saved.finalization_outcome(),
            Some(ExchangeOutcome::Complete)
        );
        assert_eq!(saved.execution_started_at_ms(), None);
        assert_eq!(saved.metrics.activity_counts(), (0, 0));
        assert_eq!(saved.duration_ms(), exchange.duration_ms());
        assert_eq!(saved.turn[0].completed(), saved_before.turn[0].completed());
        Ok(())
    }

    fn verify_indexed_final_checkpoint_rollback(store: &mut SqliteStore) -> Result<()> {
        use crate::exchange::ExchangeState;
        use crate::storage::test::execute_fixture_sql;
        use forge_provider_api::{ItemId, ProviderEvent, TextUpdate};

        let (mut exchange, address) = start_indexed_checkpoint_exchange(store)?;
        let mut checkpoint = CheckpointRecord {
            id: "initial".into(),
            session_id: exchange.session_id.clone(),
            workspace: "D:/work".into(),
            head: "UNBORN".into(),
            tree: None,
            retained: None,
            file: Vec::new(),
            deleted: Vec::new(),
            checkout: Default::default(),
            excluded: Default::default(),
            created_at_ms: 30,
        };
        let initial = store.save_initial_checkpoint(&checkpoint, &exchange, "check-owner")?;
        exchange.checkpoint_before = Some(initial.clone());
        exchange.check_owner = Some("check-owner".into());
        let scope = address.scope.clone().into();
        let item_id = ItemId::new("background")?;
        let event = |event| ProviderEvent::Item {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            item_id: item_id.clone(),
            event,
        };
        let admitted = exchange
            .observe_provider_evidence(
                &scope,
                &event(ItemEvent::Started(ItemStart::CommandExecution(
                    ToolDescriptor {
                        name: "exec".into(),
                        title: "Background tool".into(),
                        semantics: Default::default(),
                        arguments: InspectableArguments::new(serde_json::Value::Null),
                    },
                ))),
                31,
                Vec::new(),
            )?
            .tool_lifecycle
            .context("missing tool admission")?;
        assert!(store.save_addressed_item_admission(&exchange, None, Some(&admitted))?);
        for update in [ToolItemEvent::ExecutionStarted, ToolItemEvent::Backgrounded] {
            let observed = exchange
                .observe_provider_evidence(
                    &scope,
                    &event(ItemEvent::Tool { event: update }),
                    32,
                    Vec::new(),
                )?
                .tool_lifecycle
                .context("missing tool activity")?;
            store.save_tool_lifecycle(&exchange, &observed)?;
        }
        let output = exchange
            .observe_provider_evidence(
                &scope,
                &event(ItemEvent::Tool {
                    event: ToolItemEvent::Output(TextUpdate::Append("output".into())),
                }),
                33,
                Vec::new(),
            )?
            .tool_output
            .context("missing background output")?;
        store.save_tool_output_delta_behind(&exchange, &output)?;
        complete_indexed_checkpoint_turn(store, &mut exchange, &address, 34)?;
        exchange.commit_begin_finalization(ExchangeOutcome::Complete, 35, |staged, _| {
            store.save_event_finalization(staged, 35)
        })?;
        let metadata = ItemEvent::Tool {
            event: ToolItemEvent::TitleChanged("Still running".into()),
        };
        exchange.observe_provider_event(&scope, &event(metadata.clone()), 36)?;
        let call = crate::turn::ToolAddress {
            turn: address,
            item_id,
        };
        assert!(matches!(
            store.update_settled_tool(&exchange.session_id, call, &metadata, 36)?,
            crate::storage::SettledToolUpdate::Updated { .. }
        ));
        assert_eq!(exchange.metrics.activity_counts(), (1, 1));
        let before = store
            .load_exchange(&exchange.id)?
            .context("missing finalizing exchange")?;
        let clock = |store: &SqliteStore| -> Result<(i64, i64)> {
            Ok(store.connection().query_row(
                "SELECT event_id, json_extract(details, '$.occupancy.active_tools')
                 FROM session_event WHERE exchange_id = 1 AND kind = 'exchange_clock_changed'
                 ORDER BY event_id DESC LIMIT 1",
                [],
                |row| Ok((row.get(0)?, row.get(1)?)),
            )?)
        };
        let before_clock = clock(store)?;
        assert_eq!(before_clock.1, 1);

        // Reject the close after the manifest and capture have both been staged.
        execute_fixture_sql(
            store,
            "CREATE TEMP TRIGGER freeze_history BEFORE UPDATE ON session_event
             BEGIN SELECT RAISE(ABORT,'closing checkpoint rewrote prior events'); END;
             CREATE TEMP TRIGGER reject_close BEFORE INSERT ON session_event
             WHEN NEW.kind='exchange_closed'
             BEGIN SELECT RAISE(ABORT,'checkpoint close refused'); END;",
        )?;
        checkpoint.head = "closing-snapshot".into();
        checkpoint.created_at_ms = 37;
        let closing = store.checkpoint_identity(&checkpoint)?;
        exchange.checkpoint_after = Some(closing.clone());
        let error = exchange
            .commit_finish(ExchangeOutcome::Complete, 37, |staged, _| {
                store.save_event_final_checkpoint(&checkpoint, staged, Some(&initial), None)
            })
            .expect_err("closing checkpoint must roll back when closure fails");
        assert!(format!("{error:#}").contains("checkpoint close refused"));
        assert_eq!(exchange.state(), ExchangeState::Finalizing);
        assert_eq!(exchange.metrics.activity_counts(), (1, 1));
        let unchanged = store
            .load_exchange(&exchange.id)?
            .context("missing finalizing exchange")?;
        assert_eq!(
            crate::codec::to_value(&unchanged)?,
            crate::codec::to_value(&before)?
        );
        assert_eq!(clock(store)?, before_clock);
        assert!(store.load_checkpoint(&closing)?.is_none());

        execute_fixture_sql(store, "DROP TRIGGER reject_close;")?;
        exchange.commit_finish(ExchangeOutcome::Complete, 37, |staged, _| {
            store.save_event_final_checkpoint(&checkpoint, staged, Some(&initial), None)
        })?;
        let saved = store
            .load_exchange(&exchange.id)?
            .context("missing closed exchange")?;
        assert_eq!(saved.state(), ExchangeState::Complete);
        assert_eq!(saved.checkpoint_after.as_deref(), Some(closing.as_str()));
        assert_eq!(saved.metrics.activity_counts(), (0, 0));
        assert_eq!(clock(store)?.1, 0);
        let (_, _, tool) = saved
            .running_tools()
            .next()
            .context("missing retained background tool")?;
        assert_eq!(tool.output.as_ref(), "output");
        Ok(())
    }

    fn start_indexed_checkpoint_exchange(
        store: &mut SqliteStore,
    ) -> Result<(Exchange, crate::provider::TurnAddress)> {
        use crate::storage::test::{running_exchange, seed_checkpoint_turn_start, session};

        store.save_session(&session("session", "D:/work"))?;
        let mut exchange = running_exchange("1");
        store.save_event_exchange_opening(&exchange)?;
        let mut address = crate::turn::test_support::address(&exchange, "native");
        address.scope.turn_id = forge_provider_api::TurnId::new("1")?;
        address.turn_id = address.scope.turn_id()?;
        seed_checkpoint_turn_start(store, &mut exchange, &address, 30)?;
        Ok((exchange, address))
    }

    fn complete_indexed_checkpoint_turn(
        store: &mut SqliteStore,
        exchange: &mut Exchange,
        address: &crate::provider::TurnAddress,
        now: i64,
    ) -> Result<()> {
        let completion = crate::provider::test_support::completed_turn(
            address.scope.clone(),
            forge_provider_api::TurnResult::new(
                crate::turn::TurnOutcome::Completed {
                    stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                },
                now,
                None,
                Vec::new(),
                Vec::new(),
                None,
            )?,
        )?;
        let prepared = exchange
            .prepare_terminal_turn(address, &completion, now)?
            .context("missing original turn completion")?;
        store.save_terminal_turn(exchange, &prepared)?;
        exchange.apply_terminal_turn(&prepared);
        Ok(())
    }
}
