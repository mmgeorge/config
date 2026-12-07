use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, TransactionBehavior, named_params, params};

use crate::checkpoint::CheckpointRecord;
use crate::exchange::{CheckpointSettlement, Exchange, InputConsumption};

use super::{SqliteStore, encode, tool_output};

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

    /// Write the legacy closing exchange and checkpoint through an existing task transaction.
    pub(super) fn write_legacy_foreground_close(
        connection: &Connection,
        exchange: &Exchange,
        checkpoint: Option<&super::ForegroundCloseCheckpoint<'_>>,
    ) -> Result<()> {
        if let Some(closing) = checkpoint {
            ensure!(
                closing.checkpoint.session_id == exchange.session_id
                    && exchange.checkpoint_after.as_deref() == Some(closing.checkpoint.id.as_str()),
                "final checkpoint does not own this terminal exchange"
            );
            if let Some(settlement) = &closing.settlement {
                verify_native_predecessor(connection, exchange)?;
                write_exchange_settlement(
                    connection,
                    exchange,
                    settlement,
                    ExchangeSettlementWrite::Checkpoint {
                        previous_before: closing.previous_before,
                        previous_after: closing.previous_after,
                    },
                )?;
                settle_inputs(connection, exchange, settlement)?;
                tool_output::settle_exchange_activity(connection, exchange, settlement)?;
                return Self::write_owned_checkpoint(connection, closing.checkpoint);
            }
            Self::write_owned_checkpoint(connection, closing.checkpoint)?;
        }
        Self::write_exchange(connection, exchange)
    }

    /// Capture the closing workspace boundary and commit the event-backed exchange together.
    pub(crate) fn save_event_final_checkpoint(
        &mut self,
        checkpoint: &CheckpointRecord,
        exchange: &Exchange,
        previous_before: Option<&str>,
        previous_after: Option<&str>,
    ) -> Result<()> {
        ensure!(
            self.uses_event_history(),
            "closing checkpoint requires event history"
        );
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

    /// Persist the phase and activity changes before starting checkpoint capture.
    pub(crate) fn save_finalization_entry(
        &mut self,
        exchange: &Exchange,
        settlement: &CheckpointSettlement<'_>,
    ) -> Result<()> {
        ensure!(
            exchange.state() == crate::exchange::ExchangeState::Finalizing,
            "checkpoint entry requires a finalizing exchange"
        );
        self.settle_write_behind();
        if let Some(failure) = self.write_behind_failure(&exchange.session_id) {
            return Err(failure.into());
        }
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        verify_native_predecessor(&transaction, exchange)?;
        write_exchange_settlement(
            &transaction,
            exchange,
            settlement,
            ExchangeSettlementWrite::Begin,
        )?;
        tool_output::settle_exchange_activity(&transaction, exchange, settlement)?;
        transaction.commit()?;
        Ok(())
    }

    /// Commit a terminal native turn's checkpoint and the resulting lifecycle edits together.
    pub(crate) fn save_final_checkpoint(
        &mut self,
        checkpoint: &CheckpointRecord,
        exchange: &Exchange,
        previous_before: Option<&str>,
        previous_after: Option<&str>,
        settlement: &CheckpointSettlement<'_>,
    ) -> Result<()> {
        ensure!(
            checkpoint.session_id == exchange.session_id
                && exchange.is_finished()
                && exchange.checkpoint_after.as_deref() == Some(checkpoint.id.as_str()),
            "final checkpoint does not own this terminal exchange"
        );
        self.settle_write_behind();
        if let Some(failure) = self.write_behind_failure(&exchange.session_id) {
            return Err(failure.into());
        }
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        verify_native_predecessor(&transaction, exchange)?;
        write_exchange_settlement(
            &transaction,
            exchange,
            settlement,
            ExchangeSettlementWrite::Checkpoint {
                previous_before,
                previous_after,
            },
        )?;
        settle_inputs(&transaction, exchange, settlement)?;
        tool_output::settle_exchange_activity(&transaction, exchange, settlement)?;
        Self::write_owned_checkpoint(&transaction, checkpoint)?;
        transaction.commit()?;
        Ok(())
    }
}

/// Settle a managed exchange whose native turn was already committed.
pub(super) fn write_managed_exchange_settlement(
    connection: &Connection,
    exchange: &Exchange,
    settlement: &CheckpointSettlement<'_>,
) -> Result<()> {
    ensure!(
        exchange.is_finished(),
        "managed settlement requires a terminal exchange"
    );
    verify_native_predecessor(connection, exchange)?;
    write_exchange_settlement(
        connection,
        exchange,
        settlement,
        ExchangeSettlementWrite::Managed,
    )?;
    settle_inputs(connection, exchange, settlement)?;
    tool_output::settle_exchange_activity(connection, exchange, settlement)
}

fn verify_native_predecessor(connection: &Connection, exchange: &Exchange) -> Result<()> {
    let terminal = exchange
        .turn
        .last()
        .context("exchange settlement has no native turn")?;
    let address = terminal.provider();
    let current: bool = connection.query_row(
        "SELECT EXISTS(
           SELECT 1 FROM exchange_turn_header AS header
           JOIN exchange_turn_address AS owner USING(exchange_id,turn_id)
           WHERE header.exchange_id=:exchange AND header.turn_id=:turn
             AND header.ordinal=:ordinal
             AND header.ordinal=(SELECT max(ordinal) FROM exchange_turn_header WHERE exchange_id=:exchange)
             AND owner.session_id=:session AND owner.agent_id=:agent AND owner.settled=1
             AND owner.invocation_thread=:invocation_thread
             AND owner.invocation_exchange=:invocation_exchange
             AND owner.invocation_turn=:invocation_turn
             AND owner.native_thread=:native_thread AND owner.native_turn=:native_turn
             AND json_extract(header.payload,'$.state')=json(:state)
             AND json_extract(header.payload,'$.completed_at_ms') IS :completed_at
             AND json_type(header.payload,'$.completed')='object')",
        named_params! {
            ":exchange": exchange.id,
            ":turn": terminal.id(),
            ":ordinal": i64::try_from(exchange.turn.len() - 1)?,
            ":session": exchange.session_id,
            ":agent": exchange.agent_id,
            ":invocation_thread": address.scope.thread_id.as_str(),
            ":invocation_exchange": address.scope.exchange_id.as_str(),
            ":invocation_turn": address.scope.turn_id.as_str(),
            ":native_thread": address.thread_id.as_str(),
            ":native_turn": address.turn_id.as_str(),
            ":state": encode(&terminal.state())?,
            ":completed_at": terminal.completed_at_ms(),
        },
        |row| row.get(0),
    )?;
    ensure!(current, "exchange settlement lost its durable native turn");
    Ok(())
}

fn write_exchange_settlement(
    connection: &Connection,
    exchange: &Exchange,
    settlement: &CheckpointSettlement<'_>,
    write: ExchangeSettlementWrite<'_>,
) -> Result<()> {
    let write_cleanup = matches!(write, ExchangeSettlementWrite::Managed);
    let (write_checkpoint, previous_before, previous_after) = match write {
        ExchangeSettlementWrite::Begin | ExchangeSettlementWrite::Managed => (
            false,
            exchange.checkpoint_before.as_deref(),
            exchange.checkpoint_after.as_deref(),
        ),
        ExchangeSettlementWrite::Checkpoint {
            previous_before,
            previous_after,
        } => (true, previous_before, previous_after),
    };
    let updated = connection.execute(
        "UPDATE exchange_record SET payload=json_set(
            CASE WHEN :write_checkpoint THEN json_set(payload,
                '$.checkpoint_before',:before,'$.checkpoint_after',:after,
                '$.checkpoint_diff_text',:diff,'$.attributed_diff_text',:attributed_diff,
                '$.attributed_matches_checkpoint',json(:diff_match),'$.finalization_error',:error)
                WHEN :write_cleanup THEN json_set(payload,'$.finalization_error',:error)
                ELSE payload END,
            '$.state',json_extract(:phase,'$.state'),
            '$.disposition',json_extract(:phase,'$.disposition'),
            '$.completed_at_ms',json_extract(:phase,'$.completed_at_ms'),
            '$.finalization_outcome',json_extract(:phase,'$.finalization_outcome'),
            '$.provider_retry',NULL,'$.collection',json(:collection),'$.awaiting_input',json('false'),
            '$.metrics.tool',json('[]'),'$.metrics.blocker',json('[]'))
         WHERE id=:exchange AND session_id=:session AND agent_id=:agent AND ordinal=:ordinal
            AND json_extract(payload,'$.state')=json_extract(:previous_phase,'$.state')
            AND json_extract(payload,'$.disposition')=json_extract(:previous_phase,'$.disposition')
            AND json_extract(payload,'$.finalization_outcome') IS json_extract(:previous_phase,'$.finalization_outcome')
            AND json_extract(payload,'$.awaiting_input')=:previous_waiting
            AND json_extract(payload,'$.checkpoint_before') IS :previous_before
            AND json_extract(payload,'$.checkpoint_after') IS :previous_after
            AND json_extract(payload,'$.order_format')=1
            AND json_extract(payload,'$.turn_format')=1
            AND json_extract(payload,'$.tool_output_format')=3",
        named_params! {
            ":exchange": exchange.id,
            ":session": exchange.session_id,
            ":agent": exchange.agent_id,
            ":ordinal": i64::try_from(exchange.ordinal)?,
            ":phase": encode(&exchange.phase)?,
            ":previous_phase": encode(settlement.phase)?,
            ":previous_waiting": settlement.waiting,
            ":write_checkpoint": write_checkpoint,
            ":write_cleanup": write_cleanup,
            ":before": exchange.checkpoint_before,
            ":after": exchange.checkpoint_after,
            ":previous_before": previous_before,
            ":previous_after": previous_after,
            ":diff": exchange.checkpoint_diff_text,
            ":attributed_diff": exchange.attributed_diff_text,
            ":diff_match": encode(&exchange.attributed_matches_checkpoint)?,
            ":error": exchange.finalization_error,
            ":collection": encode(&exchange.collection)?,
        },
    )?;
    ensure!(
        updated == 1,
        "exchange settlement lost its durable phase predecessor"
    );
    Ok(())
}

fn settle_inputs(
    connection: &Connection,
    exchange: &Exchange,
    settlement: &CheckpointSettlement<'_>,
) -> Result<()> {
    let mut edits = settlement.settled_inputs(exchange).peekable();
    if edits.peek().is_none() {
        return Ok(());
    }
    let mut statement = connection.prepare_cached(
        "UPDATE exchange_source_node SET payload=json_set(payload,'$.prompt.consumption',json(?4))
         WHERE exchange_id=?1 AND node_id=?2 AND kind='source'
           AND json_extract(payload,'$.kind')='exchange_input'
           AND json_extract(payload,'$.prompt.id')=?2
           AND json_extract(payload,'$.prompt.consumption')=json_extract(?3,'$')",
    )?;
    let unconfirmed = encode(&InputConsumption::Unconfirmed)?;
    for (id, previous) in edits {
        let updated =
            statement.execute(params![exchange.id, id, encode(previous)?, unconfirmed])?;
        ensure!(
            updated == 1,
            "checkpoint input changed its durable consumption evidence"
        );
    }
    let updated = connection.execute(
        "UPDATE exchange_source_order SET revision=revision+1 WHERE exchange_id=?1",
        [&exchange.id],
    )?;
    ensure!(
        updated == 1,
        "checkpoint inputs lost their durable source owner"
    );
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::exchange::{ExchangeOutcome, InputIntent};
    use crate::session::SessionStore;
    use forge_provider_api::{
        InspectableArguments, ItemEvent, ItemStart, ToolDescriptor, ToolItemEvent,
    };

    #[test]
    fn addressed_finalization_entry_restores_clock_and_phase_on_write_failure() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        if store.uses_event_history() {
            return verify_indexed_finalization_entry_rollback(&mut store);
        }
        store.save_session(&super::super::test::session("session", "D:/work"))?;
        store.save_agent_run(&crate::agent::Agent::primary("session", 0))?;
        let mut exchange = super::super::test::running_exchange("finalizing");
        let address = crate::turn::test_support::address(&exchange, "native");
        exchange.start_turn(address.clone(), 30)?;
        exchange.observe_event(
            &crate::turn::test_support::completed_event(
                &address,
                crate::turn::TurnOutcome::Completed {
                    stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                },
                31,
            ),
            31,
        )?;
        exchange.observe_blocker("agent_wait".into(), true, 32);
        exchange.set_awaiting_input(true);
        store.save_exchange(&exchange)?;
        let before = crate::codec::to_value(&exchange)?;
        let database = super::super::test::raw_connection(root.path())?;
        database.execute_batch(
            "CREATE TRIGGER freeze_turn BEFORE UPDATE ON exchange_turn_header
             BEGIN SELECT RAISE(ABORT,'finalization entry rewrote terminal turn'); END;
             CREATE TRIGGER refuse_entry BEFORE UPDATE ON exchange_tool_timing
             BEGIN SELECT RAISE(ABORT,'timing transition refused'); END;",
        )?;
        let error = exchange
            .commit_begin_finalization(ExchangeOutcome::Complete, 35, |staged, receipt| {
                store.save_finalization_entry(
                    staged,
                    &receipt.context("expected addressed transition")?,
                )
            })
            .expect_err("the timing write must fail");
        assert!(format!("{error:#}").contains("timing transition refused"));
        assert_eq!(crate::codec::to_value(&exchange)?, before);
        let saved = store
            .load_exchange(&exchange.id)?
            .context("missing exchange")?;
        assert_eq!(saved.state(), crate::exchange::ExchangeState::Running);
        assert_eq!(saved.execution_started_at_ms(), Some(30));
        assert!(saved.awaiting_input());
        assert_eq!(saved.metrics.activity_counts(), (0, 1));

        database.execute_batch("DROP TRIGGER refuse_entry;")?;
        exchange.commit_begin_finalization(ExchangeOutcome::Complete, 35, |staged, receipt| {
            store
                .save_finalization_entry(staged, &receipt.context("expected addressed transition")?)
        })?;
        let saved = store
            .load_exchange(&exchange.id)?
            .context("missing exchange")?;
        assert_eq!(saved.state(), crate::exchange::ExchangeState::Finalizing);
        assert_eq!(
            saved.finalization_outcome(),
            Some(ExchangeOutcome::Complete)
        );
        assert_eq!(saved.execution_started_at_ms(), None);
        assert!(!saved.awaiting_input());
        assert_eq!(saved.metrics.activity_counts(), (0, 0));
        assert_eq!(saved.duration_ms(), 25);
        Ok(())
    }

    #[test]
    fn addressed_final_checkpoint_is_atomic_with_background_occupancy_and_inputs() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        if store.uses_event_history() {
            return verify_indexed_final_checkpoint_rollback(&mut store);
        }
        store.save_session(&super::super::test::session("session", "D:/work"))?;
        store.save_agent_run(&crate::agent::Agent::primary("session", 0))?;
        let mut exchange = super::super::test::running_exchange("final");
        let address = crate::turn::test_support::address(&exchange, "native");
        exchange.start_turn(address.clone(), 30)?;
        for event in [
            ItemEvent::Started(ItemStart::CommandExecution(ToolDescriptor {
                name: "exec".into(),
                title: "Background tool".into(),
                semantics: Default::default(),
                arguments: InspectableArguments::new(serde_json::Value::Null),
            })),
            ItemEvent::Tool {
                event: ToolItemEvent::ExecutionStarted,
            },
            ItemEvent::Tool {
                event: ToolItemEvent::Output(forge_provider_api::TextUpdate::Append(
                    "output".into(),
                )),
            },
            ItemEvent::Tool {
                event: ToolItemEvent::Backgrounded,
            },
        ] {
            exchange.observe_event(
                &crate::turn::test_support::item_event(&address, "tool", event),
                31,
            )?;
        }
        exchange.observe_event(
            &crate::turn::test_support::completed_event(
                &address,
                crate::turn::TurnOutcome::Completed {
                    stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                },
                32,
            ),
            32,
        )?;
        exchange.append_acknowledged_input(
            &address.scope,
            Some("pending".into()),
            Some(forge_provider_api::SubmissionId::try_from(
                "submission".to_owned(),
            )?),
            InputIntent::user_text("unconfirmed steer".into()),
            "unconfirmed steer".into(),
            33,
        )?;
        exchange.begin_finalization(ExchangeOutcome::Complete, 34)?;
        let turn_id = exchange.turn[0].id().to_owned();
        let active = crate::exchange::ExchangeMetrics::tool_blocker_id(&turn_id, "tool");
        exchange.observe_blocker(active, true, 35);
        store.save_exchange(&exchange)?;
        let checkpoint = CheckpointRecord {
            id: "checkpoint-final".into(),
            session_id: exchange.session_id.clone(),
            workspace: "D:/work".into(),
            head: "UNBORN".into(),
            tree: None,
            retained: None,
            file: Vec::new(),
            deleted: Vec::new(),
            checkout: Default::default(),
            excluded: Default::default(),
            created_at_ms: 36,
        };
        let database = super::super::test::raw_connection(root.path())?;
        database.execute_batch(
            "CREATE TRIGGER freeze_turn BEFORE UPDATE ON exchange_turn_header
             BEGIN SELECT RAISE(ABORT,'checkpoint rewrote terminal turn'); END;
             CREATE TRIGGER freeze_tool BEFORE UPDATE OF projection,execution ON tool_output_owner
             BEGIN SELECT RAISE(ABORT,'checkpoint rewrote background tool'); END;
             CREATE TRIGGER reject_checkpoint BEFORE INSERT ON checkpoint_record
             BEGIN SELECT RAISE(ABORT,'checkpoint refused'); END;",
        )?;
        exchange.checkpoint_after = Some(checkpoint.id.clone());
        let mut commit = |staged: &Exchange, receipt: Option<CheckpointSettlement<'_>>| {
            store.save_final_checkpoint(
                &checkpoint,
                staged,
                None,
                None,
                &receipt.context("expected addressed settlement")?,
            )
        };
        let error = exchange
            .commit_finish(ExchangeOutcome::Complete, 36, &mut commit)
            .expect_err("checkpoint must fail");
        assert!(format!("{error:#}").contains("checkpoint refused"));
        assert_eq!(exchange.metrics.activity_counts(), (1, 1));
        assert_eq!(exchange.awaiting_inputs().count(), 1);
        let retained = |store: &SqliteStore| {
            store
                .load_exchange("final")
                .and_then(|row| row.context("missing exchange"))
        };
        let saved = retained(&store)?;
        assert_eq!(saved.state(), crate::exchange::ExchangeState::Finalizing);
        assert!(saved.checkpoint_after.is_none());
        assert_eq!(saved.metrics.activity_counts(), (1, 1));
        assert_eq!(saved.awaiting_inputs().count(), 1);
        assert!(store.load_checkpoint(&checkpoint.id)?.is_none());

        database.execute_batch("DROP TRIGGER reject_checkpoint;")?;
        exchange.commit_finish(ExchangeOutcome::Complete, 36, |staged, receipt| {
            store.save_final_checkpoint(
                &checkpoint,
                staged,
                None,
                None,
                &receipt.context("expected addressed settlement")?,
            )
        })?;
        let saved = retained(&store)?;
        assert!(saved.is_finished());
        assert_eq!(
            saved.checkpoint_after.as_deref(),
            Some(checkpoint.id.as_str())
        );
        assert_eq!(saved.metrics.activity_counts(), (0, 0));
        assert_eq!(saved.awaiting_inputs().count(), 0);
        assert_eq!(
            saved.input_node("pending").unwrap().consumption,
            InputConsumption::Unconfirmed
        );
        let (_, _, tool) = saved
            .running_tools()
            .next()
            .context("missing retained background tool")?;
        assert_eq!(tool.output.as_ref(), "output");
        Ok(())
    }

    fn verify_indexed_finalization_entry_rollback(store: &mut SqliteStore) -> Result<()> {
        use crate::exchange::ExchangeState;
        use crate::storage::test::execute_fixture_sql;

        let (mut exchange, address) = start_indexed_checkpoint_exchange(store, "finalizing")?;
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

        let (mut exchange, address) = start_indexed_checkpoint_exchange(store, "final")?;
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
                 FROM session_event WHERE exchange_id='final' AND kind='exchange_clock_changed'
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
        id: &str,
    ) -> Result<(Exchange, crate::provider::TurnAddress)> {
        use crate::storage::test::{running_exchange, seed_checkpoint_turn_start, session};

        store.save_session(&session("session", "D:/work"))?;
        let mut exchange = running_exchange(id);
        store.save_event_exchange_opening(&exchange)?;
        let address = crate::turn::test_support::address(&exchange, "native");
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
