use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, TransactionBehavior, named_params, params};

use crate::checkpoint::CheckpointRecord;
use crate::exchange::{CheckpointSettlement, Exchange, InputConsumption};

use super::{SqliteStore, encode, tool_output};

enum ExchangeSettlementWrite<'a> {
    Begin,
    Managed,
    Checkpoint { previous_before: Option<&'a str>, previous_after: Option<&'a str> },
}

impl SqliteStore {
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
            &transaction, exchange, settlement, ExchangeSettlementWrite::Begin,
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
            &transaction, exchange, settlement,
            ExchangeSettlementWrite::Checkpoint { previous_before, previous_after },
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
    ensure!(exchange.is_finished(), "managed settlement requires a terminal exchange");
    verify_native_predecessor(connection, exchange)?;
    write_exchange_settlement(connection, exchange, settlement, ExchangeSettlementWrite::Managed)?;
    settle_inputs(connection, exchange, settlement)?;
    tool_output::settle_exchange_activity(connection, exchange, settlement)
}

fn verify_native_predecessor(connection: &Connection, exchange: &Exchange) -> Result<()> {
    let terminal = exchange.turn.last().context("exchange settlement has no native turn")?;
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
            false, exchange.checkpoint_before.as_deref(), exchange.checkpoint_after.as_deref(),
        ),
        ExchangeSettlementWrite::Checkpoint { previous_before, previous_after } => (
            true, previous_before, previous_after,
        ),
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
    ensure!(updated == 1, "exchange settlement lost its durable phase predecessor");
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
        let updated = statement.execute(params![exchange.id, id, encode(previous)?, unconfirmed])?;
        ensure!(updated == 1, "checkpoint input changed its durable consumption evidence");
    }
    let updated = connection.execute(
        "UPDATE exchange_source_order SET revision=revision+1 WHERE exchange_id=?1",
        [&exchange.id],
    )?;
    ensure!(updated == 1, "checkpoint inputs lost their durable source owner");
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::exchange::{ExchangeOutcome, InputIntent};
    use crate::session::SessionStore;
    use forge_provider_api::{InspectableArguments, ItemEvent, ItemStart, ToolDescriptor, ToolItemEvent};

    #[test]
    fn addressed_finalization_entry_restores_clock_and_phase_on_write_failure() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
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
        let error = exchange.commit_begin_finalization(ExchangeOutcome::Complete, 35, |staged, receipt| {
            store.save_finalization_entry(staged, &receipt.context("expected addressed transition")?)
        }).expect_err("the timing write must fail");
        assert!(format!("{error:#}").contains("timing transition refused"));
        assert_eq!(crate::codec::to_value(&exchange)?, before);
        let saved = store.load_exchange(&exchange.id)?.context("missing exchange")?;
        assert_eq!(saved.state(), crate::exchange::ExchangeState::Running);
        assert_eq!(saved.execution_started_at_ms(), Some(30));
        assert!(saved.awaiting_input());
        assert_eq!(saved.metrics.activity_counts(), (0, 1));

        database.execute_batch("DROP TRIGGER refuse_entry;")?;
        exchange.commit_begin_finalization(ExchangeOutcome::Complete, 35, |staged, receipt| {
            store.save_finalization_entry(staged, &receipt.context("expected addressed transition")?)
        })?;
        let saved = store.load_exchange(&exchange.id)?.context("missing exchange")?;
        assert_eq!(saved.state(), crate::exchange::ExchangeState::Finalizing);
        assert_eq!(saved.finalization_outcome(), Some(ExchangeOutcome::Complete));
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
            ItemEvent::Tool { event: ToolItemEvent::ExecutionStarted },
            ItemEvent::Tool {
                event: ToolItemEvent::Output(forge_provider_api::TextUpdate::Append("output".into())),
            },
            ItemEvent::Tool { event: ToolItemEvent::Backgrounded },
        ] {
            exchange.observe_event(&crate::turn::test_support::item_event(&address, "tool", event), 31)?;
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
            Some(forge_provider_api::SubmissionId::try_from("submission".to_owned())?),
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
                &checkpoint, staged, None, None, &receipt.context("expected addressed settlement")?,
            )
        };
        let error = exchange.commit_finish(ExchangeOutcome::Complete, 36, &mut commit)
            .expect_err("checkpoint must fail");
        assert!(format!("{error:#}").contains("checkpoint refused"));
        assert_eq!(exchange.metrics.activity_counts(), (1, 1));
        assert_eq!(exchange.awaiting_inputs().count(), 1);
        let retained = |store: &SqliteStore| store.load_exchange("final").and_then(|row| row.context("missing exchange"));
        let saved = retained(&store)?;
        assert_eq!(saved.state(), crate::exchange::ExchangeState::Finalizing);
        assert!(saved.checkpoint_after.is_none());
        assert_eq!(saved.metrics.activity_counts(), (1, 1));
        assert_eq!(saved.awaiting_inputs().count(), 1);
        assert!(store.load_checkpoint(&checkpoint.id)?.is_none());

        database.execute_batch("DROP TRIGGER reject_checkpoint;")?;
        exchange.commit_finish(ExchangeOutcome::Complete, 36, |staged, receipt| {
            store.save_final_checkpoint(
                &checkpoint, staged, None, None, &receipt.context("expected addressed settlement")?,
            )
        })?;
        let saved = retained(&store)?;
        assert!(saved.is_finished());
        assert_eq!(saved.checkpoint_after.as_deref(), Some(checkpoint.id.as_str()));
        assert_eq!(saved.metrics.activity_counts(), (0, 0));
        assert_eq!(saved.awaiting_inputs().count(), 0);
        assert_eq!(saved.input_node("pending").unwrap().consumption, InputConsumption::Unconfirmed);
        let (_, _, tool) = saved.running_tools().next().context("missing retained background tool")?;
        assert_eq!(tool.output.as_ref(), "output");
        Ok(())
    }
}
