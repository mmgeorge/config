use crate::exchange::{Exchange, TerminalTurn};
use crate::turn::TurnState;
use anyhow::{Context, Result, ensure};
use forge_provider_api::{CompletedTurn, TurnAddress};

use super::SqliteStore;

/// Result of resolving native terminal evidence under its durable original turn.
pub(crate) enum SettledTerminal {
    Unresolved,
    Duplicate,
    Committed { exchange_id: String },
}

impl SqliteStore {
    /// Commit the terminal facts and dependent rows before applying them to the live owner.
    pub(crate) fn save_terminal_turn(
        &mut self,
        exchange: &Exchange,
        terminal: &TerminalTurn,
        pending_message_ids: &[String],
    ) -> Result<()> {
        ensure!(
            terminal.turn.address.scope.exchange_id.as_str() == exchange.id,
            "terminal evidence belongs to another exchange"
        );
        let writer = self.connection.writer(&self.data_root)?;
        let pending = writer.pending(&exchange.session_id);
        writer.commit_borrowed(
            super::writer::WriteScope::Session(exchange.session_id.clone()),
            |transaction| {
                if matches!(
                    terminal.turn.completed.result().outcome(),
                    crate::turn::TurnOutcome::Completed { .. }
                ) {
                    super::event_store::retain_pending_steering(
                        transaction,
                        &terminal.turn.address.scope,
                        None,
                        pending.as_deref(),
                        pending_message_ids,
                        terminal.turn.completed.result().completed_at_ms(),
                    )?;
                    for id in pending_message_ids {
                        transaction.remove_pending(&exchange.session_id, id)?;
                    }
                }
                super::event_store::checklist::commit_checklist(transaction, exchange)?;
                super::event_store::usage::commit_resident_usage(transaction, exchange)?;
                super::event_store::commit_terminal(transaction, &exchange.session_id, terminal)?;
                Ok(())
            },
        )
    }

    /// Commit a retained historical receipt only when durable accounting and activity agree.
    pub(crate) fn save_retained_terminal_turn(
        &mut self,
        exchange: &Exchange,
        terminal: &TerminalTurn,
    ) -> Result<bool> {
        if terminal.turn.previous_state == TurnState::Running
            || !terminal.compactions.is_empty()
            || terminal.turn.streaming_messages().next().is_some()
        {
            return Ok(false);
        }
        ensure!(
            terminal.turn.address.scope.exchange_id.as_str() == exchange.id,
            "retained terminal belongs to another exchange"
        );
        let writer = self.connection.writer(&self.data_root)?;
        let committed = writer.commit_borrowed(
            super::writer::WriteScope::Session(exchange.session_id.clone()),
            |transaction| {
                super::event_store::commit_resident_retained_terminal(
                    transaction,
                    exchange,
                    terminal,
                )
            },
        )?;
        if committed {
            return Ok(true);
        }
        // A reconstructed projection can lack the original native receipt. Validate
        // a missed guard against the addressed saved row before treating it as a replay.
        Ok(matches!(
            self.commit_event_late_collection(exchange, terminal)?,
            SettledTerminal::Committed { .. }
        ))
    }

    /// Commit the first native receipt of a settled turn using its normalized records.
    pub(crate) fn save_settled_terminal_turn(
        &mut self,
        session_id: &str,
        address: &TurnAddress,
        completed: &CompletedTurn,
        now_ms: i64,
    ) -> Result<SettledTerminal> {
        if let Some(failure) = self.history_write_failure(session_id) {
            return Err(failure.into());
        }
        {
            let Some(exchange_id) = self.event_settled_turn_owner(session_id, address)? else {
                return Ok(SettledTerminal::Unresolved);
            };
            let exchange = self
                .load_event_exchange_metadata(&exchange_id)?
                .context("settled turn lost its exchange")?;
            let Some(terminal) = exchange.prepare_terminal_turn(address, completed, now_ms)? else {
                return Ok(
                    if self.settled_terminal_replay(session_id, address, completed)? {
                        SettledTerminal::Duplicate
                    } else {
                        SettledTerminal::Unresolved
                    },
                );
            };
            self.commit_event_late_collection(&exchange, &terminal)
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::session::SessionStore;
    use forge_provider_api::{
        InspectableArguments, ItemEvent, ItemStart, ProviderEvent, ToolDescriptor, ToolItemEvent,
        TurnEvent, TurnResult, TurnUsageReport, UsageReportId,
        turn::{TurnCompletionReason, TurnStarted},
    };

    fn start_fixture_turn(
        store: &mut SqliteStore,
        exchange: &mut Exchange,
        address: &TurnAddress,
    ) -> Result<()> {
        {
            store.save_event_exchange_opening(exchange)?;
            super::super::test::seed_event_turn_request(store, &address.scope, 9)?;
            let evidence = ProviderEvent::Turn {
                thread_id: address.thread_id.clone(),
                turn_id: address.turn_id.clone(),
                event: TurnEvent::Started(TurnStarted::new(10)),
            };
            let start = exchange
                .observe_provider_evidence(
                    &address.scope.clone().into(),
                    &evidence,
                    10,
                    Vec::new(),
                )?
                .turn_start
                .context("fixture native start")?;
            assert!(store.save_native_turn_start(exchange, &start, &[])?);
        }
        Ok(())
    }

    fn admit_fixture_message(
        store: &mut SqliteStore,
        exchange: &mut Exchange,
        address: &TurnAddress,
    ) -> Result<()> {
        let message = crate::turn::test_support::message(address, "prose", None, "partial answer");
        {
            let crate::provider::events::HarnessEvent::Native { event, .. } = message else {
                unreachable!("fixture carries native message evidence");
            };
            let update = exchange
                .observe_provider_evidence(&address.scope.clone().into(), &event, 11, Vec::new())?
                .message
                .context("fixture message admission")?;
            let transaction = store.connection_mut().transaction()?;
            super::super::event_store::commit_message(&transaction, exchange, 11, &update)?;
            transaction.commit()?;
        }
        Ok(())
    }

    fn admit_fixture_tool(
        store: &mut SqliteStore,
        exchange: &mut Exchange,
        address: &TurnAddress,
        title: &str,
    ) -> Result<()> {
        for item in [
            ItemEvent::Started(ItemStart::CommandExecution(ToolDescriptor {
                name: "exec".into(),
                title: title.into(),
                semantics: Default::default(),
                arguments: InspectableArguments::new(serde_json::Value::Null),
            })),
            ItemEvent::Tool {
                event: ToolItemEvent::ExecutionStarted,
            },
        ] {
            let native = crate::turn::test_support::item_event(address, "tool", item);
            {
                let crate::provider::events::HarnessEvent::Native { event, .. } = native else {
                    unreachable!("fixture carries native tool evidence");
                };
                let lifecycle = exchange
                    .observe_provider_evidence(
                        &address.scope.clone().into(),
                        &event,
                        12,
                        Vec::new(),
                    )?
                    .tool_lifecycle
                    .context("fixture tool lifecycle")?;
                if lifecycle.updates_existing_tool() {
                    store.save_tool_lifecycle(exchange, &lifecycle)?;
                } else {
                    assert!(store.save_addressed_item_admission(
                        exchange,
                        None,
                        Some(&lifecycle)
                    )?);
                }
            }
        }
        Ok(())
    }

    #[test]
    fn terminal_turn_commits_reports_messages_and_tools_atomically() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        store.save_session(&super::super::test::session("session", "D:/work"))?;
        store.save_agent_run(&crate::agent::Agent::primary("session", 0))?;
        let mut exchange = super::super::test::running_exchange("1");
        let address = crate::storage::test::indexed_turn_address(&exchange, "1");

        start_fixture_turn(&mut store, &mut exchange, &address)?;
        let now = std::time::Instant::now();
        exchange.turn[0].model_activity =
            Some(crate::exchange::model_activity::ModelActivity::new(
                now - std::time::Duration::from_secs(2),
            ));
        admit_fixture_message(&mut store, &mut exchange, &address)?;
        admit_fixture_tool(&mut store, &mut exchange, &address, "Foreground tool")?;
        let compaction = crate::provider::Compaction {
            id: "running-compaction".into(),
            thread_id: address.thread_id.as_str().into(),
            state: crate::provider::CompactionState::Running,
            manual: false,
            started_at_ms: Some(16),
            completed_at_ms: None,
            result: Default::default(),
        };
        let mut other_thread = compaction.clone();
        {
            let saved = store.retain_active_exchange_compaction(
                &exchange.session_id,
                &exchange,
                &compaction,
                16,
                Some(&address),
            )?;
            assert!(
                exchange
                    .project_retained_compaction_edit(&saved.node, &saved.predecessor)?
                    .is_some()
            );
            store.save_session(&super::super::test::session("other", "D:/work"))?;
            let mut other = super::super::test::running_exchange("2");
            other.session_id = "other".into();
            other.agent_id = crate::session::HarnessSession::primary_agent_id(&other.session_id);
            let other_address = crate::storage::test::indexed_turn_address(&other, "2");
            start_fixture_turn(&mut store, &mut other, &other_address)?;
            other_thread.thread_id = other_address.thread_id.as_str().into();
            store.retain_active_exchange_compaction(
                &other.session_id,
                &other,
                &other_thread,
                16,
                Some(&other_address),
            )?;
        }
        let result = TurnResult::new(
            crate::turn::TurnOutcome::Completed {
                stop_reason: TurnCompletionReason::Normal,
            },
            18,
            Some(7),
            Vec::new(),
            vec![TurnUsageReport::accounting(
                UsageReportId::new("final")?,
                18,
                Some(forge_provider_api::usage::TokenUsage {
                    output: Some(100),
                    ..Default::default()
                }),
                Some(7),
            )?],
            None,
        )?;
        let completed = crate::provider::test_support::completed_turn(
            address.scope.clone(),
            result.with_native_tool_waits(Some(vec![(
                std::time::Instant::now() - std::time::Duration::from_secs(1),
                std::time::Instant::now() - std::time::Duration::from_millis(500),
            )])),
        )?;
        let preserving = exchange
            .prepare_terminal_turn(&address, &completed, 20)?
            .expect("terminal evidence changes the turn");
        assert!(preserving.compactions.is_empty());
        let terminal = exchange
            .prepare_terminal_turn_with_compactions(
                &address,
                &completed,
                20,
                crate::exchange::TerminalCompactionPolicy::UnconfirmThread { observed_at_ms: 15 },
            )?
            .expect("terminal evidence changes the turn");
        assert_eq!(terminal.usage.records().count(), 1);
        assert_eq!(terminal.tool_finishes.len(), 1);
        assert_eq!(terminal.turn.streaming_messages().count(), 1);
        assert_eq!(terminal.compactions.len(), 1);
        let turn_id = address.scope.turn_id.as_str();
        let before = terminal_rows(&store, turn_id)?;
        assert_eq!(before.turn.state, 1);
        assert_eq!(before.turn.finished_at_ms, None);
        assert_eq!(before.turn.usage_report_count, 0);
        assert_eq!(before.turn.native_model_active_ms, None);
        assert_eq!(before.message_state, 0);
        assert_eq!(before.tool_outcome, None);
        assert_eq!(before.compaction, (0, None));

        let writer = store.connection.writer(&store.data_root)?.clone();
        writer.lease()?.connection().execute_batch(
            "CREATE TEMP TRIGGER reject_terminal_exchange BEFORE UPDATE OF observed_elapsed_ms ON exchange
             WHEN OLD.id = 1
             BEGIN SELECT RAISE(ABORT, 'terminal exchange rejected'); END;",
        )?;
        let error = store
            .save_terminal_turn(&exchange, &terminal, &[])
            .unwrap_err();
        assert!(
            format!("{error:#}").contains("terminal exchange rejected"),
            "{error:#}"
        );
        assert_eq!(terminal_rows(&store, turn_id)?, before);
        assert!(exchange.can_apply_terminal_turn(&terminal));
        writer
            .lease()?
            .connection()
            .execute_batch("DROP TRIGGER reject_terminal_exchange")?;

        store.save_terminal_turn(&exchange, &terminal, &[])?;
        exchange.apply_terminal_turn(&terminal);
        let retained = terminal_rows(&store, turn_id)?;
        assert_eq!(retained.turn.state, 2);
        assert_eq!(retained.turn.finished_at_ms, Some(18));
        assert_eq!(retained.turn.native_completed_at_ms, Some(18));
        assert_eq!(retained.turn.reported_duration_ms, Some(7));
        assert_eq!(retained.turn.usage_report_count, 1);
        assert!(terminal.estimated_model_active_ms >= 2_000);
        assert_eq!(
            retained.turn.estimated_model_active_ms,
            terminal.estimated_model_active_ms
        );
        assert!(
            terminal
                .native_model_active_ms
                .is_some_and(|ms| ms < terminal.estimated_model_active_ms)
        );
        assert_eq!(
            retained.turn.native_model_active_ms,
            terminal.native_model_active_ms
        );
        assert_eq!(retained.message_state, 1);
        assert!(retained.tool_outcome.is_some());
        assert_eq!(retained.compaction, (3, Some(16)));

        let (other_state, other_finished): (i64, Option<i64>) = store.connection().query_row(
            "SELECT state, completed_at_ms FROM compaction WHERE session_id = 'other'",
            [],
            |row| Ok((row.get(0)?, row.get(1)?)),
        )?;
        assert_eq!((other_state, other_finished), (0, None));
        assert!(
            exchange
                .prepare_terminal_turn(&address, &completed, 21)?
                .is_none()
        );
        exchange.finish(crate::exchange::ExchangeOutcome::Complete, 22)?;
        store.save_event_exchange_close(&exchange)?;
        let saved_native: Option<u64> = store.connection().query_row(
            "SELECT native_model_active_ms FROM exchange_summary WHERE exchange_id = ?1",
            [&exchange.id],
            |row| row.get(0),
        )?;
        assert_eq!(saved_native, terminal.native_model_active_ms);
        let reopened = store
            .load_exchange(&exchange.id)?
            .context("missing settled exchange")?;
        assert_eq!(
            reopened.model_throughput_measurement(),
            (Some(100), terminal.estimated_model_active_ms)
        );
        remove_fixture_source(&store, &exchange.id)?;
        assert!(store.settled_terminal_replay(&exchange.session_id, &address, &completed)?);
        Ok(())
    }

    #[test]
    fn resident_late_terminal_commits_final_usage_and_summary_without_reads() -> Result<()> {
        assert_resident_late_terminal(None, 9)?;
        assert_resident_late_terminal(Some(11), 11)
    }

    fn assert_resident_late_terminal(
        reported_duration_ms: Option<u64>,
        expected_duration_ms: i64,
    ) -> Result<()> {
        use rusqlite::hooks::{AuthAction, AuthContext, Authorization};

        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        store.save_session(&super::super::test::session("session", "D:/work"))?;
        store.save_agent_run(&crate::agent::Agent::primary("session", 0))?;
        let mut exchange = super::super::test::running_exchange("1");
        let address = crate::storage::test::indexed_turn_address(&exchange, "1");
        start_fixture_turn(&mut store, &mut exchange, &address)?;
        admit_fixture_tool(&mut store, &mut exchange, &address, "Settled tool")?;
        let prior_usage = TurnUsageReport::accounting(
            UsageReportId::new("prior")?,
            13,
            Some(forge_provider_api::usage::TokenUsage {
                input: Some(4),
                output: Some(3),
                ..Default::default()
            }),
            Some(3),
        )?;
        let mutation = exchange
            .metrics
            .prepare_usage_report(&address, &prior_usage)?
            .context("prior usage accounts for measured time")?;
        assert!(exchange.project_usage(mutation, 3));
        exchange.cancellation_requested = true;
        exchange.commit_stop(14, |stopped, edits| {
            store.save_event_stopped_exchange(stopped, edits, &[], false)
        })?;
        let result = TurnResult::new(
            crate::turn::TurnOutcome::Interrupted,
            16,
            reported_duration_ms,
            Vec::new(),
            vec![TurnUsageReport::accounting(
                UsageReportId::new("final")?,
                16,
                Some(forge_provider_api::usage::TokenUsage {
                    input: Some(14),
                    output: Some(5),
                    ..Default::default()
                }),
                Some(6),
            )?],
            Some(forge_provider_api::CheckpointId::new("late-boundary")?),
        )?;
        let received =
            crate::provider::test_support::completed_turn(address.scope.clone(), result)?;
        let terminal = exchange
            .prepare_terminal_turn(&address, &received, 18)?
            .context("first resident native receipt")?;

        fn deny_reads(context: AuthContext<'_>) -> Authorization {
            if matches!(context.action, AuthAction::Select) {
                Authorization::Deny
            } else {
                Authorization::Allow
            }
        }
        let writer = crate::storage::writer::HistoryWriter::for_root(&store.data_root)?;
        let writer_connection = writer.connection()?;
        writer_connection.execute_batch(
            "CREATE TEMP TABLE rejected_late_usage (receipt TEXT NOT NULL);
             CREATE TEMP TRIGGER reject_late_usage BEFORE UPDATE OF usage_reports_json ON main.turn
             BEGIN INSERT INTO rejected_late_usage VALUES (NULL); END;",
        )?;
        writer_connection.flush_prepared_statement_cache();
        writer_connection.authorizer(Some(deny_reads))?;
        drop(writer_connection);
        store.connection().flush_prepared_statement_cache();
        store.connection().authorizer(Some(deny_reads))?;

        let observer = crate::storage::test::raw_connection(root.path())?;
        let turn = || -> rusqlite::Result<(Option<i64>, i64, Option<String>, i64)> {
            observer.query_row(
                "SELECT native_completed_at_ms, reported_duration_ms, provider_boundary_id,
                        (SELECT count(*) FROM json_each(usage_reports_json))
                 FROM turn WHERE id = 1",
                [],
                |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?, row.get(3)?)),
            )
        };
        let summary = || -> rusqlite::Result<(i64, i64, Option<i64>, i64, i64)> {
            observer.query_row(
                "SELECT token_input_count, token_output_count, response_token_output_count,
                        response_duration_ms, tool_count
                 FROM exchange_summary WHERE exchange_id = 1",
                [],
                |row| {
                    Ok((
                        row.get(0)?,
                        row.get(1)?,
                        row.get(2)?,
                        row.get(3)?,
                        row.get(4)?,
                    ))
                },
            )
        };
        assert_eq!(turn()?, (None, 3, None, 1));
        assert_eq!(summary()?, (4, 3, None, 3, 1));
        let failure = store
            .save_retained_terminal_turn(&exchange, &terminal)
            .err()
            .context("fixture must reject final usage after staging the native receipt")?;
        assert!(format!("{failure:#}").contains("rejected_late_usage.receipt"));
        assert_eq!(turn()?, (None, 3, None, 1));
        assert_eq!(summary()?, (4, 3, None, 3, 1));
        assert!(exchange.can_apply_terminal_turn(&terminal));

        writer
            .connection()?
            .execute_batch("DROP TRIGGER reject_late_usage")?;
        assert!(store.save_retained_terminal_turn(&exchange, &terminal)?);
        assert_eq!(
            turn()?,
            (
                Some(16),
                expected_duration_ms,
                Some("late-boundary".into()),
                2
            )
        );
        assert_eq!(summary()?, (18, 8, None, expected_duration_ms, 1));
        exchange.apply_terminal_turn(&terminal);
        assert_eq!(
            exchange.metrics.reported_response_ms,
            Some(u64::try_from(expected_duration_ms)?)
        );
        assert_eq!(
            exchange.turn[0].duration_ms(),
            Some(u64::try_from(expected_duration_ms)?)
        );
        assert!(
            exchange
                .prepare_terminal_turn(&address, &received, 19)?
                .is_none()
        );
        Ok(())
    }

    #[test]
    fn first_settled_terminal_receipt_commits_without_the_source_chain() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        store.save_session(&super::super::test::session("session", "D:/work"))?;
        store.save_agent_run(&crate::agent::Agent::primary("session", 0))?;
        let mut exchange = super::super::test::running_exchange("1");
        let address = crate::storage::test::indexed_turn_address(&exchange, "1");

        start_fixture_turn(&mut store, &mut exchange, &address)?;
        {
            admit_fixture_message(&mut store, &mut exchange, &address)?;
        }
        admit_fixture_tool(&mut store, &mut exchange, &address, "Settled tool")?;
        exchange.cancellation_requested = true;
        exchange.commit_stop(14, |stopped, edits| {
            store.save_event_stopped_exchange(stopped, edits, &[], false)
        })?;

        let completed = |at| -> Result<CompletedTurn> {
            let result = TurnResult::new(
                crate::turn::TurnOutcome::Interrupted,
                at,
                Some(6),
                Vec::new(),
                vec![TurnUsageReport::timing(UsageReportId::new("final")?, at, 6)],
                Some(forge_provider_api::CheckpointId::new("retained-boundary")?),
            )?;
            Ok(crate::provider::test_support::completed_turn(
                address.scope.clone(),
                result,
            )?)
        };
        let received = completed(16)?;
        let turn_id = address.scope.turn_id.as_str();
        let before = retained_turn(&store, turn_id)?;
        let original_tool = retained_tool(&store, turn_id)?;
        assert_eq!(before.state, 4);
        assert_eq!(before.finished_at_ms, Some(14));
        assert_eq!(before.interruption_cause.as_deref(), Some("stopped"));
        assert_eq!(before.native_completed_at_ms, None);
        assert_eq!(before.usage_report_count, 0);
        assert_eq!(original_tool.0, Some(4));

        remove_fixture_source(&store, &exchange.id)?;
        assert!(store.load_exchange(&exchange.id).is_err());

        store.connection().execute_batch(
            "CREATE TRIGGER reject_late_usage BEFORE UPDATE OF usage_reports_json ON turn
             WHEN OLD.id = 1
             BEGIN SELECT RAISE(ABORT, 'late usage rejected'); END;",
        )?;
        let failure = store
            .save_settled_terminal_turn(&exchange.session_id, &address, &received, 18)
            .err()
            .context("late usage trigger must fail")?;
        assert!(format!("{failure:#}").contains("late usage rejected"));
        assert_eq!(retained_turn(&store, turn_id)?, before);
        assert_eq!(retained_tool(&store, turn_id)?, original_tool);
        assert!(!store.settled_terminal_replay(&exchange.session_id, &address, &received)?);
        store
            .connection()
            .execute_batch("DROP TRIGGER reject_late_usage")?;

        assert!(matches!(
            store.save_settled_terminal_turn(&exchange.session_id, &address, &received, 18)?,
            SettledTerminal::Committed { exchange_id } if exchange_id == exchange.id
        ));
        let committed = retained_turn(&store, turn_id)?;
        assert_eq!(committed.state, before.state);
        assert_eq!(committed.finished_at_ms, before.finished_at_ms);
        assert_eq!(committed.interruption_cause, before.interruption_cause);
        assert_eq!(committed.native_completed_at_ms, Some(16));
        assert_eq!(committed.reported_duration_ms, Some(6));
        assert_eq!(
            committed.provider_boundary_id.as_deref(),
            Some("retained-boundary")
        );
        assert_eq!(committed.usage_report_count, 1);
        assert_eq!(retained_tool(&store, turn_id)?, original_tool);

        assert!(matches!(
            store.save_settled_terminal_turn(&exchange.session_id, &address, &received, 19)?,
            SettledTerminal::Duplicate
        ));
        assert!(
            store
                .save_settled_terminal_turn(&exchange.session_id, &address, &completed(17)?, 19)
                .is_err()
        );
        for (field, late_value) in [
            ("final_usage", serde_json::json!([])),
            (
                "covered_inputs",
                serde_json::json!([{
                    "submission_id": "unrelated-input", "attempt_id": "unrelated-attempt",
                }]),
            ),
            ("reported_duration_ms", serde_json::Value::Null),
        ] {
            let mut changed = serde_json::to_value(&received)?;
            changed["result"][field] = late_value;
            let conflict: CompletedTurn = serde_json::from_value(changed)?;
            let error = store
                .settled_terminal_replay(&exchange.session_id, &address, &conflict)
                .expect_err("an evicted receipt must retain all its original facts");
            assert!(format!("{error:#}").contains("collected turn result cannot change"));
            assert!(
                store
                    .save_settled_terminal_turn(&exchange.session_id, &address, &conflict, 19)
                    .is_err()
            );
        }
        assert_eq!(retained_turn(&store, turn_id)?, committed);
        assert_eq!(retained_tool(&store, turn_id)?, original_tool);
        Ok(())
    }

    #[test]
    fn evicted_late_receipt_refreshes_collapsed_usage_without_tool_edits() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        store.save_session(&super::super::test::session("session", "D:/work"))?;
        store.save_agent_run(&crate::agent::Agent::primary("session", 0))?;
        let mut exchange = super::super::test::running_exchange("1");
        let address = crate::storage::test::indexed_turn_address(&exchange, "1");
        start_fixture_turn(&mut store, &mut exchange, &address)?;
        exchange.cancellation_requested = true;
        exchange.commit_stop(14, |stopped, edits| {
            store.save_event_stopped_exchange(stopped, edits, &[], false)
        })?;
        drop(exchange);
        let summary = |store: &SqliteStore| -> rusqlite::Result<_> {
            store.connection().query_row(
                "SELECT token_input_count, token_output_count, response_token_output_count,
                        response_duration_ms, tool_count
                 FROM exchange_summary WHERE exchange_id = 1",
                [],
                |row| {
                    Ok((
                        row.get::<_, Option<u64>>(0)?,
                        row.get::<_, Option<u64>>(1)?,
                        row.get::<_, Option<u64>>(2)?,
                        row.get::<_, Option<u64>>(3)?,
                        row.get::<_, u64>(4)?,
                    ))
                },
            )
        };
        let before = summary(&store)?;
        assert_eq!(before.3, None);
        assert_eq!(before.4, 0);
        let result = TurnResult::new(
            crate::turn::TurnOutcome::Interrupted,
            16,
            Some(6),
            Vec::new(),
            vec![TurnUsageReport::accounting(
                UsageReportId::new("final")?,
                16,
                Some(forge_provider_api::usage::TokenUsage {
                    input: Some(14),
                    output: Some(5),
                    ..Default::default()
                }),
                None,
            )?],
            None,
        )?;
        let received =
            crate::provider::test_support::completed_turn(address.scope.clone(), result)?;
        assert!(matches!(
            store.save_settled_terminal_turn("session", &address, &received, 18)?,
            SettledTerminal::Committed { .. }
        ));
        assert_eq!(summary(&store)?, (Some(14), Some(5), None, Some(6), 0));
        assert!(store.settled_terminal_replay("session", &address, &received)?);
        assert!(matches!(
            store.save_settled_terminal_turn("session", &address, &received, 19)?,
            SettledTerminal::Duplicate
        ));
        assert_eq!(summary(&store)?, (Some(14), Some(5), None, Some(6), 0));
        Ok(())
    }

    #[derive(Debug, Eq, PartialEq)]
    struct TerminalRows {
        turn: RetainedTurn,
        message_state: i64,
        tool_outcome: Option<i64>,
        compaction: (i64, Option<i64>),
    }

    #[derive(Debug, Eq, PartialEq)]
    struct RetainedTurn {
        state: i64,
        finished_at_ms: Option<i64>,
        native_completed_at_ms: Option<i64>,
        reported_duration_ms: Option<i64>,
        provider_boundary_id: Option<String>,
        interruption_cause: Option<String>,
        usage_report_count: i64,
        estimated_model_active_ms: u64,
        native_model_active_ms: Option<u64>,
    }

    fn terminal_rows(store: &SqliteStore, turn_id: &str) -> Result<TerminalRows> {
        let message_state = store.connection().query_row(
            "SELECT state FROM exchange_text WHERE turn_id = ?1 AND native_item_id = 'prose'",
            [turn_id],
            |row| row.get(0),
        )?;
        let compaction = store.connection().query_row(
            "SELECT state, completed_at_ms FROM compaction WHERE turn_id = ?1",
            [turn_id],
            |row| Ok((row.get(0)?, row.get(1)?)),
        )?;
        Ok(TerminalRows {
            turn: retained_turn(store, turn_id)?,
            message_state,
            tool_outcome: retained_tool(store, turn_id)?.0,
            compaction,
        })
    }

    fn retained_turn(store: &SqliteStore, turn_id: &str) -> Result<RetainedTurn> {
        Ok(store.connection().query_row(
            "SELECT state, finished_at_ms, native_completed_at_ms, reported_duration_ms,
                    provider_boundary_id, interruption_cause,
                    (SELECT count(*) FROM json_each(usage_reports_json)), estimated_model_active_ms,
                    native_model_active_ms
             FROM turn WHERE id = ?1",
            [turn_id],
            |row| {
                Ok(RetainedTurn {
                    state: row.get(0)?,
                    finished_at_ms: row.get(1)?,
                    native_completed_at_ms: row.get(2)?,
                    reported_duration_ms: row.get(3)?,
                    provider_boundary_id: row.get(4)?,
                    interruption_cause: row.get(5)?,
                    usage_report_count: row.get(6)?,
                    estimated_model_active_ms: row.get(7)?,
                    native_model_active_ms: row.get(8)?,
                })
            },
        )?)
    }

    fn retained_tool(store: &SqliteStore, turn_id: &str) -> Result<(Option<i64>, Option<i64>)> {
        Ok(store.connection().query_row(
            "SELECT outcome, completed_at_ms FROM tool_call WHERE turn_id = ?1 AND item_id = 'tool'",
            [turn_id],
            |row| Ok((row.get(0)?, row.get(1)?)),
        )?)
    }

    fn remove_fixture_source(store: &SqliteStore, exchange_id: &str) -> Result<()> {
        let changed = store.connection().execute(
            "UPDATE exchange_text SET body = NULL, text_end_byte = 1 WHERE exchange_id = ?1",
            [exchange_id],
        )?;
        assert!(changed > 0);
        Ok(())
    }
}
