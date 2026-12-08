use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, TransactionBehavior, params};

use crate::exchange::{Exchange, TerminalTurn, ToolClock, UsageCompletion};
use crate::turn::{MessageKind, Turn, TurnCompletion, TurnState};
use forge_provider_api::{CompletedTurn, MessageClassification, TurnAddress};

use super::{SqliteStore, history_compaction, history_turn_metadata, history_usage, tool_output};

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
    ) -> Result<()> {
        ensure!(
            terminal.turn.address.scope.exchange_id.as_str() == exchange.id,
            "terminal evidence belongs to another exchange"
        );
        self.settle_write_behind();
        if let Some(failure) = self.write_behind_failure(&exchange.session_id) {
            return Err(failure.into());
        }
        let writer = self.connection.writer(&self.data_root)?.clone();
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        super::event_store::commit_terminal(&transaction, &exchange.session_id, terminal)?;
        super::event_store::capture_terminal_timeline(
            &transaction,
            &self.objects,
            &exchange.session_id,
            &exchange.id,
            terminal.turn.address.scope.turn_id.as_str(),
            terminal.turn.completed.result().completed_at_ms(),
        )?;
        transaction.commit()?;
        writer.publish_commit();
        return Ok(());
    }

    /// Commit a retained historical receipt only when durable accounting and activity agree.
    pub(crate) fn save_retained_terminal_turn(
        &mut self,
        session_id: &str,
        exchange_id: &str,
        terminal: &TerminalTurn,
        now_ms: i64,
    ) -> Result<bool> {
        if terminal.turn.previous_state == TurnState::Running
            || !terminal.compactions.is_empty()
            || !terminal.tool_finishes.is_empty()
            || !terminal.tool_blockers.is_empty()
            || terminal.turn.streaming_messages().next().is_some()
        {
            return Ok(false);
        }
        {
            ensure!(
                terminal.turn.address.scope.exchange_id.as_str() == exchange_id,
                "retained terminal belongs to another exchange"
            );
            self.settle_write_behind();
            if let Some(failure) = self.write_behind_failure(session_id) {
                return Err(failure.into());
            }
            return Ok(matches!(
                self.commit_event_late_collection(session_id, terminal)?,
                SettledTerminal::Committed { .. }
            ));
        }
    }

    /// Commit the first native receipt of a settled turn using its normalized records.
    pub(crate) fn save_settled_terminal_turn(
        &mut self,
        session_id: &str,
        address: &TurnAddress,
        completed: &CompletedTurn,
        now_ms: i64,
    ) -> Result<SettledTerminal> {
        self.settle_write_behind();
        if let Some(failure) = self.write_behind_failure(session_id) {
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
                return Ok(SettledTerminal::Duplicate);
            };
            return self.commit_event_late_collection(session_id, &terminal);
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
            assert!(store.save_native_turn_start(exchange, &start)?);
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
            vec![TurnUsageReport::timing(UsageReportId::new("final")?, 18, 7)],
            None,
        )?;
        let completed =
            crate::provider::test_support::completed_turn(address.scope.clone(), result)?;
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
        let before = serde_json::to_value(&exchange)?;

        store.connection().execute_batch({
            "CREATE TEMP TRIGGER terminal_header_failure BEFORE INSERT ON session_event
             WHEN NEW.kind = 'turn_finished'
             BEGIN SELECT RAISE(ABORT,'terminal header rejected'); END;"
        })?;
        let error = store.save_terminal_turn(&exchange, &terminal).unwrap_err();
        assert!(
            format!("{error:#}").contains("terminal header rejected"),
            "{error:#}"
        );
        let restored = store
            .load_exchange(&exchange.id)?
            .expect("durable exchange");
        assert!(
            restored
                .compactions()
                .all(|row| row.state == crate::provider::CompactionState::Running)
        );
        assert_eq!(serde_json::to_value(restored)?, before);
        assert!(exchange.can_apply_terminal_turn(&terminal));

        store.connection().execute_batch({
            "DROP TRIGGER terminal_header_failure;
             CREATE TEMP TRIGGER forbid_terminal_header_rewrite BEFORE UPDATE ON session_event
             WHEN OLD.kind = 'exchange_opened'
             BEGIN SELECT RAISE(ABORT,'terminal rewrote whole history'); END;"
        })?;
        store.save_terminal_turn(&exchange, &terminal)?;
        exchange.apply_terminal_turn(&terminal);
        let restored = store
            .load_exchange(&exchange.id)?
            .expect("durable exchange");
        let mut compactions = restored
            .compactions()
            .map(|row| (row.state, row.completed_at_ms))
            .collect::<Vec<_>>();
        {
            let unrelated = store.load_exchange("2")?.context("unrelated exchange")?;
            compactions.extend(
                unrelated
                    .compactions()
                    .map(|row| (row.state, row.completed_at_ms)),
            );
        }
        assert_eq!(
            compactions,
            [
                (crate::provider::CompactionState::Unconfirmed, Some(16)),
                (crate::provider::CompactionState::Running, None),
            ],
        );
        assert_eq!(
            serde_json::to_value(restored)?,
            serde_json::to_value(&exchange)?
        );
        assert!(
            exchange
                .prepare_terminal_turn(&address, &completed, 21)?
                .is_none()
        );
        remove_fixture_source(&store, &exchange.id)?;
        assert!(store.load_exchange(&exchange.id).is_err());
        assert!(store.settled_terminal_replay(&exchange.session_id, &address, &completed)?);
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
        let outcome = crate::turn::TurnOutcome::Interrupted;
        {
            let clock = exchange.clock;
            exchange.pause_for_restart(14)?;
            store.save_event_restart_pause(&exchange, clock, 14)?;
        }
        let completed = |at| -> Result<CompletedTurn> {
            let result = TurnResult::new(
                outcome,
                at,
                true.then_some(6),
                Vec::new(),
                vec![TurnUsageReport::timing(UsageReportId::new("final")?, at, 6)],
                None,
            )?;
            Ok(crate::provider::test_support::completed_turn(
                address.scope.clone(),
                result,
            )?)
        };
        let received = completed(16)?;
        remove_fixture_source(&store, &exchange.id)?;
        assert!(store.load_exchange(&exchange.id).is_err());

        store.connection().execute_batch({
            "CREATE TEMP TRIGGER reject_late_terminal BEFORE INSERT ON session_event
             WHEN NEW.kind = 'turn_collected'
             BEGIN SELECT RAISE(ABORT,'late terminal rejected'); END;"
        })?;
        let failure = store
            .save_settled_terminal_turn(&exchange.session_id, &address, &received, 18)
            .err()
            .context("terminal header trigger must fail")?;
        assert!(format!("{failure:#}").contains("late terminal rejected"));
        let read_tool = |store: &SqliteStore| -> Result<(String, bool)> {
            Ok(store.connection().query_row(
                {
                    "SELECT json_extract(tool.details,'$.outcome.kind'),
                       (SELECT json_extract(clock.details,'$.occupancy.active_tools') != 0 FROM session_event AS clock
                        WHERE clock.exchange_id=tool.exchange_id AND clock.kind='exchange_clock_changed'
                        ORDER BY clock.event_id DESC LIMIT 1)
                     FROM session_event AS tool WHERE exchange_id=?1 AND kind='tool_finished'"
                },
                [&exchange.id], |row| Ok((row.get(0)?, row.get(1)?)),
            )?)
        };
        assert_eq!(
            read_tool(&store)?,
            if true {
                ("interrupted".into(), false)
            } else {
                ("running".into(), true)
            }
        );
        assert!(!store.settled_terminal_replay(&exchange.session_id, &address, &received)?);
        let usage_reports = |store: &SqliteStore| -> Result<usize> {
            {
                let count: i64 = store.connection().query_row(
                    "SELECT count(*) FROM session_event WHERE exchange_id=?1 AND kind='turn_usage'",
                    [&exchange.id],
                    |row| row.get(0),
                )?;
                Ok(usize::try_from(count)?)
            }
        };
        assert_eq!(usage_reports(&store)?, 0);

        store.connection().execute_batch({
            "DROP TRIGGER reject_late_terminal;
             CREATE TEMP TRIGGER forbid_late_history_rewrite BEFORE UPDATE ON session_event
             WHEN OLD.kind IN ('exchange_opened', 'turn_finished', 'tool_finished')
             BEGIN SELECT RAISE(ABORT,'late terminal rewrote whole history'); END;"
        })?;
        assert!(matches!(
            store.save_settled_terminal_turn(&exchange.session_id, &address, &received, 18)?,
            SettledTerminal::Committed { exchange_id } if exchange_id == exchange.id
        ));
        assert_eq!(read_tool(&store)?, ("interrupted".into(), false));
        assert_eq!(usage_reports(&store)?, 1);
        {
            let details: String = store.connection().query_row(
                "SELECT details FROM session_event WHERE exchange_id=?1 AND kind='turn_collected'",
                [&exchange.id],
                |row| row.get(0),
            )?;
            let durable: CompletedTurn = crate::codec::from_str(&details)?;
            assert_eq!(durable, received);
            assert_eq!(durable.result().reported_duration_ms(), Some(6));
        }
        assert!(matches!(
            store.save_settled_terminal_turn(&exchange.session_id, &address, &received, 19)?,
            SettledTerminal::Duplicate
        ));
        assert!(
            store
                .save_settled_terminal_turn(&exchange.session_id, &address, &completed(17)?, 19,)
                .is_err()
        );
        Ok(())
    }

    fn remove_fixture_source(store: &SqliteStore, exchange_id: &str) -> Result<()> {
        let changed = store.connection().execute(
            {
                "DELETE FROM content_chunk WHERE stream_id IN (
                   SELECT stream_id FROM session_event WHERE exchange_id=?1 AND kind='message_opened'
                 )"
            },
            [exchange_id],
        )?;
        assert!(changed > 0);
        Ok(())
    }
}
