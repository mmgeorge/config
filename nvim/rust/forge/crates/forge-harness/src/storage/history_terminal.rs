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
        if self.uses_event_history() {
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
            transaction.commit()?;
            writer.publish_commit();
            return Ok(());
        }
        self.commit_terminal_turn(&exchange.session_id, &exchange.id, terminal, None)?;
        Ok(())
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
        if self.uses_event_history() {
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
        self.commit_terminal_turn(session_id, exchange_id, terminal, Some(now_ms))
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
        if self.uses_event_history() {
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
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let Some(owner) = history_turn_metadata::load_owner(&transaction, session_id, address)?
            .filter(|owner| owner.settled)
        else {
            return Ok(SettledTerminal::Unresolved);
        };
        let (payload, streaming): (String, bool) = transaction.query_row(
            "SELECT json_set(header.payload,'$.message',json_array(),'$.item',json_array(),
                        '$.usage_reports',json((SELECT json_group_object(report_id,json(payload))
                            FROM exchange_usage_report WHERE exchange_id=?1 AND turn_id=?2))),
                    EXISTS(SELECT 1 FROM exchange_message WHERE exchange_id=?1 AND turn_id=?2
                        AND json_extract(payload,'$.state')='streaming')
             FROM exchange_turn_header AS header WHERE exchange_id=?1 AND turn_id=?2",
            params![owner.exchange_id, owner.turn_id],
            |row| Ok((row.get(0)?, row.get(1)?)),
        )?;
        // A settled turn has no streaming messages to classify at the terminal boundary.
        ensure!(
            !streaming,
            "settled terminal turn still owns streaming messages"
        );
        let previous: Turn = super::decode(&payload)?;
        let Some(turn) = previous.prepare_completion(completed)? else {
            return Ok(SettledTerminal::Duplicate);
        };
        let clock: ToolClock = super::decode(
            owner
                .clock
                .as_deref()
                .context("settled terminal owner has no clock")?,
        )?;
        let elapsed_ms = clock.elapsed(now_ms);
        let usage = history_usage::load_metrics(&transaction, &owner.exchange_id)?
            .prepare_usage_completion(address, completed.result())?;
        let (finishes, blockers) = tool_output::prepare_settled_turn_tools(
            &transaction,
            &owner.exchange_id,
            &turn,
            &clock,
        )?;

        // Install the accepted receipt without touching source nodes or output bodies.
        write_terminal_accounting(&transaction, &owner.exchange_id, &turn, &usage, elapsed_ms)?;
        tool_output::settle_turn_tools(
            &transaction,
            &owner.exchange_id,
            &turn,
            &finishes,
            &blockers,
            elapsed_ms,
        )?;
        write_terminal_header(&transaction, &owner.exchange_id, &turn)?;
        transaction.commit()?;
        for finish in finishes {
            self.late_tool_output.get_mut().remove(&finish.call);
        }
        Ok(SettledTerminal::Committed {
            exchange_id: owner.exchange_id,
        })
    }

    fn commit_terminal_turn(
        &mut self,
        session_id: &str,
        exchange_id: &str,
        terminal: &TerminalTurn,
        validate_elapsed_at: Option<i64>,
    ) -> Result<bool> {
        self.settle_write_behind();
        if let Some(failure) = self.write_behind_failure(session_id) {
            return Err(failure.into());
        }
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        history_turn_metadata::verify_terminal_owner(
            &transaction,
            session_id,
            exchange_id,
            &terminal.turn,
        )?;
        if let Some(now_ms) = validate_elapsed_at
            && !retained_predecessor(&transaction, exchange_id, terminal, now_ms)?
        {
            return Ok(false);
        }
        write_terminal_accounting(
            &transaction,
            exchange_id,
            &terminal.turn,
            &terminal.usage,
            terminal.elapsed_ms,
        )?;
        write_terminal_messages(&transaction, exchange_id, terminal)?;
        tool_output::settle_turn_tools(
            &transaction,
            exchange_id,
            &terminal.turn,
            &terminal.tool_finishes,
            &terminal.tool_blockers,
            terminal.elapsed_ms,
        )?;
        history_compaction::settle_terminal_compactions(&transaction, exchange_id, terminal)?;
        write_terminal_header(&transaction, exchange_id, &terminal.turn)?;
        transaction.commit()?;
        for finish in &terminal.tool_finishes {
            self.late_tool_output.get_mut().remove(&finish.call);
        }
        Ok(true)
    }
}

fn write_terminal_accounting(
    connection: &Connection,
    exchange_id: &str,
    turn: &TurnCompletion,
    usage: &UsageCompletion,
    elapsed_ms: u64,
) -> Result<()> {
    for (position, previous, report) in usage.records() {
        history_usage::write_report(
            connection,
            exchange_id,
            &turn.turn_id,
            elapsed_ms,
            position,
            previous,
            report,
        )?;
    }
    if let Some((position, duration)) = usage.duration() {
        history_usage::write_completion(
            connection,
            exchange_id,
            &turn.turn_id,
            position,
            duration,
        )?;
    }
    history_usage::advance_fingerprint(connection, exchange_id, elapsed_ms, usage.fingerprints())
}

fn retained_predecessor(
    connection: &Connection,
    exchange_id: &str,
    terminal: &TerminalTurn,
    now_ms: i64,
) -> Result<bool> {
    use crate::turn::TurnOutcome;

    let keeps_background = matches!(
        terminal.turn.completed.result().outcome(),
        TurnOutcome::Completed { .. }
    );
    let (clock, active_compaction, affected): (String, bool, bool) = connection.query_row(
        "SELECT clock,
            EXISTS(SELECT 1 FROM exchange_source_node WHERE exchange_id=?1 AND kind='compaction'
                 AND json_extract(payload,'$.compaction.state')='running'),
            EXISTS(SELECT 1 FROM tool_output_owner WHERE exchange_id=?1 AND turn_id=?2
                 AND (timing_active OR (json_extract(projection,'$.state')='running'
                      AND NOT (background_running AND ?3))))
         FROM exchange_tool_timing WHERE exchange_id=?1",
        params![exchange_id, terminal.turn.turn_id, keeps_background],
        |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?)),
    )?;
    let clock: crate::exchange::ToolClock = super::decode(&clock)?;
    if affected
        || active_compaction != terminal.active_compaction
        || terminal.elapsed_ms != clock.elapsed(now_ms)
    {
        return Ok(false);
    }
    Ok(history_usage::load_fingerprint(connection, exchange_id)?.0
        == terminal.usage.fingerprints().0)
}

fn write_terminal_messages(
    connection: &Connection,
    exchange_id: &str,
    terminal: &TerminalTurn,
) -> Result<()> {
    let turn_id = &terminal.turn.turn_id;
    let mut statement = connection.prepare_cached(
        "UPDATE exchange_message
         SET payload=CASE WHEN ?8 IS NULL THEN json_set(payload,'$.state','interrupted')
             ELSE json_set(payload,'$.state','interrupted','$.content.classification',json(?8)) END,
             elapsed_ms=max(elapsed_ms,?10)
         WHERE exchange_id=?1 AND turn_id=?2 AND message_id=?3 AND item_id=?4
           AND bytes=?5 AND sequence=?6 AND json_extract(payload,'$.state')='streaming'
           AND json_extract(payload,'$.content.content')=?7
           AND (?7<>'agent' OR json_extract(payload,'$.content.classification')=json(?9))",
    )?;
    for message in terminal.turn.streaming_messages() {
        let family = match message.kind {
            MessageKind::User => "user",
            MessageKind::Unknown | MessageKind::Assistant => "agent",
            MessageKind::Reasoning | MessageKind::ReasoningSummary => "reasoning",
        };
        let classification = message
            .settled_role
            .map(MessageClassification::Known)
            .as_ref()
            .map(super::encode)
            .transpose()?;
        let updated = statement.execute(params![
            exchange_id,
            turn_id,
            message.id,
            message.provider_id.as_str(),
            i64::try_from(message.bytes)?,
            i64::try_from(message.append_sequence)?,
            family,
            classification,
            super::encode(&message.classification)?,
            i64::try_from(terminal.elapsed_ms)?,
        ])?;
        ensure!(
            updated == 1,
            "terminal message changed its durable predecessor"
        );
    }
    Ok(())
}

fn write_terminal_header(
    connection: &Connection,
    exchange_id: &str,
    turn: &TurnCompletion,
) -> Result<()> {
    let result = turn.completed.result();
    let state = TurnState::Finished {
        outcome: result.outcome(),
    };
    let updated = connection.execute(
        "UPDATE exchange_turn_header SET payload=json_set(payload,
            '$.state',json(?3),'$.completed',json(?4),'$.completed_at_ms',?5,
            '$.reported_duration_ms',json(?6))
         WHERE exchange_id=?1 AND turn_id=?2",
        params![
            exchange_id,
            turn.turn_id,
            super::encode(&state)?,
            super::encode(&turn.completed)?,
            result.completed_at_ms(),
            super::encode(&turn.reported_duration_ms)?,
        ],
    )?;
    ensure!(updated == 1, "terminal turn lost its durable header");
    connection.execute(
        "UPDATE exchange_turn_address SET settled=1 WHERE exchange_id=?1 AND turn_id=?2",
        params![exchange_id, turn.turn_id],
    )?;
    Ok(())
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
        if store.uses_event_history() {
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
        } else {
            exchange.start_turn(address.clone(), 10)?;
        }
        Ok(())
    }

    fn admit_fixture_message(
        store: &mut SqliteStore,
        exchange: &mut Exchange,
        address: &TurnAddress,
    ) -> Result<()> {
        let message = crate::turn::test_support::message(address, "prose", None, "partial answer");
        if store.uses_event_history() {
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
        } else {
            assert!(exchange.observe_event(&message, 11)?);
        }
        Ok(())
    }

    fn admit_fixture_tool(
        store: &mut SqliteStore,
        exchange: &mut Exchange,
        address: &TurnAddress,
        title: &str,
    ) -> Result<()> {
        let indexed = store.uses_event_history();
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
            if indexed {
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
            } else {
                assert!(exchange.observe_event(&native, 12)?);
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
        let mut exchange = super::super::test::running_exchange("terminal-records");
        let address = crate::turn::test_support::address(&exchange, "turn");
        let indexed = store.uses_event_history();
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
        if indexed {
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
            let mut other = super::super::test::running_exchange("unrelated-compaction");
            other.session_id = "other".into();
            other.agent_id = crate::session::HarnessSession::primary_agent_id(&other.session_id);
            let other_address = crate::turn::test_support::address(&other, "turn");
            start_fixture_turn(&mut store, &mut other, &other_address)?;
            other_thread.thread_id = other_address.thread_id.as_str().into();
            store.retain_active_exchange_compaction(
                &other.session_id,
                &other,
                &other_thread,
                16,
                Some(&other_address),
            )?;
        } else {
            exchange.observe_compaction(compaction, 16);
            other_thread.thread_id = "unrelated-thread".into();
            exchange.observe_compaction(other_thread, 16);
            store.save_exchange(&exchange)?;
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

        store.connection().execute_batch(if indexed {
            "CREATE TEMP TRIGGER terminal_header_failure BEFORE INSERT ON session_event
             WHEN NEW.kind = 'turn_finished'
             BEGIN SELECT RAISE(ABORT,'terminal header rejected'); END;"
        } else {
            "CREATE TEMP TRIGGER terminal_header_failure BEFORE UPDATE ON exchange_turn_header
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

        store.connection().execute_batch(if indexed {
            "DROP TRIGGER terminal_header_failure;
             CREATE TEMP TRIGGER forbid_terminal_header_rewrite BEFORE UPDATE ON session_event
             WHEN OLD.kind = 'exchange_opened'
             BEGIN SELECT RAISE(ABORT,'terminal rewrote whole history'); END;"
        } else {
            "DROP TRIGGER terminal_header_failure;
             CREATE TEMP TRIGGER forbid_terminal_header_rewrite BEFORE UPDATE ON exchange_record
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
        if indexed {
            let unrelated = store
                .load_exchange("unrelated-compaction")?
                .context("unrelated exchange")?;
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
        let mut exchange = super::super::test::running_exchange("late-terminal-records");
        let address = crate::turn::test_support::address(&exchange, "late-turn");
        let indexed = store.uses_event_history();
        start_fixture_turn(&mut store, &mut exchange, &address)?;
        if indexed {
            admit_fixture_message(&mut store, &mut exchange, &address)?;
        }
        admit_fixture_tool(&mut store, &mut exchange, &address, "Settled tool")?;
        let outcome = crate::turn::TurnOutcome::Interrupted;
        if indexed {
            let clock = exchange.clock;
            exchange.pause_for_restart(14)?;
            store.save_event_restart_pause(&exchange, clock, 14)?;
        } else {
            exchange.turn[0].finish(outcome, 14)?;
            store.save_exchange(&exchange)?;
        }
        let completed = |at| -> Result<CompletedTurn> {
            let result = TurnResult::new(
                outcome,
                at,
                indexed.then_some(6),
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

        store.connection().execute_batch(if indexed {
            "CREATE TEMP TRIGGER reject_late_terminal BEFORE INSERT ON session_event
             WHEN NEW.kind = 'turn_collected'
             BEGIN SELECT RAISE(ABORT,'late terminal rejected'); END;"
        } else {
            "CREATE TEMP TRIGGER reject_late_terminal BEFORE UPDATE ON exchange_turn_header
             BEGIN SELECT RAISE(ABORT,'late terminal rejected'); END;"
        })?;
        let failure = store
            .save_settled_terminal_turn(&exchange.session_id, &address, &received, 18)
            .err()
            .context("terminal header trigger must fail")?;
        assert!(format!("{failure:#}").contains("late terminal rejected"));
        let read_tool = |store: &SqliteStore| -> Result<(String, bool)> {
            Ok(store.connection().query_row(
                if indexed {
                    "SELECT json_extract(tool.details,'$.outcome.kind'),
                       (SELECT json_extract(clock.details,'$.occupancy.active_tools') != 0 FROM session_event AS clock
                        WHERE clock.exchange_id=tool.exchange_id AND clock.kind='exchange_clock_changed'
                        ORDER BY clock.event_id DESC LIMIT 1)
                     FROM session_event AS tool WHERE exchange_id=?1 AND kind='tool_finished'"
                } else {
                    "SELECT json_extract(projection,'$.state'),timing_active FROM tool_output_owner
                     WHERE exchange_id=?1 AND tool_id='tool'"
                },
                [&exchange.id], |row| Ok((row.get(0)?, row.get(1)?)),
            )?)
        };
        assert_eq!(
            read_tool(&store)?,
            if indexed {
                ("interrupted".into(), false)
            } else {
                ("running".into(), true)
            }
        );
        assert!(!store.settled_terminal_replay(&exchange.session_id, &address, &received)?);
        let usage_reports = |store: &SqliteStore| -> Result<usize> {
            if indexed {
                let count: i64 = store.connection().query_row(
                    "SELECT count(*) FROM session_event WHERE exchange_id=?1 AND kind='turn_usage'",
                    [&exchange.id],
                    |row| row.get(0),
                )?;
                Ok(usize::try_from(count)?)
            } else {
                Ok(
                    history_usage::load_metrics(store.connection(), &exchange.id)?
                        .history_reports()
                        .count(),
                )
            }
        };
        assert_eq!(usage_reports(&store)?, 0);

        store.connection().execute_batch(if indexed {
            "DROP TRIGGER reject_late_terminal;
             CREATE TEMP TRIGGER forbid_late_history_rewrite BEFORE UPDATE ON session_event
             WHEN OLD.kind IN ('exchange_opened', 'turn_finished', 'tool_finished')
             BEGIN SELECT RAISE(ABORT,'late terminal rewrote whole history'); END;"
        } else {
            "DROP TRIGGER reject_late_terminal;
             CREATE TEMP TRIGGER forbid_late_history_rewrite BEFORE UPDATE ON exchange_record
             BEGIN SELECT RAISE(ABORT,'late terminal rewrote whole history'); END;"
        })?;
        assert!(matches!(
            store.save_settled_terminal_turn(&exchange.session_id, &address, &received, 18)?,
            SettledTerminal::Committed { exchange_id } if exchange_id == exchange.id
        ));
        assert_eq!(read_tool(&store)?, ("interrupted".into(), false));
        assert_eq!(usage_reports(&store)?, 1);
        if indexed {
            let details: String = store.connection().query_row(
                "SELECT details FROM session_event WHERE exchange_id=?1 AND kind='turn_collected'",
                [&exchange.id],
                |row| row.get(0),
            )?;
            let durable: CompletedTurn = crate::codec::from_str(&details)?;
            assert_eq!(durable, received);
            assert_eq!(durable.result().reported_duration_ms(), Some(6));
        } else {
            let duration: i64 = store.connection().query_row(
                "SELECT json_extract(payload,'$.reported_duration_ms') FROM exchange_turn_header
                 WHERE exchange_id=?1",
                [&exchange.id],
                |row| row.get(0),
            )?;
            assert_eq!(duration, 6);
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
            if store.uses_event_history() {
                "DELETE FROM content_chunk WHERE stream_id IN (
                   SELECT stream_id FROM session_event WHERE exchange_id=?1 AND kind='message_opened'
                 )"
            } else {
                "DELETE FROM exchange_source_order WHERE exchange_id=?1"
            },
            [exchange_id],
        )?;
        assert!(changed > 0);
        Ok(())
    }
}
