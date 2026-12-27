//! Exercise live history transactions through a session backed by MockProvider.

use super::super::{InitializeRequest, SessionFixture, SessionHandle};
use super::bootstrap::submit_input;
use super::bootstrap::{initialize, service};
use crate::error::{Context, Result, ensure};
use crate::history::test::raw_connection;
use crate::history::writer::HistoryWriter;
use crate::protocol::input::ApplyInput;
use crate::session::command::{
    CancelExchangeRequest, CancellationOutcome, CancelledInputPolicy, Command, CommandId,
    CommandOutcome, CommandRequest,
};
use crate::session::provider::mock_response::{MockResponseCommand, MockResponseControl};
use crate::session::timeline::ViewRequest;
use forge_buffer::{
    identity::{DocumentId, ViewId},
    patch::BufferSnapshot,
    width::WidthProfile,
};
use forge_protocol::outbound::{self, MessageSender};
use forge_provider_api::{
    InspectableArguments, ItemId, ToolDescriptor, ToolOutcome, TurnUsageReport, UsageReportId,
    testing::{
        TestHoldId, TestMessageContent, TestPromptScript, TestPromptStep, TestPromptTerminal,
        TestToolEvent,
    },
    usage::TokenUsage,
};
use rusqlite::{
    Connection,
    hooks::{AuthAction, AuthContext, Authorization},
    params,
};
use std::{
    future::Future,
    sync::{Arc, Mutex},
};
use tokio::{sync::Notify, task::JoinHandle};

/// Revealing hidden usage shows the current measurement. Later reports update it
/// even before the next message, and estimates never replace the recorded endpoints.
#[tokio::test]
async fn context_growth_reaches_live_and_reopened_exchange() -> Result<()> {
    use crate::settings::{PortableSettings, SettingScope, SettingTarget, SettingsStore};
    use forge_transcript::heading::HeadingDisplay;
    let root = tempfile::tempdir()?;
    let workspace = crate::session::test::git_repository();
    let mut request = initialize(&root, "mock");
    request.workspace = workspace.path().to_string_lossy().into_owned();
    SettingsStore::open(std::path::Path::new(&request.data_root))?.patch(
        SettingTarget {
            scope: SettingScope::Global,
            workspace: &request.workspace,
            session: "",
        },
        &PortableSettings {
            show_context_growth: Some(false),
            show_token_usage: Some(false),
            ..Default::default()
        },
    )?;
    let fixture = Box::pin(LiveHistoryFixture::start(request)).await?;
    let display = HeadingDisplay::from_settings(Some(false), Some(true));
    let database = fixture.database()?;
    for (input, used) in [("baseline", 42_100), ("growth", 58_700)] {
        let hold = TestHoldId::new(input)?;
        let estimate = TestHoldId::new(format!("{input}-estimated"))?;
        let mut steps = vec![TestPromptStep::Message {
            content: TestMessageContent::Commentary,
            text: format!("Working on {input}"),
        }];
        let hidden = TestHoldId::new("hidden-growth")?;
        if input == "growth" {
            steps.extend([
                TestPromptStep::ContextUsage {
                    report: forge_provider_api::context::ContextUsage::reported(51_200, 100_000)
                        .context("valid hidden usage")?,
                },
                TestPromptStep::Barrier { id: hidden.clone() },
            ]);
        }
        steps.extend([
            TestPromptStep::ContextUsage {
                report: forge_provider_api::context::ContextUsage::reported(used, 100_000)
                    .context("valid window")?,
            },
            TestPromptStep::Barrier { id: hold.clone() },
            TestPromptStep::ContextUsage {
                report: forge_provider_api::context::ContextUsage {
                    estimated: true,
                    ..forge_provider_api::context::ContextUsage::reported(used + 101, 100_000)
                        .context("valid estimate")?
                },
            },
            TestPromptStep::Barrier {
                id: estimate.clone(),
            },
            TestPromptStep::Message {
                content: TestMessageContent::Response,
                text: format!("Finished {input}"),
            },
        ]);
        fixture.script(steps).await?;
        fixture.submit(input, input).await?;
        if input == "growth" {
            fixture.wait(&hidden).await?;
            fixture.wait_for_usage(51_200).await?;
            let label = "│ 42.1k → 51.2k";
            assert!(!contains(&fixture.snapshot().await?, label));
            drop(crate::session::timeline::SessionTimeline::lock_for_display(
                &fixture.handle.services.view.timeline,
                display,
                None,
            )?);
            assert!(contains(&fixture.snapshot().await?, label));
            fixture.release(&hidden).await?;
        }
        fixture.wait(&hold).await?;
        fixture.wait_for_usage(used).await?;
        let exchange: i64 = database.query_row(
            "SELECT max(id) FROM exchange WHERE session_id = ?1",
            [&fixture.session],
            |row| row.get(0),
        )?;
        let snapshot = fixture.snapshot().await?;
        let label = "│ 42.1k → 58.7k";
        assert_eq!(
            contains(&snapshot, label),
            input == "growth",
            "live heading during {input}"
        );
        fixture.release(&hold).await?;
        fixture.wait(&estimate).await?;
        fixture.wait_for_usage(used + 101).await?;
        assert_eq!(
            contains(&fixture.snapshot().await?, label),
            input == "growth"
        );
        fixture.release(&estimate).await?;
        wait_for_close(&database, exchange).await?;
        if input == "growth" {
            let endpoints: (i64, i64) = database.query_row(
                "SELECT context_before, context_after FROM exchange_summary WHERE exchange_id = ?1",
                [exchange],
                |row| Ok((row.get(0)?, row.get(1)?)),
            )?;
            assert_eq!(endpoints, (42_100, 58_700));
            let turn: (i64, i64, i64) = database.query_row(
                "SELECT context_before, context_after, context_compacted FROM turn WHERE exchange_id = ?1",
                [exchange], |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?)),
            )?;
            assert_eq!(turn, (42_100, 58_700, 0));
            assert!(
                fixture
                    .saved_exchange_with_display(exchange, display)?
                    .contains(label)
            );
        }
    }
    fixture.finish().await
}

/// Stream the original request and the check results under one exchange.
#[tokio::test]
async fn streaming_and_closing_an_exchange_issue_no_sql_selects() -> Result<()> {
    Box::pin(stream_and_close_exchange()).await
}

async fn stream_and_close_exchange() -> Result<()> {
    let root = tempfile::tempdir()?;
    let workspace = crate::session::test::git_repository();
    crate::session::checks::configure_fixture(workspace.path());
    let mut request = initialize(&root, "mock");
    request.workspace = workspace.path().to_string_lossy().into_owned();
    let fixture = Box::pin(LiveHistoryFixture::start(request)).await?;
    let database = fixture.database()?;
    let initial_checkpoint_count: i64 =
        database.query_row("SELECT count(*) FROM checkpoint", [], |row| row.get(0))?;
    let tool = ItemId::new("live-tool")?;
    let before_output = TestHoldId::new("before-tool-output")?;
    let after_output = TestHoldId::new("after-tool-output")?;
    let hold = TestHoldId::new("stream-rendered")?;
    let steps = vec![
        TestPromptStep::UnclassifiedMessageStart {
            item: "progress".into(),
            text: "Applying ".into(),
        },
        TestPromptStep::MessageDelta {
            item: "progress".into(),
            text: "the orchard patch".into(),
        },
        TestPromptStep::MessageSnapshot {
            item: "progress".into(),
            content: TestMessageContent::Commentary,
        },
        announced_tool(&tool),
        TestPromptStep::ToolEvent {
            id: tool.clone(),
            event: TestToolEvent::ExecutionStarted,
        },
        TestPromptStep::Barrier {
            id: before_output.clone(),
        },
        TestPromptStep::ToolEvent {
            id: tool.clone(),
            event: TestToolEvent::OutputDelta {
                text: "live only λ output".into(),
            },
        },
        TestPromptStep::Barrier {
            id: after_output.clone(),
        },
        TestPromptStep::ToolEvent {
            id: tool.clone(),
            event: TestToolEvent::Completed {
                outcome: ToolOutcome::Succeeded,
            },
        },
        TestPromptStep::Usage {
            report: TurnUsageReport::call(
                UsageReportId::new("orchard-usage")?,
                None,
                0,
                Some(TokenUsage {
                    input: Some(16),
                    output: Some(7),
                    ..Default::default()
                }),
                None,
            )?,
        },
        TestPromptStep::ContextUsage {
            report: forge_provider_api::context::ContextUsage::reported(42_100, 100_000)
                .context("valid context window")?,
        },
        TestPromptStep::Barrier { id: hold.clone() },
    ];
    fixture.script(steps).await?;
    fixture
        .script(vec![TestPromptStep::Message {
            content: TestMessageContent::Response,
            text: "The exchange finished.".into(),
        }])
        .await?;
    let audit = Arc::new(SelectAudit::default());
    fixture.arm(&audit).await?;
    let outcome = audit.observe(&fixture.errors, Box::pin(async {
        audit.phase("opening the native exchange");
        fixture.submit("live-input", "Update the orchard records").await?;
        fixture.wait(&before_output).await?;
        let exchange_id = fixture.wait_for_started_exchange(&database).await?;
        loop {
            let presented = {
                let timeline = fixture.handle.services.view.timeline.lock().unwrap();
                timeline.live_exchange(&exchange_id.to_string()).is_some_and(|exchange| {
                    exchange.turn.last().is_some_and(|turn| {
                        exchange
                            .tool(turn.id(), &tool)
                            .is_some_and(|record| record.started_at_ms.is_some())
                    })
                })
            };
            if presented {
                break;
            }
            tokio::task::yield_now().await;
        }
        let persisted_tools: i64 = database.query_row(
            "SELECT count(*) FROM tool_call WHERE exchange_id = ?1",
            [exchange_id],
            |row| row.get(0),
        )?;
        assert_eq!(persisted_tools, 0, "live tool committed before settlement");
        let before_append = fixture.writer.connection()?.total_changes();
        audit.phase("streaming and expanding live tool output");
        fixture.release(&before_output).await?;
        fixture.wait(&after_output).await?;
        fixture.expand_tools().await?;
        fixture.wait_for_text("live only λ output").await?;
        assert_eq!(fixture.writer.connection()?.total_changes(), before_append, "tool output committed a history write");
        fixture.release(&after_output).await?;
        fixture.wait(&hold).await?;
        audit.phase("applying provider events");
        fixture.wait_for_text("Applying the orchard patch").await?;
        audit.phase("redrawing the active exchange");
        let baseline: String = database.query_row(
            "SELECT baseline_checkpoint_id FROM exchange WHERE id = ?1 AND closing_checkpoint_id IS NULL",
            [exchange_id], |row| row.get(0),
        )?;
        let live_exchange = loop {
            {
                let timeline = fixture.handle.services.view.timeline.lock().unwrap();
                if let Some(exchange) = timeline.live_exchange(&exchange_id.to_string())
                {
                    break exchange.clone();
                }
            }
            tokio::task::yield_now().await;
        };
        let active_checkpoint_count: i64 = database.query_row("SELECT count(*) FROM checkpoint", [], |row| row.get(0))?;
        assert_eq!(active_checkpoint_count, initial_checkpoint_count + 1);
        drop(fixture.handle.session.lock().await);
        let before_snapshot = fixture.writer.connection()?.total_changes();
        let snapshot = fixture.snapshot().await?;
        assert!(contains(&snapshot, "Applying the orchard patch"));
        let synchronized = Box::pin(fixture.service.document(
            Some(fixture.session.clone()),
            ViewRequest::Sync {
                document: fixture.document.clone(),
                revision: snapshot.revision,
            },
            &fixture.sink,
        )).await?;
        assert!(synchronized.into_sync()?.snapshot.is_none());
        assert_eq!(fixture.writer.connection()?.total_changes(), before_snapshot, "redraw committed a history write");
        let finish_check = crate::session::checks::hold_tool_check(
            fixture.handle.services.view.check_runner.clone(), &live_exchange,
            "orchard-continuation-check",
        )?;
        std::fs::write(workspace.path().join("seed.txt"), "workspace change\n")?;
        audit.phase("continuing and closing the exchange");
        fixture.release(&hold).await?;
        loop {
            let first_turn_finished = {
                let timeline = fixture.handle.services.view.timeline.lock().unwrap();
                timeline
                    .live_exchange(&exchange_id.to_string())
                    .and_then(|exchange| exchange.turn.first())
                    .is_some_and(|turn| turn.completed_at_ms().is_some())
            };
            if first_turn_finished {
                break;
            }
            tokio::task::yield_now().await;
        }
        finish_check()?;
        fixture.wait_for_text("The exchange finished.").await?;
        wait_for_close(&database, exchange_id).await?;
        while fixture.handle.services.provider_slot.available_permits() == 0 {
            tokio::task::yield_now().await;
        }
        let (closing, turn_count, with_boundary, input, output): (String, i64, i64, i64, i64) = database.query_row(
            "SELECT e.closing_checkpoint_id,
                    (SELECT count(*) FROM turn WHERE exchange_id = e.id),
                    (SELECT count(*) FROM turn WHERE exchange_id = e.id AND provider_boundary_id IS NOT NULL),
                    (SELECT sum(input_tokens) FROM turn WHERE exchange_id = e.id),
                    (SELECT sum(output_tokens) FROM turn WHERE exchange_id = e.id)
             FROM exchange AS e JOIN exchange_summary AS s ON s.exchange_id = e.id
             WHERE e.id = ?1 AND e.state = 3",
            [exchange_id], |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?, row.get(3)?, row.get(4)?)),
        )?;
        assert_ne!(baseline, closing, "the closing checkpoint did not capture the workspace change");
        assert_eq!((turn_count, with_boundary, input, output), (2, 2, 16, 7));
        let saved_tool: bool = database.query_row(
            "SELECT EXISTS (SELECT 1 FROM tool_call AS t
              WHERE t.exchange_id = ?1 AND t.item_id = ?2 AND t.outcome IS NOT NULL)",
            params![exchange_id, tool.as_str()], |row| row.get(0),
        )?;
        assert!(saved_tool);
        Ok(())
    })).await;
    fixture.disarm().await?;
    outcome?;
    fixture.finish().await
}

/// Acknowledge Stop and settle only the selected exchange while the interrupt stays unanswered.
#[tokio::test(start_paused = true)]
async fn stop_settles_live_exchange_without_replaying_history() -> Result<()> {
    Box::pin(stop_live_exchange(false)).await
}

/// Hide a resumed task prompt that never produced output while history reads stay denied.
#[tokio::test(start_paused = true)]
async fn stop_hides_a_resumed_task_without_output_or_sql_selects() -> Result<()> {
    Box::pin(stop_live_exchange(true)).await
}

async fn stop_live_exchange(output_free: bool) -> Result<()> {
    let root = tempfile::tempdir()?;
    crate::session::checks::configure_fixture(root.path());
    let fixture = Box::pin(LiveHistoryFixture::start(initialize(&root, "mock"))).await?;
    let database = fixture.database()?;
    let transaction = database.unchecked_transaction()?;
    let unrelated: i64 = transaction.query_row(
        "INSERT INTO exchange (session_id, state, opened_at_ms, opening_kind, workspace_path)
         VALUES (?1, 0, 0, 0, ?2) RETURNING id",
        params![fixture.session, root.path().to_string_lossy()],
        |row| row.get(0),
    )?;
    transaction.execute(
        "INSERT INTO exchange_summary (exchange_id) VALUES (?1)",
        [unrelated],
    )?;
    transaction.commit()?;
    let hold = TestHoldId::new("before-stop")?;
    let mut steps = Vec::new();
    if !output_free {
        let tool = ItemId::new("stopped-tool")?;
        steps.extend([
            announced_tool(&tool),
            TestPromptStep::ToolEvent {
                id: tool,
                event: TestToolEvent::ExecutionStarted,
            },
            // The visible text confirms the host has applied the earlier tool events.
            TestPromptStep::UnclassifiedMessageStart {
                item: "stopped-message".into(),
                text: "Preserve the visible prefix".into(),
            },
        ]);
        fixture
            .control
            .apply_command(&fixture.session, MockResponseCommand::HoldInterrupt)
            .await?;
    }
    steps.push(TestPromptStep::Barrier { id: hold.clone() });
    fixture.script(steps).await?;
    let resumed_exchange_id = if output_free {
        let mut store =
            crate::history::HistoryStore::open(&fixture.handle.services.view.data_root)?;
        let tasks = &fixture.handle.services.tasks;
        let task = tasks.start_test_task(
            &mut store,
            crate::task::Task::goal("Finish recording the apples".into(), Default::default(), 1),
            1,
        )?;
        tasks.pause(&mut store, &task.revision, 1)?;
        drop(store);
        #[derive(serde::Serialize)]
        #[serde(tag = "action", rename_all = "snake_case")]
        enum GoalCommand<'a> {
            Resume { operation_id: &'a str },
        }
        Box::pin(fixture.service.handle_request(
            Some(fixture.session.clone()),
            forge_protocol::message::Request::new(
                2,
                "session.active.command.apply",
                GoalCommand::Resume {
                    operation_id: "resume-orchard-goal",
                },
            )?,
            &fixture.sink,
        ))
        .await?;
        fixture.wait(&hold).await?;
        let exchange = fixture.wait_for_started_exchange(&database).await?;
        drop(fixture.handle.session.lock().await);
        assert!(
            fixture
                .handle
                .services
                .view
                .timeline
                .lock()
                .unwrap()
                .live_exchange(&exchange.to_string())
                .is_some_and(|exchange| {
                    matches!(
                        exchange.opening,
                        crate::session::ExchangeOpening::TaskFollowUp { .. }
                    )
                })
        );
        Some(exchange)
    } else {
        None
    };
    let audit = Arc::new(SelectAudit::default());
    fixture.arm(&audit).await?;
    let outcome = audit.observe(&fixture.errors, Box::pin(async {
        let exchange_id = if let Some(exchange_id) = resumed_exchange_id {
            exchange_id
        } else {
            audit.phase("opening the native exchange");
            fixture.submit("live-input", "Stop this exchange").await?;
            fixture.wait(&hold).await?;
            fixture.wait_for_started_exchange(&database).await?
        };
        audit.phase("applying provider events");
        if !output_free {
            fixture.wait_for_text("Preserve the visible prefix").await?;
            audit.phase("queuing the next input");
            let mut input = ApplyInput::queue("queued-input", "Keep this queued draft")?;
            input.operation.pause_revision =
                fixture.handle.services.view.input.snapshot()?.pause_revision;
            fixture.service.handle_request(
                Some(fixture.session.clone()),
                forge_protocol::RpcRequest::into_request(input, 3)?,
                &fixture.sink,
            ).await?;
        }
        audit.phase("stopping the exchange");
        let requested = tokio::time::Instant::now();
        let stopped = fixture.handle.sender.execute_identified(
            CommandRequest {
                id: CommandId::new("stop-orchard-exchange")?,
                command: Command::CancelExchange(CancelExchangeRequest {
                    input: if output_free {
                        CancelledInputPolicy::RestoreIfUnconsumed
                    } else {
                        CancelledInputPolicy::Retain
                    },
                    ..CancelExchangeRequest::default()
                }),
            },
            fixture.sink.clone(),
        ).await?;
        if output_free {
            assert!(matches!(
                stopped.outcome,
                CommandOutcome::Cancelled(CancellationOutcome::Cancelled { .. } | CancellationOutcome::Retracted { .. })
            ));
            let retraction = tokio::time::timeout(std::time::Duration::from_secs(60), async {
                loop {
                    let retracted: bool = database.query_row(
                        "SELECT retracted_at_ms IS NOT NULL FROM exchange WHERE id = ?1",
                        [exchange_id], |row| row.get(0),
                    )?;
                    if retracted {
                        return Ok::<(), crate::error::HarnessError>(());
                    }
                    tokio::time::sleep(std::time::Duration::from_millis(100)).await;
                }
            }).await;
            match retraction {
                Ok(result) => result?,
                Err(_) => {
                    let row: (i64, Option<i64>, Option<i64>, Option<String>) =
                        database.query_row(
                            "SELECT e.state, e.retracted_at_ms, t.finished_at_ms, t.provider_boundary_id
                             FROM exchange AS e JOIN turn AS t ON t.exchange_id = e.id
                             WHERE e.id = ?1",
                            [exchange_id],
                            |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?, row.get(3)?)),
                        )?;
                    crate::error::bail!(
                        "output-free Stop did not collect its native receipt and retract. Command {:?}, row {row:?}",
                        stopped.outcome
                    );
                }
            }
        } else {
            assert!(matches!(stopped.outcome, CommandOutcome::Cancelled(CancellationOutcome::Cancelled { .. })));
            assert!(requested.elapsed().is_zero(), "Stop waited for the native interrupt");
        }
        let (state, cause, retracted): (i64, String, bool) = database.query_row(
            "SELECT state, close_cause, retracted_at_ms IS NOT NULL FROM exchange WHERE id = ?1",
            [exchange_id], |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?)),
        )?;
        assert_eq!((state, cause.as_str(), retracted), (5, "stopped", output_free));
        if !output_free {
            let pending = fixture.handle.services.view.input.snapshot()?;
            assert!(
                pending.messages.iter().any(|message| message.id.as_str() == "queued-input")
            );
            let settled: (i64, i64) = database.query_row(
                "SELECT (SELECT count(*) FROM tool_call WHERE exchange_id = ?1 AND outcome IS NOT NULL),
                        (SELECT count(*) FROM exchange_text WHERE exchange_id = ?1 AND state <> 0)",
                [exchange_id], |row| Ok((row.get(0)?, row.get(1)?)),
            )?;
            assert_eq!(settled, (1, 1));
        }
        let queued: (i64, Option<String>, Option<i64>) = database.query_row(
            "SELECT state, close_cause, closed_at_ms FROM exchange WHERE id = ?1",
            [unrelated], |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?)),
        )?;
        assert_eq!(queued, (0, None, None));
        Ok(())
    })).await;
    fixture.disarm().await?;
    outcome?;
    if !output_free {
        tokio::time::sleep(std::time::Duration::from_secs(21)).await;
    }
    fixture.finish().await
}

/// Git work elsewhere in the repository can delay Stop's closing capture for as long as it runs.
#[tokio::test]
async fn a_second_stop_is_answered_while_the_first_waits_to_capture_the_workspace() -> Result<()> {
    use forge_git::mutation::MutationScope;
    use std::time::Duration;

    let root = tempfile::tempdir()?;
    let workspace = crate::session::test::git_repository();
    let mut request = initialize(&root, "mock");
    request.workspace = workspace.path().to_string_lossy().into_owned();
    let fixture = Box::pin(LiveHistoryFixture::start(request)).await?;
    let database = fixture.database()?;
    let hold = TestHoldId::new("before-stop")?;
    fixture
        .script(vec![TestPromptStep::Barrier { id: hold.clone() }])
        .await?;
    fixture.submit("sorting", "Sort the seed packets").await?;
    fixture.wait(&hold).await?;
    let exchange = fixture.wait_for_started_exchange(&database).await?;

    let repositories = &fixture.service.repositories;
    let repository = repositories
        .open(workspace.path().to_owned())
        .await?
        .context("missing repository")?;
    let worktree = repository.identity.worktree.clone().context("worktree")?;
    let commit = repositories
        .writes
        .admit(vec![MutationScope::Index(worktree)])?;
    let commit = repositories.writes.wait_start(commit)?.await?;
    let stop = async |id: &str| -> Result<_> {
        Ok(fixture
            .handle
            .sender
            .execute_identified(
                CommandRequest {
                    id: CommandId::new(id)?,
                    command: Command::CancelExchange(CancelExchangeRequest::default()),
                },
                fixture.sink.clone(),
            )
            .await?)
    };
    stop("first-stop").await?;
    // Let the interrupt settle, so the first Stop has reached its capture.
    tokio::time::sleep(Duration::from_millis(500)).await;
    tokio::time::timeout(Duration::from_secs(1), stop("second-stop"))
        .await
        .context("the second Stop waited for the workspace capture")??;
    commit.finish();

    let saved = || -> Result<bool> {
        Ok(database.query_row(
            "SELECT closing_checkpoint_id IS NOT NULL FROM exchange WHERE id = ?1",
            [exchange],
            |row| row.get(0),
        )?)
    };
    while !saved()? {
        tokio::time::sleep(Duration::from_millis(5)).await;
    }
    fixture.finish().await
}

/// A late saved summary must precede a newer root already visible to the editor.
#[tokio::test]
async fn late_cancelled_goal_preserves_transcript_order() -> Result<()> {
    use crate::session::phase::SessionPhase;
    use crate::session::timeline::SessionTimeline;

    let root = tempfile::tempdir()?;
    crate::session::checks::configure_fixture(root.path());
    let fixture = Box::pin(LiveHistoryFixture::start(initialize(&root, "mock"))).await?;
    let database = fixture.database()?;
    let history = crate::history::ReadStore::current(&fixture.handle.services.view.data_root)?;
    let mut timeline = SessionTimeline::new(fixture.session.clone());
    timeline.initialize_with_status(Vec::new(), None)?;
    let document = DocumentId("late-summary".into());
    let opened = timeline.open_with_history(
        &history,
        document.clone(),
        ViewId("late-summary".into()),
        WidthProfile::default(),
    )?;
    let hold = TestHoldId::new("goal-in-progress")?;
    fixture
        .script(vec![
            TestPromptStep::UnclassifiedMessageStart {
                item: "progress".into(),
                text: "Goal in progress".into(),
            },
            TestPromptStep::Barrier { id: hold.clone() },
        ])
        .await?;
    Box::pin(fixture.service.handle_request(
        Some(fixture.session.clone()),
        forge_protocol::RpcRequest::into_request(
            crate::protocol::SessionCommand::goal("ordered-goal", "First goal"),
            2,
        )?,
        &fixture.sink,
    ))
    .await?;
    fixture.wait(&hold).await?;
    fixture.wait_for_text("Goal in progress").await?;
    let first = fixture.wait_for_started_exchange(&database).await?;
    fixture
        .handle
        .sender
        .execute_identified(
            CommandRequest {
                id: CommandId::new("stop-goal")?,
                command: Command::CancelExchange(CancelExchangeRequest {
                    input: CancelledInputPolicy::Retain,
                    ..CancelExchangeRequest::default()
                }),
            },
            fixture.sink.clone(),
        )
        .await?;
    wait_for_close(&database, first).await?;
    let next = TestHoldId::new("later-chat")?;
    fixture
        .script(vec![TestPromptStep::Barrier { id: next.clone() }])
        .await?;
    fixture.submit("later", "Later chat").await?;
    fixture.wait(&next).await?;
    let later = history
        .latest_exchange(&fixture.session)?
        .context("later chat")?;
    assert_ne!(later.id, first.to_string());
    timeline.update_live_with_questions(
        Some(&mut Arc::new(later)),
        SessionPhase::Idle,
        false,
        None,
    )?;
    timeline.refresh_saved_exchanges(&history, [first.to_string().as_str()])?;
    timeline.sync(&document, opened.transcript.revision)?;
    let snapshot = timeline.snapshot(&document)?;
    let rows = snapshot
        .block
        .iter()
        .flat_map(|block| block.text.rows())
        .collect::<Vec<_>>();
    let goal = rows
        .iter()
        .position(|row| row.contains("First goal"))
        .context("goal row")?;
    let chat = rows
        .iter()
        .position(|row| row.contains("Later chat"))
        .context("chat row")?;
    assert!(
        goal < chat,
        "late summary moved the goal after the chat: {rows:?}"
    );
    fixture.release(&next).await?;
    fixture.finish().await
}

struct LiveHistoryFixture {
    service: SessionFixture,
    handle: Arc<SessionHandle>,
    session: String,
    control: MockResponseControl,
    writer: HistoryWriter,
    document: DocumentId,
    sink: MessageSender,
    errors: Arc<RequestFailures>,
    reader: JoinHandle<Result<()>>,
}

impl LiveHistoryFixture {
    async fn start(request: InitializeRequest) -> Result<Self> {
        let service = service();
        let opened = Box::pin(service.open_session(1, request)).await?;
        ensure!(
            opened.error().is_none(),
            "session initialization failed: {opened:?}"
        );
        let registry = service.registry().await?;
        let session = registry.initial_session_id().to_owned();
        let handle = registry.resolve(&session).await?;
        let (sink, output) = outbound::channel();
        let errors = Arc::new(RequestFailures::default());
        let reader = tokio::spawn(Arc::clone(&errors).collect(output));
        handle.wait_for_provider(&sink).await?;
        handle.attach_input(&sink)?;
        let document = DocumentId("live-history".into());
        Box::pin(service.document(
            Some(session.clone()),
            ViewRequest::Open {
                document: document.clone(),
                view: ViewId("transcript".into()),
                width: WidthProfile::default(),
            },
            &sink,
        ))
        .await?;
        let control = handle
            .provider_handle()
            .mock_response_control()
            .context("mock controls")?;
        let writer = HistoryWriter::for_root(&handle.services.view.data_root)?;
        Ok(Self {
            service,
            handle,
            session,
            control,
            writer,
            document,
            sink,
            errors,
            reader,
        })
    }

    async fn arm(&self, audit: &Arc<SelectAudit>) -> Result<()> {
        {
            let live = self.handle.session.lock().await;
            SelectAudit::install(
                crate::session::test::fixture_connection(&live),
                "session connection",
                audit,
            )?;
        }
        let connection = self.writer.connection()?;
        SelectAudit::install(&connection, "history writer", audit)?;
        drop(connection);
        let reader = crate::history::ReadStore::current(&self.handle.services.view.data_root)?;
        SelectAudit::install(
            crate::history::test::fixture_connection(&reader),
            "pooled history reader",
            audit,
        )?;
        Ok(())
    }

    async fn disarm(&self) -> Result<()> {
        {
            let live = self.handle.session.lock().await;
            crate::session::test::fixture_connection(&live)
                .authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;
        }
        self.writer
            .connection()?
            .authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;
        let reader = crate::history::ReadStore::current(&self.handle.services.view.data_root)?;
        crate::history::test::fixture_connection(&reader)
            .authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;
        Ok(())
    }

    fn database(&self) -> Result<Connection> {
        Ok(raw_connection(&self.handle.services.view.data_root)?)
    }

    /// Render committed rows from a fresh reader without replaying session events.
    fn saved_exchange_with_display(
        &self,
        exchange: i64,
        display: forge_transcript::heading::HeadingDisplay,
    ) -> Result<String> {
        let store = crate::history::HistoryStore::read_only(&self.handle.services.view.data_root)?;
        crate::history::test::fixture_connection(&store).authorizer(Some(
            |context: AuthContext<'_>| match context.action {
                AuthAction::Read {
                    table_name: "session_event",
                    ..
                } => Authorization::Deny,
                _ => Authorization::Allow,
            },
        ))?;
        let page = crate::history::saved_timeline::exchange(
                &store,
                forge_transcript::history::entry::HistoryView {
                    session_id: &self.session,
                    width: &WidthProfile::default(),
                    heading_display: display,
                },
                &exchange.to_string(),
                &Default::default(),
                None,
            )?
            .context("missing saved exchange")?;
        Ok(page
            .entry
            .block
            .iter()
            .flat_map(|block| block.text.rows())
            .collect::<Vec<_>>()
            .join("\n"))
    }

    async fn submit(&self, id: &str, text: &str) -> Result<()> {
        Box::pin(submit_input(
            &self.service,
            &self.handle,
            &self.session,
            2,
            id,
            text,
            &self.sink,
        ))
        .await
    }

    async fn script(&self, steps: Vec<TestPromptStep>) -> Result<()> {
        self.script_terminal(steps, TestPromptTerminal::Completed)
            .await
    }

    /// Queue a prompt with an explicit terminal outcome.
    async fn script_terminal(
        &self,
        steps: Vec<TestPromptStep>,
        terminal: TestPromptTerminal,
    ) -> Result<()> {
        self.control
            .apply_command(
                &self.session,
                MockResponseCommand::Script {
                    script: TestPromptScript {
                        acceptance: Default::default(),
                        steps,
                        terminal,
                    },
                },
            )
            .await?;
        Ok(())
    }

    async fn wait(&self, hold: &TestHoldId) -> Result<()> {
        self.control
            .apply_command(
                &self.session,
                MockResponseCommand::Wait {
                    id: hold.as_str().into(),
                },
            )
            .await?;
        Ok(())
    }

    async fn release(&self, hold: &TestHoldId) -> Result<()> {
        self.control
            .apply_command(
                &self.session,
                MockResponseCommand::Release {
                    id: hold.as_str().into(),
                },
            )
            .await?;
        Ok(())
    }

    async fn snapshot(&self) -> Result<BufferSnapshot> {
        Box::pin(self.service.document(
            Some(self.session.clone()),
            ViewRequest::Snapshot {
                document: self.document.clone(),
            },
            &self.sink,
        ))
        .await?
        .into_snapshot()
    }

    async fn wait_for_usage(&self, used: u64) -> Result<()> {
        while self
            .handle
            .services
            .view
            .context_usage()?
            .map(|usage| usage.used)
            != Some(used)
        {
            tokio::task::yield_now().await;
        }
        Ok(())
    }

    async fn wait_for_text(&self, text: &str) -> Result<()> {
        while !contains(&self.snapshot().await?, text) {
            tokio::task::yield_now().await;
        }
        Ok(())
    }

    async fn expand_tools(&self) -> Result<()> {
        use forge_buffer::node::{NodeDisplay, NodeKind};
        let mut expanded = std::collections::HashSet::new();
        while let Some(node) = self
            .snapshot()
            .await?
            .block
            .into_iter()
            .filter_map(|block| block.metadata.node)
            .find(|node| {
                matches!(
                    node.kind,
                    NodeKind::Thought | NodeKind::ToolGroup | NodeKind::Tool
                ) && node.display != NodeDisplay::Full
                    && expanded.insert(node.id.clone())
            })
        {
            Box::pin(self.service.document(
                Some(self.session.clone()),
                ViewRequest::Node {
                    request: forge_transcript::nodes::NodeRequest {
                        document: self.document.clone(),
                        view: ViewId("transcript".into()),
                        sequence: u64::try_from(expanded.len())?,
                        node: node.id.0,
                        generation: node.generation,
                        action: forge_transcript::nodes::NodeAction::SetExpansion {
                            expanded: true,
                        },
                        rows: 64,
                        width: WidthProfile::default(),
                    },
                },
                &self.sink,
            ))
            .await?;
        }
        Ok(())
    }

    async fn wait_for_started_exchange(&self, _database: &Connection) -> Result<i64> {
        loop {
            let started = {
                let timeline = self.handle.services.view.timeline.lock().unwrap();
                timeline
                    .unfinished_exchange()
                    .filter(|exchange| !exchange.turn.is_empty())
                    .map(|exchange| exchange.id.parse::<i64>())
            };
            if let Some(exchange_id) = started {
                return Ok(exchange_id?);
            }
            tokio::task::yield_now().await;
        }
    }

    async fn finish(self) -> Result<()> {
        let result = Box::pin(self.service.shutdown(std::time::Duration::from_secs(5))).await;
        self.reader.abort();
        result
    }
}

#[derive(Default)]
struct SelectAudit {
    first: Mutex<Option<(&'static str, &'static str)>>,
    phase: Mutex<&'static str>,
    denied: Notify,
}

#[derive(Default)]
struct RequestFailures {
    first: Mutex<Option<String>>,
    changed: Notify,
}

impl RequestFailures {
    /// Drain the output and keep the first failed response.
    async fn collect(self: Arc<Self>, mut output: outbound::MessageReceiver) -> Result<()> {
        use forge_protocol::message::Message;
        while let Some(frame) = output.recv().await? {
            let Message::Response(response) = frame.decode()? else {
                continue;
            };
            let Some(error) = response.error() else {
                continue;
            };
            let mut first = self.first.lock().unwrap();
            if first.is_none() {
                *first = Some(error.message.clone());
                self.changed.notify_one();
            }
        }
        Ok(())
    }
}

impl SelectAudit {
    fn install(connection: &Connection, name: &'static str, audit: &Arc<Self>) -> Result<()> {
        connection.flush_prepared_statement_cache();
        let audit = audit.clone();
        connection.authorizer(Some(move |context: AuthContext<'_>| {
            if !matches!(context.action, AuthAction::Select) {
                return Authorization::Allow;
            }
            let mut first = audit.first.lock().unwrap();
            if first.is_none() {
                *first = Some((name, *audit.phase.lock().unwrap()));
                audit.denied.notify_one();
            }
            Authorization::Deny
        }))?;
        Ok(())
    }

    fn phase(&self, phase: &'static str) {
        *self.phase.lock().unwrap() = phase;
    }

    async fn observe(
        &self,
        errors: &RequestFailures,
        work: impl Future<Output = Result<()>>,
    ) -> Result<()> {
        let result = tokio::select! {
            biased;
            _ = self.denied.notified() => Ok(()),
            _ = errors.changed.notified() => Ok(()),
            result = work => result,
        };
        let error = errors.first.lock().unwrap();
        if let Some((connection, phase)) = self.first.lock().unwrap().as_ref() {
            crate::error::bail!(
                "live history requested a SELECT on the {connection} while {phase}\nrequest error: {error:?}"
            );
        }
        if let Some(error) = error.as_deref() {
            crate::error::bail!(
                "live history request failed while {}: {error}",
                self.phase.lock().unwrap()
            );
        }
        result
    }
}

fn announced_tool(id: &ItemId) -> TestPromptStep {
    TestPromptStep::ToolEvent {
        id: id.clone(),
        event: TestToolEvent::Announced {
            descriptor: ToolDescriptor {
                name: "orchard_tool".into(),
                title: "Stream output".into(),
                semantics: Default::default(),
                arguments: InspectableArguments::empty(),
            },
        },
    }
}

fn contains(snapshot: &BufferSnapshot, text: &str) -> bool {
    snapshot
        .block
        .iter()
        .flat_map(|block| block.text.rows())
        .any(|row| row.contains(text))
}

async fn wait_for_close(database: &Connection, exchange_id: i64) -> Result<()> {
    loop {
        let closed: bool = database.query_row(
            "SELECT closed_at_ms IS NOT NULL FROM exchange WHERE id = ?1",
            [exchange_id],
            |row| row.get(0),
        )?;
        if closed {
            return Ok(());
        }
        tokio::task::yield_now().await;
    }
}
