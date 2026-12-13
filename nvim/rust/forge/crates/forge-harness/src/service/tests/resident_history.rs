//! Exercise live history transactions through the native owner and MockProvider.

use super::super::{InitializeRequest, SessionController, SessionFixture};
use super::bootstrap::{initialize, service};
use super::owner_transition::submit_input;
use crate::buffer::session::PresentationRequest;
use crate::exchange::command::{
    CancelExchangeRequest, CancellationOutcome, CancelledInputPolicy, Command, CommandId,
    CommandOutcome, CommandRequest, InputControl,
};
use crate::provider::mock_response::{MockResponseCommand, MockResponseControl};
use crate::storage::test::raw_connection;
use crate::storage::writer::HistoryWriter;
use anyhow::{Context, Result, ensure};
use forge_buffer::{
    identity::{DocumentId, ViewId},
    patch::BufferSnapshot,
    width::WidthProfile,
};
use forge_protocol::outbound::{self, MessageSender};
use forge_provider_api::{
    InspectableArguments, ItemId, ProviderFailureKind, ToolDescriptor, ToolOutcome,
    TurnUsageReport, UsageReportId,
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
use serde_json::json;
use std::{
    future::Future,
    sync::{Arc, Mutex},
};
use tokio::{sync::Notify, task::JoinHandle};

/// Show a failed turn's explanation once after the host settles the exchange.
#[tokio::test]
async fn provider_error_message_survives_exchange_close() -> Result<()> {
    let root = tempfile::tempdir()?;
    let fixture = Box::pin(LiveHistoryFixture::start(initialize(&root, "mock"))).await?;
    let database = fixture.database()?;
    let message = "The amber ledger declined revision Ω42.";
    fixture
        .script_terminal(
            vec![],
            TestPromptTerminal::FailedWithMessage {
                kind: ProviderFailureKind::Unknown,
                message: message.into(),
            },
        )
        .await?;
    fixture.submit("first", "First question").await?;
    let exchange = fixture.wait_for_started_exchange(&database).await?;
    wait_for_close(&database, exchange).await?;
    while fixture.controller.coordinator.execution.available_permits() == 0 {
        tokio::task::yield_now().await;
    }
    let snapshot = fixture.snapshot().await?;
    let live = snapshot
        .block
        .iter()
        .flat_map(|block| block.text.rows())
        .collect::<Vec<_>>()
        .join("\n");
    assert_eq!(live.matches(message).count(), 1, "{live}");
    let saved = fixture.saved_exchange_text(exchange)?;
    assert_eq!(saved.matches(message).count(), 1, "{saved}");

    fixture
        .script(vec![TestPromptStep::Message {
            content: TestMessageContent::Response,
            text: "Second answer.".into(),
        }])
        .await?;
    fixture.submit("second", "Second question").await?;
    fixture.wait_for_text("Second answer.").await?;
    let second: i64 = database.query_row(
        "SELECT id FROM exchange WHERE session_id = ?1 AND id > ?2 ORDER BY id LIMIT 1",
        params![fixture.session, exchange],
        |row| row.get(0),
    )?;
    wait_for_close(&database, second).await?;
    let saved = fixture.saved_exchange_text(second)?;
    assert!(saved.contains("Second answer."), "{saved}");
    assert!(!saved.contains(message), "{saved}");
    let submissions = fixture.control.submitted_inputs(&fixture.session);
    assert_eq!(submissions.len(), 2);
    for (submission, expected) in submissions
        .iter()
        .zip(["First question", "Second question"])
    {
        assert_eq!(
            submission.turn.user_input(),
            Some(&forge_provider_api::PromptInput::Text(expected.into()))
        );
    }
    let history = crate::storage::SqliteStore::read_only(&fixture.controller.data_root)?
        .list_exchange(&fixture.session)?;
    assert_eq!(history.len(), 2);
    assert_eq!(history[0].state(), crate::exchange::ExchangeState::Failed);
    assert_eq!(history[1].state(), crate::exchange::ExchangeState::Complete);
    assert_eq!((history[0].turn.len(), history[1].turn.len()), (1, 1));
    fixture.finish().await
}

/// A binding-only report must reach the current heading before any further item arrives.
#[tokio::test]
async fn context_growth_reaches_live_and_reopened_exchange() -> Result<()> {
    context_growth_scenario(true).await
}

#[tokio::test]
async fn context_growth_is_collected_while_hidden() -> Result<()> {
    context_growth_scenario(false).await
}

async fn context_growth_scenario(visible: bool) -> Result<()> {
    use crate::settings::{PortableSettings, SettingScope, SettingTarget, SettingsStore};
    use forge_transcript::heading::HeadingDisplay;
    let root = tempfile::tempdir()?;
    let workspace = crate::broker::test::git_repository();
    let mut request = initialize(&root, "mock");
    request.workspace = workspace.path().to_string_lossy().into_owned();
    SettingsStore::open(std::path::Path::new(&request.data_root))?.patch(
        SettingTarget {
            scope: SettingScope::Global,
            workspace: &request.workspace,
            session: "",
        },
        &PortableSettings {
            show_context_growth: Some(visible),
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
        fixture
            .script(vec![
                TestPromptStep::Message {
                    content: TestMessageContent::Commentary,
                    text: format!("Working on {input}"),
                },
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
            ])
            .await?;
        fixture.submit(input, input).await?;
        fixture.wait(&hold).await?;
        while fixture
            .controller
            .observer
            .context_usage()?
            .map(|value| value.used)
            != Some(used)
        {
            tokio::task::yield_now().await;
        }
        let exchange: i64 = database.query_row(
            "SELECT max(id) FROM exchange WHERE session_id = ?1",
            [&fixture.session],
            |row| row.get(0),
        )?;
        let snapshot = fixture.snapshot().await?;
        let label = "ctx 42.1k → 58.7k";
        let expected = visible && input == "growth";
        assert_eq!(
            contains(&snapshot, label),
            expected,
            "live heading during {input}"
        );
        if input == "growth" && !visible {
            fixture
                .controller
                .presentation
                .lock()
                .unwrap()
                .set_heading_display(display)?;
            assert!(contains(&fixture.snapshot().await?, label));
        }
        fixture.release(&hold).await?;
        fixture.wait(&estimate).await?;
        while fixture
            .controller
            .observer
            .context_usage()?
            .map(|value| value.used)
            != Some(used + 101)
        {
            tokio::task::yield_now().await;
        }
        assert_eq!(
            contains(&fixture.snapshot().await?, label),
            input == "growth"
        );
        fixture.release(&estimate).await?;
        wait_for_close(&database, exchange).await?;
        if input == "growth" {
            let endpoints: (i64, i64, i64) = database.query_row(
                "SELECT context_before, context_after, context_compacted FROM exchange_summary WHERE exchange_id = ?1",
                [exchange], |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?)),
            )?;
            assert_eq!(endpoints, (42_100, 58_700, 0));
            let turn: (i64, i64, i64) = database.query_row(
                "SELECT context_before, context_after, context_compacted FROM turn WHERE exchange_id = ?1",
                [exchange], |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?)),
            )?;
            assert_eq!(turn, endpoints);
            assert!(
                fixture
                    .saved_exchange_with_display(exchange, display)?
                    .contains(label)
            );
        }
    }
    fixture.finish().await
}

/// Keep completed source visible across a later prose append in the same message.
#[tokio::test]
async fn streaming_prose_preserves_completed_fence() -> Result<()> {
    let root = tempfile::tempdir()?;
    let workspace = crate::broker::test::git_repository();
    let mut request = initialize(&root, "mock");
    request.workspace = workspace.path().to_string_lossy().into_owned();
    let fixture = Box::pin(LiveHistoryFixture::start(request)).await?;
    let incomplete = TestHoldId::new("incomplete")?;
    let code = TestHoldId::new("code")?;
    let prose = TestHoldId::new("prose")?;
    fixture
        .script(vec![
            TestPromptStep::UnclassifiedMessageStart {
                item: "answer".into(),
                text: "Intro\n\n```rust\nfn sta".into(),
            },
            TestPromptStep::Barrier {
                id: incomplete.clone(),
            },
            TestPromptStep::MessageDelta {
                item: "answer".into(),
                text: "ble() {}".into(),
            },
            TestPromptStep::MessageDelta {
                item: "answer".into(),
                text: "\n```\n\nMore".into(),
            },
            TestPromptStep::Barrier { id: code.clone() },
            TestPromptStep::MessageDelta {
                item: "answer".into(),
                text: " prose".into(),
            },
            TestPromptStep::Barrier { id: prose.clone() },
            TestPromptStep::MessageCompletion {
                item: "answer".into(),
                content: TestMessageContent::Response,
            },
        ])
        .await?;
    fixture.submit("fence-input", "Show code").await?;
    fixture.wait(&incomplete).await?;
    fixture.wait_for_text("fn sta").await?;
    let pending = fixture.snapshot().await?;
    let partial = pending
        .block
        .iter()
        .find(|block| block.text.rows().any(|row| row.contains("fn sta")))
        .context("missing partial fence")?;
    assert!(partial.metadata.visible_decoration.is_empty());
    assert!(!partial.text.rows().any(|row| row.contains("Intro")));
    fixture.release(&incomplete).await?;
    fixture.wait(&code).await?;
    fixture.wait_for_text("More").await?;
    let initial = fixture.snapshot().await?;
    let sync = Box::pin(fixture.service.document(
        Some(fixture.session.clone()),
        PresentationRequest::Sync {
            document: fixture.document.clone(),
            revision: initial.revision,
        },
        &fixture.sink,
    ))
    .await?;
    assert_eq!(sync["syntax_pending"], false);
    let before = loop {
        let snapshot = fixture.snapshot().await?;
        if snapshot.block.iter().any(|block| {
            block.text.rows().any(|row| row.contains("fn stable"))
                && !block.metadata.visible_decoration.is_empty()
        }) {
            break snapshot;
        }
        tokio::task::yield_now().await;
    };
    let fence = before
        .block
        .iter()
        .find(|block| block.text.rows().any(|row| row.contains("fn stable")))
        .context("missing fence")?;
    assert!(!fence.metadata.visible_decoration.is_empty());
    assert_eq!(partial.id, fence.id);
    fixture.release(&code).await?;
    fixture.wait(&prose).await?;
    fixture.wait_for_text("More prose").await?;
    let after = fixture.snapshot().await?;
    let current = after
        .block
        .iter()
        .find(|block| block.id == fence.id)
        .context("lost fence")?;
    assert_eq!(
        current.metadata.visible_decoration,
        fence.metadata.visible_decoration
    );
    assert_eq!(current.text, fence.text);
    let sync = Box::pin(fixture.service.document(
        Some(fixture.session.clone()),
        PresentationRequest::Sync {
            document: fixture.document.clone(),
            revision: before.revision,
        },
        &fixture.sink,
    ))
    .await?;
    assert!(sync["snapshot"].is_null());
    let patch = sync["patch"].to_string();
    assert!(patch.contains("prose"), "{patch}");
    assert!(
        !patch.contains("fn stable") && !patch.contains("@keyword"),
        "{patch}"
    );
    fixture.release(&prose).await?;
    fixture.finish().await
}

/// Stream normal model work and an owed check continuation under one resident exchange.
#[tokio::test]
async fn resident_exchange_observations_and_close_issue_no_sql_selects() -> Result<()> {
    Box::pin(resident_exchange()).await
}

async fn resident_exchange() -> Result<()> {
    let root = tempfile::tempdir()?;
    let workspace = crate::broker::test::git_repository();
    crate::checks::configure_fixture(workspace.path());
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
            text: "resident work".into(),
        },
        TestPromptStep::MessageCompletion {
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
            report: TurnUsageReport::accounting(
                UsageReportId::new("resident-usage")?,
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
                .context("valid resident window")?,
        },
        TestPromptStep::Barrier { id: hold.clone() },
    ];
    fixture.script(steps).await?;
    fixture
        .script(vec![TestPromptStep::Message {
            content: TestMessageContent::Response,
            text: "The resident exchange finished.".into(),
        }])
        .await?;
    let audit = Arc::new(SelectAudit::default());
    fixture.arm(&audit).await?;
    let outcome = audit.observe(&fixture.errors, Box::pin(async {
        audit.phase("opening the native exchange");
        fixture.submit("live-input", "Keep this exchange resident").await?;
        fixture.wait(&before_output).await?;
        let exchange_id = fixture.wait_for_started_exchange(&database).await?;
        loop {
            let started: bool = database.query_row(
                "SELECT EXISTS (SELECT 1 FROM tool_call WHERE exchange_id = ?1 AND started_at_ms IS NOT NULL)",
                [exchange_id], |row| row.get(0),
            )?;
            let presented = {
                let presentation = fixture.controller.presentation.lock().unwrap();
                presentation.live_exchange(&exchange_id.to_string()).is_some_and(|exchange| {
                    exchange.turn.last().is_some_and(|turn| exchange.tool(turn.id(), &tool).is_some())
                })
            };
            if started && presented {
                break;
            }
            tokio::task::yield_now().await;
        }
        let before_append = *fixture.writer.commits().borrow();
        audit.phase("streaming and expanding live tool output");
        fixture.release(&before_output).await?;
        fixture.wait(&after_output).await?;
        fixture.expand_tools().await?;
        fixture.wait_for_text("live only λ output").await?;
        assert_eq!(*fixture.writer.commits().borrow(), before_append, "tool output committed a history write");
        fixture.release(&after_output).await?;
        fixture.wait(&hold).await?;
        audit.phase("applying native observations");
        fixture.wait_for_text("Applying resident work").await?;
        audit.phase("redrawing the active exchange");
        let baseline: String = database.query_row(
            "SELECT baseline_checkpoint_id FROM exchange WHERE id = ?1 AND closing_checkpoint_id IS NULL",
            [exchange_id], |row| row.get(0),
        )?;
        let resident = loop {
            {
                let presentation = fixture.controller.presentation.lock().unwrap();
                if let Some(resident) = presentation.live_exchange(&exchange_id.to_string())
                {
                    break resident.clone();
                }
            }
            tokio::task::yield_now().await;
        };
        let active_checkpoint_count: i64 = database.query_row("SELECT count(*) FROM checkpoint", [], |row| row.get(0))?;
        assert_eq!(active_checkpoint_count, initial_checkpoint_count + 1);
        drop(fixture.controller.broker.lock().await);
        let before_snapshot = *fixture.writer.commits().borrow();
        let snapshot = fixture.snapshot().await?;
        assert!(contains(&snapshot, "Applying resident work"));
        let synchronized = Box::pin(fixture.service.document(
            Some(fixture.session.clone()),
            PresentationRequest::Sync {
                document: fixture.document.clone(),
                revision: snapshot.revision,
            },
            &fixture.sink,
        )).await?;
        assert!(synchronized["snapshot"].is_null());
        assert_eq!(*fixture.writer.commits().borrow(), before_snapshot, "redraw committed a history write");
        let finish_check = crate::checks::hold_tool_check(
            fixture.controller.checks.clone(), &resident, &resident.turn[0].provider().scope,
            "resident-continuation-check",
        )?;
        std::fs::write(workspace.path().join("seed.txt"), "workspace change\n")?;
        audit.phase("continuing and closing the exchange");
        fixture.release(&hold).await?;
        loop {
            let first_turn_finished: bool = database.query_row(
                "SELECT finished_at_ms IS NOT NULL FROM turn WHERE exchange_id = ?1 ORDER BY id LIMIT 1",
                [exchange_id], |row| row.get(0),
            )?;
            if first_turn_finished {
                break;
            }
            tokio::task::yield_now().await;
        }
        finish_check()?;
        fixture.controller.exchange_owner.input_ready(fixture.sink.clone()).await?;
        fixture.wait_for_text("The resident exchange finished.").await?;
        wait_for_close(&database, exchange_id).await?;
        while fixture.controller.coordinator.execution.available_permits() == 0 {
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
        let legacy: bool = database.query_row(
            "SELECT EXISTS (SELECT 1 FROM sqlite_schema WHERE name IN ('session_event', 'content_chunk', 'checklist_item', 'checklist'))
                 OR EXISTS (SELECT 1 FROM pragma_table_info('tool_call') WHERE name LIKE 'output_%')
                 OR EXISTS (SELECT 1 FROM pragma_table_info('turn') WHERE name = 'timeline_snapshot_artifact_id')",
            [], |row| row.get(0),
        )?;
        assert!(!legacy);
        Ok(())
    })).await;
    fixture.disarm().await?;
    outcome?;
    fixture.finish().await
}

/// Save the completed answer and admit the next prompt when only checkpoint storage fails.
#[tokio::test]
async fn closing_checkpoint_failure_does_not_block_the_next_prompt() -> Result<()> {
    let root = tempfile::tempdir()?;
    let workspace = tempfile::tempdir()?;
    forge_git::test_support::init_repository(workspace.path());
    forge_git::test_support::set_identity(workspace.path());
    std::fs::write(workspace.path().join("seed.txt"), "before\n")?;
    forge_git::test_support::stage_and_commit(workspace.path(), &["seed.txt"], "Seed");
    crate::checks::configure_fixture(workspace.path());
    let mut request = initialize(&root, "mock");
    request.workspace = workspace.path().to_string_lossy().into_owned();
    let fixture = Box::pin(LiveHistoryFixture::start(request)).await?;
    let database = fixture.database()?;
    let hold = TestHoldId::new("before-closing-checkpoint")?;
    fixture
        .script(vec![
            TestPromptStep::Barrier { id: hold.clone() },
            TestPromptStep::Message {
                content: TestMessageContent::Response,
                text: "First answer.".into(),
            },
        ])
        .await?;
    fixture.submit("first", "First question").await?;
    fixture.wait(&hold).await?;
    let exchange = fixture.wait_for_started_exchange(&database).await?;
    loop {
        let baseline: bool = database.query_row(
            "SELECT baseline_checkpoint_id IS NOT NULL FROM exchange WHERE id = ?1",
            [exchange],
            |row| row.get(0),
        )?;
        if baseline {
            break;
        }
        tokio::task::yield_now().await;
    }
    std::fs::write(workspace.path().join("seed.txt"), "after\n")?;
    database.execute_batch(
        "CREATE TRIGGER reject_closing_checkpoint BEFORE UPDATE OF closing_checkpoint_id ON exchange
         WHEN NEW.closing_checkpoint_id IS NOT NULL
         BEGIN SELECT RAISE(ABORT, 'test refused closing checkpoint'); END;",
    )?;
    fixture.release(&hold).await?;
    SelectAudit::default()
        .observe(
            &fixture.errors,
            Box::pin(async {
                loop {
                    let (closed, failed): (bool, bool) = database.query_row(
                        "SELECT closed_at_ms IS NOT NULL,
                 COALESCE(json_extract(close_intent_json, '$.outcome') = 'failed', FALSE)
                 FROM exchange WHERE id = ?1",
                        [exchange],
                        |row| Ok((row.get(0)?, row.get(1)?)),
                    )?;
                    assert!(
                        !failed,
                        "the checkpoint failure prevented the successful exchange close"
                    );
                    if closed {
                        break;
                    }
                    tokio::task::yield_now().await;
                }
                let (state, after, diagnostic): (i64, Option<String>, String) = database.query_row(
            "SELECT state, closing_checkpoint_id, close_diagnostic FROM exchange WHERE id = ?1",
            [exchange],
            |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?)),
        )?;
                assert_eq!(state, 3);
                assert!(after.is_none());
                assert!(
                    diagnostic.contains("test refused closing checkpoint"),
                    "{diagnostic}"
                );
                database.execute_batch("DROP TRIGGER reject_closing_checkpoint")?;
                fixture
                    .script(vec![TestPromptStep::Message {
                        content: TestMessageContent::Response,
                        text: "Second answer.".into(),
                    }])
                    .await?;
                fixture.submit("second", "Second question").await?;
                fixture.wait_for_text("Second answer.").await?;
                Ok(())
            }),
        )
        .await?;
    fixture.finish().await
}

/// Acknowledge Stop and settle only the selected exchange while the interrupt stays unanswered.
#[tokio::test(start_paused = true)]
async fn resident_stop_settles_owned_work_without_replaying_history() -> Result<()> {
    Box::pin(resident_stop(false)).await
}

/// Retract a task continuation that never produced output while history reads stay denied.
#[tokio::test(start_paused = true)]
async fn resident_stop_retracts_an_output_free_continuation_without_sql_selects() -> Result<()> {
    Box::pin(resident_stop(true)).await
}

async fn resident_stop(output_free: bool) -> Result<()> {
    let root = tempfile::tempdir()?;
    crate::checks::configure_fixture(root.path());
    let fixture = Box::pin(LiveHistoryFixture::start(initialize(&root, "mock"))).await?;
    let database = fixture.database()?;
    let unrelated: i64 = database.query_row(
        "INSERT INTO exchange (session_id, state, opened_at_ms, opening_kind)
         VALUES (?1, 0, 0, 0) RETURNING id",
        [&fixture.session],
        |row| row.get(0),
    )?;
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
            .dispatch(&fixture.session, MockResponseCommand::HoldInterrupt)
            .await?;
    }
    steps.push(TestPromptStep::Barrier { id: hold.clone() });
    fixture.script(steps).await?;
    let continuation = if output_free {
        let mut store = crate::storage::SqliteStore::open(&fixture.controller.data_root)?;
        let tasks = &fixture.controller.task_controller;
        tasks.change(
            &mut store,
            None,
            crate::task::TaskChange::Install(Box::new(crate::task::Task::goal(
                "Resume the resident goal".into(),
                Default::default(),
                1,
            ))),
            1,
        )?;
        let task = tasks.current()?.context("installed goal")?;
        tasks.change(
            &mut store,
            Some(&task.revision),
            crate::task::TaskChange::Pause,
            1,
        )?;
        drop(store);
        Box::pin(fixture.service.dispatch(
            Some(fixture.session.clone()),
            forge_protocol::message::Request {
                id: 2,
                method: "session.active.command.apply".into(),
                params: json!({"operation_id":"resume-resident-goal","action":"resume"}),
            },
            &fixture.sink,
        ))
        .await?;
        fixture.wait(&hold).await?;
        let exchange = fixture.wait_for_started_exchange(&database).await?;
        drop(fixture.controller.broker.lock().await);
        assert!(
            fixture
                .controller
                .presentation
                .lock()
                .unwrap()
                .live_exchange(&exchange.to_string())
                .is_some_and(|exchange| {
                    matches!(
                        exchange.opening,
                        crate::exchange::ExchangeOpening::TaskContinuation { .. }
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
        let exchange_id = if let Some(exchange_id) = continuation {
            exchange_id
        } else {
            audit.phase("opening the native exchange");
            fixture.submit("live-input", "Stop this exchange").await?;
            fixture.wait(&hold).await?;
            fixture.wait_for_started_exchange(&database).await?
        };
        audit.phase("applying native observations");
        if !output_free {
            fixture.wait_for_text("Preserve the visible prefix").await?;
            audit.phase("queuing the next input");
            let control_revision = fixture.controller.coordinator.submissions.snapshot()?.control_revision;
            fixture.service.dispatch(
                Some(fixture.session.clone()),
                forge_protocol::message::Request {
                    id: 3,
                    method: "session.active.input.apply".into(),
                    params: json!({"id":"queued-input", "control_revision":control_revision,
                        "action":{"kind":"submit","message":{
                            "id":"queued-input","text":"Keep this queued draft","intent":"queue","attachments":[]}}}),
                },
                &fixture.sink,
            ).await?;
        }
        audit.phase("stopping the resident exchange");
        let requested = tokio::time::Instant::now();
        let stopped = fixture.controller.exchange_owner.execute_identified(
            CommandRequest {
                id: CommandId::new("resident-stop")?,
                command: Command::CancelExchange(CancelExchangeRequest {
                    input: if output_free {
                        CancelledInputPolicy::RestoreIfUnconsumed
                    } else {
                        CancelledInputPolicy::Retain
                    },
                    ..CancelExchangeRequest::default()
                }),
                input_control: InputControl::AtExecution,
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
                    let retracted_and_collected: bool = database.query_row(
                        "SELECT retracted_at_ms IS NOT NULL
                                AND EXISTS (SELECT 1 FROM turn
                                            WHERE exchange_id = exchange.id AND native_completed_at_ms IS NOT NULL)
                         FROM exchange WHERE id = ?1",
                        [exchange_id], |row| row.get(0),
                    )?;
                    if retracted_and_collected {
                        return Ok::<(), anyhow::Error>(());
                    }
                    tokio::time::sleep(std::time::Duration::from_millis(100)).await;
                }
            }).await;
            match retraction {
                Ok(result) => result?,
                Err(_) => {
                    let row: (i64, Option<i64>, Option<i64>, Option<String>, Option<i64>) =
                        database.query_row(
                            "SELECT e.state, e.retracted_at_ms, t.finished_at_ms, t.provider_boundary_id,
                                    t.native_completed_at_ms
                             FROM exchange AS e JOIN turn AS t ON t.exchange_id = e.id
                             WHERE e.id = ?1",
                            [exchange_id],
                            |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?, row.get(3)?, row.get(4)?)),
                        )?;
                    anyhow::bail!(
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
            let pending = fixture.controller.coordinator.submissions.snapshot()?;
            assert!(pending.messages.iter().any(|message| message.id == "queued-input"));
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

/// A late saved summary must precede a newer root already visible to the editor.
#[tokio::test]
async fn late_cancelled_goal_preserves_transcript_order() -> Result<()> {
    use crate::buffer::session::SessionPresentation;
    use crate::session::state_machine::SessionPhase;

    let root = tempfile::tempdir()?;
    crate::checks::configure_fixture(root.path());
    let fixture = Box::pin(LiveHistoryFixture::start(initialize(&root, "mock"))).await?;
    let database = fixture.database()?;
    let history = crate::storage::HistoryReader::current(&fixture.controller.data_root)?;
    let mut presentation = SessionPresentation::new(fixture.session.clone());
    presentation.initialize(Vec::new())?;
    let document = DocumentId("late-summary".into());
    let opened = presentation.open_with_history(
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
    Box::pin(fixture.service.dispatch(
        Some(fixture.session.clone()),
        forge_protocol::message::Request {
            id: 2,
            method: "session.active.goal.set".into(),
            params: json!({"operation_id":"ordered-goal","objective":"First goal"}),
        },
        &fixture.sink,
    ))
    .await?;
    fixture.wait(&hold).await?;
    fixture.wait_for_text("Goal in progress").await?;
    let first = fixture.wait_for_started_exchange(&database).await?;
    fixture
        .controller
        .exchange_owner
        .execute_identified(
            CommandRequest {
                id: CommandId::new("stop-goal")?,
                command: Command::CancelExchange(CancelExchangeRequest {
                    input: CancelledInputPolicy::Retain,
                    ..CancelExchangeRequest::default()
                }),
                input_control: InputControl::AtExecution,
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
    presentation.update_live(Some(later), SessionPhase::Idle, false)?;
    presentation.refresh_indexed_exchange(&history, &first.to_string())?;
    presentation.sync(&document, opened.transcript.revision)?;
    let snapshot = presentation.snapshot(&document)?;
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
    controller: Arc<SessionController>,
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
        let controller = registry.resolve(&session).await?;
        let (sink, mut output) = outbound::channel();
        let errors = Arc::new(RequestFailures::default());
        let observed_errors = Arc::clone(&errors);
        let sink = sink.observe_responses(move |response| {
            if let Some(error) = response.error() {
                let mut first = observed_errors.first.lock().unwrap();
                if first.is_none() {
                    *first = Some(error.message.clone());
                    observed_errors.changed.notify_one();
                }
            }
            Ok(())
        });
        let reader = tokio::spawn(async move {
            while output.recv().await?.is_some() {}
            Ok(())
        });
        controller.wait_for_provider(&sink).await?;
        controller.attach_input(&sink).await?;
        let document = DocumentId("resident-history".into());
        Box::pin(service.document(
            Some(session.clone()),
            PresentationRequest::Open {
                document: document.clone(),
                view: ViewId("transcript".into()),
                width: WidthProfile::default(),
            },
            &sink,
        ))
        .await?;
        let control = controller
            .provider_handle()
            .mock_response_control()
            .context("mock controls")?;
        let writer = HistoryWriter::for_root(&controller.data_root)?;
        Ok(Self {
            service,
            controller,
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
            let broker = self.controller.broker.lock().await;
            SelectAudit::install(
                crate::broker::test::owner_fixture_connection(&broker),
                "broker connection",
                audit,
            )?;
        }
        let connection = self.writer.connection()?;
        SelectAudit::install(&connection, "history writer", audit)?;
        drop(connection);
        let reader = crate::storage::HistoryReader::current(&self.controller.data_root)?;
        SelectAudit::install(
            crate::storage::test::fixture_connection(&reader),
            "pooled history reader",
            audit,
        )?;
        Ok(())
    }

    async fn disarm(&self) -> Result<()> {
        {
            let broker = self.controller.broker.lock().await;
            crate::broker::test::owner_fixture_connection(&broker)
                .authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;
        }
        self.writer
            .connection()?
            .authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;
        let reader = crate::storage::HistoryReader::current(&self.controller.data_root)?;
        crate::storage::test::fixture_connection(&reader)
            .authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;
        Ok(())
    }

    fn database(&self) -> Result<Connection> {
        Ok(raw_connection(&self.controller.data_root)?)
    }

    /// Render committed rows from a fresh reader without replaying session events.
    fn saved_exchange_text(&self, exchange: i64) -> Result<String> {
        self.saved_exchange_with_display(exchange, Default::default())
    }

    fn saved_exchange_with_display(
        &self,
        exchange: i64,
        display: forge_transcript::heading::HeadingDisplay,
    ) -> Result<String> {
        let store = crate::storage::SqliteStore::read_only(&self.controller.data_root)?;
        crate::storage::test::fixture_connection(&store).authorizer(Some(
            |context: AuthContext<'_>| match context.action {
                AuthAction::Read {
                    table_name: "session_event",
                    ..
                } => Authorization::Deny,
                _ => Authorization::Allow,
            },
        ))?;
        let page = store
            .indexed_transcript_expansion_with_usage(
                &self.session,
                &exchange.to_string(),
                &WidthProfile::default(),
                &Default::default(),
                display,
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
            &self.controller,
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
            .dispatch(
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
            .dispatch(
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
            .dispatch(
                &self.session,
                MockResponseCommand::Release {
                    id: hold.as_str().into(),
                },
            )
            .await?;
        Ok(())
    }

    async fn snapshot(&self) -> Result<BufferSnapshot> {
        Ok(serde_json::from_value(
            Box::pin(self.service.document(
                Some(self.session.clone()),
                PresentationRequest::Snapshot {
                    document: self.document.clone(),
                },
                &self.sink,
            ))
            .await?,
        )?)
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
                serde_json::from_value(json!({
                    "operation": "node", "document": self.document, "view": "transcript",
                    "sequence": expanded.len(), "node": node.id, "generation": node.generation,
                    "action": "set_expansion", "expanded": true, "rows": 64,
                    "width": WidthProfile::default(),
                }))?,
                &self.sink,
            ))
            .await?;
        }
        Ok(())
    }

    async fn wait_for_started_exchange(&self, database: &Connection) -> Result<i64> {
        use rusqlite::OptionalExtension;
        loop {
            if let Some(exchange_id) = database
                .query_row(
                    "SELECT e.id FROM exchange AS e JOIN turn AS t ON t.exchange_id = e.id
                 WHERE e.session_id = ?1 AND t.started_at_ms IS NOT NULL
                 ORDER BY t.id LIMIT 1",
                    [&self.session],
                    |row| row.get(0),
                )
                .optional()?
            {
                return Ok(exchange_id);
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
            anyhow::bail!(
                "live history requested a SELECT on the {connection} while {phase}\nrequest error: {error:?}"
            );
        }
        if let Some(error) = error.as_deref() {
            anyhow::bail!(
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
                name: "resident_tool".into(),
                title: "Stream output".into(),
                semantics: Default::default(),
                arguments: InspectableArguments::new(json!({})),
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
