use super::{
    projection::{Transcript, text},
    settled,
};
use forge_buffer::{
    node::{NodeDisplay, NodeKind},
    patch::BufferSnapshot,
};
use forge_harness::error::{Context, Result};
use forge_harness::protocol::SessionCommand;
use forge_harness::protocol::configuration::ConfigureSession;
use forge_harness::protocol::input::SessionStatus;
use forge_harness::protocol::input::{ApplyInput, GetInput, InputAction, InputDelivery};
use forge_harness::task::TaskStatus;
use forge_harness::{
    exchange::{ExchangeOpening, ExchangeState},
    session::SessionStore,
};
use forge_provider_api::{
    CompactionState, ReasoningKind, TestMessageContent,
    testing::{TestPromptStep, TestPromptTerminal},
};
use forge_test::Test;
use forge_test::provider::step::{
    barrier, collection_barrier, commentary, read_file, response, tool,
};
use serde::Serialize;

/// Keep pending steering in status while the provider continues producing output.
#[tokio::test(start_paused = true)]
async fn pending_steers_stay_in_status() -> Result<()> {
    let mut test = Test::new().await?;
    let transcript = Transcript::open(&test, Default::default()).await?;
    test.provider().hold_steer().await?;
    test.provider()
        .turn([
            commentary("Reading files"),
            barrier("reading"),
            commentary("Writing notes"),
            barrier("writing"),
        ])
        .await?;
    let opening = test.submit("Review").await?;
    test.client.wait(&test.session, "reading").await?;
    while !text(&transcript.snapshot().await?).contains("Reading files") {
        tokio::task::yield_now().await;
    }
    for (id, prompt) in [("first", "Which files?"), ("second", "Why?")] {
        test.client.submit(&test.session, id, prompt).await?;
        let frame = transcript.snapshot().await?;
        let sync = transcript.sync(frame.revision).await?;
        assert!(!text(&sync.status).contains(prompt));
        assert!(sync.can_interrupt_steering);
        assert!(sync.activity_due_in_ms.is_some_and(|delay| delay <= 64));
        tokio::time::advance(std::time::Duration::from_millis(63)).await;
        let status = text(&transcript.sync(frame.revision).await?.status);
        assert!(!status.contains(prompt), "{status}");
        if id == "second" {
            assert!(status.contains("Which files?"));
        }
        tokio::time::advance(std::time::Duration::from_millis(1)).await;
        let sync = transcript.sync(frame.revision).await?;
        assert!(
            text(&sync.status).contains(prompt),
            "{}",
            text(&sync.status)
        );
        let visible = text(&transcript.snapshot().await?);
        assert!(!visible.contains(prompt), "{visible}");
    }
    // Stop and shutdown own independent deadlines that must not auto-advance.
    tokio::time::resume();
    test.client.release(&test.session, "reading").await?;
    test.client.wait(&test.session, "writing").await?;
    while !text(&transcript.snapshot().await?).contains("Writing notes") {
        tokio::task::yield_now().await;
    }
    let frame = transcript.snapshot().await?;
    let status = text(&transcript.sync(frame.revision).await?.status);
    assert!(
        status.contains("Which files?") && status.contains("Why?"),
        "{status}"
    );
    let visible = text(&transcript.snapshot().await?);
    assert!(visible.contains("Writing notes"), "{visible}");
    assert!(
        !visible.contains("Which files?") && !visible.contains("Why?"),
        "{visible}"
    );
    test.client.stop(&test.session, "stop").await?;
    test.settled(&opening).await?;
    // The Status view can be idle while Stop still owns the native invocation.
    test.client
        .rpc(
            Some(&test.session),
            ConfigureSession::default().effort("high")?,
        )
        .await?;
    test.shutdown().await
}

#[tokio::test]
async fn latest_commentary_gives_way_to_the_streaming_answer() -> Result<()> {
    let mut test = Test::new().await?;
    test.client
        .rpc(
            Some(&test.session),
            ConfigureSession::default().approval_mode(forge_harness::session::ApprovalMode::Allow),
        )
        .await?;
    let transcript = Transcript::open(&test, Default::default()).await?;
    let path = test.state.path().join("notes.txt");
    test.provider()
        .turn([
            commentary("First update"),
            barrier("first"),
            commentary("Editing the notes"),
            read_file(&path),
            forge_test::provider::step::write_file(&path, "new notes"),
            barrier("editing"),
            response("Here are the notes"),
            barrier("answered"),
        ])
        .await?;
    let submission = test.submit("Update notes").await?;
    test.client.wait(&test.session, "first").await?;
    loop {
        let frame = transcript.snapshot().await?;
        if let Some(first) = frame
            .block
            .iter()
            .find(|block| block.text.rows().any(|row| row.contains("First update")))
        {
            let marker = first
                .metadata
                .layout
                .as_ref()
                .and_then(|layout| layout.marker.as_ref())
                .context("missing progress marker")?;
            assert_eq!(marker.capture, "ForgeHarnessProgress");
            break;
        }
        tokio::task::yield_now().await;
    }
    test.client.release(&test.session, "first").await?;
    test.client.wait(&test.session, "editing").await?;
    let live = loop {
        let frame = transcript.snapshot().await?;
        if text(&frame).contains("Edits · 1 operation") {
            break frame;
        }
        tokio::task::yield_now().await;
    };
    let visible = text(&live);
    assert!(!visible.contains("First update"), "{visible}");
    let mut nodes = live
        .block
        .iter()
        .filter_map(|block| block.metadata.node.as_ref());
    let thinking = nodes
        .find(|node| node.kind == NodeKind::Exchange)
        .context("missing Thinking")?;
    assert_eq!(thinking.display, NodeDisplay::Heading);
    let progress = live
        .block
        .iter()
        .find(|block| {
            block
                .text
                .rows()
                .any(|row| row.contains("Editing the notes"))
        })
        .context("missing latest commentary")?;
    let layout = progress
        .metadata
        .layout
        .as_ref()
        .context("missing progress layout")?;
    assert_eq!(layout.indent, 2);
    assert_eq!(layout.marker.as_ref().unwrap().text, "●");
    assert_eq!(
        layout.marker.as_ref().unwrap().capture,
        "ForgeHarnessProgress"
    );
    let owner = progress.metadata.node.as_ref().unwrap();
    assert!(owner.parent.is_none());
    for kind in [NodeKind::ToolGroup, NodeKind::Changes] {
        let group = nodes
            .find(|node| node.kind == kind && node.parent.as_ref() == Some(&owner.id))
            .context("missing activity group")?;
        assert_eq!(group.display, NodeDisplay::Heading);
    }
    test.client.release(&test.session, "editing").await?;
    test.client.wait(&test.session, "answered").await?;
    loop {
        let frame = transcript.snapshot().await?;
        let visible = text(&frame);
        if visible.contains("Here are the notes") {
            assert!(
                !visible.contains("Editing the notes") && !visible.contains("Edits · 1 operation"),
                "{visible}"
            );
            transcript
                .expand(&frame, 1, |node| node.kind == NodeKind::Exchange)
                .await?;
            let expanded = text(&transcript.snapshot().await?);
            assert!(
                expanded.contains("First update") && expanded.contains("Editing the notes"),
                "{expanded}"
            );
            break;
        }
        tokio::task::yield_now().await;
    }
    test.client.release(&test.session, "answered").await?;
    test.settled(&submission).await?;
    test.shutdown().await
}

#[tokio::test]
async fn edits_without_a_git_baseline_remain_incomplete_after_reopen() -> Result<()> {
    use forge_test::provider::step::write_file;

    let mut test = Test::new().await?;
    let state = test.state.clone();
    let session = test.session.clone();
    let path = state.path().join("notes.txt");
    test.client.rpc(
        Some(&session),
        ConfigureSession::default().approval_mode(forge_harness::session::ApprovalMode::Allow),
    ).await?;
    let transcript = Transcript::open(&test, Default::default()).await?;
    test.provider().turn([write_file(&path, "updated\n"), response("Done")]).await?;
    let submission = test.submit("Create notes").await?;
    test.settled(&submission).await?;
    test.wait_idle().await?;
    let verify = |frame: &BufferSnapshot| {
        let visible = text(frame);
        assert!(visible.contains("Edits · incomplete"), "{visible}");
        assert!(!visible.contains("Checkpoint"), "{visible}");
    };
    verify(&transcript.snapshot().await?);
    test.shutdown().await?;
    let resumed = Test::new().state(state).resume(session).await?;
    let transcript = Transcript::open(&resumed, Default::default()).await?;
    verify(&transcript.snapshot().await?);
    resumed.shutdown().await
}

#[tokio::test]
async fn edits_stream_net_changes_and_reopen_beside_matching_checkpoint() -> Result<()> {
    verify_edit_results(false).await
}

#[tokio::test]
async fn edits_and_checkpoint_keep_distinct_contents_with_identical_counts() -> Result<()> {
    verify_edit_results(true).await
}

async fn verify_edit_results(external_write: bool) -> Result<()> {
    use forge_test::prelude::TestState;
    use forge_test::provider::step::write_file;

    let root = forge_test_support::git_repository();
    std::fs::create_dir_all(root.path().join(".git/info"))?;
    std::fs::write(root.path().join(".git/info/exclude"), "/data/\n/.forge.json\n")?;
    let path = root.path().join("notes.txt");
    std::fs::write(&path, "original\n")?;
    forge_git::test_support::stage_and_commit(root.path(), &["notes.txt"], "Original");
    let state = TestState::from(root);
    let mut test = Test::new().state(state.clone()).await?;
    test.client.rpc(
        Some(&test.session),
        ConfigureSession::default().approval_mode(forge_harness::session::ApprovalMode::Allow),
    ).await?;
    let transcript = Transcript::open(&test, Default::default()).await?;
    test.provider().turn([
        commentary("Editing notes"),
        write_file(&path, "intermediate\nsecond line\n"),
        barrier("first-edit"),
        write_file(&path, "reported\n"),
        barrier("last-edit"),
        response("Finished"),
    ]).await?;
    let submission = test.submit("Update notes").await?;
    for (barrier, totals) in [
        ("first-edit", "Edits · 1 file +2 -1"),
        ("last-edit", "Edits · 1 file +1 -1"),
    ] {
        test.client.wait(&test.session, barrier).await?;
        loop {
            let visible = text(&transcript.snapshot().await?);
            if let Some(position) = visible.find(totals) {
                assert!(position < visible.find("Editing notes").context("missing latest commentary")?, "{visible}");
                assert!(!visible.contains("Checkpoint ·"), "{visible}");
                let heading = visible.lines().find(|line| line.contains("Thinking")).context("missing thinking heading")?;
                assert!(!heading.contains("file"), "{visible}");
                break;
            }
            tokio::task::yield_now().await;
        }
        if external_write && barrier == "last-edit" {
            std::fs::write(&path, "external\n")?;
        }
        test.client.release(&test.session, barrier).await?;
    }
    test.settled(&submission).await?;
    test.wait_idle().await?;
    let checkpoint = if external_write { "Checkpoint · 1 file +1 -1" } else { "Checkpoint · matches edits" };
    let settled = text(&transcript.snapshot().await?);
    assert!(settled.contains(checkpoint), "{settled}");
    let session = test.session.clone();
    test.shutdown().await?;
    std::fs::write(&path, "later\n")?;
    let resumed = Test::new().state(state).resume(session).await?;
    let transcript = Transcript::open(&resumed, Default::default()).await?;
    let frame = transcript.snapshot().await?;
    let saved = text(&frame);
    assert!(saved.contains("Edits · 1 file +1 -1") && saved.contains(checkpoint), "{saved}");
    assert!(!saved.contains("notes.txt"), "{saved}");
    transcript.expand(&frame, 1, |node| node.id.0.ends_with(":results:edits")).await?;
    let frame = transcript.snapshot().await?;
    let expanded = text(&frame);
    assert!(expanded.contains("notes.txt") && expanded.contains(checkpoint), "{expanded}");
    transcript.expand(&frame, 2, |node| node.id.0.ends_with(":results:changes")).await?;
    let both = text(&transcript.snapshot().await?);
    assert!(both.matches("notes.txt").count() >= 2, "{both}");
    resumed.shutdown().await
}

#[tokio::test]
async fn live_and_saved_thought_omit_reasoning_and_native_child_output() -> Result<()> {
    let mut test = Test::new().await?;
    let transcript = Transcript::open(&test, Default::default()).await?;
    test.provider().turn(thought_steps()).await?;
    let submission = test.submit("Review the result").await?;
    test.client
        .wait(&test.session, "after-live-thought")
        .await?;
    let live = loop {
        let frame = transcript.snapshot().await?;
        if text(&frame).contains("Another progress update") {
            break frame;
        }
        tokio::task::yield_now().await;
    };
    assert_no_private_thought(&live);
    let opening_times = |frame: &BufferSnapshot| {
        frame
            .block
            .iter()
            .filter_map(|block| block.metadata.exchange_opened_at_ms)
            .collect::<Vec<_>>()
    };
    let opened = opening_times(&live);
    assert_eq!(opened.len(), 1);
    assert!(opened[0] > 0);
    transcript
        .expand(&live, 1, |node| node.kind == NodeKind::Exchange)
        .await?;
    test.client
        .release(&test.session, "after-live-thought")
        .await?;
    assert_eq!(
        test.settled(&submission).await?.state(),
        ExchangeState::Complete
    );
    assert_saved_thought(&transcript, 2).await?;
    assert_eq!(opening_times(&transcript.snapshot().await?), opened);
    transcript.reopen().await?;
    assert_eq!(opening_times(&transcript.snapshot().await?), opened);
    transcript
        .expand(&transcript.snapshot().await?, 3, |node| {
            node.kind == NodeKind::Exchange
        })
        .await?;
    assert_saved_thought(&transcript, 4).await?;
    assert!(test.store.list_agent_task(&test.session)?.is_empty());
    let state = test.client.state(&test.session).await?;
    assert!(state.observed_agents.is_empty());
    test.shutdown().await
}

fn thought_steps() -> [TestPromptStep; 10] {
    [
        TestPromptStep::NativeSubagent {
            name: "search".into(),
            text: "Found the parser.".into(),
            finishes_after_cancel: false,
        },
        TestPromptStep::Message {
            content: TestMessageContent::Reasoning(ReasoningKind::Summary),
            text: "Status-only reasoning summary".into(),
        },
        TestPromptStep::Message {
            content: TestMessageContent::Reasoning(ReasoningKind::Full),
            text: "Reasoning-only fixture text".into(),
        },
        commentary("Visible progress update"),
        read_file("notes.txt"),
        TestPromptStep::UnclassifiedMessageStart {
            item: "unclassified".into(),
            text: "Another progress".into(),
        },
        TestPromptStep::MessageDelta {
            item: "unclassified".into(),
            text: " update".into(),
        },
        barrier("after-live-thought"),
        TestPromptStep::MessageCompletion {
            item: "unclassified".into(),
            content: TestMessageContent::Commentary,
        },
        response("Final answer"),
    ]
}

fn assert_no_private_thought(frame: &BufferSnapshot) {
    let visible = text(frame);
    for hidden in [
        "Status-only reasoning summary",
        "Reasoning-only fixture text",
        "Found the parser.",
    ] {
        assert!(!visible.contains(hidden), "transcript exposed {hidden}");
    }
}

async fn assert_saved_thought(transcript: &Transcript, sequence: u64) -> Result<()> {
    let frame = transcript.snapshot().await?;
    let commentary = frame
        .block
        .iter()
        .find(|block| {
            block
                .text
                .rows()
                .any(|row| row.contains("Visible progress update"))
        })
        .and_then(|block| block.metadata.node.as_ref())
        .context("settled commentary lost its activity fold")?;
    assert_eq!(commentary.kind, NodeKind::Thought);
    transcript
        .expand(&frame, sequence, |node| node.id == commentary.id)
        .await?;
    let expanded = transcript.snapshot().await?;
    let tools = expanded
        .block
        .iter()
        .filter_map(|block| block.metadata.node.as_ref())
        .find(|node| node.kind == NodeKind::ToolGroup)
        .context("missing tools under expanded commentary")?;
    assert_eq!(tools.parent.as_ref(), Some(&commentary.id));
    assert_no_private_thought(&expanded);
    let saved = text(&expanded);
    for expected in [
        "Review the result",
        "Visible progress update",
        "Another progress update",
        "Tools",
        "Final answer",
    ] {
        assert!(saved.contains(expected), "transcript lost {expected}");
    }
    Ok(())
}

#[tokio::test]
async fn goal_continuation_runs_before_queued_follow_up() -> Result<()> {
    let mut test = Test::new().await?;
    let client = &mut test.client;
    let session = &test.session;
    let store = &test.store;
    let first = client.hold(session).await?;
    client
        .rpc(
            Some(session),
            SessionCommand::goal("start", "Preserve the held provider"),
        )
        .await?;
    client.wait(session, &first).await?;
    client
        .queue(session, "follow-up", "Run this after the goal")
        .await?;
    let successor = client.hold(session).await?;
    client.release(session, &first).await?;
    client.wait(session, &successor).await?;
    let exchanges = store.list_exchange(session)?;
    assert_eq!(exchanges.len(), 2);
    assert_eq!(exchanges[0].state(), ExchangeState::Complete);
    assert!(matches!(
        exchanges[1].opening,
        ExchangeOpening::TaskContinuation { .. }
    ));
    let queue = client.rpc(Some(session), GetInput {}).await?;
    let messages = queue.messages;
    assert_eq!(messages.len(), 1, "task input leaked into the shared queue");
    assert_eq!(messages[0].id, "follow-up");
    assert_eq!(messages[0].delivery(), InputDelivery::Queued);
    test.shutdown().await
}

#[tokio::test]
async fn completed_goal_clears_the_task_after_collection() -> Result<()> {
    let complete = GoalReport::Complete {
        summary: "Goal finished",
    };
    let (mut test, state) = collect_goal(complete, TestPromptTerminal::Completed).await?;
    assert!(state.session.active_task.is_none());
    assert_eq!(
        test.chat("Continue after completion").await?.state(),
        ExchangeState::Complete
    );
    test.shutdown().await
}

#[tokio::test]
async fn blocked_goal_reports_the_reason_after_collection() -> Result<()> {
    let blocked = GoalReport::Blocked {
        reason: "Needs external input",
    };
    let (test, state) = collect_goal(blocked, TestPromptTerminal::Completed).await?;
    assert_eq!(state.task_status(), Some(TaskStatus::Blocked));
    assert_eq!(
        state.status,
        SessionStatus::Blocked {
            reason: "the model reported: Needs external input".into(),
        }
    );
    test.shutdown().await
}

#[tokio::test]
async fn cancellation_discards_the_pending_goal_completion() -> Result<()> {
    let complete = GoalReport::Complete {
        summary: "Goal finished",
    };
    let (test, state) = collect_goal(complete, TestPromptTerminal::Cancelled).await?;
    assert_eq!(state.task_status(), Some(TaskStatus::Running));
    test.shutdown().await
}

#[derive(Serialize)]
#[serde(untagged)]
enum GoalReport {
    Complete { summary: &'static str },
    Blocked { reason: &'static str },
}

async fn collect_goal(
    report: GoalReport,
    terminal: TestPromptTerminal,
) -> Result<(Test, forge_harness::protocol::input::ActiveState)> {
    let method = match report {
        GoalReport::Complete { .. } => "goal_complete",
        GoalReport::Blocked { .. } => "goal_blocked",
    };
    let request = tool(method, report);
    let mut test = Test::new().await?;
    let expected = if terminal == TestPromptTerminal::Cancelled {
        ExchangeState::Interrupted
    } else {
        ExchangeState::Complete
    };
    test.provider()
        .outcome(
            [
                request,
                collection_barrier("goal-collected"),
                barrier("goal-requested"),
                response("Final response"),
            ],
            terminal,
        )
        .await?;
    let client = &mut test.client;
    let session = &test.session;
    client
        .rpc(
            Some(session),
            SessionCommand::goal("start", "Preserve the held provider"),
        )
        .await?;
    for barrier in ["goal-requested", "goal-collected"] {
        client.wait(session, barrier).await?;
        let state = client.state(session).await?;
        assert_eq!(state.task_status(), Some(TaskStatus::Running), "{barrier}");
        client.release(session, barrier).await?;
    }
    assert_eq!(settled(&test.store, session, 1).await?[0].state(), expected);
    let state = client.state(session).await?;
    Ok((test, state))
}

#[tokio::test]
async fn queued_compaction_runs_between_follow_up_prompts() -> Result<()> {
    let mut test = Test::new().await?;
    let client = &mut test.client;
    let session = &test.session;
    let store = &test.store;
    let first = client.hold_turn(session).await?;
    let last = client.hold(session).await?;
    client
        .rpc(
            Some(session),
            ApplyInput::new(
                "submit-compact",
                InputAction::Compact {
                    id: "compact".into(),
                },
            ),
        )
        .await?;
    let queue = client
        .queue(session, "last", "Start after compaction")
        .await?;
    let queued: Vec<_> = queue
        .messages
        .iter()
        .filter(|message| message.delivery() == InputDelivery::Queued)
        .map(|message| message.id.as_str())
        .collect();
    assert_eq!(queued, ["compact", "last"]);
    let successful_compactions = || -> Result<usize> {
        Ok(store
            .list_compaction(session)?
            .iter()
            .filter(|entry| entry.state == CompactionState::Completed)
            .count())
    };
    assert_eq!(successful_compactions()?, 0);
    client.release(session, &first).await?;
    client.wait(session, &last).await?;
    assert_eq!(successful_compactions()?, 1);
    client.release(session, &last).await?;
    settled(store, session, 2).await?;
    test.shutdown().await
}

#[tokio::test]
async fn child_prompt_settings_and_sources_follow_the_child() -> Result<()> {
    let root = forge_test::TestState::new()?;
    let source = root.path().join("child & source.txt");
    std::fs::write(&source, "Child requirements")?;
    let mut test = Test::new().state(root).await?;
    let client = &mut test.client;
    let id = &test.session;
    let store = &test.store;
    let session = Some(id.as_str());
    client
        .rpc(session, ConfigureSession::default().subagent_tools(true))
        .await?;
    use forge_harness::{
        agent::{AgentPromptSelection, SpawnAgentRequest},
        protocol::agent::{FollowUp, StartAgent},
    };
    let mut start = StartAgent::new(
        "child-source-spawn",
        SpawnAgentRequest {
            profile: Some("worker".into()),
            text: "Inspect".into(),
            access: None,
        },
    );
    start.attachments = vec!["child & source.txt".into()];
    start.selection = Some(AgentPromptSelection {
        model: Some("mock-alternate".into()),
        ..Default::default()
    });
    let child = client.rpc(session, start).await?.agent.id;
    assert_ne!(
        store.load_session(id)?.context("parent missing")?.model,
        "mock-alternate"
    );
    let mut followup = FollowUp::new("child-source-followup", &child, "Use this source");
    followup.prompt.attachments = vec!["child & source.txt".into()];
    followup.selection = Some(AgentPromptSelection {
        model: Some("mock-model".into()),
        ..Default::default()
    });
    client.rpc(session, followup.clone()).await?;
    let assignments = store.list_agent_task(id)?;
    assert_eq!(assignments.len(), 2);
    for task in &assignments {
        assert_eq!(task.agent_id, child);
        assert_eq!(task.message.matches("child &amp; source.txt").count(), 1);
    }
    let second = assignments
        .iter()
        .find(|task| task.ordinal == 2)
        .context("follow-up missing")?;
    let selection = store.managed_assignment_selection(&child, &second.id)?;
    assert_eq!(
        selection.context("follow-up settings missing")?.model,
        "mock-model"
    );
    assert_eq!(
        store.load_session(&child)?.context("child missing")?.model,
        "mock-alternate"
    );
    std::fs::remove_file(source)?;
    client.rpc(session, followup).await?;
    assert_eq!(store.list_agent_task(id)?.len(), 2);
    test.shutdown().await
}

#[tokio::test]
async fn opens_saved_managed_child_after_main_timeline_refresh() -> Result<()> {
    let mut test = Test::new().await?;
    test.client
        .rpc(
            Some(&test.session),
            ConfigureSession::default().subagent_tools(true),
        )
        .await?;
    test.provider()
        .turn([tool(
            "agent_spawn",
            forge_harness::agent::SpawnAgentRequest {
                profile: Some("worker".into()),
                text: "Inspect the entry point.".into(),
                access: None,
            },
        )])
        .await?;
    let parent = test.chat("Delegate an investigation.").await?;

    // A new owner must reconstruct assignment links from the saved timeline.
    let resume = Test::new()
        .state(test.state.clone())
        .resume(test.session.clone());
    test.shutdown().await?;
    let mut test = resume.await?;
    test.client
        .rpc(
            Some(&test.session),
            forge_harness::protocol::history::ListExchanges {},
        )
        .await?;
    let child = test
        .store
        .list_agent_task(&test.session)?
        .into_iter()
        .next()
        .context("spawn assignment missing")?;
    let transcript = Transcript::open(&test, Default::default()).await?;
    let agents = format!("{}:agents", parent.id);
    let collapsed = transcript.snapshot().await?;
    let heading = collapsed
        .block
        .iter()
        .filter_map(|block| block.metadata.node.as_ref())
        .find(|node| node.id.0 == agents)
        .context("missing saved agent heading")?;
    assert_eq!(heading.display, NodeDisplay::Heading);
    assert_eq!(heading.loaded_rows, 0);
    let saved = text(&collapsed);
    assert!(saved.contains("Agents · 1/1 completed"), "{saved}");
    transcript
        .expand(&collapsed, 1, |node| node.id.0 == agents)
        .await?;
    let main = transcript.snapshot().await?;
    let action = transcript
        .activate(&main, &format!("{agents}:{}", child.id))
        .await?;
    let forge_harness::buffer::projection::TranscriptAction::AgentExchange { exchange_id, .. } =
        action
    else {
        forge_harness::bail!("expected an agent exchange link")
    };
    assert_eq!(exchange_id, child.id);
    let prompt = format!("{}:prompt", child.id);
    let shows_child = |frame: &BufferSnapshot| frame.block.iter().any(|block| block.id.0 == prompt);
    assert!(!shows_child(&main));
    assert!(shows_child(
        &transcript.select_agent(1, Some(&child)).await?
    ));
    assert!(!shows_child(&transcript.select_agent(2, None).await?));
    test.shutdown().await
}
