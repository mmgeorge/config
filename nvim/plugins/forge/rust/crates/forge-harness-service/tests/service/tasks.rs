use super::{
    transcript::{Transcript, text},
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
use forge_harness::protocol::input::{ApplyInput, GetInput, InputAction, InputId, InputStatus};
use forge_harness::session::tasks::TaskStatus;
use forge_harness::session::{ExchangeOpening, ExchangeState};
use forge_history::{compaction, database::HistoryConnection};
use forge_provider_api::{
    CompactionState, ReasoningKind, TestMessageContent,
    testing::{TestPromptStep, TestPromptTerminal},
};
use forge_test::SessionFixture;
use forge_test::provider::step::{
    barrier, collection_barrier, commentary, read_file, response, tool,
};
use serde::Serialize;

/// Keep pending steering in status while the provider continues producing output.
#[tokio::test]
async fn pending_steers_stay_in_status() -> Result<()> {
    let mut test = SessionFixture::builder().open().await?;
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
    // Keep setup and the first provider barrier outside the simulated status clock.
    tokio::time::pause();
    for (id, prompt) in [("first", "Which files?"), ("second", "Why?")] {
        test.client.submit(&test.session, id, prompt).await?;
        let frame = transcript.snapshot().await?;
        let sync = transcript.sync(frame.revision).await?;
        assert!(!transcript.current_status_text().contains(prompt));
        assert!(sync.can_interrupt_steering);
        assert!(sync.activity_due_in_ms.is_some_and(|delay| delay <= 64));
        tokio::time::advance(std::time::Duration::from_millis(63)).await;
        let status = transcript.status_text(frame.revision).await?;
        assert!(!status.contains(prompt), "{status}");
        if id == "second" {
            assert!(status.contains("Which files?"));
        }
        tokio::time::advance(std::time::Duration::from_millis(1)).await;
        let status = transcript.status_text(frame.revision).await?;
        assert!(status.contains(prompt), "{status}");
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
    let status = transcript.status_text(frame.revision).await?;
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
    let mut test = SessionFixture::builder().open().await?;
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

    let mut test = SessionFixture::builder().open().await?;
    let state = test.state.clone();
    let session = test.session.clone();
    let path = state.path().join("notes.txt");
    test.client
        .rpc(
            Some(&session),
            ConfigureSession::default().approval_mode(forge_harness::session::ApprovalMode::Allow),
        )
        .await?;
    let transcript = Transcript::open(&test, Default::default()).await?;
    test.provider()
        .turn([write_file(&path, "updated\n"), response("Done")])
        .await?;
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
    let resumed = SessionFixture::builder()
        .state(state)
        .resume(session)
        .open()
        .await?;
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
    std::fs::write(
        root.path().join(".git/info/exclude"),
        "/data/\n/.forge/checks.toml\n",
    )?;
    let path = root.path().join("notes.txt");
    std::fs::write(&path, "Shelf label: Cedar\n")?;
    forge_git::test_support::stage_and_commit(root.path(), &["notes.txt"], "Original");
    let state = TestState::from(root);
    let mut test = SessionFixture::builder()
        .state(state.clone())
        .open()
        .await?;
    test.client
        .rpc(
            Some(&test.session),
            ConfigureSession::default().approval_mode(forge_harness::session::ApprovalMode::Allow),
        )
        .await?;
    let transcript = Transcript::open(&test, Default::default()).await?;
    test.provider()
        .turn([
            commentary("Editing notes"),
            write_file(&path, "intermediate\nsecond line\n"),
            barrier("first-edit"),
            write_file(&path, "Shelf label: Birch\n"),
            barrier("last-edit"),
            response("Finished"),
        ])
        .await?;
    let submission = test.submit("Update notes").await?;
    for (barrier, totals) in [
        ("first-edit", "Edits · 1 file +2 -1"),
        ("last-edit", "Edits · 1 file +1 -1"),
    ] {
        test.client.wait(&test.session, barrier).await?;
        loop {
            let visible = text(&transcript.snapshot().await?);
            if let Some(position) = visible.find(totals) {
                assert!(
                    position
                        < visible
                            .find("Editing notes")
                            .context("missing latest commentary")?,
                    "{visible}"
                );
                assert!(!visible.contains("Checkpoint ·"), "{visible}");
                let heading = visible
                    .lines()
                    .find(|line| line.contains("Thinking"))
                    .context("missing thinking heading")?;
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
    let checkpoint = if external_write {
        "Checkpoint · 1 file +1 -1"
    } else {
        "Checkpoint · matches edits"
    };
    let settled = text(&transcript.snapshot().await?);
    assert!(settled.contains(checkpoint), "{settled}");
    let session = test.session.clone();
    test.shutdown().await?;
    std::fs::write(&path, "later\n")?;
    let resumed = SessionFixture::builder()
        .state(state)
        .resume(session)
        .open()
        .await?;
    let transcript = Transcript::open(&resumed, Default::default()).await?;
    let frame = transcript.snapshot().await?;
    let saved = text(&frame);
    assert!(
        saved.contains("Edits · 1 file +1 -1") && saved.contains(checkpoint),
        "{saved}"
    );
    assert!(!saved.contains("notes.txt"), "{saved}");
    transcript
        .expand(&frame, 1, |node| node.id.0.ends_with(":results:edits"))
        .await?;
    let frame = transcript.snapshot().await?;
    let expanded = text(&frame);
    assert!(
        expanded.contains("notes.txt") && expanded.contains(checkpoint),
        "{expanded}"
    );
    transcript
        .expand(&frame, 2, |node| node.kind == NodeKind::File)
        .await?;
    let edits = transcript.snapshot().await?;
    let rows = edits
        .block
        .iter()
        .flat_map(|block| &block.metadata.source_lines)
        .filter(|target| target.path == "notes.txt")
        .collect::<Vec<_>>();
    assert_eq!(rows.len(), 1, "{}", text(&edits));
    assert_eq!(rows[0].line, 1);
    assert!(text(&edits).contains("Shelf label: Birch"));
    assert!(
        edits
            .block
            .iter()
            .flat_map(|block| &block.metadata.gutter)
            .flat_map(|mark| &mark.chunk)
            .any(|chunk| chunk.capture == "ForgeInlineRemovedText" && chunk.text == "Cedar")
    );
    transcript
        .expand(&edits, 3, |node| node.id.0.ends_with(":results:changes"))
        .await?;
    let both = text(&transcript.snapshot().await?);
    assert!(both.matches("notes.txt").count() >= 2, "{both}");
    resumed.shutdown().await
}

#[tokio::test]
async fn retired_delta_cannot_change_a_successor_turn() -> Result<()> {
    use forge_provider_api::{
        AdapterActivity, AgentMessageRole, AgentMessageStart, ItemEvent, ItemId, ItemStart,
        MessageClassification, MessageItemEvent,
        turn::{TurnEndReason, TurnOutcome},
    };
    use forge_test::provider::{activity, address, held_provider, message};

    let providers = crate::MockProvider::default();
    let (native, mut turns) = held_provider(crate::descriptor());
    providers.session(crate::with_models(native));
    let mut test = SessionFixture::builder().provider(providers).open().await?;
    let transcript = Transcript::open(&test, Default::default()).await?;
    let complete = TurnOutcome::Completed {
        stop_reason: TurnEndReason::Normal,
    };

    let original = test.submit("Check the river gauge").await?;
    let first = turns.recv().await.context("missing original turn")?;
    let old_sink = first.sink.clone();
    let old_address = address(&first.request.scope);
    let item_id = ItemId::new("gauge-reading")?;
    first
        .item(
            &item_id,
            ItemEvent::Started(ItemStart::AgentMessage(AgentMessageStart {
                text: "The river is steady.".to_owned().into(),
                classification: MessageClassification::Known(AgentMessageRole::Response),
            })),
        )
        .await?;
    first.finish(complete)?;
    assert_eq!(
        test.settled(&original).await?.state(),
        ExchangeState::Complete
    );

    let successor = test.submit("Check the orchard").await?;
    let next = turns.recv().await.context("missing successor turn")?;
    assert_eq!(next.sink.binding_id(), old_sink.binding_id());
    old_sink
        .send_wait(AdapterActivity::Item {
            thread_id: old_address.thread_id,
            turn_id: old_address.turn_id,
            item_id,
            event: ItemEvent::Message {
                event: MessageItemEvent::Delta(" A retired reading.".into()),
            },
        })
        .await?;
    for event in message(
        &address(&next.request.scope),
        "orchard-reading",
        Some(TestMessageContent::Response),
        "The trees are blooming.",
    ) {
        next.sink.send_wait(activity(event)?).await?;
    }
    next.finish(complete)?;
    assert_eq!(
        test.settled(&successor).await?.state(),
        ExchangeState::Complete
    );
    let visible = text(&transcript.snapshot().await?);
    assert!(visible.contains("The trees are blooming."));
    assert!(!visible.contains("A retired reading."));
    test.shutdown().await
}

#[tokio::test]
async fn missing_child_summary_keeps_the_parent_result() -> Result<()> {
    use forge_provider_api::{
        AdapterActivity,
        agent::{
            AgentActiveState, AgentDelegation, AgentDescription, AgentEvent, AgentId,
            AgentLifecycleEvent, AgentProfile,
        },
        turn::{TurnEndReason, TurnOutcome},
    };
    use forge_test::provider::{activity, address, held_provider, message};

    let providers = crate::MockProvider::default();
    let (native, mut turns) = held_provider(crate::descriptor());
    providers.session(crate::with_models(native));
    let mut test = SessionFixture::builder().provider(providers).open().await?;
    let transcript = Transcript::open(&test, Default::default()).await?;
    let submission = test.submit("Survey the trail").await?;
    let turn = turns.recv().await.context("missing survey turn")?;
    turn.sink
        .send_wait(AdapterActivity::Agent {
            agent_id: AgentId::new("trail-scout")?,
            event: AgentEvent::Lifecycle {
                event: AgentLifecycleEvent::Started {
                    agent: AgentDescription {
                        model: None,
                        reasoning_effort: None,
                        parent_agent_id: None,
                        delegation: Some(AgentDelegation {
                            parent_thread_id: turn.request.thread_id.clone(),
                            parent_turn_id: turn.request.turn_id.clone(),
                            parent_item_id: None,
                        }),
                        thread_id: None,
                        definition: AgentProfile::Unavailable,
                        nickname: None,
                        task: None,
                    }
                    .into(),
                    state: AgentActiveState::Running,
                },
            },
        })
        .await?;
    for event in message(
        &address(&turn.request.scope),
        "survey",
        Some(TestMessageContent::Response),
        "The trail is open.",
    ) {
        turn.sink.send_wait(activity(event)?).await?;
    }
    turn.finish(TurnOutcome::Completed {
        stop_reason: TurnEndReason::Normal,
    })?;
    let exchange = test.settled(&submission).await?;
    assert_eq!(exchange.state(), ExchangeState::Complete);
    let visible = text(&transcript.snapshot().await?);
    assert!(visible.contains("The trail is open."));
    assert!(visible.contains("Agents · 1 incomplete"), "{visible}");
    test.shutdown().await
}

#[tokio::test]
async fn native_child_stops_showing_live_activity_when_parent_is_cancelled() -> Result<()> {
    use forge_harness::session::agents::{AgentAvailability, AgentState};

    let mut test = SessionFixture::builder().open().await?;
    test.provider()
        .turn([TestPromptStep::NativeSubagent {
            name: "indexer".into(),
            text: "Recorded the last shelf.".into(),
            finishes_after_cancel: true,
        }])
        .await?;
    let submission = test.submit("Locate the missing volume").await?;
    loop {
        let state = test.client.state(&test.session).await?;
        if state
            .children
            .iter()
            .any(|child| !child.exchanges().is_empty())
        {
            break;
        }
        tokio::task::yield_now().await;
    }
    test.client.cancel_turn(&test.session).await?;
    assert_eq!(
        test.settled(&submission).await?.state(),
        ExchangeState::Cancelled
    );
    let state = test.client.state(&test.session).await?;
    for child in &state.children {
        assert!(
            child.availability() == AgentAvailability::Unavailable
                || matches!(child.state(), AgentState::Finished(_))
        );
    }
    test.shutdown().await
}

#[tokio::test]
async fn native_child_summary_counts_siblings_once_and_keeps_duplicate_names_distinct() -> Result<()>
{
    let mut test = SessionFixture::builder().open().await?;
    let transcript = Transcript::open(&test, Default::default()).await?;
    let survey = |answer: &str| TestPromptStep::NativeSubagent {
        name: "/root/scout-7".into(),
        text: answer.into(),
        finishes_after_cancel: false,
    };
    test.provider()
        .turn([
            survey("North trail clear."),
            survey("South trail closed."),
            response("Survey complete."),
        ])
        .await?;
    let exchange = test.chat("Survey both trails").await?;
    let group = format!("{}:agents", exchange.id);
    let frame = transcript.snapshot().await?;
    let visible = text(&frame);
    assert_eq!(visible.matches("Agents · ✓ 2/2").count(), 1, "{visible}");
    assert!(!visible.contains("North trail clear."));
    transcript
        .expand(&frame, 1, |node| node.id.0 == group)
        .await?;
    let expanded = transcript.snapshot().await?;
    let group_heading = format!("{group}:group:");
    assert!(expanded.block.iter().any(|block| {
        block.id.0.starts_with(&group_heading)
            && block.text.rows().any(|line| line.contains("atlas · high"))
    }));
    let prefix = format!("{group}:");
    let rows = expanded
        .block
        .iter()
        .filter(|block| block.id.0.starts_with(&prefix) && !block.id.0.starts_with(&group_heading))
        .collect::<Vec<_>>();
    assert_eq!(rows.len(), 2);
    assert_ne!(rows[0].id, rows[1].id);
    for row in rows {
        assert!(row.text.rows().any(|line| line.contains("✓ scout-7")));
        assert!(row.text.rows().all(|line| !line.contains("completed")));
    }
    test.shutdown().await
}

#[tokio::test]
async fn native_child_detail_survives_reopen_without_a_managed_assignment() -> Result<()> {
    let state = forge_test::TestState::new()?;
    let mut test = SessionFixture::builder()
        .state(state.clone())
        .open()
        .await?;
    test.provider()
        .turn([
            TestPromptStep::NativeSubagent {
                name: "/root/catalog".into(),
                text: "Located the blue atlas.".into(),
                finishes_after_cancel: false,
            },
            response("Catalog review complete."),
        ])
        .await?;
    let exchange = test.chat("Inspect the shelves").await?;
    assert_eq!(exchange.state(), ExchangeState::Complete);
    let session = test.session.clone();
    test.shutdown().await?;
    let resumed = SessionFixture::builder()
        .state(state)
        .resume(session)
        .open()
        .await?;
    let transcript = Transcript::open(&resumed, Default::default()).await?;
    let frame = transcript.snapshot().await?;
    assert!(text(&frame).contains("Catalog review complete."));
    assert!(!text(&frame).contains("Located the blue atlas."));
    assert!(text(&frame).contains("Agents · ✓ 1/1"));
    let group = format!("{}:agents", exchange.id);
    let frame = transcript.snapshot().await?;
    transcript
        .expand(&frame, 1, |node| node.id.0 == group)
        .await?;
    let expanded = transcript.snapshot().await?;
    let row = expanded
        .block
        .iter()
        .find(|block| block.id.0.starts_with(&format!("{group}:")))
        .context("missing linked child in the saved summary")?;
    assert!(row.text.rows().any(|line| line.contains("atlas · high")));
    assert!(row.text.rows().any(|line| line.contains("✓ catalog")));
    assert!(row.text.rows().all(|line| !line.contains("completed")));
    let action = transcript.activate(&expanded, &row.id.0, 2).await?;
    let child = transcript.follow_child(action, 3).await?;
    assert!(text(&child).contains("1/1 tools"));
    for (sequence, kind) in [
        (4, NodeKind::Exchange),
        (5, NodeKind::Thought),
        (6, NodeKind::ToolGroup),
    ] {
        let frame = transcript.snapshot().await?;
        if frame
            .block
            .iter()
            .filter_map(|block| block.metadata.node.as_ref())
            .any(|node| node.kind == kind)
        {
            transcript
                .expand(&frame, sequence, |node| node.kind == kind)
                .await?;
        }
    }
    let selected = text(&transcript.snapshot().await?);
    assert!(selected.contains("Read README.md"), "{selected}");
    assert!(!selected.contains("Catalog review complete."));
    assert!(text(&transcript.select_main(7).await?).contains("Catalog review complete."));
    assert!(selected.contains("Located the blue atlas."), "{selected}");
    resumed.shutdown().await
}

#[tokio::test]
async fn native_child_picker_reopens_only_the_inherited_prefix() -> Result<()> {
    use forge_harness::protocol::{input::AgentHistory, session::ForkSession};

    #[derive(serde::Deserialize)]
    struct Picker {
        #[serde(rename = "observed")]
        agents: Vec<Destination>,
    }
    #[derive(serde::Deserialize)]
    struct Destination {
        parent_exchange: String,
        state: String,
    }

    let state = forge_test::TestState::new()?;
    let mut test = SessionFixture::builder()
        .state(state.clone())
        .open()
        .await?;
    let survey = |name: &str| {
        [
            TestPromptStep::NativeSubagent {
                name: name.into(),
                text: format!("Counted {name}."),
                finishes_after_cancel: false,
            },
            response("Survey finished."),
        ]
    };
    test.provider().turn(survey("herons")).await?;
    let first = test.chat("Survey the marsh").await?;
    test.wait_idle().await?;
    let fork = test
        .client
        .rpc(
            Some(&test.session),
            ForkSession {
                session_id: Some(test.session.clone()),
                ..ForkSession::default()
            },
        )
        .await?
        .snapshot
        .session
        .id;
    assert!(
        test.store
            .load_session(&fork)?
            .context("missing branch")?
            .provider_session_id
            .is_some()
    );
    test.provider().turn(survey("cranes")).await?;
    test.chat("Survey the lake").await?;
    test.shutdown().await?;

    let mut resumed = SessionFixture::builder()
        .state(state)
        .resume(fork)
        .open()
        .await?;
    let snapshot = resumed
        .client
        .rpc_response(Some(&resumed.session), AgentHistory {})
        .await?
        .decode_result::<Picker>()?
        .context("missing picker snapshot")?;
    assert_eq!(snapshot.agents.len(), 1);
    assert_eq!(snapshot.agents[0].parent_exchange, first.id);
    assert_eq!(snapshot.agents[0].state, "completed");
    let transcript = Transcript::open(&resumed, Default::default()).await?;
    let frame = transcript.snapshot().await?;
    let group = format!("{}:agents", first.id);
    transcript
        .expand(&frame, 1, |node| node.id.0 == group)
        .await?;
    let frame = transcript.snapshot().await?;
    let heading = frame
        .block
        .iter()
        .find(|block| {
            block.id.0.starts_with(&format!("{group}:"))
                && block.text.rows().any(|row| row.contains("herons"))
        })
        .context("missing inherited child")?;
    let action = transcript.activate(&frame, &heading.id.0, 2).await?;
    let selected = text(&transcript.follow_child(action, 3).await?);
    assert!(selected.contains("Counted herons."), "{selected}");
    assert!(!selected.contains("Counted cranes."), "{selected}");
    resumed.shutdown().await
}

#[tokio::test]
async fn live_and_saved_thought_omit_reasoning_and_native_child_output() -> Result<()> {
    let mut test = SessionFixture::builder().open().await?;
    let transcript = Transcript::open(&test, Default::default()).await?;
    test.provider().turn(thought_steps()).await?;
    let submission = test.submit("Review the result").await?;
    test.client
        .wait(&test.session, "after-live-thought")
        .await?;
    // The parent can reach its barrier before the transcript shows the child's outcome.
    let (live, state) = loop {
        let frame = transcript.snapshot().await?;
        assert_no_private_thought(&frame);
        let visible = text(&frame);
        if visible.contains("Another progress update") && visible.contains("Agents · ✓ 1/1") {
            let state = test.client.state(&test.session).await?;
            if state.children.iter().any(|child| {
                matches!(
                    child.state(),
                    forge_harness::session::agents::AgentState::Finished(_)
                ) && child
                    .exchanges()
                    .iter()
                    .any(|exchange| exchange.is_finished())
            }) {
                break (frame, state);
            }
        }
        tokio::task::yield_now().await;
    };
    assert!(text(&live).contains("1/1 tools"));
    let [child] = state.children.as_slice() else {
        forge_harness::error::bail!("expected one native child under the current root");
    };
    let [turn] = child.exchanges() else {
        forge_harness::error::bail!("expected one child exchange");
    };
    assert_eq!(turn.opening, ExchangeOpening::NativeAgent);
    assert_eq!(turn.state(), ExchangeState::Complete);
    assert_eq!(turn.tool_counter.completed, 1);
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
    let expanded = transcript.snapshot().await?;
    let visible = text(&expanded);
    assert!(visible.contains("Agents · ✓ 1/1"), "{visible}");
    assert_no_private_thought(&expanded);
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
    assert!(
        test.store
            .list_exchange(&test.session)?
            .iter()
            .all(|exchange| exchange.opening != ExchangeOpening::NativeAgent)
    );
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
        TestPromptStep::MessageSnapshot {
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
    let mut test = SessionFixture::builder().open().await?;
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
    assert_eq!(messages[0].id.as_str(), "follow-up");
    assert_eq!(messages[0].status(), InputStatus::Queued);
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
        test.chat("Continue after the goal ends").await?.state(),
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
async fn cancellation_discards_the_pending_goal_finish_request() -> Result<()> {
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
) -> Result<(SessionFixture, forge_harness::protocol::input::ActiveState)> {
    let method = match report {
        GoalReport::Complete { .. } => "goal_complete",
        GoalReport::Blocked { .. } => "goal_blocked",
    };
    let request = tool(method, report);
    let mut test = SessionFixture::builder().open().await?;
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
    let mut test = SessionFixture::builder().open().await?;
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
                    id: InputId::new("compact")?,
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
        .filter(|message| message.status() == InputStatus::Queued)
        .map(|message| message.id.as_str())
        .collect();
    assert_eq!(queued, ["compact", "last"]);
    #[expect(
        clippy::disallowed_methods,
        reason = "verify the saved compaction while the next turn remains held"
    )]
    let history = HistoryConnection::read_only(&test.state.path().join("data"))?;
    let successful_compactions = || -> Result<usize> {
        Ok(compaction::list(&history, session)?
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
