use super::{
    projection::{Transcript, text},
    settled,
};
use anyhow::{Context, Result};
use forge_buffer::{node::NodeKind, patch::BufferSnapshot};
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
use serde_json::json;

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
    transcript
        .expand(&live, |node| node.kind == NodeKind::Exchange)
        .await?;
    test.client
        .release(&test.session, "after-live-thought")
        .await?;
    assert_eq!(
        test.settled(&submission).await?.state(),
        ExchangeState::Complete
    );
    assert_saved_thought(&transcript.snapshot().await?);
    transcript.reopen().await?;
    transcript
        .expand(&transcript.snapshot().await?, |node| {
            node.kind == NodeKind::Exchange
        })
        .await?;
    assert_saved_thought(&transcript.snapshot().await?);
    assert!(test.store.list_agent_task(&test.session)?.is_empty());
    assert_eq!(
        test.client.state(&test.session).await?["observed_agents"],
        json!([])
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

fn assert_saved_thought(frame: &BufferSnapshot) {
    assert_no_private_thought(frame);
    let saved = text(frame);
    for expected in [
        "Review the result",
        "Visible progress update",
        "Another progress update",
        "Tools",
        "Final answer",
    ] {
        assert!(saved.contains(expected), "transcript lost {expected}");
    }
}

#[tokio::test]
async fn goal_continuation_runs_before_queued_follow_up() -> Result<()> {
    let mut test = Test::new().await?;
    let client = &mut test.client;
    let session = &test.session;
    let store = &test.store;
    let first = client.hold(session).await?;
    client
        .call(
            Some(session),
            "session.active.command.apply",
            json!({
                "operation_id":"start","action":"goal","text":"Preserve the held provider"
            }),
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
    let queue = client
        .call(Some(session), "session.active.input.get", json!({}))
        .await?;
    let messages = queue["messages"]
        .as_array()
        .context("missing input queue")?;
    assert_eq!(messages.len(), 1, "task input leaked into the shared queue");
    assert_eq!(messages[0]["id"], "follow-up");
    assert_eq!(messages[0]["delivery"], "queued");
    test.shutdown().await
}

#[tokio::test]
async fn completed_goal_clears_the_task_after_collection() -> Result<()> {
    let complete = tool("goal_complete", json!({"summary":"Goal finished"}));
    let (mut test, state) = collect_goal(complete, TestPromptTerminal::Completed).await?;
    assert!(state["session"]["active_task"].is_null(), "{state}");
    assert_eq!(
        test.chat("Continue after completion").await?.state(),
        ExchangeState::Complete
    );
    test.shutdown().await
}

#[tokio::test]
async fn blocked_goal_reports_the_reason_after_collection() -> Result<()> {
    let blocked = tool("goal_blocked", json!({"reason":"Needs external input"}));
    let (test, state) = collect_goal(blocked, TestPromptTerminal::Completed).await?;
    assert_eq!(state["session"]["active_task"]["status"], "blocked");
    assert_eq!(state["status"]["kind"], "blocked");
    assert_eq!(
        state["status"]["reason"],
        "the model reported: Needs external input"
    );
    test.shutdown().await
}

#[tokio::test]
async fn cancellation_discards_the_pending_goal_completion() -> Result<()> {
    let complete = tool("goal_complete", json!({"summary":"Goal finished"}));
    let (test, state) = collect_goal(complete, TestPromptTerminal::Cancelled).await?;
    assert_eq!(state["session"]["active_task"]["status"], "running");
    test.shutdown().await
}

async fn collect_goal(
    request: TestPromptStep,
    terminal: TestPromptTerminal,
) -> Result<(Test, serde_json::Value)> {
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
        .call(
            Some(session),
            "session.active.goal.set",
            json!({
                "operation_id":"start","text":"Preserve the held provider"
            }),
        )
        .await?;
    for barrier in ["goal-requested", "goal-collected"] {
        client.wait(session, barrier).await?;
        let state = client.state(session).await?;
        assert_eq!(
            state["session"]["active_task"]["status"], "running",
            "{barrier}"
        );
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
        .call(
            Some(session),
            "session.active.input.apply",
            json!({
                "id":"submit-compact", "action":{"kind":"compact","id":"compact"}
            }),
        )
        .await?;
    let queue = client
        .queue(session, "last", "Start after compaction")
        .await?;
    let queued: Vec<_> = queue["messages"]
        .as_array()
        .context("missing input queue")?
        .iter()
        .filter(|message| message["delivery"] == "queued")
        .filter_map(|message| message["id"].as_str())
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
        .call(
            session,
            "session.active.configure",
            json!({"subagent_tools":true}),
        )
        .await?;
    client
        .call(
            session,
            "session.active.agent.start",
            json!({
                "operation_id":"child-source-spawn", "profile":"worker", "text":"Inspect",
                "attachments":["child & source.txt"], "selection":{"model":"mock-alternate"}
            }),
        )
        .await?;
    let child = store
        .list_agent_task(id)?
        .into_iter()
        .next()
        .context("spawn assignment missing")?
        .agent_id;
    assert_ne!(
        store.load_session(id)?.context("parent missing")?.model,
        "mock-alternate"
    );
    let followup = json!({
        "operation_id":"child-source-followup","target":child,"message":"Use this source",
        "attachments":["child & source.txt"],"selection":{"model":"mock-model"}
    });
    client
        .call(session, "session.active.agent.followup", followup.clone())
        .await?;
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
    client
        .call(session, "session.active.agent.followup", followup)
        .await?;
    assert_eq!(store.list_agent_task(id)?.len(), 2);
    test.shutdown().await
}

#[tokio::test]
async fn opens_saved_managed_child_after_main_timeline_refresh() -> Result<()> {
    let mut test = Test::new().await?;
    test.client
        .call(
            Some(&test.session),
            "session.active.configure",
            json!({"subagent_tools":true}),
        )
        .await?;
    test.provider()
        .turn([tool(
            "agent_spawn",
            json!({
                "profile":"worker","text":"Inspect the entry point."
            }),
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
        .call(Some(&test.session), "session.exchange.list", json!({}))
        .await?;
    let child = test
        .store
        .list_agent_task(&test.session)?
        .into_iter()
        .next()
        .context("spawn assignment missing")?;
    let transcript = Transcript::open(&test, Default::default()).await?;
    let agents = format!("{}:agents", parent.id);
    transcript
        .expand(&transcript.snapshot().await?, |node| node.id.0 == agents)
        .await?;
    let main = transcript.snapshot().await?;
    let action = transcript
        .activate(&main, &format!("{agents}:{}", child.id))
        .await?;
    assert_eq!(action["kind"], "agent_exchange");
    assert_eq!(action["exchange_id"], child.id);
    let prompt = format!("{}:prompt", child.id);
    let shows_child = |frame: &BufferSnapshot| frame.block.iter().any(|block| block.id.0 == prompt);
    assert!(!shows_child(&main));
    assert!(shows_child(
        &transcript.select_agent(1, Some(&child)).await?
    ));
    assert!(!shows_child(&transcript.select_agent(2, None).await?));
    test.shutdown().await
}
