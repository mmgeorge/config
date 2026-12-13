use super::{Client, service, settled};
use anyhow::{Context, Result};
use forge_buffer::{
    identity::{DocumentId, InputSequence, ViewId},
    input::DocumentInput,
    patch::BufferSnapshot,
    width::WidthProfile,
};
use forge_harness::{
    buffer::session::PresentationRequest,
    exchange::{ExchangeOpening, ExchangeState},
    session::SessionStore,
};
use forge_provider_api::{
    ReasoningKind, TestMessageContent,
    testing::{TestPromptStep, TestPromptTerminal},
};
use forge_test::provider::step::{
    barrier, collection_barrier, commentary, read_file, response, tool,
};
use serde_json::json;
use std::time::Duration;

#[tokio::test]
async fn live_and_saved_thought_omit_reasoning_and_native_child_output() -> Result<()> {
    let mut test = forge_test::Test::new().await?;
    let client = &mut test.client;
    let id = &test.session;
    let store = &test.store;
    let session = id.as_str();
    let sink = client.sink.clone();
    let document = DocumentId("thought-transcript".into());
    let view = ViewId("transcript".into());
    let width = WidthProfile::default();
    let service = client.service.clone();
    let call = |request| service.document(Some(session.to_owned()), request, &sink);
    let open = || PresentationRequest::Open {
        document: document.clone(),
        view: view.clone(),
        width: width.clone(),
    };
    let snapshot = || async {
        let value = call(PresentationRequest::Snapshot {
            document: document.clone(),
        })
        .await?;
        Ok::<BufferSnapshot, anyhow::Error>(serde_json::from_value(value)?)
    };
    let expand = |frame: &BufferSnapshot| {
        let node = frame
            .block
            .iter()
            .filter_map(|block| block.metadata.node.as_ref())
            .find(|node| node.kind == forge_buffer::node::NodeKind::Exchange)
            .context("Thought fold missing")?;
        Ok::<PresentationRequest, anyhow::Error>(serde_json::from_value(json!({
            "operation": "node",
            "document": document,
            "view": view,
            "sequence": 1,
            "node": node.id,
            "generation": node.generation,
            "action": "set_expansion",
            "expanded": true,
            "rows": 80,
            "width": width,
        }))?)
    };
    let contains = |frame: &BufferSnapshot, text: &str| {
        frame
            .block
            .iter()
            .flat_map(|block| block.text.rows())
            .any(|row| row.contains(text))
    };
    call(open()).await?;

    client
        .provider(session)
        .turn([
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
        ])
        .await?;
    client
        .submit(session, "prompt", "Review the result")
        .await?;
    client.wait(session, "after-live-thought").await?;
    let live = loop {
        let live = snapshot().await?;
        if contains(&live, "Another progress update") {
            break live;
        }
        tokio::task::yield_now().await;
    };
    let assert_filtered = |frame: &BufferSnapshot| {
        for hidden in [
            "Status-only reasoning summary",
            "Reasoning-only fixture text",
            "Found the parser.",
        ] {
            assert!(!contains(frame, hidden), "transcript exposed {hidden}");
        }
    };
    assert_filtered(&live);
    call(expand(&live)?).await?;
    client.release(session, "after-live-thought").await?;
    let exchanges = settled(store, session, 1).await?;
    assert_eq!(exchanges[0].state(), ExchangeState::Complete);
    assert!(store.list_agent_task(session)?.is_empty());

    let assert_saved = |frame: &BufferSnapshot| {
        assert_filtered(frame);
        for visible in [
            "Review the result",
            "Visible progress update",
            "Another progress update",
            "Tools",
            "Final answer",
        ] {
            assert!(contains(frame, visible), "transcript lost {visible}");
        }
    };
    assert_saved(&snapshot().await?);
    call(PresentationRequest::Close {
        document: document.clone(),
    })
    .await?;
    call(open()).await?;
    call(expand(&snapshot().await?)?).await?;
    assert_saved(&snapshot().await?);
    let state = client
        .call(Some(session), "session.active.state.get", json!({}))
        .await?;
    assert_eq!(state["observed_agents"], json!([]));
    test.shutdown().await
}

#[tokio::test]
async fn goal_continuation_runs_before_queued_follow_up() -> Result<()> {
    let mut test = forge_test::Test::new().await?;
    let client = &mut test.client;
    let id = &test.session;
    let store = &test.store;
    let session = id.as_str();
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
    client.call(Some(session), "session.active.input.apply", json!({
        "id":"queue-after-goal", "action":{"kind":"submit","message":{
            "id":"follow-up","text":"Run this after the goal","intent":"queue","attachments":[]
        }}
    })).await?;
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
async fn goal_requests_wait_for_native_completion_and_collection() -> Result<()> {
    for (name, arguments, terminal) in [
        (
            "goal_complete",
            json!({"summary":"Goal finished"}),
            TestPromptTerminal::Completed,
        ),
        (
            "goal_blocked",
            json!({"reason":"Needs external input"}),
            TestPromptTerminal::Completed,
        ),
        (
            "goal_complete",
            json!({"summary":"Goal finished"}),
            TestPromptTerminal::Cancelled,
        ),
    ] {
        let mut test = forge_test::Test::new().await?;
        let client = &mut test.client;
        let id = &test.session;
        let store = &test.store;
        let session = id.as_str();
        let cancelled = terminal == TestPromptTerminal::Cancelled;
        client
            .provider(session)
            .outcome(
                [
                    tool(name, arguments),
                    collection_barrier("goal-collected"),
                    barrier("goal-requested"),
                    response("Final response"),
                ],
                terminal,
            )
            .await?;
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
            let state = client
                .call(Some(session), "session.active.state.get", json!({}))
                .await?;
            assert_eq!(
                state["session"]["active_task"]["status"], "running",
                "{name} at {barrier}"
            );
            client.release(session, barrier).await?;
        }
        let exchanges = settled(store, session, 1).await?;
        let state = client
            .call(Some(session), "session.active.state.get", json!({}))
            .await?;
        let task = &state["session"]["active_task"];
        if cancelled {
            assert_eq!(exchanges[0].state(), ExchangeState::Interrupted);
            assert_eq!(task["status"], "running");
        } else {
            assert_eq!(exchanges[0].state(), ExchangeState::Complete);
            if name == "goal_blocked" {
                assert_eq!(task["status"], "blocked");
                assert_eq!(state["status"]["kind"], "blocked");
                assert_eq!(
                    state["status"]["reason"],
                    "the model reported: Needs external input"
                );
            } else {
                assert!(task.is_null(), "{task}");
                client
                    .submit(session, "after-goal", "Continue after completion")
                    .await?;
                assert_eq!(
                    settled(store, session, 2).await?[1].state(),
                    ExchangeState::Complete
                );
            }
        }
        test.shutdown().await?;
    }
    Ok(())
}

#[tokio::test]
async fn queued_compaction_runs_between_follow_up_prompts() -> Result<()> {
    let mut test = forge_test::Test::new().await?;
    let client = &mut test.client;
    let id = &test.session;
    let store = &test.store;
    let session = id.as_str();
    let first = client.hold(session).await?;
    client
        .submit(session, "first", "Start before compaction")
        .await?;
    client.wait(session, &first).await?;
    let last = client.hold(session).await?;
    for (id, action) in [
        ("submit-compact", json!({"kind":"compact","id":"compact"})),
        (
            "submit-last",
            json!({"kind":"submit","message":{
                "id":"last","text":"Start after compaction","intent":"queue"
            }}),
        ),
    ] {
        client
            .call(
                Some(session),
                "session.active.input.apply",
                json!({"id":id,"action":action}),
            )
            .await?;
    }
    let queue = client
        .call(Some(session), "session.active.input.get", json!({}))
        .await?;
    let queued: Vec<_> = queue["messages"]
        .as_array()
        .context("missing input queue")?
        .iter()
        .filter(|message| message["delivery"] == "queued")
        .filter_map(|message| message["id"].as_str())
        .collect();
    assert_eq!(queued, ["compact", "last"]);
    #[expect(
        clippy::disallowed_methods,
        reason = "check compaction commit order from a read-only connection"
    )]
    let connection = forge_harness_storage::database::HistoryConnection::read_only(
        &test.state.path().join("data"),
    )?;
    let successful_compactions = || {
        connection.query_row(
            "SELECT count(*) FROM compaction WHERE session_id = ?1 AND state = 1",
            [session],
            |row| row.get::<_, u32>(0),
        )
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
    let mut test = forge_test::Test::new().state(root).await?;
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
    client
        .call(
            session,
            "session.active.agent.message.send",
            json!({
                "operation_id":"child-source-message","target":child,"message":"Use this source",
                "attachments":["child & source.txt"]
            }),
        )
        .await?;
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
    #[expect(
        clippy::disallowed_methods,
        reason = "inspect the selection committed for this assignment"
    )]
    let connection = forge_harness_storage::database::HistoryConnection::read_only(
        &test.state.path().join("data"),
    )?;
    let selection = forge_harness_storage::delegation::managed_assignment_selection(
        &connection,
        &child,
        &second.id,
    )?;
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
    let root = tempfile::tempdir()?;
    let profiles = root.path().join(".rulesync/subagents");
    std::fs::create_dir_all(&profiles)?;
    std::fs::write(
        profiles.join("reader.md"),
        "---\nname: reader\n---\nRead the workspace.\n",
    )?;
    let service = service();
    let mut client = Client::new(&service);
    let (session_id, store) = client.open_session(&root).await?;
    client
        .call(
            Some(&session_id),
            "session.active.configure",
            json!({"subagent_tools":true}),
        )
        .await?;

    let document = DocumentId("managed-agent-navigation".into());
    let view = ViewId("transcript".into());
    let width = WidthProfile::default();
    client
        .provider(&session_id)
        .turn([tool(
            "agent_spawn",
            json!({
                "profile":"reader","text":"Inspect the entry point."
            }),
        )])
        .await?;
    client
        .submit(&session_id, "delegate", "Delegate an investigation.")
        .await?;
    let parent = settled(&store, &session_id, 1).await?.remove(0);
    // An active owner retains its live delegation links. Resume the saved session to
    // exercise the indexed assignment links a returning user sees.
    service.sessions.shutdown(Duration::from_secs(5)).await?;
    let service = super::service();
    let initialized = service
        .initialize_services(1, super::initialize(&root)?)
        .await?;
    assert!(initialized.error().is_none(), "{initialized:?}");
    let mut client = Client::new(&service);
    let sink = client.sink.clone();
    client
        .call(
            Some(&session_id),
            "session.resume",
            json!({"session_id":session_id}),
        )
        .await?;
    client
        .call(Some(&session_id), "session.exchange.list", json!({}))
        .await?;
    let child = store
        .list_agent_task(&session_id)?
        .into_iter()
        .next()
        .context("spawn assignment missing")?;
    service
        .document(
            Some(session_id.clone()),
            PresentationRequest::Open {
                document: document.clone(),
                view: view.clone(),
                width: width.clone(),
            },
            &sink,
        )
        .await?;
    let snapshot = || async {
        let result = service
            .document(
                Some(session_id.clone()),
                PresentationRequest::Snapshot {
                    document: document.clone(),
                },
                &sink,
            )
            .await?;
        Ok::<BufferSnapshot, anyhow::Error>(serde_json::from_value(result)?)
    };
    let main = snapshot().await?;
    let agents = format!("{}:agents", parent.id);
    let heading = main
        .block
        .iter()
        .find_map(|block| {
            block
                .metadata
                .node
                .as_ref()
                .filter(|node| node.id.0 == agents)
        })
        .context("saved Agents heading missing")?;
    service
        .document(
            Some(session_id.clone()),
            serde_json::from_value(json!({
                "operation": "node",
                "document": document,
                "view": view,
                "sequence": 1,
                "node": agents,
                "generation": heading.generation,
                "action": "set_expansion",
                "expanded": true,
                "rows": 80,
                "width": width,
            }))?,
            &sink,
        )
        .await?;
    let main = snapshot().await?;
    let leaf = main
        .block
        .iter()
        .find(|block| block.id.0 == format!("{agents}:{}", child.id))
        .with_context(|| {
            format!(
                "saved child {} missing from {:?}",
                child.id,
                main.block.iter().map(|block| &block.id).collect::<Vec<_>>()
            )
        })?;
    let target = leaf
        .metadata
        .target
        .first()
        .context("child link target missing")?;
    let action = service
        .document(
            Some(session_id.clone()),
            PresentationRequest::Input {
                input: DocumentInput {
                    document: document.clone(),
                    view,
                    revision: main.revision,
                    sequence: InputSequence(1),
                    action: "activate".into(),
                    block: leaf.id.clone(),
                    position: target.range.start,
                    target: Some(target.id.clone()),
                },
            },
            &sink,
        )
        .await?;
    assert_eq!(action["kind"], "agent_exchange");
    assert_eq!(action["exchange_id"].as_str(), Some(child.id.as_str()));
    let child_prompt = format!("{}:prompt", child.id);
    service
        .document(
            Some(session_id.clone()),
            PresentationRequest::SelectAgent {
                document: document.clone(),
                sequence: 1,
                run_id: Some(child.agent_id),
                exchange_id: Some(child.id),
            },
            &sink,
        )
        .await
        .context("saved Agents link failed to open the child timeline")?;
    assert!(!main.block.iter().any(|block| block.id.0 == child_prompt));
    assert!(
        snapshot()
            .await?
            .block
            .iter()
            .any(|block| block.id.0 == child_prompt)
    );
    service
        .document(
            Some(session_id.clone()),
            PresentationRequest::SelectAgent {
                document: document.clone(),
                sequence: 2,
                run_id: None,
                exchange_id: None,
            },
            &sink,
        )
        .await?;
    assert!(
        !snapshot()
            .await?
            .block
            .iter()
            .any(|block| block.id.0 == child_prompt)
    );
    service.sessions.shutdown(Duration::from_secs(5)).await
}
