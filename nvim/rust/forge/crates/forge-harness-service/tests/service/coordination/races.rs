//! Exercise child callbacks while their parent and siblings retain independent authority.
use super::*;
use crate::descriptor;
use forge_harness::turn::TurnState;
use forge_harness_storage::{database::HistoryConnection, pending_messages};
use forge_provider_api::{
    AdapterActivity, InspectableArguments, ItemCompletion, ItemEvent, ItemId, ItemStart,
    ToolCompletion, ToolDescriptor, ToolItemEvent, ToolOutcome,
    access::{DirectoryScope, WriteScope},
    permissions::{PermissionRequest, PermissionResponse, PermissionSubject, PermissionTarget},
    turn::{TurnCompletionReason, TurnOutcome},
};
use forge_test::provider::{HeldTurn, call_tool, held_provider};
use forge_thread_identity::ScopeOwner;

const COMPLETED: TurnOutcome = TurnOutcome::Completed {
    stop_reason: TurnCompletionReason::Normal,
};

/// Give each child its own binding and wait for the observed start before choosing the next fixture.
async fn spawn(
    providers: &crate::MockProvider,
    parent: &HeldTurn,
    access: &str,
) -> Result<(String, HeldTurn)> {
    let (native, mut turns) = held_provider(descriptor());
    providers.child(crate::with_models(native)?);
    let receipt = call_tool(
        &parent.request,
        "agent_spawn",
        json!({"profile":"worker", "text":"Inspect the sources", "access":access}),
    )
    .await?;
    let id = receipt["agent"]["id"]
        .as_str()
        .with_context(|| format!("child rejected: {receipt}"))?;
    let turn = turns.recv().await.context("child never started")?;
    assert_eq!(turn.request.thread_id, root_thread(id));
    Ok((id.to_owned(), turn))
}

/// Verify the actual policies submitted to the planner and both classes of child.
#[tokio::test]
async fn managed_children_inherit_active_plan_access_roots() -> Result<()> {
    let providers = crate::MockProvider::default();
    let (native, mut turns) = held_provider(descriptor());
    providers.session(crate::with_models(native)?);
    let mut test = open(Test::new().provider(providers), 2).await?;
    let session = Some(test.session.as_str());
    let state = test
        .client
        .call(session, "session.active.state.get", json!({}))
        .await?;
    let mut access = state["session"]["access"].clone();
    access["read_access"] = json!("workspace");
    access["write_access"] = json!("workspace");
    test.client
        .call(
            session,
            "session.active.configure",
            json!({"access":access}),
        )
        .await?;
    test.client
        .call(
            session,
            "session.active.command.apply",
            json!({"action":"plan","text":"Plan with subagents","operation_id":"plan"}),
        )
        .await?;
    let parent = turns.recv().await.context("missing planner")?;
    let plan = test
        .store
        .list_plan(&test.session)?
        .pop()
        .context("missing plan")?;
    let data = forge_harness_storage::state::directory(&test.state.path().join("data"));
    let path = |area: &str| {
        data.join(area)
            .join(&test.session)
            .join(&plan.id)
            .to_string_lossy()
            .into_owned()
    };
    let draft = path("plan-workspaces");
    let baseline = path("plans");
    let (_, writer) = spawn(&test.providers, &parent, "write").await?;
    let (_, reader) = spawn(&test.providers, &parent, "read").await?;
    let workspace = test.state.path().to_string_lossy();
    for turn in [&parent, &writer, &reader] {
        let policy = &turn.request.configuration.access;
        assert_eq!(policy.read_access, DirectoryScope::Workspace);
        assert_eq!(
            policy.effective_read_roots.as_deref().map(Vec::as_slice),
            Some([draft.clone(), baseline.clone()].as_slice())
        );
    }
    for turn in [&parent, &writer] {
        let policy = &turn.request.configuration.access;
        assert_eq!(policy.write_access, WriteScope::Workspace);
        assert_eq!(
            policy.writable_roots(&workspace),
            std::slice::from_ref(&draft)
        );
    }
    let policy = &reader.request.configuration.access;
    assert_eq!(policy.write_access, WriteScope::Off);
    assert!(policy.writable_roots(&workspace).is_empty());
    writer.finish(COMPLETED)?;
    reader.finish(COMPLETED)?;
    wait_for_children(&test.store, &test.session, 2).await?;
    test.shutdown().await
}

/// Ask for identical native permissions through distinct child invocations.
fn ask(turn: &HeldTurn) -> tokio::task::JoinHandle<PermissionResponse> {
    let request = turn.request.clone();
    tokio::spawn(async move {
        request
            .permissions
            .authorize(
                &request.scope,
                PermissionRequest {
                    id: "approval".into(),
                    provider: descriptor().kind,
                    subject: PermissionSubject::Tool(ItemId::new("probe").unwrap()),
                    reason: None,
                    target_list: vec![PermissionTarget::Tool {
                        target: "probe_task".into(),
                    }],
                },
            )
            .await
    })
}

/// Observe pending approvals through the same tool available to a running parent.
async fn awaiting(parent: &HeldTurn, target: &str) -> Result<bool> {
    let activity = call_tool(&parent.request, "agent_activity", json!({"target":target})).await?;
    activity["awaiting_approval"]
        .as_bool()
        .with_context(|| format!("missing approval state: {activity}"))
}

/// The provider's authority can retire before its callback reads the coordinator's cancellation.
fn assert_revoked(answer: PermissionResponse) {
    match answer {
        PermissionResponse::Cancelled => {}
        PermissionResponse::Deny {
            reason: Some(reason),
        } => assert!(
            reason.contains("Provider session observation was retired while approval was pending."),
            "{reason}"
        ),
        other => panic!("permission remained valid or lost its reason: {other:?}"),
    }
}

/// Interrupt one child and answer the sibling's original request through the editor.
#[tokio::test]
async fn child_approval_events_reach_the_wire_and_interrupt_preserves_sibling_approval()
-> Result<()> {
    let providers = crate::MockProvider::default();
    let (native, mut turns) = held_provider(descriptor());
    providers.session(crate::with_models(native)?);
    let mut test = open(Test::new().provider(providers), 2).await?;
    test.client
        .submit(&test.session, "delegate", "Inspect both modules")
        .await?;
    let parent = turns.recv().await.context("missing parent")?;
    let (first_id, first) = spawn(&test.providers, &parent, "read").await?;
    let (sibling_id, sibling) = spawn(&test.providers, &parent, "read").await?;

    // A pending permission changes the child's activity without altering its native history.
    let mut answers = Vec::new();
    for (target, turn) in [(&first_id, &first), (&sibling_id, &sibling)] {
        let task = turn.request.scope.exchange_id.as_str();
        let before = loop {
            if let Some(exchange) = test.store.load_exchange(task)?
                && !exchange.turn.is_empty()
            {
                break serde_json::to_value(exchange.turn)?;
            }
            tokio::task::yield_now().await;
        };
        let mut answer = ask(turn);
        let requested = tokio::select! {
            frame = test.client.wait_for_frame(|frame| frame["payload"]["kind"] == "approval_requested") => frame?,
            result = &mut answer => anyhow::bail!("child permission returned before asking: {result:?}"),
        };
        let saved = test
            .store
            .load_exchange(task)?
            .context("child disappeared")?;
        assert_eq!(serde_json::to_value(saved.turn)?, before);
        let data = &requested["payload"]["data"];
        assert_eq!(
            data["scope"]["Item"]["turn_id"],
            turn.request.turn_id.as_str(),
            "{data}"
        );
        assert_eq!(data["scope"]["Item"]["item_id"], "probe");
        assert_eq!(
            data["execution_owner"]["agent_id"],
            turn.request.scope.owner().agent_id().as_str()
        );
        assert!(awaiting(&parent, target).await?);
        answers.push((answer, data.clone()));
    }

    // The first cancellation must preserve the other callback and its activity marker.
    test.client
        .call(
            Some(&test.session),
            INTERRUPT,
            json!({"operation_id":"interrupt","target":first_id}),
        )
        .await?;
    assert_revoked(answers.remove(0).0.await?);
    let (answer, request) = answers.remove(0);
    assert!(!answer.is_finished());
    assert!(!awaiting(&parent, &first_id).await?);
    assert!(awaiting(&parent, &sibling_id).await?);
    // A stopped child suppresses further observations. The sibling still owns its original request.
    let resolved = test.client.call(Some(&test.session), "session.active.approval.resolve", json!({
        "approval_id":request["request_id"],
        "answer_list":[{"item_id":request["targets"][0]["target_id"],"choice_id":"allow_once"}]
    })).await?;
    assert_eq!(resolved["resolved"], true);
    assert!(matches!(answer.await?, PermissionResponse::Allow));
    let resolved = test
        .client
        .wait_for_frame(|frame| frame["payload"]["kind"] == "approval_resolved")
        .await?;
    assert_eq!(
        resolved["payload"]["data"]["request_id"],
        request["request_id"]
    );
    assert!(!awaiting(&parent, &sibling_id).await?);
    sibling.finish(TurnOutcome::uncertain_failure())?;
    test.client
        .wait_for_frame(|frame| {
            frame["payload"]["kind"] == "agent_updated"
                && frame["payload"]["data"]["summary"][&sibling_id]["state"] == "failed"
        })
        .await?;
    assert!(
        !test
            .client
            .buffered_frames()
            .any(|frame| frame["payload"]["kind"] == "approval_requested")
    );
    let tasks = wait_for_children(&test.store, &test.session, 2).await?;
    assert!(
        tasks
            .iter()
            .any(|task| task.agent_id == first_id && task.state == ExchangeState::Cancelled)
    );
    assert!(
        tasks
            .iter()
            .any(|task| task.agent_id == sibling_id && task.state == ExchangeState::Failed)
    );
    test.shutdown().await
}

/// Publish only the child's terminal result after its background command exits.
#[tokio::test]
async fn managed_child_waits_for_background_terminal_exit() -> Result<()> {
    background_terminal(false).await
}

/// Let user cancellation release a child whose background command has yet to exit.
#[tokio::test]
async fn managed_child_stop_releases_background_terminal_wait() -> Result<()> {
    background_terminal(true).await
}

/// Check opening identity and the single pending report on either terminal path.
async fn background_terminal(stop: bool) -> Result<()> {
    let mut test = open(Test::new(), 1).await?;
    let (native, mut turns) = held_provider(descriptor());
    test.providers.child(crate::with_models(native.clone())?);
    let receipt = test
        .client
        .call(Some(&test.session), START, assignment("background"))
        .await?;
    let agent = receipt["agent"]["id"].as_str().context("missing child")?;
    let task = receipt["task"]["id"]
        .as_str()
        .context("missing assignment")?;
    let turn = turns.recv().await.context("child did not start")?;
    let scope = turn.request.scope.clone();
    let binding = native.opening_binding(&scope.owner()).await?;
    let opened = binding
        .provider_session_id
        .context("missing opening history identity")?;
    let item = |event| AdapterActivity::Item {
        thread_id: scope.owner().thread_id(),
        turn_id: scope.turn_id().unwrap(),
        item_id: ItemId::new("background").unwrap(),
        event,
    };
    for event in [
        ItemEvent::Started(ItemStart::CommandExecution(ToolDescriptor {
            name: "exec".into(),
            title: "Background terminal".into(),
            semantics: Default::default(),
            arguments: InspectableArguments::new(Value::Null),
        })),
        ItemEvent::Tool {
            event: ToolItemEvent::ExecutionStarted,
        },
        ItemEvent::Tool {
            event: ToolItemEvent::Backgrounded,
        },
    ] {
        turn.sink.send_wait(item(event)).await?;
    }
    turn.finish(COMPLETED)?;

    // The native turn has completed, but its running terminal still owns the assignment.
    loop {
        let exchange = test
            .store
            .load_exchange(task)?
            .context("assignment missing")?;
        if exchange
            .turn
            .first()
            .is_some_and(|turn| turn.completed_at_ms().is_some())
        {
            assert_eq!(
                exchange.turn[0].state(),
                TurnState::Finished { outcome: COMPLETED }
            );
            assert!(exchange.has_running_background_terminals());
            assert_eq!(exchange.state(), ExchangeState::Running);
            break;
        }
        tokio::task::yield_now().await;
    }
    #[expect(
        clippy::disallowed_methods,
        reason = "observe the committed report independently of the owner"
    )]
    let history = HistoryConnection::read_only(&test.state.path().join("data"))?;
    let report_id = AgentTask::report_id(task);
    let report_count = || -> Result<usize> {
        Ok(
            pending_messages::load_for_recipient(&history, &test.session)?
                .iter()
                .filter(|message| message.id == report_id)
                .count(),
        )
    };
    let saved_identity = || -> Result<Option<String>> {
        Ok(test
            .store
            .load_session(agent)?
            .context("missing child")?
            .provider_session_id)
    };
    assert_eq!(saved_identity()?.as_deref(), Some(opened.as_str()));
    assert_eq!(report_count()?, 0);

    // Release the original invocation through its retained sink or interrupt the child.
    if stop {
        test.client
            .call(
                Some(&test.session),
                INTERRUPT,
                json!({"operation_id":"stop","target":agent}),
            )
            .await?;
    } else {
        native
            .invocation_sink(&scope)
            .await?
            .send_wait(item(ItemEvent::Completed(
                ItemCompletion::CommandExecution(ToolCompletion {
                    outcome: ToolOutcome::Succeeded,
                    descriptor: None,
                    output: Some("finished".into()),
                    changes: Default::default(),
                }),
            )))
            .await?;
    }
    let tasks = wait_for_children(&test.store, &test.session, 1).await?;
    assert_eq!(
        tasks[0].state,
        if stop {
            ExchangeState::Cancelled
        } else {
            ExchangeState::Complete
        }
    );
    assert_eq!(saved_identity()?.as_deref(), Some(opened.as_str()));
    assert_eq!(report_count()?, 1);
    test.shutdown().await
}
