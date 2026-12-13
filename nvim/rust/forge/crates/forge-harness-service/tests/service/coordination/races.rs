//! Exercise child callbacks while their parent and siblings retain independent authority.
use super::*;
use crate::descriptor;
use forge_harness::protocol::configuration::ConfigureSession;
use forge_harness::turn::TurnState;
use forge_provider_api::{
    AdapterActivity, InspectableArguments, ItemCompletion, ItemEvent, ItemId, ItemStart,
    ToolCompletion, ToolDescriptor, ToolItemEvent, ToolOutcome,
    access::{DirectoryScope, WriteScope},
    permissions::{PermissionRequest, PermissionResponse, PermissionSubject, PermissionTarget},
    turn::{TurnCompletionReason, TurnOutcome},
};
use forge_test::provider::{HeldTurn, held_provider, query_tool};
use forge_thread_identity::ScopeOwner;

use serde::Deserialize;

#[derive(Deserialize)]
struct ChildFrame<T> {
    payload: ChildUpdate<T>,
}

#[derive(Deserialize)]
struct ChildUpdate<T> {
    kind: String,
    data: T,
}

#[derive(Deserialize)]
struct ChildApproval {
    execution_owner: forge_thread_identity::ThreadOwner,
    #[serde(flatten)]
    request: forge_harness::protocol::approval::PermissionApprovalRequest,
}

const COMPLETED: TurnOutcome = TurnOutcome::Completed {
    stop_reason: TurnCompletionReason::Normal,
};

/// Give each child its own binding and wait for the observed start before choosing the next fixture.
async fn spawn(
    providers: &crate::MockProvider,
    parent: &HeldTurn,
    access: SpawnAccess,
) -> Result<(String, HeldTurn)> {
    let (native, mut turns) = held_provider(descriptor());
    providers.child(crate::with_models(native)?);
    let admission: forge_harness::protocol::agent::Admission = query_tool(
        &parent.request,
        "agent_spawn",
        SpawnAgentRequest {
            access: Some(access),
            ..worker("Inspect the sources")
        },
    )
    .await?;
    let id = admission.agent.id;
    let turn = turns.recv().await.context("child never started")?;
    assert_eq!(turn.request.thread_id, root_thread(&id));
    Ok((id, turn))
}

/// Verify the actual policies submitted to the planner and both classes of child.
#[tokio::test]
async fn managed_children_inherit_active_plan_access_roots() -> Result<()> {
    let providers = crate::MockProvider::default();
    let (native, mut turns) = held_provider(descriptor());
    providers.session(crate::with_models(native)?);
    let mut test = open(Test::new().provider(providers), 2).await?;
    let session = Some(test.session.as_str());
    let mut access = test
        .store
        .load_session(&test.session)?
        .context("missing parent")?
        .access;
    access.read_access = forge_provider_api::access::DirectoryScope::Workspace;
    access.write_access = forge_provider_api::access::WriteScope::Workspace;
    test.client
        .rpc(session, ConfigureSession::default().access(access))
        .await?;
    test.client
        .rpc(
            session,
            forge_harness::protocol::SessionCommand::plan("plan", "Plan with subagents"),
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
    let (_, writer) = spawn(&test.providers, &parent, SpawnAccess::Write).await?;
    let (_, reader) = spawn(&test.providers, &parent, SpawnAccess::Read).await?;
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
    use forge_harness::agent::{ActivityRequest, AgentActivity};
    let request = ActivityRequest {
        target: target.to_owned(),
        limit: None,
    };
    let reply: AgentActivity = query_tool(&parent.request, "agent_activity", request).await?;
    Ok(reply.awaiting_approval)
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
    let (first_id, first) = spawn(&test.providers, &parent, SpawnAccess::Read).await?;
    let (sibling_id, sibling) = spawn(&test.providers, &parent, SpawnAccess::Read).await?;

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
            frame = test.client.wait_for_frame(|frame| ChildFrame::<serde::de::IgnoredAny>::deserialize(frame).is_ok_and(|frame| frame.payload.kind == "approval_requested")) => frame?,
            result = &mut answer => anyhow::bail!("child permission returned before asking: {result:?}"),
        };
        let saved = test
            .store
            .load_exchange(task)?
            .context("child disappeared")?;
        assert_eq!(serde_json::to_value(saved.turn)?, before);
        let approval = ChildFrame::<ChildApproval>::deserialize(&requested)?
            .payload
            .data;
        let forge_harness::protocol::approval::ApprovalScope::Item {
            turn_id, item_id, ..
        } = &approval.request.scope
        else {
            anyhow::bail!("child approval did not identify the tool item");
        };
        assert_eq!(turn_id.as_str(), turn.request.turn_id.as_str());
        assert_eq!(item_id.as_str(), "probe");
        assert_eq!(
            approval.execution_owner.agent_id(),
            turn.request.scope.owner().agent_id()
        );
        assert!(awaiting(&parent, target).await?);
        answers.push((answer, approval.request));
    }

    // The first cancellation must preserve the other callback and its activity marker.
    test.client
        .rpc(Some(&test.session), Interrupt::new("interrupt", &first_id))
        .await?;
    assert_revoked(answers.remove(0).0.await?);
    let (answer, request) = answers.remove(0);
    assert!(!answer.is_finished());
    assert!(!awaiting(&parent, &first_id).await?);
    assert!(awaiting(&parent, &sibling_id).await?);
    // A stopped child suppresses further observations. The sibling still owns its original request.
    use forge_harness::protocol::approval::{ApprovalAnswer, Resolve};
    let resolved = test
        .client
        .rpc(
            Some(&test.session),
            Resolve {
                approval_id: request.request_id.as_str().into(),
                answer_list: vec![ApprovalAnswer {
                    item_id: request.targets[0].target_id.as_str().into(),
                    choice_id: "allow_once".into(),
                }],
            },
        )
        .await?;
    assert!(resolved.resolved);
    assert!(matches!(answer.await?, PermissionResponse::Allow));
    let resolved = test
        .client
        .wait_for_frame(|frame| {
            ChildFrame::<serde::de::IgnoredAny>::deserialize(frame)
                .is_ok_and(|frame| frame.payload.kind == "approval_resolved")
        })
        .await?;
    let resolved =
        ChildFrame::<forge_harness::provider::PermissionApprovalResolution>::deserialize(
            &resolved,
        )?;
    assert_eq!(resolved.payload.data.request_id, request.request_id);
    assert!(!awaiting(&parent, &sibling_id).await?);
    sibling.finish(TurnOutcome::uncertain_failure())?;
    test.client
        .wait_for_frame(|frame| {
            ChildFrame::<forge_harness::protocol::input::AgentState>::deserialize(frame).is_ok_and(
                |frame| {
                    frame.payload.kind == "agent_updated"
                        && frame
                            .payload
                            .data
                            .summary
                            .get(&sibling_id)
                            .is_some_and(|agent| {
                                matches!(
                                    agent.state,
                                    forge_harness::broker::AgentSummaryState::Exchange(
                                        ExchangeState::Failed
                                    )
                                )
                            })
                },
            )
        })
        .await?;
    assert!(!test.client.buffered_frames().any(|frame| {
        ChildFrame::<serde::de::IgnoredAny>::deserialize(frame)
            .is_ok_and(|frame| frame.payload.kind == "approval_requested")
    }));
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
        .rpc(Some(&test.session), assignment("background"))
        .await?;
    let agent = &receipt.agent.id;
    let task = &receipt.task.id;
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
            arguments: InspectableArguments::absent(),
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
    let report_id = AgentTask::report_id(task);
    let report_count = || -> Result<usize> {
        Ok(test
            .store
            .pending_messages(&test.session)?
            .iter()
            .filter(|message| message.id == report_id)
            .count())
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
            .rpc(Some(&test.session), Interrupt::new("stop", agent))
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
