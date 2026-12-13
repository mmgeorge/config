use super::super::{
    ApprovalMode, Exchange, ExchangeAdmission, ExchangeState, HarnessBroker, InitializeRequest,
    PromptMode, ProviderEvent, ProviderInput, ProviderLaunch,
};
use super::test_support::{
    admit_child_fixture, child_address, child_completed, child_event, completed_message,
    planning_question_broker, repository, settle_managed_children,
};
use crate::provider::ScopeOwner;
use anyhow::{Context, Result};
use serde_json::{Value, json};
use std::sync::Arc;
use std::sync::atomic::Ordering;
use uuid::Uuid;

struct RoutingProvider {
    kind: crate::provider::ProviderId,
    turn: std::sync::atomic::AtomicUsize,
    request: Arc<std::sync::Mutex<Vec<forge_provider_api::PromptRequest>>>,
    reject_steering: bool,
}

fn admitted_request_fixture(
    broker: &HarnessBroker,
    agent: crate::agent::Agent,
) -> Result<crate::agent::AgentWork> {
    let coordinator = crate::agent::AgentCoordinator::new(agent.session_id.clone());
    let task = broker
        .store
        .list_agent_task(&agent.session_id)?
        .into_iter()
        .find(|task| task.agent_id == agent.id)
        .context("fixture agent has no task")?;
    coordinator.retain(agent.clone(), task)?;
    let operation = crate::agent::AgentRequest {
        selection: None,
        operation_id: "request-fixture".into(),
        source: crate::agent::AgentSource::User,
        operation: crate::agent::AgentOperation::Followup {
            target: agent.id.clone(),
            message: "request fixture".into(),
        },
    };
    let reservation =
        coordinator.reserve_followup(&operation, &agent.id, "request fixture", "parent", 1)?;
    let task = reservation.task.clone();
    match reservation.commit(task)? {
        crate::agent::AgentCommit::Admitted(work) => Ok(work),
        crate::agent::AgentCommit::Existing(_) => anyhow::bail!("fixture unexpectedly reused work"),
    }
}

fn child_message(
    address: &crate::provider::TurnAddress,
    id: impl Into<String>,
    role: crate::provider::TestMessageContent,
    text: impl Into<String>,
) -> Vec<ProviderEvent> {
    completed_message(address, id, role, text)
}

async fn query_child(
    broker: &mut HarnessBroker,
    operation: crate::agent::AgentOperation,
) -> Result<Value> {
    broker
        .handle_agent_request(
            crate::agent::AgentRequest {
                selection: None,
                operation_id: Uuid::new_v4().to_string(),
                source: crate::agent::AgentSource::User,
                operation,
            },
            None,
            &mut Vec::new(),
        )
        .await
}

#[tokio::test]
async fn child_approval_events_reach_the_wire_and_interrupt_preserves_sibling_approval()
-> Result<()> {
    use crate::permissions::matcher::{PermissionRequest, PermissionTarget};
    let repository = repository();
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(repository.path(), data.path(), false);
    let first = admit_child_fixture(&mut broker, "approval-first")?;
    let sibling = admit_child_fixture(&mut broker, "approval-sibling")?;
    let mut approval_streams = Vec::new();
    let mut waiters = Vec::new();
    let mut event = Vec::new();
    for admission in [&first, &sibling] {
        let owner = crate::provider::ThreadOwner::new(
            (broker.session.id.clone()).into(),
            forge_provider_api::agent::AgentId::new(admission.agent.id.clone()).unwrap(),
        )
        .expect("registered session and agent identities are nonempty");
        let address = child_address(&broker, &owner, &admission.task.id);
        let execution_owner = address.scope.owner();
        broker
            .observe_child_fixture(
                owner.clone(),
                &admission.task.id,
                child_event(
                    &address,
                    crate::provider::TurnEvent::Started(
                        forge_provider_api::turn::TurnStarted::new(0),
                    ),
                ),
                &mut event,
            )
            .await?;
        let permission = broker.permission_coordinator.clone();
        let scope = address.scope.clone();
        let (sink, mut stream) = crate::provider::events::channel(scope.clone());
        waiters.push(tokio::spawn(async move {
            permission
                .authorize(
                    ApprovalMode::Ask,
                    PermissionRequest {
                        id: "approval".into(),
                        provider: forge_provider_api::ProviderId::new("fixture")
                            .expect("fixture identity is valid"),
                        subject: forge_provider_api::permissions::PermissionSubject::Unattached,
                        reason: None,
                        target_list: vec![PermissionTarget::Tool {
                            target: "probe_task".into(),
                        }],
                    },
                    Some(crate::provider::TurnAddress {
                        thread_id: (scope).owner().thread_id(),
                        turn_id: (scope).turn_id().unwrap(),
                        scope,
                    }),
                    Some(&sink),
                )
                .await
        }));
        let requested = stream.recv().await?.context("approval event missing")?;
        approval_streams.push(stream);
        let owner = crate::provider::ThreadOwner::new(
            (broker.session.id.clone()).into(),
            forge_provider_api::agent::AgentId::new(admission.agent.id.clone()).unwrap(),
        )
        .expect("registered session and agent identities are nonempty");
        crate::storage::test::execute_fixture_sql(
            &broker.store,
            "CREATE TEMP TRIGGER freeze_child_approval_turn BEFORE UPDATE ON turn
             BEGIN SELECT RAISE(ABORT,'managed approval rewrote child turn history'); END;",
        )?;
        let before_approval = event.len();
        broker
            .observe_child_fixture(owner.clone(), &admission.task.id, requested, &mut event)
            .await?;
        crate::storage::test::execute_fixture_sql(
            &broker.store,
            "DROP TRIGGER freeze_child_approval_turn",
        )?;
        let activity = query_child(
            &mut broker,
            crate::agent::AgentOperation::Activity {
                target: admission.agent.id.clone(),
                limit: None,
            },
        )
        .await?;
        assert_eq!(activity["awaiting_approval"], true);
        assert_eq!(
            event[before_approval..]
                .iter()
                .filter(|event| event.payload["kind"] == "approval_requested"
                    && event.payload["data"]["scope"]["Turn"]["turn_id"]
                        == address.turn_id.as_str()
                    && event.payload["data"]["execution_owner"]["agent_id"]
                        == execution_owner.agent_id().as_str())
                .count(),
            1,
        );
    }
    broker
        .interrupt_managed_agent(&first.agent.id, crate::agent::AgentSource::User, &mut event)
        .await?;
    assert_eq!(
        waiters.remove(0).await??,
        crate::provider::approval::ApprovalResolution::Cancel
    );
    assert!(!waiters[0].is_finished());
    assert_eq!(broker.permission_coordinator.pending_list()?.len(), 1);
    {
        let exact = approval_streams[0]
            .recv()
            .await?
            .context("approval cancellation missing")?;
        let crate::provider::session_execution::OwnerObservation::Event(
            crate::provider::HarnessEvent::Host {
                event:
                    crate::provider::HostEvent::PermissionApproval {
                        event: terminal, ..
                    },
                ..
            },
        ) = &exact
        else {
            anyhow::bail!("expected the original approval cancellation");
        };
        let retained = broker
            .store
            .load_exchange(&first.task.id)?
            .context("stopped child exchange missing")?;
        assert_eq!(
            serde_json::to_value(retained.approval_resolution)?,
            json!([terminal])
        );
        let before = event.len();
        broker
            .observe_child_fixture(first.owner().clone(), &first.task.id, exact, &mut event)
            .await?;
        assert_eq!(
            event.len(),
            before,
            "the delayed cancellation was published twice"
        );
    }
    let first_activity = query_child(
        &mut broker,
        crate::agent::AgentOperation::Activity {
            target: first.agent.id.clone(),
            limit: None,
        },
    )
    .await?;
    let sibling_activity = query_child(
        &mut broker,
        crate::agent::AgentOperation::Activity {
            target: sibling.agent.id.clone(),
            limit: None,
        },
    )
    .await?;
    assert_eq!(first_activity["awaiting_approval"], false);
    assert_eq!(sibling_activity["awaiting_approval"], true);
    let first_owner = broker.managed_execution_owner(first.owner());
    assert!(
        event
            .iter()
            .any(|event| event.payload["kind"] == "approval_cancelled"
                && event.payload["data"]["execution_owner"]["agent_id"]
                    == first_owner.agent_id().as_str())
    );
    let owner = crate::provider::ThreadOwner::new(
        (broker.session.id.clone()).into(),
        forge_provider_api::agent::AgentId::new(sibling.agent.id.clone()).unwrap(),
    )
    .expect("registered session and agent identities are nonempty");
    {
        let address = child_address(&broker, &owner, &sibling.task.id);
        broker
            .observe_child_fixture(
                owner.clone(),
                &sibling.task.id,
                child_completed(&address, crate::turn::TurnOutcome::Interrupted, 100),
                &mut event,
            )
            .await?;
    }
    broker
        .complete_managed_agent(
            owner,
            sibling.task.id.clone(),
            Err(anyhow::anyhow!("provider failed")),
            Vec::new(),
            None,
            &mut event,
        )
        .await?;
    assert_eq!(
        waiters.remove(0).await??,
        crate::provider::approval::ApprovalResolution::Cancel
    );
    assert!(broker.permission_coordinator.pending_list()?.is_empty());
    assert!(
        event
            .iter()
            .any(|event| event.payload["kind"] == "agent_updated"
                && event.payload["data"]["summary"][&sibling.agent.id]["state"] == "failed")
    );
    Ok(())
}

#[tokio::test]
async fn interrupted_child_retains_conversation_and_all_children_guard_workspace_rollback()
-> Result<()> {
    let repository = repository();
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(repository.path(), data.path(), false);
    let admission = admit_child_fixture(&mut broker, "retained")?;
    let owner = crate::provider::ThreadOwner::new(
        (broker.session.id.clone()).into(),
        forge_provider_api::agent::AgentId::new(admission.agent.id.clone()).unwrap(),
    )
    .expect("registered session and agent identities are nonempty");
    let mut event = Vec::new();
    assert!(
        broker
            .prepare_rollback(json!({"exchange_id":"unrelated"}))
            .await
            .unwrap_err()
            .to_string()
            .contains("child execution")
    );
    assert!(
        broker
            .apply_rollback(json!({"preview_id":"unrelated"}))
            .await
            .unwrap_err()
            .to_string()
            .contains("child execution")
    );
    let address = child_address(&broker, &owner, &admission.task.id);
    broker.prepare_child_fixture(&owner, &address.scope).await?;
    let thread_id = address.thread_id;
    let identity = |id: &str| {
        crate::provider::test_support::native_event(
            forge_provider_api::EventScope::Binding {
                thread_id: thread_id.clone(),
            },
            ProviderEvent::Thread {
                thread_id: thread_id.clone(),
                event: forge_provider_api::ThreadEvent::IdentityResolved(
                    id.to_owned().try_into().unwrap(),
                ),
            },
        )
    };
    let stale = identity("old-conversation");
    for evidence in [
        identity("durable-child-conversation"),
        identity("durable-child-conversation"),
        stale,
    ] {
        broker
            .observe_managed_agent(
                owner.clone(),
                &admission.task.id,
                None,
                crate::provider::session_execution::OwnerObservation::Event(evidence),
                &mut event,
            )
            .await?;
    }
    broker
        .interrupt_managed_agent(
            &admission.agent.id,
            crate::agent::AgentSource::User,
            &mut event,
        )
        .await?;
    broker
        .complete_managed_agent(
            owner,
            admission.task.id.clone(),
            Err(anyhow::anyhow!("interrupted")),
            Vec::new(),
            None,
            &mut event,
        )
        .await?;
    let retained = broker.agent_coordinator.resolve(&admission.agent.id)?;
    assert_eq!(
        retained.provider_thread_id.as_deref(),
        Some("durable-child-conversation")
    );
    let request = broker.agent_provider_factory.request(
        &broker.provider_request(ProviderInput::from_user_text(""), PromptMode::Chat)?,
        &admitted_request_fixture(&broker, retained.clone())?,
        forge_provider_api::forge::AgentTask {
            sent_at_ms: None,
            builtin_prompt: None,
            task_id: "follow-up".into(),
            from: forge_provider_api::forge::ROOT_AGENT_PATH.into(),
            text: "Follow-up".into(),
            messages: Vec::new(),
        },
    )?;
    assert_eq!(
        request.provider_session_id.clone().map(String::from),
        retained.provider_thread_id
    );
    // The parent's request reaches the child as an `assignment` message rather than user text, and the
    // child learns its own path and profile from the standing `<agent>` section.
    assert!(matches!(
        request.input.turn().kind(),
        forge_provider_api::forge::TurnKind::AgentTask { task } if task.text == "Follow-up"
    ));
    assert_eq!(request.input.turn().user_input(), None);
    let section = request
        .child_agent
        .as_ref()
        .context("child request names its agent")?;
    assert_eq!(section.path, retained.task_path);
    assert_eq!(section.parent, forge_provider_api::forge::ROOT_AGENT_PATH);
    assert_eq!(
        section.profile_instructions,
        retained
            .selection
            .as_ref()
            .context("fixture child has a selection")?
            .instructions
    );
    assert_eq!(request.standing_sections(&[]).agent, Some(section));
    // The fixture acquired the lease directly, so no child worker releases it at completion.
    broker
        .store
        .release_session_lease(&retained.id, &broker.client_id)?;
    broker
        .store
        .interrupt_detached_execution(&broker.session.id)?;
    assert_eq!(
        broker
            .store
            .list_agent_run(&broker.session.id)?
            .into_iter()
            .find(|agent| agent.id == retained.id)
            .unwrap()
            .provider_thread_id,
        retained.provider_thread_id
    );
    Ok(())
}

#[tokio::test]
async fn managed_child_replays_and_late_failures_preserve_sibling_and_followup_history()
-> Result<()> {
    let repository = repository();
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(repository.path(), data.path(), false);
    let mut parent = Exchange::agent_admission(&broker.session.id, 1, "Admission".into(), 100);
    broker
        .store
        .save_allocated_exchange_opening(&mut parent, None, None)?;
    let selection = crate::agent::AgentSelection {
        builtin: None,
        forked: false,
        profile: "worker".into(),
        instructions: String::new(),
        provider: forge_provider_fixtures::catalog()
            .nonselectable_id()
            .expect("registry supplies a nonselectable fixture identity"),
        model: "mock-model".into(),
        reasoning_effort: "low".into(),
        context_window: None,
        service_tier: Default::default(),
        access: broker.session.access.clone(),
        approval_mode: broker.session.approval_mode,
    };
    let mut admission = Vec::new();
    for name in ["first", "sibling"] {
        let spawn = crate::agent::SpawnAgentRequest {
            profile: Some(name.into()),
            access: None,
            text: "Inspect".into(),
        };
        let request = crate::agent::AgentRequest {
            selection: None,
            operation_id: name.into(),
            source: crate::agent::AgentSource::User,
            operation: crate::agent::AgentOperation::Spawn(spawn.clone()),
        };
        let admitted = broker.agent_coordinator.reserve_spawn(
            &request,
            &spawn,
            crate::agent::PreparedAgentSpawn::fresh(selection.clone()),
            &parent.id,
            100,
        )?;
        let task = broker
            .store
            .admit_agent_task(&admitted.agent, &admitted.task, &parent)?;
        parent.append_agent_task(&task)?;
        let admitted = match admitted.commit(task)? {
            crate::agent::AgentCommit::Admitted(work)
            | crate::agent::AgentCommit::Existing(work) => work,
        };
        broker.agent_registry.insert(admitted.agent.clone());
        admission.push(admitted);
    }
    let mut event = Vec::new();
    for admitted in &admission {
        let owner = crate::provider::ThreadOwner::new(
            (broker.session.id.clone()).into(),
            forge_provider_api::agent::AgentId::new(admitted.agent.id.clone()).unwrap(),
        )
        .expect("registered session and agent identities are nonempty");
        let update = child_event(
            &child_address(&broker, &owner, &admitted.task.id),
            crate::provider::TurnEvent::Started(forge_provider_api::turn::TurnStarted::new(0)),
        );
        broker
            .observe_child_fixture(owner.clone(), &admitted.task.id, update, &mut event)
            .await?;
    }
    let first = &admission[0];
    let owner = crate::provider::ThreadOwner::new(
        (broker.session.id.clone()).into(),
        forge_provider_api::agent::AgentId::new(first.agent.id.clone()).unwrap(),
    )
    .expect("registered session and agent identities are nonempty");
    let mut update = child_message(
        &child_address(&broker, &owner, &first.task.id),
        "thought",
        crate::provider::TestMessageContent::Commentary,
        "First child thought",
    );
    broker
        .observe_child_fixture(owner.clone(), &first.task.id, update.clone(), &mut event)
        .await?;
    broker
        .observe_child_fixture(owner.clone(), &first.task.id, update.clone(), &mut event)
        .await?;
    let retained = broker.store.load_exchange(&first.task.id)?.unwrap();
    assert_eq!(
        retained
            .turn
            .iter()
            .flat_map(|turn| turn.messages())
            .count(),
        1
    );
    assert_eq!(retained.turn[0].messages()[0].text(), "First child thought");
    assert!(
        broker
            .store
            .load_exchange(&admission[1].task.id)?
            .unwrap()
            .turn[0]
            .messages()
            .is_empty()
    );
    let mut foreign = update.clone();
    if let ProviderEvent::Item { thread_id, .. } = &mut foreign[0] {
        let sibling = crate::provider::ThreadOwner::new(
            broker.session.id.clone().into(),
            forge_provider_api::agent::AgentId::new(admission[1].agent.id.clone())?,
        )?;
        *thread_id = broker.managed_execution_owner(&sibling).thread_id();
    }
    assert!(
        broker
            .observe_child_fixture(owner.clone(), &first.task.id, foreign.remove(0), &mut event)
            .await
            .is_err()
    );
    let (_routing, routing_fixture) = routing_fixture(
        forge_provider_fixtures::catalog()
            .nonselectable_id()
            .expect("registry supplies a nonselectable fixture identity"),
        true,
    )?;
    broker
        .child_provider_by_agent
        .insert(first.agent.id.clone(), routing_fixture.provider_handle());
    let message = broker
        .handle_agent_request(
            crate::agent::AgentRequest {
                selection: None,
                operation_id: "steering-race".into(),
                source: crate::agent::AgentSource::User,
                operation: crate::agent::AgentOperation::Message {
                    target: first.agent.id.clone(),
                    message: String::from("Retain after rejected steering").into(),
                },
            },
            None,
            &mut event,
        )
        .await?;
    assert_eq!(message["delivery"], "queued");
    assert_eq!(
        broker.agent_coordinator.resolve(&first.agent.id)?.inbox[0]
            .message
            .as_str(),
        "Retain after rejected steering"
    );
    update = child_message(
        &child_address(&broker, &owner, &first.task.id),
        "final",
        crate::provider::TestMessageContent::Response,
        "Child final response",
    );
    broker
        .observe_child_fixture(owner.clone(), &first.task.id, update.clone(), &mut event)
        .await?;
    {
        let address = child_address(&broker, &owner, &first.task.id);
        broker
            .observe_child_fixture(
                owner.clone(),
                &first.task.id,
                child_completed(&address, crate::turn::TurnOutcome::Interrupted, 110),
                &mut event,
            )
            .await?;
    }
    broker
        .complete_managed_agent(
            owner.clone(),
            first.task.id.clone(),
            Err(anyhow::anyhow!("provider failed")),
            Vec::new(),
            None,
            &mut event,
        )
        .await?;
    assert_eq!(
        broker
            .agent_coordinator
            .task(&first.task.id)
            .unwrap()
            .final_response
            .as_deref(),
        Some("Child final response")
    );
    let request = crate::agent::AgentRequest {
        selection: None,
        operation_id: "followup-event-test".into(),
        source: crate::agent::AgentSource::User,
        operation: crate::agent::AgentOperation::Followup {
            target: first.agent.id.clone(),
            message: "Follow-up".into(),
        },
    };
    let next = broker.agent_coordinator.reserve_followup(
        &request,
        &first.agent.id,
        "Follow-up",
        &parent.id,
        101,
    )?;
    let task = broker
        .store
        .admit_agent_task(&next.agent, &next.task, &parent)?;
    parent.append_agent_task(&task)?;
    let next = match next.commit(task)? {
        crate::agent::AgentCommit::Admitted(work) | crate::agent::AgentCommit::Existing(work) => {
            work
        }
    };
    update = vec![child_event(
        &child_address(&broker, &owner, &next.task.id),
        crate::provider::TurnEvent::Started(forge_provider_api::turn::TurnStarted::new(0)),
    )];
    broker
        .observe_child_fixture(owner.clone(), &next.task.id, update.clone(), &mut event)
        .await?;
    update = child_message(
        &child_address(&broker, &owner, &next.task.id),
        "next-thought",
        crate::provider::TestMessageContent::Commentary,
        "New task thought",
    );
    broker
        .observe_child_fixture(owner.clone(), &next.task.id, update.clone(), &mut event)
        .await?;
    assert_eq!(
        broker.store.load_exchange(&next.task.id)?.unwrap().turn[0].messages()[0].text(),
        "New task thought"
    );
    let saved_next = serde_json::to_value(broker.store.load_exchange(&next.task.id)?)?;
    update = child_message(
        &child_address(&broker, &owner, &first.task.id),
        "late-old-task",
        crate::provider::TestMessageContent::Commentary,
        "LATE OLD TASK",
    );
    broker
        .observe_child_fixture(owner.clone(), &first.task.id, update, &mut event)
        .await?;
    broker
        .complete_managed_agent(
            owner,
            first.task.id.clone(),
            Err(anyhow::anyhow!("duplicate failure")),
            Vec::new(),
            None,
            &mut event,
        )
        .await?;
    assert_eq!(
        serde_json::to_value(broker.store.load_exchange(&next.task.id)?)?,
        saved_next
    );
    assert_eq!(
        broker.child_exchange_runtime_by_agent[&first.agent.id]
            .exchange
            .id,
        next.task.id
    );
    assert_eq!(
        broker
            .agent_coordinator
            .task(&first.task.id)
            .unwrap()
            .error
            .as_deref(),
        Some("provider failed")
    );
    assert_eq!(broker.agent_coordinator.active_count(), 2);
    assert!(
        broker
            .store
            .list_agent_exchange(&broker.session.primary_agent_id)?
            .iter()
            .all(|exchange| exchange.turn.is_empty())
    );
    Ok(())
}

impl RoutingProvider {
    fn fixture(self: &Arc<Self>) -> Arc<crate::provider::test_support::EventFixtureProvider> {
        let descriptor = crate::provider::ProviderDescriptor {
            kind: self.kind.clone(),
            label: self.kind.as_str().into(),
            capability: crate::provider::test_support::fixture_capability(),
        };
        let turns = Arc::new(std::sync::atomic::AtomicUsize::new(
            self.turn.load(Ordering::Acquire),
        ));
        let captured = self.request.clone();
        let handler = crate::provider::test_support::EventFixtureProvider::new(
            descriptor.clone(),
            move |request, sink, start, _cancelled| {
                let turns = turns.clone();
                let captured = captured.clone();

                async move {
                    start.observed(0).await?;

                    captured.lock().unwrap().push(request.clone());
                    let ordinal = turns.fetch_add(1, Ordering::AcqRel);
                    let root = request.scope.owner().is_root();
                    let text = crate::provider::test_support::input_text(&request.input);
                    let response = if root {
                        if ordinal == 0 {
                            crate::provider::test_support::call_tool(
                                &request,
                                "agent_spawn",
                                json!({"profile":"routing-child","text":"CHILD_RESULT"}),
                            )
                            .await?;
                            "Waiting"
                        } else {
                            if !text.contains("CHILD_RESULT") {
                                return Err(crate::provider::ProviderError::failure(
                                    forge_provider_api::ProviderOperation::TurnStart,
                                    forge_provider_api::ProviderFailureKind::Protocol,
                                ));
                            }
                            "SYNTHESIZED_RESULT"
                        }
                    } else {
                        if !text.ends_with("CHILD_RESULT") {
                            return Err(crate::provider::ProviderError::failure(
                                forge_provider_api::ProviderOperation::TurnStart,
                                forge_provider_api::ProviderFailureKind::Protocol,
                            ));
                        }
                        "CHILD_RESULT"
                    };
                    let scope = request.scope.clone();
                    let address = crate::provider::TurnAddress {
                        thread_id: (scope.clone()).owner().thread_id(),
                        turn_id: (scope.clone()).turn_id().unwrap(),
                        scope: scope.clone(),
                    };

                    for event in completed_message(
                        &address,
                        "routing-response",
                        crate::provider::TestMessageContent::Response,
                        response,
                    ) {
                        sink.send_wait(crate::provider::test_support::activity(event)?)
                            .await?;
                    }
                    if let Some(history) = Some(
                        if root {
                            "root-history"
                        } else {
                            "child-history"
                        }
                        .to_owned()
                        .try_into()
                        .expect("fixture ID is valid"),
                    ) {
                        sink.send_wait(forge_provider_api::AdapterActivity::Thread {
                            thread_id: request.thread_id.clone(),
                            event: forge_provider_api::ThreadEvent::IdentityResolved(history),
                        })
                        .await?;
                    }
                    let native_outcome = crate::turn::TurnOutcome::Completed {
                        stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                    };
                    let native_completed_at_ms = 2;

                    Ok(forge_provider_api::TurnResult::new(
                        native_outcome,
                        native_completed_at_ms,
                        None,
                        request.input_coverage(),
                        Vec::new(),
                        None,
                    )
                    .expect("fixture native coverage is valid"))
                }
            },
        );
        let model = forge_provider_api::ProviderModel {
            id: "fixture-model".into(),
            label: None,
            service_tiers: vec![
                forge_provider_api::ServiceTier::Standard,
                forge_provider_api::ServiceTier::Fast,
            ],
            reasoning: vec!["low".into()],
            default_reasoning: Some("low".into()),
            selected_reasoning: None,
            context_window: vec![forge_provider_api::ProviderContextWindow {
                id: "extended".into(),
                token_limit: Some(200_000),
            }],
            default_context_window: None,
            selected_context_window: None,
            vision: false,
            description: None,
            is_default: true,
        };
        let provider = handler.with_models(vec![model]);
        let reject_steering = self.reject_steering;
        provider.with_steering(move |_request| async move {
            if reject_steering {
                Err(crate::provider::ProviderError::failure(
                    forge_provider_api::ProviderOperation::TurnStart,
                    forge_provider_api::ProviderFailureKind::Rejected,
                ))
            } else {
                Ok(())
            }
        });
        provider
    }
}

fn routing_fixture(
    kind: crate::provider::ProviderId,
    reject_steering: bool,
) -> Result<(
    Arc<RoutingProvider>,
    crate::provider::test_support::ProviderTestSession,
)> {
    let native = Arc::new(RoutingProvider {
        kind,
        turn: std::sync::atomic::AtomicUsize::new(0),
        request: Default::default(),
        reject_steering,
    });
    let fixture =
        crate::provider::test_support::ProviderTestSession::from_native(native.fixture())?;
    Ok((native, fixture))
}

#[tokio::test]
async fn durable_operation_receipts_prevent_duplicate_child_tasks_before_and_after_completion()
-> Result<()> {
    let repository = repository();
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(repository.path(), data.path(), false);
    let request = json!({"profile":"worker","text":"FIRST","operation_id":"spawn-receipt"});
    {
        let connection = crate::storage::test::raw_connection(data.path())?;
        connection.execute_batch(
            "CREATE TRIGGER reject_manual_admission_close BEFORE UPDATE OF closed_at_ms ON exchange
             WHEN NEW.closed_at_ms IS NOT NULL
             BEGIN SELECT RAISE(ABORT, 'manual admission close rejected'); END;",
        )?;
        let error = broker
            .start_agent(request.clone())
            .await
            .err()
            .context("closing the failed admission must reject the command")?;
        assert!(format!("{error:#}").contains("manual admission close rejected"));
        assert!(broker.store.list_exchange(&broker.session.id)?.is_empty());
        assert!(broker.store.list_agent_task(&broker.session.id)?.is_empty());
        assert!(broker.store.list_agent_run(&broker.session.id)?.is_empty());
        assert_eq!(broker.agent_coordinator.active_count(), 0);
        connection.execute_batch("DROP TRIGGER reject_manual_admission_close")?;
    }
    let first = broker.start_agent(request.clone()).await?.0;
    let parent_id = first["task"]["parent_exchange_id"]
        .as_str()
        .context("admission has no parent")?;
    let parent = broker
        .store
        .load_exchange(parent_id)?
        .context("host admission was lost")?;
    assert_eq!(parent.state(), ExchangeState::Complete);
    assert!(parent.turn.is_empty());
    let repeated = broker.start_agent(request.clone()).await?.0;
    assert_eq!(first["agent"]["id"], repeated["agent"]["id"]);
    assert_eq!(first["task"]["id"], repeated["task"]["id"]);
    settle_managed_children(&mut broker).await?;
    let completed = broker.start_agent(request.clone()).await?.0;
    assert_eq!(first["task"]["id"], completed["task"]["id"]);
    assert_eq!(broker.store.list_agent_task(&broker.session.id)?.len(), 1);
    assert_eq!(broker.store.list_exchange(&broker.session.id)?.len(), 1);
    let mut changed = request;
    changed["text"] = json!("DIFFERENT");
    assert!(broker.start_agent(changed).await.is_err());
    let session_id = broker.session.id.clone();
    broker.provider.shutdown().await?;
    drop(broker);
    let mut recovered = HarnessBroker::initialize(
        forge_provider_fixtures::catalog(),
        InitializeRequest {
            background: false,
            provider_launch_by_provider: Default::default(),
            config_dir: None,
            data_root: data.path().to_string_lossy().into_owned(),
            permission_file: None,
            workspace: repository.path().to_string_lossy().into_owned(),
            client_id: "receipt-reopen".into(),
            provider: ProviderLaunch {
                kind: forge_provider_fixtures::catalog()
                    .nonselectable_id()
                    .expect("registry supplies a nonselectable fixture identity"),
                command: vec!["mock".into()],
            },
            model: "mock-model".into(),
            effort: "low".into(),
            session_id: Some(session_id),
            new_session_name: None,
            goal_max_turns: 20,
        },
    )?;
    let replayed = recovered
        .start_agent(json!({"profile":"worker","text":"FIRST","operation_id":"spawn-receipt"}))
        .await?
        .0;
    assert_eq!(first["task"]["id"], replayed["task"]["id"]);
    assert_eq!(recovered.agent_coordinator.active_count(), 0);
    assert_eq!(
        recovered
            .store
            .list_agent_task(&recovered.session.id)?
            .len(),
        1
    );
    Ok(())
}

#[derive(Default)]
struct ResultReceivingProvider {
    turn: Arc<std::sync::atomic::AtomicUsize>,
    input: Arc<std::sync::Mutex<Vec<String>>>,
    followup_target: Option<String>,
}

impl ResultReceivingProvider {
    fn fixture(self: &Arc<Self>) -> Arc<crate::provider::test_support::EventFixtureProvider> {
        let descriptor = crate::provider::ProviderDescriptor {
            kind: forge_provider_fixtures::catalog()
                .nonselectable_id()
                .expect("fixture identity exists"),
            label: "Normalized child result receiver".into(),
            capability: crate::provider::test_support::fixture_capability(),
        };
        let turn = self.turn.clone();
        let input = self.input.clone();
        let followup_target = self.followup_target.clone();
        let provider = crate::provider::test_support::EventFixtureProvider::new(
            descriptor,
            move |request, sink, start, _cancelled| {
                let turn = turn.clone();
                let input = input.clone();
                let followup_target = followup_target.clone();
                async move {
                    start.observed(0).await?;

                    let first = turn.fetch_add(1, Ordering::AcqRel) == 0;
                    let text = crate::provider::test_support::input_text(&request.input);
                    let delivered = request
                        .recovered_inputs
                        .iter()
                        .map(|earlier| crate::provider::test_support::input_text(&earlier.input))
                        .chain(std::iter::once(text.clone()))
                        .collect::<Vec<_>>()
                        .join("\n");
                    input.lock().unwrap().push(delivered);
                    if first && let Some(target) = followup_target {
                        let admitted = crate::provider::test_support::call_tool(
                            &request,
                            "agent_followup",
                            json!({"target":target,"message":"Inspect the new request"}),
                        )
                        .await?;
                        assert!(admitted.to_string().contains("admitted"), "{admitted}");
                    } else if first && !text.contains("EXPLICIT_NEXT_TURN") {
                        for task in ["first", "second"] {
                            crate::provider::test_support::call_tool(
                                &request,
                                "agent_spawn",
                                json!({
                                    "profile":"worker", "text":format!("CHILD_REPORT_{task}"),
                                }),
                            )
                            .await?;
                        }
                    }
                    let scope = request.scope.clone();
                    let address = crate::provider::TurnAddress {
                        thread_id: (scope.clone()).owner().thread_id(),
                        turn_id: (scope.clone()).turn_id().unwrap(),
                        scope: scope.clone(),
                    };

                    for event in completed_message(
                        &address,
                        "synthesized-response",
                        crate::provider::TestMessageContent::Response,
                        "SYNTHESIZED_RESULT",
                    ) {
                        sink.send_wait(crate::provider::test_support::activity(event)?)
                            .await?;
                    }
                    if let Some(history) = Some(
                        "result-parent-history"
                            .to_owned()
                            .try_into()
                            .expect("fixture ID is valid"),
                    ) {
                        sink.send_wait(forge_provider_api::AdapterActivity::Thread {
                            thread_id: request.thread_id.clone(),
                            event: forge_provider_api::ThreadEvent::IdentityResolved(history),
                        })
                        .await?;
                    }
                    let native_outcome = crate::turn::TurnOutcome::Completed {
                        stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                    };
                    let native_completed_at_ms = 1;

                    Ok(forge_provider_api::TurnResult::new(
                        native_outcome,
                        native_completed_at_ms,
                        None,
                        request.input_coverage(),
                        Vec::new(),
                        None,
                    )
                    .expect("fixture native coverage is valid"))
                }
            },
        );
        provider
            .with_steering(|_| async { panic!("child results must wait for a continuation turn") })
    }
}
#[tokio::test]
async fn child_results_reach_their_parent_exchange_once_on_continuation() -> Result<()> {
    {
        let repository = repository();
        let data = tempfile::tempdir()?;
        let mut broker = planning_question_broker(repository.path(), data.path(), false);
        let provider = Arc::new(ResultReceivingProvider::default());
        broker.provider = super::workflow_fixture_bridge(&broker, provider.fixture());
        broker.agent_coordinator.set_enabled(true);
        let session_id = broker.session.id.clone();
        crate::broker::test::test_support::settle_fixture_prompt(broker, "Research").await?;
        let history = crate::storage::SqliteStore::read_only(data.path())?;
        let turn_count = provider.turn.load(Ordering::Acquire);
        let input = provider.input.lock().unwrap();
        let (opening, continuation) = input.split_first().context("no root turn started")?;
        assert!(!opening.contains("CHILD_REPORT_"));
        assert!((2..=3).contains(&turn_count));
        for (task, result) in history
            .list_agent_task(&session_id)?
            .iter()
            .zip(["first", "second"])
        {
            assert!(task.parent_reported);
            assert_eq!(
                continuation
                    .iter()
                    .filter(|message| message.contains(&task.id))
                    .count(),
                1
            );
            assert!(
                continuation
                    .iter()
                    .any(|message| message.contains(&format!("CHILD_REPORT_{result}")))
            );
        }
        // Each report is a typed `final_answer` `<agent_message>` carrying only the child's identity, status, and
        // outcome, never Harness bookkeeping such as `parent_reported`.
        for message in continuation {
            assert!(
                message.contains("<agent_message type=\"final_answer\" from=\"/root/")
                    && message.contains(" assignment_id=\"")
                    && message.contains(" status=\""),
                "{message}"
            );
            assert!(!message.contains("parent_reported"), "{message}");
        }
        let exchanges = history.list_exchange(&session_id)?;
        assert_eq!(exchanges.len(), 1);
        assert_eq!(exchanges[0].state(), ExchangeState::Complete);
        assert_eq!(exchanges[0].turn.len(), turn_count);
        assert!(
            !exchanges[0]
                .turn
                .iter()
                .flat_map(|turn| turn.messages())
                .any(|message| message.text().contains("CHILD_REPORT_")),
            "child result was rendered as a parent message"
        );
    }
    Ok(())
}

#[tokio::test]
async fn idle_child_result_is_retained_until_one_explicit_parent_turn() -> Result<()> {
    let repository = repository();
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(repository.path(), data.path(), false);
    let provider = Arc::new(ResultReceivingProvider::default());
    broker.provider = super::workflow_fixture_bridge(&broker, provider.fixture());
    let admission = admit_child_fixture(&mut broker, "idle-result")?;
    let owner = crate::provider::ThreadOwner::new(
        (broker.session.id.clone()).into(),
        forge_provider_api::agent::AgentId::new(admission.agent.id.clone()).unwrap(),
    )
    .expect("registered session and agent identities are nonempty");
    let mut event = Vec::new();
    broker
        .observe_child_fixture(
            owner.clone(),
            &admission.task.id,
            child_event(
                &child_address(&broker, &owner, &admission.task.id),
                crate::provider::TurnEvent::Started(forge_provider_api::turn::TurnStarted::new(0)),
            ),
            &mut event,
        )
        .await?;
    let response = child_message(
        &child_address(&broker, &owner, &admission.task.id),
        "result",
        crate::provider::TestMessageContent::Response,
        "RETAINED_CHILD_REPORT",
    );
    broker
        .observe_child_fixture(owner.clone(), &admission.task.id, response, &mut event)
        .await?;
    let finished = child_completed(
        &child_address(&broker, &owner, &admission.task.id),
        crate::turn::TurnOutcome::Completed {
            stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
        },
        100,
    );
    broker
        .observe_child_fixture(owner.clone(), &admission.task.id, finished, &mut event)
        .await?;
    broker
        .complete_managed_agent(
            owner.clone(),
            admission.task.id.clone(),
            Ok(Default::default()),
            Vec::new(),
            None,
            &mut event,
        )
        .await?;
    broker
        .complete_managed_agent(
            owner,
            admission.task.id.clone(),
            Err(anyhow::anyhow!("duplicate")),
            Vec::new(),
            None,
            &mut event,
        )
        .await?;
    assert_eq!(provider.turn.load(Ordering::Acquire), 0);
    assert!(!broker.store.list_agent_task(&broker.session.id)?[0].parent_reported);
    for _ in 0..2 {
        broker
            .run_interaction(
                "EXPLICIT_NEXT_TURN".into(),
                PromptMode::Chat,
                Some(ExchangeAdmission::chat("EXPLICIT_NEXT_TURN".into())),
            )
            .await?;
    }
    let input = provider.input.lock().unwrap();
    assert!(input[0].contains("RETAINED_CHILD_REPORT"));
    assert_eq!(input[0].matches("RETAINED_CHILD_REPORT").count(), 1);
    assert!(!input[1].contains("RETAINED_CHILD_REPORT"));
    assert!(broker.store.list_agent_task(&broker.session.id)?[0].parent_reported);
    Ok(())
}

/// Retain the model's parent exchange before admitting any of its children.
fn open_model_parent(broker: &mut HarnessBroker, prompt: &str, now_ms: i64) -> Result<Exchange> {
    let mut parent = Exchange::agent_admission(
        &broker.session.id,
        broker.store.next_exchange_ordinal(&broker.session.id)?,
        prompt.into(),
        now_ms,
    );
    broker
        .store
        .save_allocated_exchange_opening(&mut parent, None, None)?;
    Ok(parent)
}

/// Admit one model-delegated child task under `parent`, persisting the delegation as the broker does.
pub(super) fn admit_model_task(
    broker: &mut HarnessBroker,
    parent: &mut Exchange,
    operation: crate::agent::AgentOperation,
) -> Result<crate::agent::AgentWork> {
    let request = crate::agent::AgentRequest {
        selection: None,
        operation_id: Uuid::new_v4().to_string(),
        source: crate::agent::AgentSource::Model,
        operation: operation.clone(),
    };
    let admission = match &operation {
        crate::agent::AgentOperation::Spawn(spawn) => broker.agent_coordinator.reserve_spawn(
            &request,
            spawn,
            crate::agent::PreparedAgentSpawn::fresh(crate::agent::AgentSelection {
                builtin: None,
                forked: false,
                profile: "worker".into(),
                instructions: String::new(),
                provider: forge_provider_fixtures::catalog()
                    .nonselectable_id()
                    .expect("registry supplies a nonselectable fixture identity"),
                model: "mock".into(),
                reasoning_effort: "low".into(),
                context_window: None,
                service_tier: Default::default(),
                access: broker.session.access.clone(),
                approval_mode: broker.session.approval_mode,
            }),
            &parent.id,
            100,
        )?,
        crate::agent::AgentOperation::Followup { target, message } => broker
            .agent_coordinator
            .reserve_followup(&request, target, message, &parent.id, 100)?,
        _ => anyhow::bail!("fixture admits only spawns and follow-ups"),
    };
    let work = match broker.commit_agent_reservation(
        parent,
        admission,
        crate::storage::SqliteStore::admit_agent_with_history,
    )? {
        crate::agent::AgentCommit::Admitted(work) => work,
        crate::agent::AgentCommit::Existing(_) => anyhow::bail!("fixture reused a child admission"),
    };
    broker.agent_registry.insert(work.agent.clone());
    Ok(work)
}

/// Keep registration stable while the same conversation learns about profile changes.
#[tokio::test]
async fn managed_coordination_profile_catalog_reaches_the_model() -> Result<()> {
    let repository = repository();
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(repository.path(), data.path(), false);
    broker.agent_coordinator.set_enabled(true);
    let profile = repository.path().join(".rulesync/subagents/atlas.md");
    let definition =
        "---\nname: atlas\ndescription: Locate the atlas index\n---\nRead the index.\n";
    std::fs::write(&profile, definition)?;
    let openings = Arc::new(std::sync::Mutex::new(Vec::new()));
    let turns = Arc::new(std::sync::Mutex::new(Vec::new()));
    let native = Arc::new(ResultReceivingProvider::default())
        .fixture()
        .with_session_open({
            let openings = openings.clone();
            move |request| {
                openings.lock().unwrap().push(request.tools);
                async { Ok(()) }
            }
        })
        .with_pre_dispatch({
            let turns = turns.clone();
            move |request| {
                turns.lock().unwrap().push(request.user_message_block());
                async { Ok(()) }
            }
        });
    broker.provider = super::workflow_fixture_bridge(&broker, native);
    for step in 0..5 {
        match step {
            2 => std::fs::remove_file(&profile)?,
            3 => std::fs::write(&profile, definition)?,
            4 => broker.agent_coordinator.set_enabled(false),
            _ => {}
        }
        let prompt = format!("EXPLICIT_NEXT_TURN {step}");
        broker
            .run_interaction(
                prompt.clone().into(),
                PromptMode::Chat,
                Some(ExchangeAdmission::chat(prompt)),
            )
            .await?;
    }
    let openings = openings.lock().unwrap();
    assert_eq!(openings.len(), 1);
    let spawn = openings[0]
        .iter()
        .find(|tool| tool.name == "agent_spawn")
        .context("spawn tool")?;
    assert!(
        spawn.input_schema["properties"]["profile"]
            .get("enum")
            .is_none()
    );
    assert!(spawn.input_schema["properties"].get("fork").is_none());
    assert!(spawn.description.contains("Checks cannot start"));
    for fork in [true, false] {
        assert!(
            serde_json::from_value::<crate::agent::SpawnAgentRequest>(
                json!({"profile":"worker","text":"Inspect","fork":fork}),
            )
            .is_err()
        );
    }
    let turns = turns.lock().unwrap();
    assert_eq!(turns.len(), 5);
    assert!(
        turns[0].contains("atlas: Locate the atlas index"),
        "{}",
        turns[0]
    );
    assert!(turns[0].contains("Default: atlas"));
    assert!(!turns[1].contains("Locate the atlas index"));
    assert!(!turns[2].contains("Locate the atlas index"));
    assert!(turns[2].contains("Default: code-explorer"));
    assert!(turns[3].contains("Locate the atlas index"));
    assert!(!turns[4].contains("Locate the atlas index"));
    Ok(())
}

/// Start a child through the host so the control addresses its own provider.
async fn start_message_recipient(
    broker: &mut HarnessBroker,
) -> Result<(
    String,
    String,
    crate::provider::mock_response::MockResponseControl,
)> {
    use crate::agent::{AgentOperation, AgentRequest, AgentSource};
    let mut events = Vec::new();
    let child = broker
        .handle_agent_request(
            AgentRequest {
                selection: None,
                operation_id: Uuid::new_v4().to_string(),
                source: AgentSource::User,
                operation: AgentOperation::Spawn(crate::agent::SpawnAgentRequest {
                    profile: Some("worker".into()),
                    text: "Inspect".into(),
                    access: None,
                }),
            },
            None,
            &mut events,
        )
        .await?;
    let agent_id = child["agent"]["id"]
        .as_str()
        .context("child id")?
        .to_owned();
    let task_id = child["task"]["id"].as_str().context("task id")?.to_owned();
    let control = broker.child_provider_by_agent[&agent_id]
        .mock_response_control()
        .context("child mock controls missing")?;
    Ok((agent_id, task_id, control))
}

/// Keep an unconfirmed instruction from a cancelled assignment out of a follow-up's guidance.
#[tokio::test]
async fn managed_coordination_rejected_message_keeps_its_assignment() -> Result<()> {
    verify_deferred_messages(false).await
}

#[tokio::test]
async fn managed_coordination_rejected_message_survives_reopen() -> Result<()> {
    verify_deferred_messages(true).await
}

async fn verify_deferred_messages(reopen: bool) -> Result<()> {
    use crate::agent::{AgentOperation, AgentRequest, AgentSource};
    use crate::provider::mock_response::MockResponseCommand;
    use crate::session::SessionStore;
    use forge_provider_api::testing::{
        TestHoldId, TestPromptScript, TestPromptStep, TestPromptTerminal,
    };

    let repository = repository();
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(repository.path(), data.path(), false);
    broker.agent_coordinator.set_enabled(true);
    let (agent_id, task_id, control) = start_message_recipient(&mut broker).await?;
    let barrier = TestHoldId::new("responding")?;
    control
        .dispatch(
            &agent_id,
            MockResponseCommand::Script {
                script: TestPromptScript {
                    acceptance: Default::default(),
                    steps: vec![TestPromptStep::Barrier { id: barrier }],
                    terminal: TestPromptTerminal::Completed,
                },
            },
        )
        .await?;
    control
        .dispatch(
            &agent_id,
            MockResponseCommand::Wait {
                id: "responding".into(),
            },
        )
        .await?;
    let mut events = Vec::new();
    while broker.drain_next_agent_command(None, &mut events).await {}
    let send = |id: &str, text: &str| AgentRequest {
        selection: None,
        operation_id: id.into(),
        source: AgentSource::User,
        operation: AgentOperation::Message {
            target: agent_id.clone(),
            message: text.to_owned().into(),
        },
    };
    let old = broker
        .handle_agent_request(send("pause", "Pause for checks"), None, &mut events)
        .await?;
    let opened = broker
        .store
        .load_session(&agent_id)?
        .context("missing child")?
        .provider_session_id
        .context("missing opening identity")?;
    broker
        .interrupt_managed_agent(&agent_id, AgentSource::Model, &mut events)
        .await?;
    settle_managed_children(&mut broker).await?;
    let idle = broker
        .handle_agent_request(send("idle", "Read the notes"), None, &mut events)
        .await?;
    if reopen {
        broker = reopen_parent(broker, data.path(), repository.path()).await?;
        broker.agent_coordinator.set_enabled(true);
        let replay = broker
            .handle_agent_request(send("pause", "Pause for checks"), None, &mut events)
            .await?;
        assert_eq!(replay, old);
    }
    broker
        .handle_agent_request(
            AgentRequest {
                selection: None,
                operation_id: "resume".into(),
                source: AgentSource::User,
                operation: AgentOperation::Followup {
                    target: agent_id.clone(),
                    message: "Checks passed. Resume editing".into(),
                },
            },
            None,
            &mut events,
        )
        .await?;
    let control = broker.child_provider_by_agent[&agent_id]
        .mock_response_control()
        .context("follow-up mock controls missing")?;
    settle_managed_children(&mut broker).await?;
    let resumed = broker
        .store
        .load_session(&agent_id)?
        .context("missing resumed child")?;
    assert_eq!(
        resumed.provider_session_id.as_deref(),
        Some(opened.as_str())
    );
    let inputs = control.submitted_inputs(&agent_id);
    let input = &inputs.last().context("follow-up missing")?.turn;
    let block = forge_provider_api::forge::input_block(input);
    assert!(block.contains("Resume editing"), "{block}");
    let pause = block.find("Pause for checks").context("pause missing")?;
    let notes = block
        .find("Read the notes")
        .context("idle message missing")?;
    let resume = block.find("Resume editing").context("assignment missing")?;
    assert!(pause < notes && notes < resume, "{block}");
    assert!(block.contains(&format!(
        "assignment_id=\"{task_id}\" sent_at_ms=\"100\">\nPause for checks"
    )));
    assert_eq!(block.matches("sent_at_ms=").count(), 3);
    assert!(block.contains("Your inbox also contains messages received before this run."));
    assert_eq!(old["outcome"], "pending");
    assert_eq!(idle["outcome"], "pending");
    assert_eq!(block.matches("Read the notes").count(), 1);
    assert_eq!(old["task_id"], task_id);
    assert!(idle["task_id"].is_null());
    Ok(())
}

struct HeldRecipient {
    agent_id: String,
    task_id: String,
    control: crate::provider::mock_response::MockResponseControl,
    id: String,
}

impl HeldRecipient {
    async fn release(self) -> Result<()> {
        use crate::provider::mock_response::MockResponseCommand;
        self.control
            .dispatch(&self.agent_id, MockResponseCommand::Release { id: self.id })
            .await?;
        Ok(())
    }
}

async fn hold_recipient(broker: &mut HarnessBroker) -> Result<HeldRecipient> {
    use crate::provider::mock_response::MockResponseCommand;
    let (agent_id, task_id, control) = start_message_recipient(broker).await?;
    let hold = control
        .dispatch(
            &agent_id,
            MockResponseCommand::Hold {
                mode: None,
                any_session: false,
            },
        )
        .await?;
    let id = hold["id"].as_str().context("missing hold")?.to_owned();
    control
        .dispatch(&agent_id, MockResponseCommand::Wait { id: id.clone() })
        .await
        .context("waiting for the child mock to receive the assignment")?;
    let mut events = Vec::new();
    while broker.drain_next_agent_command(None, &mut events).await {}
    Ok(HeldRecipient {
        agent_id,
        task_id,
        control,
        id,
    })
}

/// Send to the actual child bridge while the mock still accepts input.
#[tokio::test]
async fn managed_coordination_live_message_reaches_only_the_running_child() -> Result<()> {
    use crate::agent::{AgentOperation, AgentRequest, AgentSource};
    let repository = repository();
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(repository.path(), data.path(), false);
    let mut events = Vec::new();
    let child = hold_recipient(&mut broker).await?;
    let sibling = hold_recipient(&mut broker).await?;
    let agent_id = child.agent_id.clone();
    let task_id = child.task_id.clone();
    let sibling_id = sibling.task_id.clone();
    let send = || AgentRequest {
        selection: None,
        operation_id: "live-message".into(),
        source: AgentSource::User,
        operation: AgentOperation::Message {
            target: agent_id.clone(),
            message: String::from("Read </agent_message> & report").into(),
        },
    };
    let reply = broker.handle_agent_request(send(), None, &mut events).await;
    let retry = broker.handle_agent_request(send(), None, &mut events).await;
    let pending = broker.child_exchange_runtime_by_agent[&agent_id]
        .pending
        .snapshot();
    child.release().await?;
    sibling.release().await?;
    settle_managed_children(&mut broker).await?;
    let other = broker
        .store
        .load_exchange(&sibling_id)?
        .context("sibling exchange")?;
    assert!(
        !other
            .response()
            .context("sibling response")?
            .1
            .text()
            .contains("& report")
    );
    let reply = reply?;
    assert!(pending.is_empty(), "accepted input stayed pending: {reply}");
    assert_eq!(reply["delivery"], "queued");
    assert_eq!(reply["outcome"], "steered");
    assert_eq!(reply["task_id"], task_id);
    assert_eq!(retry?, reply);
    let exchange = broker
        .store
        .load_exchange(&task_id)?
        .context("child exchange")?;
    let response = exchange.response().context("child response")?.1.text();
    assert_eq!(
        response
            .matches("Read &lt;/agent_message> & report")
            .count(),
        1,
        "{response}"
    );
    Ok(())
}

/// A message after a queued assignment must wait for that assignment, even at equal timestamps.
#[tokio::test]
async fn managed_coordination_messages_follow_their_queued_assignments() -> Result<()> {
    use crate::agent::{AgentOperation, AgentRequest, AgentSource};

    let repository = repository();
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(repository.path(), data.path(), false);
    let child = hold_recipient(&mut broker).await?;
    let target = &child.agent_id;
    let mut events = Vec::new();
    for name in ["first", "second"] {
        let assignment = broker
            .handle_agent_request(
                AgentRequest {
                    selection: None,
                    operation_id: format!("assign-{name}"),
                    source: AgentSource::User,
                    operation: AgentOperation::Followup {
                        target: target.clone(),
                        message: format!("Inspect {name}"),
                    },
                },
                None,
                &mut events,
            )
            .await?;
        let reply = broker
            .handle_agent_request(
                AgentRequest {
                    selection: None,
                    operation_id: format!("note-{name}"),
                    source: AgentSource::User,
                    operation: AgentOperation::Message {
                        target: target.clone(),
                        message: Arc::new(format!("Note for {name}")),
                    },
                },
                None,
                &mut events,
            )
            .await?;
        assert_eq!(reply["task_id"], assignment["task"]["id"]);
        assert_eq!(reply["outcome"], "pending");
    }
    let control = broker.child_provider_by_agent[target]
        .mock_response_control()
        .context("mock controls missing")?;
    let target = target.clone();
    child.release().await?;
    settle_managed_children(&mut broker).await?;
    let inputs = control.submitted_inputs(&target);
    assert_eq!(inputs.len(), 3);
    for (input, name) in inputs[1..].iter().zip(["first", "second"]) {
        let block = forge_provider_api::forge::input_block(&input.turn);
        let assignment = block
            .find(&format!("Inspect {name}"))
            .context("missing assignment")?;
        let note = block
            .find(&format!("Note for {name}"))
            .context("missing note")?;
        assert!(assignment < note, "{block}");
        assert_eq!(block.matches("Note for").count(), 1, "{block}");
    }
    Ok(())
}

/// Losing the write after native acceptance must preserve the uncertain receipt and pending ID.
#[tokio::test]
async fn managed_coordination_failed_acceptance_write_remains_unconfirmed() -> Result<()> {
    use crate::agent::{AgentOperation, AgentRequest, AgentSource};
    use crate::storage::test::execute_fixture_sql;

    let repository = repository();
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(repository.path(), data.path(), false);
    let child = hold_recipient(&mut broker).await?;
    let target = child.agent_id.clone();
    let send = || AgentRequest {
        selection: None,
        operation_id: "lost-receipt".into(),
        source: AgentSource::User,
        operation: AgentOperation::Message {
            target: target.clone(),
            message: Arc::new("Read the change".into()),
        },
    };
    execute_fixture_sql(
        &broker.store,
        "CREATE TEMP TRIGGER reject_message_delete BEFORE DELETE ON pending_messages
         BEGIN SELECT RAISE(ABORT,'receipt unavailable'); END;",
    )?;
    let mut events = Vec::new();
    let result = broker.handle_agent_request(send(), None, &mut events).await;
    execute_fixture_sql(&broker.store, "DROP TRIGGER reject_message_delete")?;
    child.release().await?;
    settle_managed_children(&mut broker).await?;
    assert!(format!("{:#}", result.unwrap_err()).contains("receipt unavailable"));
    let mut broker = reopen_parent(broker, data.path(), repository.path()).await?;
    let replay = broker
        .handle_agent_request(send(), None, &mut events)
        .await?;
    assert_eq!(replay["outcome"], "unconfirmed");
    assert_eq!(broker.agent_coordinator.resolve(&target)?.inbox.len(), 1);
    Ok(())
}

/// Keep a rejected live steering message in the original child session's inbox.
#[tokio::test]
async fn foreground_message_settles_against_child_inbox() -> Result<()> {
    verify_foreground_send(false).await
}

#[tokio::test]
async fn managed_coordination_foreground_message_reaches_active_provider() -> Result<()> {
    verify_foreground_send(true).await
}

async fn verify_foreground_send(active: bool) -> Result<()> {
    use super::super::{ForegroundAction, ForegroundSignal, OwnedAgentRequest};
    use crate::agent::{AgentOperation, AgentSource, SpawnAgentRequest};

    let repository = repository();
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(repository.path(), data.path(), false);
    broker.checkpoint = None;
    broker.agent_coordinator.set_enabled(true);
    let held = if active {
        Some(hold_recipient(&mut broker).await?)
    } else {
        None
    };
    let mut staged = broker.stage_foreground_interaction(
        "Inspect the sources",
        PromptMode::Chat,
        Some(&ExchangeAdmission::chat("Inspect the sources".into())),
        ProviderInput::from_user_text("Inspect the sources"),
    )?;
    broker.begin_exchange_runtime(&mut staged.exchange, broker.clock.now_ms())?;
    let registry = broker.execution_registry();
    let engine = registry
        .owner(crate::provider::ThreadOwner::root(&broker.session.id))
        .await?;
    let agent = if let Some(child) = &held {
        broker.agent_coordinator.resolve(&child.agent_id)?
    } else {
        let child = admit_model_task(
            &mut broker,
            &mut staged.exchange,
            AgentOperation::Spawn(SpawnAgentRequest {
                profile: Some("worker".into()),
                access: None,
                text: "Inspect the entry point".into(),
            }),
        )?;
        broker
            .child_execution_by_agent
            .insert(child.agent.id.clone(), registry);
        child.agent
    };
    let parent_id = staged.exchange.id.clone();
    let mut transaction = broker.construct_foreground_transaction(&mut Some(staged), engine)?;
    let (response, reply) = tokio::sync::oneshot::channel();
    let action = broker.prepare_foreground_agent_request(
        &mut transaction,
        OwnedAgentRequest {
            request: crate::agent::AgentRequest {
                selection: None,
                operation_id: "foreground-message".into(),
                source: AgentSource::User,
                operation: AgentOperation::Message {
                    target: agent.task_path.clone(),
                    message: String::from("Check the entry point first").into(),
                },
            },
            authority: None,
            target: None,
            response,
            parent_id,
            task_admission: None,
        },
    )?;
    let ForegroundAction::Effect(job) = action else {
        anyhow::bail!("registered child should receive a steering attempt");
    };
    let ForegroundSignal::AgentMessageSteered {
        request,
        recipient,
        receipt,
        result,
    } = job.run().await?
    else {
        anyhow::bail!("expected the steering completion");
    };
    assert_eq!(result.is_ok(), active, "{result:?}");
    broker.commit_foreground_agent_message(
        &mut transaction,
        request,
        recipient,
        receipt,
        result,
    )?;
    let reply = reply.await??;
    assert_eq!(reply["delivery"], "queued");
    if let Some(held) = held {
        held.release().await?;
        settle_managed_children(&mut broker).await?;
        assert_eq!(reply["outcome"], "steered");
    } else {
        assert_eq!(reply["outcome"], "pending");
    }
    let child = broker.agent_coordinator.resolve(&agent.id)?;
    assert_eq!(
        child.inbox[0].message.as_str(),
        "Check the entry point first"
    );
    Ok(())
}

/// A child report that wakes during restart finalization belongs to the replacement turn.
#[tokio::test]
async fn child_report_stays_pending_during_restart_finalization() -> Result<()> {
    use super::super::{
        ForegroundAction, ForegroundCollection, ForegroundSignal, NativeForegroundSignal,
        ProviderAttempt, ProviderError, TurnCancelled, TurnTransaction, publication,
    };
    use crate::agent::{AgentOperation, AgentSource, SpawnAgentRequest};

    let repository = repository();
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(repository.path(), data.path(), false);
    broker.checkpoint = None;
    broker.agent_coordinator.set_enabled(true);
    let mut staged = broker.stage_foreground_interaction(
        "Inspect the sources",
        PromptMode::Chat,
        Some(&ExchangeAdmission::chat("Inspect the sources".into())),
        ProviderInput::from_user_text("Inspect the sources"),
    )?;
    broker.begin_exchange_runtime(&mut staged.exchange, broker.clock.now_ms())?;
    let work = admit_model_task(
        &mut broker,
        &mut staged.exchange,
        AgentOperation::Spawn(SpawnAgentRequest {
            profile: Some("worker".into()),
            access: None,
            text: "Inspect the entry point".into(),
        }),
    )?;
    let owner = crate::provider::ThreadOwner::root(&broker.session.id);
    let engine = broker.execution_registry().owner(owner.clone()).await?;
    let transaction = broker.construct_foreground_transaction(&mut Some(staged), engine)?;
    let (sink, _stream) = publication::channel();
    let TurnTransaction::Admitting(admission) = broker.begin_foreground_dispatch(
        forge_protocol::message::Request {
            id: 9,
            method: "session.active.prompt.submit".into(),
            params: json!({"text":"Inspect the sources"}),
        },
        sink,
    )?
    else {
        unreachable!();
    };
    let mut dispatch = TurnTransaction::Running {
        transaction: Box::new(transaction),
        admission,
    };

    let _quiescence = broker.agent_coordinator.begin_quiescence();
    broker
        .agent_coordinator
        .interrupt(&work.agent.id, AgentSource::User)?;
    let child = crate::provider::ThreadOwner::new(
        owner.session_id().clone(),
        work.agent.id.clone().try_into()?,
    )?;
    broker.apply_managed_agent_completion(
        child,
        work.task.id.clone(),
        Err(TurnCancelled.into()),
        Vec::new(),
        None,
    )?;
    let report = broker
        .agent_coordinator
        .task(&work.task.id)
        .context("cancelled child report is missing")?;
    assert_eq!(report.state, ExchangeState::Cancelled);
    assert!(!report.parent_reported);

    broker.step_foreground(
        &mut dispatch,
        ForegroundSignal::CollectionStarted(ForegroundCollection::Restart),
    )?;
    broker.step_foreground(
        &mut dispatch,
        ForegroundSignal::Native(NativeForegroundSignal::NativeReady(ProviderAttempt::Ready(
            Box::new(Err(ProviderError::Cancelled)),
        ))),
    )?;
    assert!(matches!(dispatch, TurnTransaction::Finalizing { .. }));
    assert!(
        matches!(
            broker.step_foreground(&mut dispatch, ForegroundSignal::AgentChanged)?,
            ForegroundAction::Wait
        ),
        "restart finalization selected a report for native steering"
    );
    assert!(
        broker
            .agent_coordinator
            .task_handle(&report.id)
            .is_some_and(|task| {
                task.id == report.id && task.completed_at_ms.is_some() && !task.parent_reported
            })
    );
    Ok(())
}

/// A resumed parent can assign fresh work to the same child after Stop and after reopen.
#[tokio::test]
async fn resumed_parent_can_reuse_a_stopped_child() -> Result<()> {
    let repository = repository();
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(repository.path(), data.path(), false);
    broker.agent_coordinator.set_enabled(true);
    let mut parent = open_model_parent(&mut broker, "Delegating parent", 100)?;
    let first = admit_model_task(
        &mut broker,
        &mut parent,
        crate::agent::AgentOperation::Spawn(crate::agent::SpawnAgentRequest {
            profile: Some("explorer".into()),
            access: None,
            text: "Inspect".into(),
        }),
    )?;
    let queued = admit_model_task(
        &mut broker,
        &mut parent,
        crate::agent::AgentOperation::Followup {
            target: first.agent.id.clone(),
            message: "Inspect more".into(),
        },
    )?;
    assert!(
        !queued.launch,
        "the follow-up waits behind the current task"
    );
    let owner = first.owner().clone();
    let mut event = Vec::new();
    let address = child_address(&broker, &owner, &first.task.id);
    broker
        .observe_child_fixture(
            owner.clone(),
            &first.task.id,
            child_event(
                &address,
                crate::provider::TurnEvent::Started(forge_provider_api::turn::TurnStarted::new(
                    100,
                )),
            ),
            &mut event,
        )
        .await?;
    broker.owner_stop_children()?;
    broker
        .complete_managed_agent(
            owner,
            first.task.id.clone(),
            Err(anyhow::Error::new(crate::broker::TurnCancelled)),
            Vec::new(),
            None,
            &mut event,
        )
        .await?;
    assert!(!broker.agent_coordinator.collection_count().has_work());

    broker.persist_finalization_entry(
        &mut parent,
        crate::exchange::ExchangeOutcome::Cancelled,
        100,
    )?;
    let mut prior = broker.retain_prior_finalization(parent.clone());
    assert!(matches!(
        broker.advance_prior_finalization(&mut prior, &mut event)?,
        super::super::prior_finalization::PriorFinalizationAction::Ready
    ));
    assert_eq!(
        broker
            .store
            .load_exchange(&parent.id)?
            .context("parent retained")?
            .state(),
        ExchangeState::Cancelled
    );

    run_resumed_child_assignment(&mut broker, &first, &queued, 1).await?;
    let mut reopened = reopen_parent(broker, data.path(), repository.path()).await?;
    run_resumed_child_assignment(&mut reopened, &first, &queued, 2).await
}

async fn reopen_parent(
    broker: HarnessBroker,
    data: &std::path::Path,
    repository: &std::path::Path,
) -> Result<HarnessBroker> {
    let session = broker.session.id.clone();
    broker.provider.shutdown().await?;
    drop(broker);

    HarnessBroker::initialize(
        forge_provider_fixtures::catalog(),
        InitializeRequest {
            background: false,
            provider_launch_by_provider: Default::default(),
            config_dir: None,
            data_root: data.to_string_lossy().into_owned(),
            permission_file: None,
            workspace: repository.to_string_lossy().into_owned(),
            client_id: "stopped-child-reopen".into(),
            provider: ProviderLaunch {
                kind: forge_provider_fixtures::catalog()
                    .nonselectable_id()
                    .expect("registry supplies a nonselectable fixture identity"),
                command: vec!["mock".into()],
            },
            model: "mock-model".into(),
            effort: "low".into(),
            session_id: Some(session),
            new_session_name: None,
            goal_max_turns: 20,
        },
    )
}

/// Have the resumed model admit a new task and inspect all original child outcomes.
async fn run_resumed_child_assignment(
    broker: &mut HarnessBroker,
    stopped: &crate::agent::AgentWork,
    queued: &crate::agent::AgentWork,
    fresh_task_count: usize,
) -> Result<()> {
    let provider = Arc::new(ResultReceivingProvider {
        followup_target: Some(stopped.agent.id.clone()),
        ..Default::default()
    });
    broker.provider = super::workflow_fixture_bridge(broker, provider.fixture());
    broker.agent_coordinator.set_enabled(true);
    let prompt = "Assign fresh work to the same child";
    broker
        .run_interaction(
            prompt.into(),
            PromptMode::Chat,
            Some(ExchangeAdmission::chat(prompt.into())),
        )
        .await?;
    settle_managed_children(broker).await?;

    let tasks = broker.store.list_agent_task(&broker.session.id)?;
    assert_eq!(tasks.len(), 2 + fresh_task_count);
    for work in [stopped, queued] {
        let task = tasks
            .iter()
            .find(|task| task.id == work.task.id)
            .context("stopped task retained")?;
        assert_eq!(task.state, ExchangeState::Cancelled);
        assert!(task.completed_at_ms.is_some());
        let exchange = broker
            .store
            .load_exchange(&task.id)?
            .context("stopped child exchange retained")?;
        assert_eq!(exchange.state(), ExchangeState::Cancelled);
        if work.task.id == queued.task.id {
            assert!(
                exchange.turn.is_empty(),
                "Stop must cancel queued work before it starts"
            );
        }
    }
    assert_eq!(
        tasks
            .iter()
            .filter(|task| task.agent_id == stopped.agent.id
                && task.parent_exchange_id != stopped.task.parent_exchange_id
                && task.message == "Inspect the new request")
            .count(),
        fresh_task_count
    );
    Ok(())
}

/// Record native failure before indexed assignment cleanup.
async fn retain_fixture_child_failure(
    broker: &mut HarnessBroker,
    owner: &crate::provider::ThreadOwner,
    task_id: &str,
    event: &mut Vec<super::super::SessionEvent>,
) -> Result<()> {
    {
        let address = child_address(broker, owner, task_id);
        let terminal = child_completed(
            &address,
            crate::turn::TurnOutcome::Failed {
                error: forge_provider_api::ProviderFailure::new(
                    forge_provider_api::ProviderOperation::TurnStart,
                    forge_provider_api::ProviderFailureKind::Protocol,
                ),
                retry: forge_provider_api::turn::RetryDecision::NotAllowed,
            },
            broker.clock.now_ms(),
        );
        broker
            .observe_child_fixture(owner.clone(), task_id, terminal, event)
            .await?;
    }
    Ok(())
}

/// Start one fixture child and settle it with a retained process cleanup obligation.
async fn child_with_cleanup_obligation(
    broker: &mut HarnessBroker,
    name: &str,
    event: &mut Vec<super::super::SessionEvent>,
) -> Result<crate::agent::AgentWork> {
    let admission = admit_child_fixture(broker, name)?;
    let owner = crate::provider::ThreadOwner::new(
        broker.session.id.clone().into(),
        forge_provider_api::agent::AgentId::new(admission.agent.id.clone())?,
    )
    .expect("registered session and agent identities are nonempty");
    broker
        .observe_child_fixture(
            owner.clone(),
            &admission.task.id,
            child_event(
                &child_address(broker, &owner, &admission.task.id),
                crate::provider::TurnEvent::Started(forge_provider_api::turn::TurnStarted::new(0)),
            ),
            event,
        )
        .await?;
    retain_fixture_child_failure(broker, &owner, &admission.task.id, event).await?;
    broker
        .complete_managed_agent(
            owner,
            admission.task.id.clone(),
            Err(anyhow::anyhow!("provider failed")),
            Vec::new(),
            Some("native process outlived its turn".into()),
            event,
        )
        .await?;
    assert!(
        broker
            .agent_coordinator
            .cleanup_task(&admission.agent.id)
            .is_some()
    );
    Ok(admission)
}

#[tokio::test]
async fn interrupt_all_retries_every_child_cleanup_after_one_fails() -> Result<()> {
    let repository = repository();
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(repository.path(), data.path(), false);
    let mut event = Vec::new();
    child_with_cleanup_obligation(&mut broker, "cleanup-first", &mut event).await?;
    child_with_cleanup_obligation(&mut broker, "cleanup-second", &mut event).await?;
    let ordered = broker
        .agent_coordinator
        .snapshot(None)
        .into_iter()
        .map(|(agent, _)| agent.id)
        .collect::<Vec<_>>();
    let (failing_native, _) = routing_fixture(
        forge_provider_fixtures::catalog()
            .nonselectable_id()
            .expect("registry supplies a nonselectable fixture identity"),
        false,
    )?;
    let failing = crate::provider::test_support::ProviderTestSession::from_native(
        failing_native.fixture().with_shutdown(|| async {
            Err(crate::provider::ProviderError::failure(
                forge_provider_api::ProviderOperation::ThreadClose,
                forge_provider_api::ProviderFailureKind::Transport,
            ))
        }),
    )?;
    let (_succeeding_native, succeeding) = routing_fixture(
        forge_provider_fixtures::catalog()
            .nonselectable_id()
            .expect("registry supplies a nonselectable fixture identity"),
        false,
    )?;
    broker
        .child_provider_by_agent
        .insert(ordered[0].clone(), failing.provider_handle());
    broker
        .child_provider_by_agent
        .insert(ordered[1].clone(), succeeding.provider_handle());
    let interrupted = broker
        .handle_agent_request(
            crate::agent::AgentRequest {
                selection: None,
                operation_id: "interrupt-all".into(),
                source: crate::agent::AgentSource::User,
                operation: crate::agent::AgentOperation::InterruptAll,
            },
            None,
            &mut event,
        )
        .await;
    assert!(interrupted.is_err(), "the failed cleanup must be reported");
    assert!(
        broker.agent_coordinator.cleanup_task(&ordered[0]).is_some(),
        "the failed cleanup remains retryable"
    );
    assert!(
        broker.agent_coordinator.cleanup_task(&ordered[1]).is_none(),
        "a later child's cleanup runs after an earlier one fails"
    );
    assert_eq!(
        broker.agent_coordinator.resolve(&ordered[1])?.state,
        crate::agent::AgentState::Ready
    );
    // A successful retry clears only the collection obligation.
    let collected = broker
        .store
        .list_agent_task(&broker.session.id)?
        .into_iter()
        .find(|task| task.agent_id == ordered[1])
        .context("collected child task retained")?;
    assert_eq!(collected.error.as_deref(), Some("provider failed"));
    assert_eq!(collected.state, ExchangeState::Failed);
    assert_eq!(
        broker
            .store
            .load_exchange(&collected.id)?
            .context("collected child exchange retained")?
            .finalization_error,
        None
    );
    Ok(())
}
#[tokio::test]
async fn idle_drain_launches_children_queued_for_capacity() -> Result<()> {
    let repository = repository();
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(repository.path(), data.path(), false);
    let mut admitted = Vec::new();
    while admitted
        .last()
        .is_none_or(|work: &crate::agent::AgentWork| work.launch)
    {
        let name = format!("capacity-{}", admitted.len());
        admitted.push(admit_child_fixture(&mut broker, &name)?);
    }
    let queued = admitted.pop().context("fixture queued no child")?;
    let running = admitted.len();
    assert_eq!(broker.agent_coordinator.active_count(), running);
    let first = &admitted[0];
    let owner = crate::provider::ThreadOwner::new(
        broker.session.id.clone().into(),
        forge_provider_api::agent::AgentId::new(first.agent.id.clone())?,
    )
    .expect("registered session and agent identities are nonempty");
    let mut event = Vec::new();
    broker
        .complete_managed_agent(
            owner,
            first.task.id.clone(),
            Err(anyhow::anyhow!("provider failed")),
            Vec::new(),
            None,
            &mut event,
        )
        .await?;
    assert_eq!(broker.agent_coordinator.active_count(), running - 1);
    let mut drained = Vec::new();
    while broker.drain_next_agent_command(None, &mut drained).await {}
    assert_eq!(
        broker.agent_coordinator.active_count(),
        running,
        "the idle drain must launch the child that waited for capacity"
    );
    assert!(
        broker
            .agent_coordinator
            .snapshot(None)
            .into_iter()
            .any(|(agent, _)| agent.id == queued.agent.id)
    );
    Ok(())
}

#[tokio::test]
async fn managed_child_cleanup_commits_addressed_settlement_and_file_effects() -> Result<()> {
    use forge_provider_api::{InspectableArguments, ItemEvent, ItemId, ItemStart, ToolDescriptor};

    let workspace = repository();
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(workspace.path(), data.path(), false);
    let work = admit_child_fixture(&mut broker, "settled-child")?;
    let owner = crate::provider::ThreadOwner::new(
        broker.session.id.clone().into(),
        forge_provider_api::agent::AgentId::new(work.agent.id.clone())?,
    )?;
    let address = child_address(&broker, &owner, &work.task.id);
    let item_id = ItemId::new("native-edit")?;
    let mut events = Vec::new();
    broker
        .observe_child_fixture(
            owner.clone(),
            &work.task.id,
            vec![
                child_event(
                    &address,
                    crate::provider::TurnEvent::Started(
                        forge_provider_api::turn::TurnStarted::new(100),
                    ),
                ),
                ProviderEvent::Item {
                    thread_id: address.thread_id.clone(),
                    turn_id: address.turn_id.clone(),
                    item_id: item_id.clone(),
                    event: ItemEvent::Started(ItemStart::FileChange(ToolDescriptor {
                        name: "edit".into(),
                        title: "Native edit".into(),
                        semantics: Default::default(),
                        arguments: InspectableArguments::new(Value::Null),
                    })),
                },
            ],
            &mut events,
        )
        .await?;
    let file_change = |id: &str| -> Result<crate::tools::lsp::HostFileChange> {
        Ok(crate::tools::lsp::HostFileChange {
            reservation: None,
            scope: address.scope.clone(),
            call_id: forge_provider_api::control::ToolCallId::new(id)?,
            native_item_id: None,
            changes: Default::default(),
        })
    };
    let previous = file_change("prepared-edit")?;
    let runtime = broker
        .child_exchange_runtime_by_agent
        .get_mut(owner.agent_id().as_str())
        .context("child runtime is missing")?;
    let store = &mut broker.store;
    let now = broker.clock.now_ms();
    runtime
        .exchange
        .commit_host_file_change(&previous, |staged, edit| {
            store.save_managed_host_file_change(staged, edit, now)
        })?;
    broker
        .observe_child_fixture(
            owner.clone(),
            &work.task.id,
            child_completed(
                &address,
                crate::turn::TurnOutcome::Completed {
                    stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                },
                110,
            ),
            &mut events,
        )
        .await?;
    let original = broker
        .store
        .load_exchange(&work.task.id)?
        .context("native terminal owner")?;
    assert_eq!(
        original.turn[0].state(),
        crate::turn::TurnState::Finished {
            outcome: crate::turn::TurnOutcome::Completed {
                stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
            },
        },
    );
    assert_eq!(original.turn[0].completed_at_ms(), Some(110));
    assert_eq!(original.state(), ExchangeState::Running);
    assert!(
        original
            .tool_history_record(&crate::turn::ToolAddress {
                turn: address.clone(),
                item_id: item_id.clone(),
            })
            .is_some()
    );

    let mut correlated = previous.clone();
    correlated.native_item_id = Some(item_id);
    let appended = file_change("new-edit")?;
    crate::storage::test::execute_fixture_sql(
        &broker.store,
        "CREATE TEMP TRIGGER freeze_settled_child_turn BEFORE UPDATE ON turn
             WHEN OLD.finished_at_ms IS NOT NULL
             BEGIN SELECT RAISE(ABORT,'managed cleanup rewrote a native turn'); END;
             CREATE TEMP TRIGGER reject_managed_agent_finish BEFORE UPDATE OF closed_at_ms ON exchange
             WHEN NEW.assignment_operation_id IS NOT NULL AND NEW.closed_at_ms IS NOT NULL
             BEGIN SELECT RAISE(ABORT,'managed agent completion rejected'); END;",
    )?;
    let cleanup = |broker: &mut HarnessBroker| {
        broker.apply_managed_agent_completion(
            owner.clone(),
            work.task.id.clone(),
            Ok(crate::provider::ProviderCompletion::default()),
            vec![appended.clone(), correlated.clone()],
            None,
        )
    };
    let rejection = cleanup(&mut broker)
        .err()
        .context("managed outcome must roll back")?;
    assert!(format!("{rejection:#}").contains("managed agent completion rejected"));
    let reloaded = broker
        .store
        .load_exchange(&work.task.id)?
        .context("rolled back child")?;
    assert_eq!(reloaded.state(), ExchangeState::Running);
    assert_eq!(reloaded.host_file_changes, vec![previous]);
    assert!(
        broker.store.list_agent_task(&broker.session.id)?[0]
            .completed_at_ms
            .is_none()
    );

    crate::storage::test::execute_fixture_sql(
        &broker.store,
        "DROP TRIGGER reject_managed_agent_finish",
    )?;
    cleanup(&mut broker).context("commit and publish the correlated managed cleanup")?;
    crate::storage::test::execute_fixture_sql(
        &broker.store,
        "DROP TRIGGER freeze_settled_child_turn",
    )?;
    let finished = broker
        .store
        .load_exchange(&work.task.id)?
        .context("finished child")?;
    assert_eq!(finished.state(), ExchangeState::Complete);
    assert_eq!(finished.host_file_changes, vec![correlated, appended]);
    assert_eq!(finished.turn[0].state(), original.turn[0].state());
    assert_eq!(
        finished.turn[0].completed_at_ms(),
        original.turn[0].completed_at_ms()
    );
    assert_eq!(
        finished.turn[0].provider_boundary(),
        original.turn[0].provider_boundary()
    );
    assert_eq!(finished.source_node_count(), original.source_node_count());
    let tasks = broker.store.list_agent_task(&broker.session.id)?;
    let task = &tasks[0];
    assert_eq!(task.state, ExchangeState::Complete);
    assert_eq!(task.completed_at_ms, finished.completed_at_ms());
    Ok(())
}

/// A failed child outcome still records committed edits before releasing writer exclusion.
#[tokio::test]
async fn child_file_change_reservation_requires_durable_completion() -> Result<()> {
    let repository = repository();
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(repository.path(), data.path(), false);
    let work = admit_child_fixture(&mut broker, "rename-child")?;
    let owner = crate::provider::ThreadOwner::new(
        broker.session.id.clone().into(),
        forge_provider_api::agent::AgentId::new(work.agent.id.clone())?,
    )?;
    let address = child_address(&broker, &owner, &work.task.id);
    broker
        .observe_child_fixture(
            owner.clone(),
            &work.task.id,
            child_event(
                &address,
                crate::provider::TurnEvent::Started(forge_provider_api::turn::TurnStarted::new(
                    100,
                )),
            ),
            &mut Vec::new(),
        )
        .await?;
    retain_fixture_child_failure(&mut broker, &owner, &work.task.id, &mut Vec::new()).await?;
    let change = crate::tools::lsp::HostFileChange {
        reservation: Some(std::sync::Arc::new(
            crate::checks::MutationReservation::acquire(
                &(repository.path()).join("harness-state"),
                repository.path(),
            )?,
        )),
        scope: address.scope,
        call_id: forge_provider_api::control::ToolCallId::new("child-rename")?,
        native_item_id: None,
        changes: Default::default(),
    };
    let database = crate::storage::test::raw_connection(data.path())?;
    let trigger = {
        "CREATE TRIGGER refuse_child_change BEFORE INSERT ON artifact_reference
         WHEN NEW.owner_kind = 'exchange' AND NEW.role = 'host_file_change'
         BEGIN SELECT RAISE(ABORT,'child change refused'); END;"
    };
    database.execute_batch(trigger)?;
    let error = broker
        .apply_managed_agent_completion(
            owner.clone(),
            work.task.id.clone(),
            Err(anyhow::anyhow!("native turn failed")),
            vec![change.clone()],
            None,
        )
        .err()
        .context("failed child storage acknowledged the mutation")?;
    assert!(format!("{error:#}").contains("child change refused"));
    assert!(
        broker
            .store
            .load_exchange(&work.task.id)?
            .context("child exchange disappeared")?
            .host_file_changes
            .is_empty()
    );
    assert!(
        crate::checks::CheckReservation::acquire(
            &(repository.path()).join("harness-state"),
            repository.path(),
            crate::checks::CheckPurpose::Verify
        )
        .is_err()
    );
    database.execute_batch("DROP TRIGGER refuse_child_change;")?;
    broker.apply_managed_agent_completion(
        owner,
        work.task.id.clone(),
        Err(anyhow::anyhow!("native turn failed")),
        vec![change.clone()],
        None,
    )?;
    let recorded = broker
        .store
        .load_exchange(&work.task.id)?
        .context("child completion disappeared")?;
    assert_eq!(recorded.host_file_changes, vec![change]);
    assert_eq!(recorded.state(), ExchangeState::Failed);
    let _verification = crate::checks::CheckReservation::acquire(
        &(repository.path()).join("harness-state"),
        repository.path(),
        crate::checks::CheckPurpose::Verify,
    )?;
    Ok(())
}

/// Build a root provider that admits one child and then fails before that child can finish.
///
/// The child runs on the configured mock adapter, so it can still be starting or running when
/// the root's failure reaches finalization.
fn failing_root_after_spawn() -> Arc<crate::provider::test_support::EventFixtureProvider> {
    let descriptor = crate::provider::ProviderDescriptor {
        kind: forge_provider_fixtures::catalog()
            .nonselectable_id()
            .expect("fixture identity exists"),
        label: "Root failure after child admission".into(),
        capability: crate::provider::test_support::fixture_capability(),
    };
    crate::provider::test_support::EventFixtureProvider::new(
        descriptor,
        move |request, _sink, start, _cancelled| async move {
            start.observed(0).await?;
            crate::provider::test_support::call_tool(
                &request,
                "agent_spawn",
                json!({"profile":"worker","text":"DELEGATED_BEFORE_FAILURE"}),
            )
            .await?;
            Ok(crate::provider::test_support::native_result(
                &request,
                crate::turn::TurnOutcome::Failed {
                    error: forge_provider_api::ProviderFailure::new(
                        forge_provider_api::ProviderOperation::TurnStart,
                        forge_provider_api::ProviderFailureKind::Protocol,
                    ),
                    retry: forge_provider_api::turn::RetryDecision::NotAllowed,
                },
            ))
        },
    )
}

/// A root turn that fails while its child is unfinished settles that child before finalizing.
///
/// Failure finalization previously stopped servicing child completions and went straight to the
/// checkpoint, whose descendant guard rejected the unfinished child. The parent then stayed
/// finalizing with that rejection, and the child's completion was never applied.
#[tokio::test]
async fn root_failure_settles_unfinished_children_before_finalizing() -> Result<()> {
    let repository = repository();
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(repository.path(), data.path(), false);
    broker.provider = super::workflow_fixture_bridge(&broker, failing_root_after_spawn());
    broker.agent_coordinator.set_enabled(true);
    // The interaction's own completion is the record this test needs. A wall-clock bound
    // here fired under load before finalization finished; nextest's limit still ends a hang.
    let outcome = broker
        .run_interaction(
            "Delegate".into(),
            PromptMode::Chat,
            Some(ExchangeAdmission::chat("Delegate".into())),
        )
        .await;
    let failure = outcome
        .err()
        .context("the root provider failure must surface")?;
    let tasks = broker.store.list_agent_task(&broker.session.id)?;
    assert_eq!(tasks.len(), 1, "root failure: {failure:#}");
    assert!(
        tasks[0].completed_at_ms.is_some(),
        "{:?}: {failure:#}",
        tasks[0]
    );
    let root = broker
        .store
        .load_exchange(&tasks[0].parent_exchange_id)?
        .context("root exchange retained")?;
    assert_eq!(
        (root.state(), root.finalization_error.as_deref()),
        (ExchangeState::Failed, None)
    );
    assert!(!tasks[0].parent_reported);
    assert!(
        broker
            .pending
            .contains(&crate::agent::AgentTask::report_id(&tasks[0].id))
    );
    Ok(())
}

/// Recover child results before closing the interrupted parent, then deliver them on fresh work.
#[tokio::test]
async fn recovery_settles_children_before_closing_parent() -> Result<()> {
    let repository = super::git_repository();
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(repository.path(), data.path(), false);
    broker.agent_coordinator.set_enabled(true);
    let mut parent = super::save_host_interrupted_exchange(&mut broker, "abandoned-parent").await;
    let running = admit_model_task(
        &mut broker,
        &mut parent,
        crate::agent::AgentOperation::Spawn(crate::agent::SpawnAgentRequest {
            profile: Some("explorer".into()),
            access: None,
            text: "Inspect".into(),
        }),
    )?;
    broker
        .store
        .start_managed_task(&running.agent, &running.task.id)?;
    let queued = admit_model_task(
        &mut broker,
        &mut parent,
        crate::agent::AgentOperation::Followup {
            target: running.agent.id.clone(),
            message: "Inspect more".into(),
        },
    )?;
    let session_id = broker.session.id.clone();
    drop(broker);

    let mut restarted = planning_question_broker(repository.path(), data.path(), false);
    assert_eq!(restarted.session.id, session_id);
    let tasks = restarted.store.list_agent_task(&session_id)?;
    assert_eq!(tasks.len(), 2);
    for task in &tasks {
        assert_eq!(task.state, ExchangeState::Interrupted);
        assert!(task.completed_at_ms.is_some() && !task.parent_reported);
    }
    let recovered = restarted
        .store
        .load_exchange(&parent.id)?
        .context("detached parent missing")?;
    assert_eq!(recovered.state(), ExchangeState::Interrupted);
    assert!(recovered.checkpoint_before.is_some());
    assert!(recovered.checkpoint_after.is_none());
    assert!(restarted.waiting_exchange_id().is_none());
    let queued_reports = restarted
        .pending_child_reports(&parent.id)?
        .into_iter()
        .flat_map(|(_, input)| input.turn().child_results().to_vec())
        .collect::<Vec<_>>();
    assert_eq!(queued_reports.len(), 2);
    assert!(
        queued_reports
            .iter()
            .any(|report| report.task_id == running.task.id)
    );
    assert!(
        queued_reports
            .iter()
            .any(|report| report.task_id == queued.task.id)
    );

    let selected = Arc::new(std::sync::Mutex::new(Vec::new()));
    let captured = Arc::clone(&selected);
    let native = crate::provider::test_support::EventFixtureProvider::new(
        restarted.provider.descriptor().clone(),
        move |request, _sink, start, _cancelled| {
            let captured = Arc::clone(&captured);
            async move {
                start.observed(101).await?;
                let reports = request
                    .recovered_inputs
                    .iter()
                    .flat_map(|earlier| earlier.input.child_results().iter().cloned())
                    .collect::<Vec<_>>();
                captured
                    .lock()
                    .expect("capture lock poisoned")
                    .push((request.scope.exchange_id.clone(), reports));
                Ok(forge_provider_api::TurnResult::new(
                    crate::turn::TurnOutcome::Completed {
                        stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                    },
                    102,
                    None,
                    request.input_coverage(),
                    Vec::new(),
                    None,
                )
                .expect("fixture coverage is valid"))
            }
        },
    );
    restarted.provider = super::workflow_fixture_bridge(&restarted, native);
    restarted
        .submit_prompt(json!({"text": "Resume work with a fresh prompt"}))
        .await?;
    let requests = selected.lock().expect("capture lock poisoned");
    let [(fresh_exchange_id, reports)] = requests.as_slice() else {
        anyhow::bail!("expected one provider turn for the new prompt");
    };
    assert_ne!(fresh_exchange_id.as_str(), parent.id);
    assert_eq!(reports, &queued_reports);
    assert!(
        reports
            .iter()
            .all(|report| report.status == "interrupted" && report.error.is_some())
    );
    assert!(restarted.pending.snapshot().is_empty());
    drop(requests);
    drop(restarted);

    let reopened = planning_question_broker(repository.path(), data.path(), false);
    assert_eq!(reopened.session.id, session_id);
    assert!(reopened.pending.snapshot().is_empty());
    assert!(
        reopened
            .store
            .list_agent_task(&session_id)?
            .iter()
            .all(|task| task.parent_reported)
    );
    Ok(())
}

/// Keep child results private until the original background terminal exits or Stop takes over.
#[tokio::test]
async fn managed_coordination_child_report_waits_for_owned_background_terminal() -> Result<()> {
    use crate::session::SessionStore;
    use crate::{
        agent::{AgentCommand, AgentRuntime, AgentSource, AgentTask},
        provider::session_execution::SessionExecutionRegistry,
        storage::writer::HistoryWriter,
    };
    use forge_provider_api::{
        InspectableArguments, ItemCompletion, ItemEvent, ItemId, ItemStart, ToolCompletion,
        ToolDescriptor, ToolItemEvent, ToolOutcome,
        turn::{TurnCompletionReason, TurnOutcome},
    };

    for stop in [false, true] {
        let repository = repository();
        let data = tempfile::tempdir()?;
        let mut broker = planning_question_broker(repository.path(), data.path(), false);
        broker.agent_coordinator.set_enabled(true);
        let mut parent = open_model_parent(&mut broker, "Waiting parent", 100)?;
        let child = admit_model_task(
            &mut broker,
            &mut parent,
            crate::agent::AgentOperation::Spawn(crate::agent::SpawnAgentRequest {
                profile: Some("explorer".into()),
                access: None,
                text: "Run a background terminal".into(),
            }),
        )?;
        let agent_id = &child.agent.id;
        let task_id = &child.task.id;
        let owner = child.owner().clone();
        let scope_capture = Arc::new(std::sync::Mutex::new(None));
        let captured = Arc::clone(&scope_capture);
        let native = crate::provider::test_support::EventFixtureProvider::new(
            broker.provider.descriptor().clone(),
            move |request, sink, start, _cancelled| {
                let captured = Arc::clone(&captured);
                async move {
                    start.observed(101).await?;
                    *captured.lock().expect("scope capture lock poisoned") =
                        Some(request.scope.clone());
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
                        sink.send_wait(crate::provider::test_support::activity(
                            ProviderEvent::Item {
                                thread_id: request.thread_id.clone(),
                                turn_id: request.turn_id.clone(),
                                item_id: ItemId::new("background").expect("fixture item ID"),
                                event,
                            },
                        )?)
                        .await?;
                    }
                    Ok(forge_provider_api::TurnResult::new(
                        TurnOutcome::Completed {
                            stop_reason: TurnCompletionReason::Normal,
                        },
                        102,
                        None,
                        request.input_coverage(),
                        Vec::new(),
                        None,
                    )
                    .expect("fixture coverage is valid"))
                }
            },
        );
        let provider = super::workflow_fixture_bridge(&broker, Arc::clone(&native));
        let registry = Arc::new(SessionExecutionRegistry::new(
            Arc::clone(&provider),
            Arc::clone(&broker.trace),
        ));
        let child_session = broker
            .store
            .acquire_session_lease(agent_id, &broker.client_id)?;
        broker.store.start_managed_task(&child.agent, task_id)?;
        let pending = HistoryWriter::for_root(data.path())?
            .attach_pending(agent_id, Arc::new(tokio::sync::Notify::new()))?;
        broker.child_exchange_runtime_by_agent.insert(
            agent_id.clone(),
            super::super::ChildExchangeRuntime {
                identity_source: None,
                exchange: HarnessBroker::child_assignment_exchange(&child.task),
                pending,
                pending_offer: None,
                background_settled: None,
            },
        );
        broker
            .child_execution_by_agent
            .insert(agent_id.clone(), Arc::clone(&registry));
        broker
            .child_provider_by_agent
            .insert(agent_id.clone(), Arc::clone(&provider));
        let mut request = broker.agent_provider_factory.request(
            &broker.provider_request(ProviderInput::from_user_text(""), PromptMode::Chat)?,
            &child,
            forge_provider_api::forge::AgentTask {
                sent_at_ms: Some(child.task.created_at_ms),
                task_id: task_id.clone(),
                from: "/root".into(),
                text: child.task.message.clone(),
                builtin_prompt: None,
                messages: Vec::new(),
            },
        )?;
        request.harness_session_id = child_session.id;
        request.execution_owner = Some(broker.managed_execution_owner(&owner));
        let mut commands = broker.agent_coordinator.subscribe();
        let runtime = AgentRuntime {
            provider,
            execution_registry: registry,
            tool_timeout: Default::default(),
            trace: Arc::clone(&broker.trace),
            submission_store: Arc::clone(&broker.submission_store),
            permission: Arc::clone(&broker.permission_coordinator),
            request,
            assignment_owner: owner.clone(),
            task_id: task_id.clone(),
            cancellation: broker.agent_coordinator.cancellation(agent_id, task_id)?,
            coordinator: Arc::clone(&broker.agent_coordinator),
            sender: broker.agent_coordinator.sender(),
            lsp_lease: None,
        };
        let mut runtime = tokio::spawn(runtime.run());
        let mut events = Vec::new();
        let report_id = AgentTask::report_id(task_id);
        loop {
            let Some(command) = broker.agent_coordinator.try_receive() else {
                tokio::select! {
                    changed = commands.changed() => changed?,
                    finished = &mut runtime => {
                        finished??;
                        anyhow::bail!("child exited before requesting its background wait");
                    }
                }
                continue;
            };
            assert!(
                !matches!(command, AgentCommand::Completed { .. }),
                "child reported before its terminal exit"
            );
            let waiting = matches!(command, AgentCommand::AwaitBackgroundTerminals { .. });
            broker
                .apply_agent_command(command, Some(&mut parent), &mut events)
                .await?;
            if waiting {
                break;
            }
        }
        assert!(
            broker.child_exchange_runtime_by_agent[agent_id]
                .background_settled
                .is_some()
        );
        assert!(!broker.pending.contains(&report_id));
        // This adapter supplies only the opening identity. A successful close can mask its loss.
        let opened = broker.child_provider_by_agent[agent_id]
            .retained_session_id(&broker.managed_execution_owner(&owner))
            .await
            .context("missing native opening identity")?;
        let saved = broker
            .store
            .load_session(agent_id)?
            .context("child missing")?;
        assert_eq!(saved.provider_session_id.as_deref(), Some(opened.as_str()));
        if stop {
            broker
                .flag_managed_agent_interrupt(agent_id, AgentSource::User, &mut events)
                .await?;
        } else {
            let scope = scope_capture
                .lock()
                .expect("scope capture lock poisoned")
                .clone()
                .context("mock invocation was not captured")?;
            native
                .invocation_sink(&scope)
                .await?
                .send_wait(crate::provider::test_support::activity(
                    ProviderEvent::Item {
                        thread_id: scope.owner().thread_id(),
                        turn_id: scope.turn_id().expect("fixture turn ID"),
                        item_id: ItemId::new("background")?,
                        event: ItemEvent::Completed(ItemCompletion::CommandExecution(
                            ToolCompletion {
                                outcome: ToolOutcome::Succeeded,
                                descriptor: None,
                                output: Some("finished".into()),
                                changes: Default::default(),
                            },
                        )),
                    },
                )?)
                .await?;
        }
        while !broker.pending.contains(&report_id) {
            if let Some(command) = broker.agent_coordinator.try_receive() {
                broker
                    .apply_agent_command(command, Some(&mut parent), &mut events)
                    .await?;
            } else {
                commands.changed().await?;
            }
        }
        runtime.await??;
        let saved = broker
            .store
            .load_session(agent_id)?
            .context("child missing")?;
        assert_eq!(saved.provider_session_id.as_deref(), Some(opened.as_str()));
        let task = broker
            .agent_coordinator
            .task(task_id)
            .context("child result missing")?;
        assert_eq!(
            task.state,
            if stop {
                ExchangeState::Cancelled
            } else {
                ExchangeState::Complete
            }
        );
        assert_eq!(
            broker
                .pending
                .snapshot()
                .iter()
                .filter(|pending| pending.id == report_id)
                .count(),
            1
        );
    }
    Ok(())
}

/// A write-off child selection stays write-off at dispatch: its request denies writes and takes
/// the shared repository reservation, while an inherited selection keeps the root's writer.
#[tokio::test]
async fn write_off_child_dispatch_denies_writes_under_a_shared_reservation() -> Result<()> {
    let repository = repository();
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(repository.path(), data.path(), false);
    broker.agent_coordinator.set_enabled(true);
    assert_ne!(
        broker.session.access.write_access,
        crate::session::WriteScope::Off,
        "the root must hold write scope for this case to distinguish the child"
    );
    let mut parent = open_model_parent(&mut broker, "Delegating parent", 100)?;
    let admitted = admit_model_task(
        &mut broker,
        &mut parent,
        crate::agent::AgentOperation::Spawn(crate::agent::SpawnAgentRequest {
            profile: Some("explorer".into()),
            access: None,
            text: "Inspect".into(),
        }),
    )?;
    let root = broker.provider_request(ProviderInput::from_user_text(""), PromptMode::Chat)?;
    for (write_access, repository_access) in [
        (None, crate::workspace_lock::RepositoryAccess::Write),
        (
            Some(crate::session::WriteScope::Off),
            crate::workspace_lock::RepositoryAccess::Read,
        ),
    ] {
        let mut agent = admitted.agent.clone();
        if let Some(write_access) = write_access {
            agent
                .selection
                .as_mut()
                .context("admitted child has a selection")?
                .access
                .write_access = write_access;
        }
        let request = broker.agent_provider_factory.request(
            &root,
            &admitted_request_fixture(&broker, agent)?,
            forge_provider_api::forge::AgentTask {
                sent_at_ms: None,
                builtin_prompt: None,
                task_id: "dispatch".into(),
                from: forge_provider_api::forge::ROOT_AGENT_PATH.into(),
                text: "Inspect".into(),
                messages: Vec::new(),
            },
        )?;
        assert_eq!(
            crate::agent::repository_access(&request.access),
            repository_access
        );
        let scope = crate::provider::InvocationScope::new(request.owner()?, "child-dispatch");
        let _directories = broker
            .permission_coordinator
            .directories(None, &request, &scope)?;
        assert_eq!(
            broker
                .permission_coordinator
                .writes_disabled(Some(&scope))?,
            write_access.is_some(),
            "dispatched write policy diverged from the child selection"
        );
    }
    Ok(())
}

/// A running child keeps the access and approval mode it was spawned with when the root's
/// settings change; a child spawned afterwards captures the root's current settings.
#[tokio::test]
async fn child_requests_keep_spawn_access_and_approval_after_root_changes() -> Result<()> {
    use crate::session::{ApprovalMode, DirectoryScope, WriteScope};
    let repository = repository();
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(repository.path(), data.path(), false);
    broker.agent_coordinator.set_enabled(true);
    let mut parent = open_model_parent(&mut broker, "Delegating parent", 100)?;
    let admitted = admit_model_task(
        &mut broker,
        &mut parent,
        crate::agent::AgentOperation::Spawn(crate::agent::SpawnAgentRequest {
            profile: Some("worker".into()),
            access: None,
            text: "Work".into(),
        }),
    )?;
    let spawn_root =
        broker.provider_request(ProviderInput::from_user_text(""), PromptMode::Chat)?;
    assert_ne!(spawn_root.access.write_access, WriteScope::Off);
    assert_ne!(spawn_root.approval_mode, ApprovalMode::Deny);
    let spawn_access = admitted
        .agent
        .selection
        .as_ref()
        .context("admitted child has a selection")?
        .access
        .clone();

    // Narrow the root after the child was spawned.
    let mut narrowed_root = spawn_root.clone();
    narrowed_root.access.write_access = WriteScope::Off;
    narrowed_root.access.read_access = DirectoryScope::Workspace;
    narrowed_root.access.readable_directory.clear();
    narrowed_root.approval_mode = ApprovalMode::Deny;
    broker
        .permission_coordinator
        .apply_write_scope(&broker.session.id, WriteScope::Off);

    let task = |id: &str| forge_provider_api::forge::AgentTask {
        sent_at_ms: None,
        builtin_prompt: None,
        task_id: id.into(),
        from: forge_provider_api::forge::ROOT_AGENT_PATH.into(),
        text: "Work".into(),
        messages: Vec::new(),
    };
    let request = broker.agent_provider_factory.request(
        &narrowed_root,
        &admitted_request_fixture(&broker, admitted.agent.clone())?,
        task("running"),
    )?;
    assert_eq!(request.access.write_access, spawn_access.write_access);
    assert_eq!(request.access.read_access, spawn_access.read_access);
    assert_eq!(
        request.access.readable_directory,
        spawn_access.readable_directory
    );
    assert_eq!(
        request.approval_mode,
        admitted
            .agent
            .selection
            .as_ref()
            .context("admitted child has a selection")?
            .approval_mode
    );

    // A child spawned now takes the narrowed root's settings.
    let later = broker
        .agent_provider_factory
        .resolve(
            &narrowed_root,
            crate::provider::ProviderId::new(broker.session.provider.as_str())?,
            &crate::agent::SpawnAgentRequest {
                profile: Some("code-explorer".into()),
                access: None,
                text: "Later".into(),
            },
        )
        .await?;
    assert_eq!(later.approval_mode, ApprovalMode::Deny);
    assert_eq!(later.access.write_access, WriteScope::Off);
    Ok(())
}

/// Cancelling admitted work that holds no execution slot terminalizes it durably, so the parent
/// settles, and the next prompt tells the model once that the child was cancelled and will not
/// report, without any result to report.
///
/// Collection once skipped child interruption whenever no execution slot was occupied, so a
/// launch queued behind a fence stayed admitted and the parent's checkpoint guard rejected it.
/// The next prompt once received nothing about the cancelled parent's child, so the model still
/// read its spawn result as admitted work and told the user the child's report was pending.
#[tokio::test]
async fn cancel_collects_pending_children_without_execution_slots() -> Result<()> {
    let repository = repository();
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(repository.path(), data.path(), false);
    let provider = Arc::new(ResultReceivingProvider::default());
    broker.provider = super::workflow_fixture_bridge(&broker, provider.fixture());
    broker.agent_coordinator.set_enabled(true);
    let mut parent = open_model_parent(&mut broker, "Delegating parent", 100)?;
    let spawn = crate::agent::SpawnAgentRequest {
        profile: Some("explorer".into()),
        access: None,
        text: "Inspect".into(),
    };
    let request = crate::agent::AgentRequest {
        selection: None,
        operation_id: "queued-spawn".into(),
        source: crate::agent::AgentSource::Model,
        operation: crate::agent::AgentOperation::Spawn(spawn.clone()),
    };
    let admission = broker.agent_coordinator.reserve_spawn(
        &request,
        &spawn,
        crate::agent::PreparedAgentSpawn::fresh(crate::agent::AgentSelection {
            builtin: None,
            forked: false,
            profile: "worker".into(),
            instructions: String::new(),
            provider: forge_provider_fixtures::catalog()
                .nonselectable_id()
                .expect("registry supplies a nonselectable fixture identity"),
            model: "mock".into(),
            reasoning_effort: "low".into(),
            context_window: None,
            service_tier: Default::default(),
            access: broker.session.access.clone(),
            approval_mode: broker.session.approval_mode,
        }),
        &parent.id,
        100,
    )?;
    // A launch fence that begins between reservation and commit queues the admitted task.
    let quiescence = broker.agent_coordinator.begin_quiescence();
    let task = broker
        .store
        .admit_agent_task(&admission.agent, &admission.task, &parent)?;
    parent.append_agent_task(&task)?;
    let queued = match admission.commit(task)? {
        crate::agent::AgentCommit::Admitted(work) => work,
        crate::agent::AgentCommit::Existing(_) => anyhow::bail!("fixture reused a child admission"),
    };
    broker.agent_registry.insert(queued.agent.clone());
    assert!(!queued.launch);
    let count = broker.agent_coordinator.collection_count();
    assert_eq!((count.running, count.queued), (0, 1));

    // Stop records the parent decision before its collection settles queued children.
    broker
        .store
        .save_resident_stop_cause(&parent.session_id, &parent.id, parent.elapsed(100))?;
    parent.cancellation_requested = true;
    let mut event = Vec::new();
    broker
        .handle_agent_request(
            crate::agent::AgentRequest {
                selection: None,
                operation_id: "cancel:collect-children".into(),
                source: crate::agent::AgentSource::User,
                operation: crate::agent::AgentOperation::InterruptAll,
            },
            None,
            &mut event,
        )
        .await?;
    drop(quiescence);
    assert!(!broker.agent_coordinator.collection_count().has_work());
    assert!(broker.agent_coordinator.ready_launch()?.is_none());
    let task = broker
        .store
        .list_agent_task(&broker.session.id)?
        .into_iter()
        .find(|task| task.id == queued.task.id)
        .context("queued task retained")?;
    assert_eq!(task.state, ExchangeState::Cancelled);
    assert!(task.completed_at_ms.is_some());
    assert_eq!(
        broker
            .store
            .load_exchange(&queued.task.id)?
            .context("queued exchange retained")?
            .state(),
        ExchangeState::Cancelled
    );

    broker.persist_finalization_entry(
        &mut parent,
        crate::exchange::ExchangeOutcome::Cancelled,
        100,
    )?;
    let mut prior = broker.retain_prior_finalization(parent);
    assert!(matches!(
        broker.advance_prior_finalization(&mut prior, &mut event)?,
        super::super::prior_finalization::PriorFinalizationAction::Ready
    ));
    broker
        .run_interaction(
            "EXPLICIT_NEXT_TURN".into(),
            PromptMode::Chat,
            Some(ExchangeAdmission::chat("EXPLICIT_NEXT_TURN".into())),
        )
        .await?;
    assert_eq!(provider.turn.load(Ordering::Acquire), 1);
    // The cancelled parent never resumes, so the next prompt carries the child's cancellation:
    // a terminal status and why it will not report, with no result for the model to report.
    let next_input = provider.input.lock().unwrap().clone();
    let notice = next_input
        .iter()
        .find(|input| input.contains(&queued.task.id))
        .with_context(|| {
            format!("the next prompt never learned of the cancelled child: {next_input:#?}")
        })?;
    assert!(
        notice.contains("status=\"cancelled\"")
            && notice.contains(crate::agent::AgentTask::STOPPED_REQUEST_CANCELLATION),
        "the next prompt does not say the child was cancelled and will not report: {notice}"
    );
    broker
        .run_interaction(
            "EXPLICIT_NEXT_TURN again".into(),
            PromptMode::Chat,
            Some(ExchangeAdmission::chat("EXPLICIT_NEXT_TURN again".into())),
        )
        .await?;
    let later_input = provider.input.lock().unwrap().clone();
    assert!(
        later_input
            .last()
            .is_some_and(|input| !input.contains(&queued.task.id)),
        "the cancellation reached a later prompt again: {later_input:#?}"
    );
    Ok(())
}

/// Show an admitted child in status until it settles, then only in its parent's Agents summary.
#[tokio::test]
async fn running_children_move_from_status_to_the_agents_summary() -> Result<()> {
    use crate::timeline::TimelineEntry;
    use forge_buffer::width::WidthProfile;
    use rusqlite::hooks::{AuthAction, AuthContext, Authorization};
    let repository = repository();
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(repository.path(), data.path(), false);
    let work = admit_child_fixture(&mut broker, "status-child")?;
    let label = work.agent.task_name.clone();
    let status_agents = |timeline: &[TimelineEntry]| {
        timeline
            .iter()
            .find_map(|entry| match entry {
                TimelineEntry::Status { agents, .. } => Some(
                    agents
                        .iter()
                        .map(|agent| agent.label.clone())
                        .collect::<Vec<_>>(),
                ),
                _ => None,
            })
            .unwrap_or_default()
    };
    let parent_id = work.task.parent_exchange_id.as_str();
    let agents_heading = |broker: &HarnessBroker| -> Result<Option<String>> {
        let entry = broker
            .store
            .indexed_transcript_summary(&broker.session.id, parent_id, &WidthProfile::default())?
            .context("the manual admission has no saved parent entry")?;
        Ok(entry
            .entry
            .block
            .into_iter()
            .find(|block| block.id.0 == format!("{parent_id}:agents"))
            .map(|block| block.text.wire_rows().join(" ")))
    };
    let timeline = broker.snapshot()?.timeline;
    assert_eq!(status_agents(&timeline), std::slice::from_ref(&label));
    assert!(agents_heading(&broker)?.is_none());

    let owner = crate::provider::ThreadOwner::new(
        broker.session.id.clone().into(),
        forge_provider_api::agent::AgentId::new(work.agent.id.clone())?,
    )
    .expect("registered session and agent identities are nonempty");
    let mut event = Vec::new();
    broker
        .complete_managed_agent(
            owner,
            work.task.id.clone(),
            Err(anyhow::anyhow!("provider failed")),
            Vec::new(),
            None,
            &mut event,
        )
        .await?;
    let timeline = broker.snapshot()?.timeline;
    assert!(status_agents(&timeline).is_empty());
    let heading =
        agents_heading(&broker)?.context("the settled child has no saved Agents heading")?;
    assert_eq!(heading.trim(), "Agents");

    let connection = crate::storage::test::fixture_connection(&broker.store);
    connection.authorizer(Some(|context: AuthContext<'_>| match context.action {
        AuthAction::Select => Authorization::Deny,
        _ => Authorization::Allow,
    }))?;
    let packet = broker.observer.agent_snapshot(&broker);
    connection.authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;
    let packet = packet?;
    assert_eq!(
        packet.summary[&work.agent.id]["state"],
        json!(ExchangeState::Failed)
    );
    assert_eq!(packet.summary[&work.agent.id]["exchange_count"], 1);
    assert_eq!(
        packet.summary[&work.agent.id]["latest_exchange_id"],
        work.task.id
    );
    Ok(())
}

/// Resolve requested spawn access through the same profile lookup used by the owner.
#[tokio::test]
async fn child_spawn_access_follows_parent_and_profile() -> Result<()> {
    use crate::session::WriteScope;

    let workspace = repository();
    let data = tempfile::tempdir()?;
    let broker = planning_question_broker(workspace.path(), data.path(), false);
    let provider = forge_provider_fixtures::catalog().select(&broker.session.provider)?;
    let mut root = broker.provider_request(
        ProviderInput::from_user_text(String::new()),
        PromptMode::Chat,
    )?;
    for (parent, profile, access, expected) in [
        (
            WriteScope::Workspace,
            "worker",
            None,
            Some(WriteScope::Workspace),
        ),
        (WriteScope::Off, "worker", None, Some(WriteScope::Off)),
        (
            WriteScope::Workspace,
            "worker",
            Some("read"),
            Some(WriteScope::Off),
        ),
        (
            WriteScope::Workspace,
            "worker",
            Some("write"),
            Some(WriteScope::Workspace),
        ),
        (
            WriteScope::Workspace,
            "code-explorer",
            None,
            Some(WriteScope::Off),
        ),
        (WriteScope::Workspace, "code-explorer", Some("write"), None),
        (WriteScope::Off, "worker", Some("write"), None),
        (WriteScope::Off, "write-required", None, None),
        (
            WriteScope::Off,
            "worker",
            Some("read"),
            Some(WriteScope::Off),
        ),
    ] {
        root.access.write_access = parent;
        let mut params = json!({"profile": profile, "text": "Inspect the checkout"});
        if let Some(access) = access {
            params["access"] = json!(access);
        }
        let spawn = serde_json::from_value(params)?;
        let selection = broker
            .agent_provider_factory
            .resolve(&root, provider.clone(), &spawn)
            .await;
        match expected {
            Some(expected) => {
                let selection = selection?;
                assert_eq!(selection.profile, profile);
                assert_eq!(selection.access.write_access, expected);
            }
            None => assert!(selection.is_err(), "{profile} gained write authority"),
        }
    }
    Ok(())
}

#[tokio::test]
async fn child_spawn_access_rechecks_authority_after_preparation() -> Result<()> {
    let workspace = repository();
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(workspace.path(), data.path(), false);
    broker.session.access.write_access = crate::session::WriteScope::Workspace;
    let spawn = serde_json::from_value(json!({"profile":"write-required","text":"Fix it."}))?;
    let root = broker.spawn_request()?;
    let selection = broker
        .agent_provider_factory
        .select_spawn(
            &root,
            forge_provider_fixtures::catalog().select(&broker.session.provider)?,
            &spawn,
        )?
        .selection;
    broker.validate_spawn_access(&spawn, &selection)?;
    broker.session.access.write_access = crate::session::WriteScope::Off;
    assert!(broker.validate_spawn_access(&spawn, &selection).is_err());
    broker.session.access.write_access = crate::session::WriteScope::Workspace;
    let file = workspace
        .path()
        .join(".rulesync/subagents/write-required.md");
    std::fs::write(
        &file,
        "---\nname: write-required\nforge:\n  write_access: read\n---\nRead only.",
    )?;
    assert!(broker.validate_spawn_access(&spawn, &selection).is_err());
    std::fs::remove_file(file)?;
    assert!(broker.validate_spawn_access(&spawn, &selection).is_err());
    Ok(())
}

/// The fixture accepts prompts but rejects native copies. Give it a saved checkpoint to
/// distinguish a failed copy from the normal empty and unavailable cases.
#[tokio::test]
async fn agent_spawn_forks_require_a_usable_checkpoint_and_preserve_copy_errors() -> Result<()> {
    use super::super::AgentPreparation;
    use crate::agent::AgentHistory;

    let workspace = repository();
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(workspace.path(), data.path(), false);
    let params = json!({"profile":"worker", "text":"Inspect the workspace."});
    let spawn = serde_json::from_value(params.clone())?;
    let capture =
        |broker: &HarnessBroker| broker.capture_agent_start(&broker.spawn_request()?, &spawn, "");
    let fresh = |broker: &HarnessBroker| -> Result<bool> {
        Ok(matches!(
            capture(broker)?,
            AgentPreparation::Spawn(_, AgentHistory::Fresh)
        ))
    };
    broker.capability.native_fork = true;
    assert!(fresh(&broker)?);
    let connection = crate::storage::test::raw_connection(data.path())?;
    broker.session.provider_session_id = Some("source-thread".into());
    connection.execute(
        "UPDATE session SET provider_thread_id = 'source-thread' WHERE id = ?1",
        [&broker.session.id],
    )?;
    connection.execute(
        "INSERT INTO exchange (id, session_id, state, opened_at_ms, closed_at_ms, opening_kind, opening_text)
         VALUES (1, ?1, 3, 1, 9, 0, 'Inspect first')",
        [&broker.session.id],
    )?;
    connection.execute(
        "INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms, started_at_ms,
                           finished_at_ms, completion_reason)
         VALUES (1, 1, 'mock', 2, 2, 3, 9, '\"normal\"')",
        [],
    )?;
    assert!(fresh(&broker)?);
    connection.execute(
        "UPDATE turn SET provider_boundary_id = 'first-checkpoint' WHERE id = 1",
        [],
    )?;
    let AgentPreparation::Spawn(_, AgentHistory::Native(point)) = capture(&broker)? else {
        anyhow::bail!("missing checkpoint")
    };
    assert_eq!(point.checkpoint_id, "first-checkpoint");
    assert_eq!(point.provider_session_id.as_str(), "source-thread");
    broker.capability.native_fork = false;
    assert!(fresh(&broker)?);
    broker.capability.native_fork = true;
    let failure = Box::pin(broker.start_agent(params))
        .await
        .err()
        .context("copy failure was ignored")?;
    let message = format!("{failure:#}");
    assert!(
        message.contains("worker") && message.contains("fork the parent's provider conversation"),
        "{message}"
    );
    assert_eq!(broker.agent_coordinator.active_count(), 0);
    assert!(broker.store.list_agent_task(&broker.session.id)?.is_empty());
    broker.capability.conversation_rewind_stops_at_compaction = true;
    connection.execute(
        "INSERT INTO compaction (session_id, item_id, provider_thread_id, provider_operation_id,
             display_at_ms, observed_at_ms, result_json, state, manual, turn_restarted)
         VALUES (?1, 'compact', 'source-thread', 'compact', 200, 200, '{}', 1, 0, 0)",
        [&broker.session.id],
    )?;
    assert!(fresh(&broker)?);
    Ok(())
}

#[tokio::test]
async fn agent_spawn_forks_send_only_finished_history_once() -> Result<()> {
    Box::pin(assert_child_handoff(crate::agent::AgentSource::User, false)).await
}

#[tokio::test]
async fn agent_spawn_forks_keep_model_handoff_with_lsp_enabled() -> Result<()> {
    Box::pin(assert_child_handoff(crate::agent::AgentSource::Model, true)).await
}

/// Substitute the mock at the adapter boundary after selecting a cross-provider handoff.
async fn assert_child_handoff(source: crate::agent::AgentSource, lsp_enabled: bool) -> Result<()> {
    use super::super::AgentPreparation;
    use crate::agent::{AgentCommit, AgentOperation, AgentRequest, AgentSource};

    let workspace = repository();
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(workspace.path(), data.path(), false);
    broker.agent_coordinator.set_enabled(true);
    broker.lsp.set_enabled(&broker.session.id, lsp_enabled);
    let profiles = broker.agent_provider_factory.profiles.clone();
    profiles.save(json!({"id":"builtin:worker","provider":"copilot"}))?;
    let spawn = serde_json::from_value::<crate::agent::SpawnAgentRequest>(json!({
        "profile": "worker", "access":"read", "text": "Inspect the workspace."
    }))?;
    let root = broker.provider_request(
        ProviderInput::from_user_text(String::new()),
        PromptMode::Chat,
    )?;
    assert!(matches!(
        broker.capture_agent_start(&root, &spawn, "")?,
        AgentPreparation::Spawn(_, crate::agent::AgentHistory::Fresh)
    ));
    let prompt = "EXPLICIT_NEXT_TURN finished discovery";
    Box::pin(broker.run_interaction(
        prompt.into(),
        PromptMode::Chat,
        Some(ExchangeAdmission::chat(prompt.into())),
    ))
    .await?;
    let model = source == AgentSource::Model;
    let mut parent = if model {
        open_model_parent(&mut broker, "Active assignment", 110)?
    } else {
        Exchange::agent_admission(&broker.session.id, 2, "Active assignment".into(), 110)
    };
    let root = broker.provider_request(
        ProviderInput::from_user_text(String::new()),
        PromptMode::Chat,
    )?;
    let AgentPreparation::Spawn(mut selected, history) =
        broker.capture_agent_start(&root, &spawn, &parent.id)?
    else {
        anyhow::bail!("missing child preparation")
    };
    assert_eq!(selected.selection.provider.as_str(), "copilot");
    assert!(matches!(&history, crate::agent::AgentHistory::Handoff(_)));
    profiles.save(json!({"id":"builtin:worker","mode":"global","history":"fresh"}))?;
    assert!(matches!(
        broker.capture_agent_start(&root, &spawn, &parent.id)?,
        AgentPreparation::Spawn(_, crate::agent::AgentHistory::Fresh)
    ));

    selected.selection.provider = forge_provider_fixtures::catalog()
        .nonselectable_id()
        .unwrap();
    let prepared = Box::pin(AgentPreparation::Spawn(selected, history).prepare(
        &broker.agent_provider_factory,
        root,
        &broker.provider,
        None,
    ))
    .await?;
    assert_eq!(
        prepared.selection.access.write_access,
        crate::session::WriteScope::Off
    );
    let request = AgentRequest {
        selection: None,
        operation_id: "cross-provider".into(),
        source,
        operation: AgentOperation::Spawn(spawn.clone()),
    };
    let admission = broker
        .agent_coordinator
        .reserve_spawn(&request, &spawn, prepared, &parent.id, 110)?;
    let admit = if model {
        crate::storage::SqliteStore::admit_agent_with_history
    } else {
        crate::storage::SqliteStore::admit_manual_agent_task
    };
    let AgentCommit::Admitted(work) =
        broker.commit_agent_reservation(&mut parent, admission, admit)?
    else {
        anyhow::bail!("new child replayed")
    };
    let id = work.agent.id.clone();
    assert!(!work.agent.selection.as_ref().unwrap().forked);
    assert!(broker.store.pending_managed_handoff(&id)?.is_some());
    broker.agent_registry.insert(work.agent.clone());
    let mut events = Vec::new();
    broker.launch_managed_agent(work, &mut events).await?;
    let control = broker.child_provider_by_agent[&id]
        .mock_response_control()
        .unwrap();
    settle_managed_children(&mut broker).await?;
    let inputs = control.submitted_inputs(&id);
    let block = &inputs
        .last()
        .context("missing initial submission")?
        .message_block;
    assert!(block.contains("finished discovery"), "{block}");
    assert!(block.contains("background for your assignment"), "{block}");
    assert!(!block.contains("Active assignment"));
    assert!(block.find("</handoff>").unwrap() < block.find("Inspect the workspace.").unwrap());
    assert!(broker.store.pending_managed_handoff(&id)?.is_none());
    let replay = broker
        .handle_agent_request(request, model.then_some(&mut parent), &mut events)
        .await?;
    assert_eq!(replay["replayed"], true);
    assert_eq!(replay["agent"]["id"], id);
    broker
        .handle_agent_request(
            AgentRequest {
                selection: None,
                operation_id: "continue-child".into(),
                source,
                operation: AgentOperation::Followup {
                    target: id.clone(),
                    message: "Continue".into(),
                },
            },
            model.then_some(&mut parent),
            &mut events,
        )
        .await?;
    let control = broker.child_provider_by_agent[&id]
        .mock_response_control()
        .unwrap();
    settle_managed_children(&mut broker).await?;
    let inputs = control.submitted_inputs(&id);
    let block = &inputs.last().context("missing follow-up")?.message_block;
    assert!(block.contains("Continue"));
    assert!(!block.contains("<handoff "));
    Ok(())
}

/// Which children the user cancels in `run_parent_with_user_cancelled_child`.
#[derive(Clone, Copy)]
enum UserChildCancel {
    /// `Ctrl-X` on the writing child, while its write-off sibling runs to completion.
    WritingChild,
    /// `Ctrl-A` while both children are writers waiting for repository ownership.
    EveryChild,
}

/// Drive one delegating root whose first turn spawns two children, then has the user cancel
/// as `cancel` selects before a writing child starts; return the root's turn inputs.
async fn run_parent_with_user_cancelled_child(
    mut broker: HarnessBroker,
    workspace: &std::path::Path,
    cancel: UserChildCancel,
) -> Result<Arc<std::sync::Mutex<Vec<String>>>> {
    let descriptor = crate::provider::ProviderDescriptor {
        kind: forge_provider_fixtures::catalog()
            .nonselectable_id()
            .expect("fixture identity exists"),
        label: "Normalized delegating root".into(),
        capability: crate::provider::test_support::fixture_capability(),
    };
    std::fs::write(
        workspace.join(".rulesync/subagents/reader.md"),
        "---\nname: reader\n---\nInspect the workspace.\n",
    )?;
    // Retain an exclusive operation until the interrupt has captured its targets.
    let reservation = Arc::new(std::sync::Mutex::new(Some(
        crate::workspace_lock::RepositoryReservation::acquire(
            broker.trace.root(),
            workspace,
            crate::workspace_lock::RepositoryAccess::Write,
        )?,
    )));
    let input = Arc::new(std::sync::Mutex::new(Vec::<String>::new()));
    let coordinator = broker.agent_coordinator.clone();
    let recorded = input.clone();
    let provider = crate::provider::test_support::EventFixtureProvider::new(
        descriptor,
        move |request, sink, start, _cancelled| {
            let recorded = recorded.clone();
            let coordinator = coordinator.clone();
            let reservation = reservation.clone();
            async move {
                start.observed(0).await?;
                let text = crate::provider::test_support::input_text(&request.input);
                let first = recorded.lock().unwrap().is_empty();
                let delivered = request
                    .recovered_inputs
                    .iter()
                    .map(|earlier| crate::provider::test_support::input_text(&earlier.input))
                    .chain(std::iter::once(text))
                    .collect::<Vec<_>>()
                    .join("\n");
                recorded.lock().unwrap().push(delivered);
                if first {
                    let sibling = match cancel {
                        UserChildCancel::WritingChild => ("reader", "SURVIVING_CHILD_TASK"),
                        UserChildCancel::EveryChild => ("worker", "SECOND_CANCELLED_CHILD_TASK"),
                    };
                    for (profile, text) in [("worker", "CANCELLED_CHILD_TASK"), sibling] {
                        let result = crate::provider::test_support::call_tool(
                            &request,
                            "agent_spawn",
                            json!({"profile":profile,"text":text}),
                        )
                        .await?;
                        assert!(result.to_string().contains("admitted"), "{result}");
                    }
                    let operation = match cancel {
                        UserChildCancel::WritingChild => {
                            let target = coordinator
                                .snapshot(None)
                                .into_iter()
                                .find(|(_, task)| {
                                    task.as_ref()
                                        .is_some_and(|task| task.message == "CANCELLED_CHILD_TASK")
                                })
                                .map(|(agent, _)| agent.id)
                                .expect("the first child was admitted");
                            crate::agent::AgentOperation::Interrupt { target }
                        }
                        UserChildCancel::EveryChild => crate::agent::AgentOperation::InterruptAll,
                    };
                    coordinator
                        .sender()
                        .request(crate::agent::AgentRequest {
                            selection: None,
                            operation_id: "user-interrupt-children".into(),
                            source: crate::agent::AgentSource::User,
                            operation,
                        })
                        .await
                        .map_err(|_| crate::provider::ProviderError::MutationUnconfirmed)?;
                    reservation.lock().unwrap().take();
                }
                let scope = request.scope.clone();
                let address = crate::provider::TurnAddress {
                    thread_id: scope.owner().thread_id(),
                    turn_id: scope.turn_id().unwrap(),
                    scope: scope.clone(),
                };
                for event in completed_message(
                    &address,
                    "root-response",
                    crate::provider::TestMessageContent::Response,
                    if first {
                        "Waiting for both children"
                    } else {
                        "SYNTHESIZED"
                    },
                ) {
                    sink.send_wait(crate::provider::test_support::activity(event)?)
                        .await?;
                }
                Ok(forge_provider_api::TurnResult::new(
                    forge_provider_api::turn::TurnOutcome::Completed {
                        stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                    },
                    2,
                    None,
                    request.input_coverage(),
                    Vec::new(),
                    None,
                )
                .expect("fixture native coverage is valid"))
            }
        },
    );
    broker.provider = crate::provider::test_support::host_fixture_provider(
        &broker.data_root,
        broker.permission_coordinator.clone(),
        broker.trace.clone(),
        provider,
    );
    broker.agent_coordinator.set_enabled(true);
    crate::broker::test::test_support::settle_fixture_prompt(broker, "Delegate two inspections")
        .await?;
    Ok(input)
}

/// A user's cancel of one child leaves its sibling's result to continue the parent by itself.
///
/// Every stopped child once suppressed the parent's automatic continuation, so after the user
/// cancelled one child the parent settled without its sibling's completed result, which then
/// reached the model only with the next user prompt. The parent also read the cancelled child's
/// raw provider error and described the user's cancel as a provider failure.
#[tokio::test]
async fn user_cancelled_child_leaves_sibling_result_to_continue_the_parent() -> Result<()> {
    let repository = repository();
    let data = tempfile::tempdir()?;
    let broker = planning_question_broker(repository.path(), data.path(), false);
    let session_id = broker.session.id.clone();
    let input = run_parent_with_user_cancelled_child(
        broker,
        repository.path(),
        UserChildCancel::WritingChild,
    )
    .await?;
    let input = input.lock().unwrap().clone();
    assert!(
        input.len() > 1,
        "the parent did not continue by itself: {input:#?}"
    );
    let continuation = input[1..].join("\n");
    assert_eq!(
        continuation.matches("SURVIVING_CHILD_TASK").count(),
        1,
        "{continuation}"
    );
    assert!(
        continuation.contains("SURVIVING_CHILD_TASK"),
        "the sibling's result is missing: {continuation}"
    );
    assert!(
        continuation.contains("status=\"cancelled\"")
            && continuation.contains("Cancelled by the user"),
        "the cancelled child's report does not name the user's cancel: {continuation}"
    );
    let history = crate::storage::SqliteStore::read_only(data.path())?;
    let tasks = history.list_agent_task(&session_id)?;
    assert_eq!(tasks.len(), 2);
    assert!(
        tasks.iter().all(|task| task.parent_reported),
        "a delivered report stays pending for a later turn"
    );
    let exchanges = history.list_exchange(&session_id)?;
    assert_eq!(exchanges.len(), 1);
    assert_eq!(exchanges[0].state(), ExchangeState::Complete);
    Ok(())
}

/// A user's cancel of every child continues the parent with each cancelled report.
///
/// A cancelled child once started no continuation unless a sibling's result accompanied it, so
/// after `Ctrl-A` no report was reportable and the parked parent settled on its last words,
/// typically a promise to report once the children finished, with nothing left to wake it.
#[tokio::test]
async fn user_cancel_of_every_child_continues_the_parent_with_their_reports() -> Result<()> {
    let repository = repository();
    let data = tempfile::tempdir()?;
    let broker = planning_question_broker(repository.path(), data.path(), false);
    let session_id = broker.session.id.clone();
    let input = run_parent_with_user_cancelled_child(
        broker,
        repository.path(),
        UserChildCancel::EveryChild,
    )
    .await?;
    let input = input.lock().unwrap().clone();
    assert!(
        input.len() > 1,
        "the parent did not continue after every child was cancelled: {input:#?}"
    );
    let continuation = input[1..].join("\n");
    assert_eq!(
        continuation.matches("Cancelled by the user").count(),
        2,
        "the continuation does not carry both cancelled reports: {continuation}"
    );
    let history = crate::storage::SqliteStore::read_only(data.path())?;
    let tasks = history.list_agent_task(&session_id)?;
    assert_eq!(tasks.len(), 2);
    assert!(
        tasks.iter().all(|task| task.parent_reported
            && task.state == ExchangeState::Cancelled
            && task.cancelled_by == Some(crate::agent::AgentSource::User)),
        "a cancelled report stays pending or lost its cancelling source: {tasks:#?}"
    );
    let exchanges = history.list_exchange(&session_id)?;
    assert_eq!(exchanges.len(), 1);
    assert_eq!(exchanges[0].state(), ExchangeState::Complete);
    Ok(())
}

/// Record each clock reading and whether a presentation refresh could have run at that instant.
struct PresentationProbeClock {
    now_ms: std::sync::atomic::AtomicI64,
    presentation: Arc<std::sync::Mutex<crate::buffer::session::SessionPresentation>>,
    armed: std::sync::atomic::AtomicBool,
    /// Each armed reading, with whether the presentation lock was free when it was taken.
    reading: std::sync::Mutex<Vec<(i64, bool)>>,
}

impl super::super::Clock for PresentationProbeClock {
    fn now_ms(&self) -> i64 {
        let now_ms = self.now_ms.fetch_add(1, Ordering::Relaxed);
        if self.armed.load(Ordering::Acquire) {
            let refreshable = self.presentation.try_lock().is_ok();
            self.reading
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .push((now_ms, refreshable));
        }
        now_ms
    }
}

/// A child's settlement measures its stop instant and shows the settled child in one
/// presentation critical section.
///
/// The presentation draws a running child's clock from its last snapshot and the current time
/// whenever it refreshes. A refresh between the broker's settle instant and the reconcile of
/// the settled child drew the stale running child past that instant, so its heading ticked to
/// `11s` and then settled at `Cancelled 10s`. No refresh may run from the settle instant until
/// the settled child replaces the running one.
#[tokio::test]
async fn child_settlement_orders_every_refresh_around_its_stop_instant() -> Result<()> {
    let repository = repository();
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(repository.path(), data.path(), false);
    let work = admit_child_fixture(&mut broker, "probe-child")?;
    let owner = crate::provider::ThreadOwner::new(
        broker.session.id.clone().into(),
        forge_provider_api::agent::AgentId::new(work.agent.id.clone())?,
    )?;
    let address = child_address(&broker, &owner, &work.task.id);
    broker
        .observe_child_fixture(
            owner.clone(),
            &work.task.id,
            child_event(
                &address,
                crate::provider::TurnEvent::Started(forge_provider_api::turn::TurnStarted::new(
                    100,
                )),
            ),
            &mut Vec::new(),
        )
        .await?;
    {
        broker
            .observe_child_fixture(
                owner.clone(),
                &work.task.id,
                child_completed(&address, crate::turn::TurnOutcome::Interrupted, 110),
                &mut Vec::new(),
            )
            .await?;
    }
    let probe = Arc::new(PresentationProbeClock {
        now_ms: std::sync::atomic::AtomicI64::new(broker.clock.now_ms() + 1_000),
        presentation: Arc::clone(&broker.presentation),
        armed: std::sync::atomic::AtomicBool::new(true),
        reading: std::sync::Mutex::default(),
    });
    broker.clock = probe.clone();
    let (applied, _) = broker.apply_managed_agent_completion(
        owner,
        work.task.id.clone(),
        Err(anyhow::anyhow!("native turn failed")),
        Vec::new(),
        None,
    )?;
    probe.armed.store(false, Ordering::Release);
    // The settled child replaces the running one before the lock that ordered the settle
    // instant is released, so the first presentation change already names the settled child.
    let super::super::AppliedProviderEvent::Effects(effects) = applied else {
        anyhow::bail!("the completion published no presentation effects");
    };
    assert!(
        matches!(
            effects.first(),
            Some(super::super::AppliedProviderEvent::Timeline(patch)) if !patch.is_empty()
        ),
        "the settled child did not replace the running one under the settle instant's lock"
    );
    let settled = broker
        .store
        .load_exchange(&work.task.id)?
        .context("child completion disappeared")?;
    let settled_at = settled
        .completed_at_ms()
        .context("the settled child has no completion instant")?;
    let unordered: Vec<_> = probe
        .reading
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner)
        .iter()
        .filter(|(now_ms, refreshable)| *now_ms >= settled_at && *refreshable)
        .map(|(now_ms, _)| *now_ms)
        .collect();
    assert!(
        unordered.is_empty(),
        "a refresh could draw the running child at {unordered:?}, after it settled at {settled_at}"
    );
    Ok(())
}

/// A managed child's Stop freezes its committed transcript while cleanup drains the old stream.
#[tokio::test]
async fn cancelled_child_keeps_committed_output_and_drops_late_publications() -> Result<()> {
    let repository = repository();
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(repository.path(), data.path(), false);
    let admission = admit_child_fixture(&mut broker, "cancelled")?;
    let owner = crate::provider::ThreadOwner::new(
        (broker.session.id.clone()).into(),
        forge_provider_api::agent::AgentId::new(admission.agent.id.clone()).unwrap(),
    )
    .expect("registered session and agent identities are nonempty");
    let address = child_address(&broker, &owner, &admission.task.id);
    let mut event = Vec::new();
    broker
        .observe_child_fixture(
            owner.clone(),
            &admission.task.id,
            child_event(
                &address,
                crate::provider::TurnEvent::Started(forge_provider_api::turn::TurnStarted::new(0)),
            ),
            &mut event,
        )
        .await?;
    assert!(!event.is_empty(), "a running child's events are published");
    broker
        .observe_child_fixture(
            owner.clone(),
            &admission.task.id,
            child_message(
                &address,
                "before-stop",
                crate::provider::TestMessageContent::Commentary,
                "Committed before Stop",
            ),
            &mut event,
        )
        .await?;
    broker
        .interrupt_managed_agent(
            &admission.agent.id,
            crate::agent::AgentSource::User,
            &mut event,
        )
        .await?;
    event.clear();
    broker
        .observe_child_fixture(
            owner.clone(),
            &admission.task.id,
            child_message(
                &address,
                "backlog",
                crate::provider::TestMessageContent::Commentary,
                "Produced before the interrupt arrived",
            ),
            &mut event,
        )
        .await?;
    assert!(
        event.is_empty(),
        "a cancelled child's backlog was published: {event:?}"
    );
    let retained = broker.store.load_exchange(&admission.task.id)?.unwrap();
    assert!(retained.cancellation_requested);
    assert_eq!(retained.execution_started_at_ms(), None);
    assert_eq!(
        retained
            .turn
            .iter()
            .flat_map(|turn| turn.messages())
            .map(|message| message.text().to_owned())
            .collect::<Vec<_>>(),
        ["Committed before Stop"]
    );
    {
        broker
            .observe_child_fixture(
                owner.clone(),
                &admission.task.id,
                child_completed(&address, crate::turn::TurnOutcome::Interrupted, 110),
                &mut event,
            )
            .await?;
        assert!(
            event.is_empty(),
            "the collected turn published stopped output: {event:?}"
        );
        let retained = broker
            .store
            .load_exchange(&admission.task.id)?
            .context("stopped child exchange missing")?;
        let collected = retained
            .turn_by_address(&address)
            .context("stopped turn missing")?;
        assert_eq!(
            collected.state(),
            crate::turn::TurnState::Finished {
                outcome: crate::turn::TurnOutcome::Interrupted,
            }
        );
        assert_eq!(collected.completed_at_ms(), Some(110));
    }
    broker
        .complete_managed_agent(
            owner,
            admission.task.id.clone(),
            Err(anyhow::anyhow!("interrupted")),
            Vec::new(),
            None,
            &mut event,
        )
        .await?;
    assert!(
        !event.is_empty(),
        "the cancelled child's settlement is published"
    );
    assert_eq!(
        broker
            .agent_coordinator
            .task(&admission.task.id)
            .context("settled task is retained")?
            .state,
        ExchangeState::Cancelled
    );
    Ok(())
}

#[tokio::test]
async fn managed_child_content_publishes_item_patches() -> Result<()> {
    use super::super::AppliedProviderEvent;
    use crate::provider::session_execution::OwnerObservation;
    use crate::timeline::stream::TimelineOperation;
    use forge_provider_api::usage::TokenUsage;
    use forge_provider_api::{
        AgentMessageRole, AgentMessageStart, InspectableArguments, ItemCompletion, ItemEvent,
        ItemId, ItemStart, MessageClassification, MessageItemEvent, TextUpdate, ToolCompletion,
        ToolDescriptor, ToolItemEvent, ToolOutcome, TurnUsageReport, UsageReportId,
    };
    let repository = repository();
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(repository.path(), data.path(), false);
    let admission = admit_child_fixture(&mut broker, "streaming")?;
    let owner = crate::provider::ThreadOwner::new(
        broker.session.id.clone().into(),
        forge_provider_api::AgentId::new(admission.agent.id.clone())?,
    )?;
    let task_id = &admission.task.id;
    let address = child_address(&broker, &owner, task_id);
    let item = |id: &str, event| -> Result<ProviderEvent> {
        Ok(ProviderEvent::Item {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            item_id: ItemId::new(id)?,
            event,
        })
    };
    broker
        .observe_child_fixture(
            owner.clone(),
            task_id,
            vec![
                child_event(
                    &address,
                    crate::provider::TurnEvent::Started(
                        forge_provider_api::turn::TurnStarted::new(0),
                    ),
                ),
                item(
                    "prose",
                    ItemEvent::Started(ItemStart::AgentMessage(AgentMessageStart {
                        text: "prefix".to_owned().into(),
                        classification: MessageClassification::Known(AgentMessageRole::Commentary),
                    })),
                )?,
                item(
                    "tool",
                    ItemEvent::Started(ItemStart::ToolCall(ToolDescriptor {
                        semantics: Default::default(),
                        name: "view".into(),
                        title: "Read".into(),
                        arguments: InspectableArguments::new(json!({})),
                    })),
                )?,
                item(
                    "tool",
                    ItemEvent::Tool {
                        event: ToolItemEvent::ExecutionStarted,
                    },
                )?,
            ],
            &mut Vec::new(),
        )
        .await?;
    let prose = |text: &str| {
        item(
            "prose",
            ItemEvent::Message {
                event: MessageItemEvent::Delta(text.into()),
            },
        )
    };
    let apply = |broker: &mut HarnessBroker, event| {
        broker.apply_managed_agent_observation(
            owner.clone(),
            task_id,
            None,
            OwnerObservation::Event(crate::provider::test_support::native_event(
                address.scope.clone(),
                event,
            )),
            &mut Vec::new(),
        )
    };
    let message = apply(&mut broker, prose(" suffix")?)?;
    assert!(matches!(message, AppliedProviderEvent::Effects(ref effects)
        if matches!(effects.as_slice(), [AppliedProviderEvent::Timeline(patch)]
            if matches!(patch.operation.as_slice(), [
                TimelineOperation::Message { exchange_id, layout_changed: false, .. }
            ] if exchange_id == task_id))));
    let tool = apply(
        &mut broker,
        item(
            "tool",
            ItemEvent::Tool {
                event: ToolItemEvent::Output(TextUpdate::Append("bytes λ".into())),
            },
        )?,
    )?;
    assert!(matches!(tool, AppliedProviderEvent::Effects(ref effects)
        if matches!(effects.as_slice(), [AppliedProviderEvent::Timeline(patch)]
            if matches!(patch.operation.as_slice(), [
                TimelineOperation::ToolOutput { exchange_id, offset: 0, delta, .. }
            ] if exchange_id == task_id && delta == "bytes λ"))));

    let completed = apply(
        &mut broker,
        item(
            "tool",
            ItemEvent::Completed(ItemCompletion::ToolCall(ToolCompletion {
                outcome: ToolOutcome::Succeeded,
                descriptor: None,
                output: None,
                changes: Default::default(),
            })),
        )?,
    )?;
    assert!(
        matches!(completed, AppliedProviderEvent::Effects(ref effects)
        if effects.iter().any(|effect| matches!(effect, AppliedProviderEvent::Timeline(patch)
            if patch.operation.iter().any(|operation| matches!(operation,
                TimelineOperation::ToolLifecycle { exchange_id, .. } if exchange_id == task_id)))))
    );

    let usage = apply(
        &mut broker,
        child_event(
            &address,
            crate::provider::TurnEvent::Usage(TurnUsageReport::tokens(
                UsageReportId::new("child-usage")?,
                None,
                0,
                Some(TokenUsage {
                    output: Some(37),
                    ..Default::default()
                }),
                None,
                None,
            )?),
        ),
    )?;
    assert!(matches!(usage, AppliedProviderEvent::Effects(ref effects)
        if matches!(effects.as_slice(), [AppliedProviderEvent::Timeline(patch)]
            if matches!(patch.operation.as_slice(), [TimelineOperation::ExchangeUsage { exchange_id, .. }]
                if exchange_id == task_id))));

    broker.agent_coordinator.defer_agent_publication();
    let mut published = Vec::new();
    broker
        .observe_child_fixture(owner, task_id, prose(" after backlog")?, &mut published)
        .await?;
    assert!(
        published
            .iter()
            .any(|event| event.payload["kind"] == "agent_updated")
    );
    let retained = broker
        .store
        .load_exchange(task_id)?
        .context("child exchange missing")?;
    let turn = retained
        .turn_by_address(&address)
        .context("child turn missing")?;
    assert_eq!(turn.usage().and_then(|usage| usage.output), None);
    assert_eq!(
        turn.provider_message(&ItemId::new("prose")?)
            .context("child message missing")?
            .text(),
        ""
    );
    assert_eq!(
        retained
            .tool(turn.id(), &ItemId::new("tool")?)
            .context("saved child tool missing")?
            .output
            .as_ref(),
        ""
    );
    let presentation = broker
        .presentation
        .lock()
        .map_err(|_| anyhow::anyhow!("session presentation lock poisoned"))?;
    let resident = presentation
        .resident_exchange(task_id)
        .context("resident child exchange missing")?;
    let resident_turn = resident
        .turn_by_address(&address)
        .context("resident child turn missing")?;
    assert_eq!(
        resident_turn.usage().and_then(|usage| usage.output),
        Some(37)
    );
    assert_eq!(
        resident_turn
            .provider_message(&ItemId::new("prose")?)
            .context("resident child message missing")?
            .text(),
        "prefix suffix after backlog"
    );
    assert_eq!(
        resident
            .tool(resident_turn.id(), &ItemId::new("tool")?)
            .context("resident child tool missing")?
            .output
            .as_ref(),
        "bytes λ"
    );
    Ok(())
}

/// A child backlog publishes the agent snapshot once, when the broker has drained it.
///
/// Children can report thirty observations a second while rebuilding and publishing the whole
/// agent snapshot took about a tenth of a second, so the broker fell further behind with every
/// event: a child whose native turn had ended still read as running fifteen seconds later, and
/// an interrupt sent meanwhile seemed to hang in `Cancelling`. Each queued observation is still
/// applied and saved in order; only the snapshot waits until no child command remains queued,
/// even when the last queued command publishes nothing of its own.
#[tokio::test]
async fn child_backlog_publishes_the_agent_snapshot_once_it_drains() -> Result<()> {
    let repository = repository();
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(repository.path(), data.path(), false);
    let admission = admit_child_fixture(&mut broker, "busy")?;
    let owner = crate::provider::ThreadOwner::new(
        broker.session.id.clone().into(),
        forge_provider_api::agent::AgentId::new(admission.agent.id.clone())?,
    )?;
    let address = child_address(&broker, &owner, &admission.task.id);
    let scope = address.scope.clone();
    broker.prepare_child_fixture(&owner, &scope).await?;
    let mut backlog = vec![child_event(
        &address,
        crate::provider::TurnEvent::Started(forge_provider_api::turn::TurnStarted::new(0)),
    )];
    backlog.extend(child_message(
        &address,
        "backlog",
        crate::provider::TestMessageContent::Commentary,
        "Produced while the broker was behind",
    ));
    let sender = broker.agent_coordinator.sender();
    for native in backlog {
        sender
            .send(crate::agent::AgentCommand::Event {
                owner: owner.clone(),
                task_id: admission.task.id.clone(),
                access_label: None,
                event: Box::new(crate::provider::session_execution::OwnerObservation::Event(
                    crate::provider::test_support::native_event(scope.clone(), native),
                )),
            })
            .await?;
    }
    // An inspection publishes nothing itself, so the drain's end must publish what it deferred.
    let (response, _listing) = tokio::sync::oneshot::channel();
    sender
        .send(crate::agent::AgentCommand::Request {
            request: Box::new(crate::agent::AgentRequest {
                selection: None,
                operation_id: "list".into(),
                source: crate::agent::AgentSource::User,
                operation: crate::agent::AgentOperation::List { prefix: None },
            }),
            authority: None,
            target: None,
            response,
            task_admission: None,
        })
        .await?;
    let agent_update_count = |published: &[super::super::SessionEvent]| {
        published
            .iter()
            .filter(|event| event.payload["kind"] == "agent_updated")
            .count()
    };
    let mut published = Vec::new();
    while broker.drain_next_agent_command(None, &mut published).await {
        assert_eq!(
            agent_update_count(&published),
            0,
            "the agent snapshot was published while child commands were still queued"
        );
    }
    assert!(
        !published
            .iter()
            .any(|event| event.payload["kind"] == "error"),
        "the backlog failed to apply: {published:?}"
    );
    assert_eq!(
        agent_update_count(&published),
        1,
        "the drained backlog published its latest agent snapshot once"
    );
    let retained = broker
        .store
        .load_exchange(&admission.task.id)?
        .context("child exchange disappeared")?;
    assert_eq!(
        retained
            .turn
            .iter()
            .flat_map(|turn| turn.messages())
            .map(|message| message.text().to_owned())
            .collect::<Vec<_>>(),
        ["Produced while the broker was behind"]
    );
    Ok(())
}

/// A follow-up sent to a child from the editor opens a host-made exchange that history lists,
/// the `/undo` picker included, so its prompt names the follow-up and the child it went to.
#[tokio::test]
async fn a_manual_followup_names_its_admission_exchange() -> Result<()> {
    use forge_buffer::{
        identity::{DocumentId, ViewId},
        width::WidthProfile,
    };

    let repository = repository();
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(repository.path(), data.path(), false);
    let first = admit_child_fixture(&mut broker, "followup-name")?;
    let owner = crate::provider::ThreadOwner::new(
        broker.session.id.clone().into(),
        forge_provider_api::agent::AgentId::new(first.agent.id.clone()).unwrap(),
    )
    .expect("registered session and agent identities are nonempty");
    let mut event = Vec::new();
    broker
        .observe_child_fixture(
            owner.clone(),
            &first.task.id,
            child_event(
                &child_address(&broker, &owner, &first.task.id),
                crate::provider::TurnEvent::Started(forge_provider_api::turn::TurnStarted::new(0)),
            ),
            &mut event,
        )
        .await?;
    retain_fixture_child_failure(&mut broker, &owner, &first.task.id, &mut event).await?;
    broker
        .complete_managed_agent(
            owner,
            first.task.id.clone(),
            Err(anyhow::anyhow!("provider failed")),
            Vec::new(),
            None,
            &mut event,
        )
        .await?;

    let document = DocumentId("manual-child-followup".into());
    {
        broker.presentation.lock().unwrap().open_with_history(
            &broker.store,
            document.clone(),
            ViewId("manual-child-view".into()),
            WidthProfile::default(),
        )?;
    }
    event.clear();
    // The admission is recorded before the child launches, so its outcome does not matter here.
    let _ = broker
        .handle_agent_request(
            crate::agent::AgentRequest {
                selection: None,
                operation_id: "manual-followup".into(),
                source: crate::agent::AgentSource::User,
                operation: crate::agent::AgentOperation::Followup {
                    target: first.agent.id.clone(),
                    message: "Check the edge case".into(),
                },
            },
            None,
            &mut event,
        )
        .await;
    let exchanges = broker.store.list_exchange(&broker.session.id)?;
    let expected = format!(
        "Follow-up to child {}: Check the edge case",
        first.agent.label()
    );
    let admission = exchanges
        .iter()
        .find(|exchange| exchange.prompt == expected)
        .context("manual follow-up was not named in history")?;
    {
        let snapshot = broker.presentation.lock().unwrap().snapshot(&document)?;
        assert!(
            snapshot.block.iter().any(|block| {
                block.metadata.transcript_exchange.as_deref() == Some(admission.id.as_str())
            }),
            "the new admission was missing from the already-open transcript"
        );
        assert!(event.iter().any(|event| event.event == "document_changed"));
    }
    Ok(())
}

/// Managed children inherit the active Plan task's temporary read and write roots, keeping
/// write-capable children fenced to the planning directory and allowing read-only children to read
/// it even under Workspace read scope.
#[tokio::test]
async fn managed_children_inherit_active_plan_access_roots() -> Result<()> {
    let repository = repository();
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(repository.path(), data.path(), false);
    broker.session.access.read_access = crate::session::DirectoryScope::Workspace;
    broker.session.access.write_access = crate::session::WriteScope::Workspace;
    let mut task = broker.observer.prepare_plan_task(
        super::super::plan_entry::PlanTaskRequest::New {
            objective: "Plan with subagents".into(),
        },
        1,
    )?;
    let plan_id = match &task.workflow {
        crate::task::WorkflowSnapshot::Plan { plan } => plan.artifact.id.clone(),
        _ => anyhow::bail!("expected Plan workflow"),
    };
    task.edit(|draft| {
        draft
            .entry
            .as_mut()
            .context("new plan task has entry")?
            .delivery = crate::task::TaskInputDelivery::Accepted;
        Ok(())
    })?;
    broker.task_controller.change(
        &mut broker.store,
        None,
        crate::task::TaskChange::Install(Box::new(task)),
        2,
    )?;
    let authoring = crate::plan::PlanAuthoringScope::new(
        broker.plan_file.clone(),
        broker.session.id.clone(),
        plan_id,
        broker.session.access.write_access,
        None,
    );
    let expected_dir = authoring.directory().to_string_lossy().into_owned();
    let expected_baseline = authoring
        .readable_directory()
        .to_string_lossy()
        .into_owned();
    assert_eq!(broker.child_access_mode()?, PromptMode::Plan);

    let root = broker.provider_request(
        ProviderInput::from_user_text(String::new()),
        broker.child_access_mode()?,
    )?;
    assert_eq!(
        root.access
            .effective_write_roots
            .as_deref()
            .map(Vec::as_slice),
        Some(&[expected_dir.clone()][..])
    );
    assert_eq!(
        root.access
            .effective_read_roots
            .as_deref()
            .map(Vec::as_slice),
        Some(&[expected_dir.clone(), expected_baseline.clone()][..])
    );

    let writer = admit_child_fixture(&mut broker, "plan-writer")?;
    let mut reader = admit_child_fixture(&mut broker, "plan-reader")?;
    reader
        .agent
        .selection
        .as_mut()
        .context("child selection missing")?
        .access
        .write_access = crate::session::WriteScope::Off;

    let child_task = |id: &str| forge_provider_api::forge::AgentTask {
        sent_at_ms: None,
        builtin_prompt: None,
        task_id: id.into(),
        from: forge_provider_api::forge::ROOT_AGENT_PATH.into(),
        text: "inspect".into(),
        messages: Vec::new(),
    };
    let writer_request =
        broker
            .agent_provider_factory
            .request(&root, &writer, child_task("writer-task"))?;
    assert_eq!(
        writer_request.access.write_access,
        crate::session::WriteScope::Workspace
    );
    assert_eq!(
        writer_request
            .access
            .writable_roots(&broker.session.workspace),
        vec![expected_dir.clone()]
    );
    assert_eq!(
        writer_request
            .access
            .effective_read_roots
            .as_deref()
            .map(Vec::as_slice),
        Some(&[expected_dir.clone(), expected_baseline.clone()][..])
    );

    let reader_request =
        broker
            .agent_provider_factory
            .request(&root, &reader, child_task("reader-task"))?;
    assert_eq!(
        reader_request.access.write_access,
        crate::session::WriteScope::Off
    );
    assert!(
        reader_request
            .access
            .writable_roots(&broker.session.workspace)
            .is_empty()
    );
    assert_eq!(
        reader_request
            .access
            .effective_read_roots
            .as_deref()
            .map(Vec::as_slice),
        Some(&[expected_dir, expected_baseline][..])
    );
    Ok(())
}
