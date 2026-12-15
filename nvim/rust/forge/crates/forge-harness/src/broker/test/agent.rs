use super::super::{
    ApprovalMode, Exchange, ExchangeAdmission, ExchangeState, HarnessBroker, PromptMode,
    ProviderEvent, ProviderInput,
};
use super::test_support::{
    admit_child_fixture, child_address, child_completed, child_event, completed_message,
    fixture_broker, repository,
};
use crate::error::{Context, Result};
use uuid::Uuid;

/// Only the owner connection can reject redundant SQL updates. Replay the exact host
/// cancellation after the interrupt commit to catch a duplicate terminal publication.
#[tokio::test]
async fn child_approval_preserves_native_turn_and_deduplicates_delayed_cancellation() -> Result<()>
{
    use crate::permissions::matcher::{PermissionRequest, PermissionTarget};
    let repository = repository();
    let data = tempfile::tempdir()?;
    let mut broker = fixture_broker(repository.path(), data.path());
    let first = admit_child_fixture(&mut broker, "first")?;
    let sibling = admit_child_fixture(&mut broker, "sibling")?;
    let mut events = Vec::new();
    let mut approvals = Vec::new();
    for child in [&first, &sibling] {
        let owner = child.owner().clone();
        let address = child_address(&broker, &owner, &child.task.id);
        broker
            .observe_child_fixture(
                owner.clone(),
                &child.task.id,
                child_event(
                    &address,
                    crate::provider::TurnEvent::Started(
                        forge_provider_api::turn::TurnStarted::new(0),
                    ),
                ),
                &mut events,
            )
            .await?;
        let permission = broker.permission_coordinator.clone();
        let (sink, mut stream) = crate::provider::events::channel(address.scope.clone());
        let waiter = tokio::spawn(async move {
            permission
                .authorize(
                    ApprovalMode::Ask,
                    PermissionRequest {
                        id: "approval".into(),
                        provider: forge_provider_api::ProviderId::new("fixture").unwrap(),
                        subject: forge_provider_api::permissions::PermissionSubject::Unattached,
                        reason: None,
                        target_list: vec![PermissionTarget::Tool {
                            target: "probe_task".into(),
                        }],
                    },
                    Some(address),
                    Some(&sink),
                )
                .await
        });

        // Guard even a write that would leave the turn's serialized value unchanged.
        let requested = stream.recv().await?.context("approval missing")?;
        crate::storage::test::execute_fixture_sql(
            &broker.store,
            "CREATE TEMP TRIGGER freeze_child_approval_turn BEFORE UPDATE ON turn
             BEGIN SELECT RAISE(ABORT,'managed approval rewrote child turn history'); END;",
        )?;
        broker
            .observe_child_fixture(owner, &child.task.id, requested, &mut events)
            .await?;
        crate::storage::test::execute_fixture_sql(
            &broker.store,
            "DROP TRIGGER freeze_child_approval_turn",
        )?;
        approvals.push((waiter, stream));
    }

    // Re-deliver the cancellation that the interrupt already committed synchronously.
    broker
        .interrupt_managed_agent(
            &first.agent.id,
            crate::agent::AgentSource::User,
            &mut events,
        )
        .await?;
    let (waiter, mut stream) = approvals.remove(0);
    assert_eq!(
        waiter.await??,
        crate::provider::approval::ApprovalResolution::Cancel
    );
    assert!(!approvals[0].0.is_finished());
    assert_eq!(broker.permission_coordinator.pending_list()?.len(), 1);
    let execution_owner = broker.managed_execution_owner(first.owner());
    #[derive(serde::Deserialize)]
    #[serde(tag = "kind", content = "data", rename_all = "snake_case")]
    enum ApprovalNotice {
        ApprovalCancelled {
            execution_owner: ChildOwner,
        },
        #[serde(other)]
        Other,
    }
    #[derive(serde::Deserialize)]
    struct ChildOwner {
        agent_id: String,
    }
    let cancellations=events.iter().filter(|event| matches!(
        event.decode_payload::<ApprovalNotice>(),
        Ok(ApprovalNotice::ApprovalCancelled{execution_owner:ref owner}) if owner.agent_id == execution_owner.agent_id().as_str()
    )).count();
    assert_eq!(cancellations, 1);
    let exact = stream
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
        crate::error::bail!("expected the original approval cancellation");
    };
    let retained = broker
        .store
        .load_exchange(&first.task.id)?
        .context("stopped child missing")?;
    use crate::provider::PermissionApprovalEvent::Cancelled;
    let ([Cancelled(saved)], Cancelled(original)) =
        (retained.approval_resolution.as_slice(), terminal)
    else {
        crate::error::bail!("expected exactly the committed child approval cancellation")
    };
    assert_eq!(saved, original);
    events.clear();
    broker
        .observe_child_fixture(first.owner().clone(), &first.task.id, exact, &mut events)
        .await?;
    assert!(
        events.is_empty(),
        "the delayed cancellation was published twice"
    );

    // The native callback can retire before a live provider reports failure. Keep
    // the coordinator waiter pending here to exercise cancellation at settlement.
    let owner = sibling.owner().clone();
    let address = child_address(&broker, &owner, &sibling.task.id);
    broker
        .observe_child_fixture(
            owner.clone(),
            &sibling.task.id,
            child_completed(&address, crate::turn::TurnOutcome::Interrupted, 100),
            &mut events,
        )
        .await?;
    broker
        .complete_managed_agent(
            owner,
            sibling.task.id,
            Err(crate::error::HarnessError::Rejected(
                "provider failed".to_owned(),
            )),
            Vec::new(),
            None,
            &mut events,
        )
        .await?;
    assert_eq!(
        approvals.remove(0).0.await??,
        crate::provider::approval::ApprovalResolution::Cancel
    );
    assert!(broker.permission_coordinator.pending_list()?.is_empty());
    Ok(())
}

/// Supply a foreign thread and an obsolete task directly to ingestion. A live provider
/// binding rejects these addresses before the broker can check assignment ownership.
#[tokio::test]
async fn replayed_child_messages_cannot_reach_a_sibling() -> Result<()> {
    let repository = repository();
    let data = tempfile::tempdir()?;
    let mut broker = fixture_broker(repository.path(), data.path());
    let (_, first, sibling) = running_siblings(&mut broker).await?;
    let mut event = Vec::new();
    let owner = first.owner().clone();
    let mut update = completed_message(
        &child_address(&broker, &owner, &first.task.id),
        "thought",
        crate::provider::TestMessageContent::Commentary,
        "First child thought",
    );
    for _ in 0..2 {
        broker
            .observe_child_fixture(owner.clone(), &first.task.id, update.clone(), &mut event)
            .await?;
    }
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
    let other = broker
        .store
        .load_exchange(&sibling.task.id)?
        .context("sibling exchange")?;
    assert!(other.turn[0].messages().is_empty());
    let mut foreign = update.remove(0);
    let ProviderEvent::Item { thread_id, .. } = &mut foreign else {
        crate::error::bail!("expected a child item");
    };
    *thread_id = broker.managed_execution_owner(sibling.owner()).thread_id();
    assert!(
        broker
            .observe_child_fixture(owner.clone(), &first.task.id, foreign, &mut event)
            .await
            .is_err()
    );
    Ok(())
}

#[tokio::test]
async fn rejected_child_steering_preserves_the_message_in_the_inbox() -> Result<()> {
    let repository = repository();
    let data = tempfile::tempdir()?;
    let mut broker = fixture_broker(repository.path(), data.path());
    let (_, first, _) = running_siblings(&mut broker).await?;
    let mut event = Vec::new();
    let routing_fixture = crate::provider::test_support::ProviderTestSession::from_native(
        idle_child_provider().with_steering(|_| async {
            Err(crate::provider::ProviderError::failure(
                forge_provider_api::ProviderOperation::TurnStart,
                forge_provider_api::ProviderFailureKind::Rejected,
            ))
        }),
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
    assert!(
        matches!(message, crate::agent::AgentReply::Message(message) if message.delivery == crate::agent::MessageDelivery::Queued)
    );
    assert_eq!(
        broker.agent_coordinator.resolve(&first.agent.id)?.inbox[0]
            .message
            .as_str(),
        "Retain after rejected steering"
    );
    Ok(())
}

#[tokio::test]
async fn late_child_failure_keeps_the_first_result_and_preserves_the_followup() -> Result<()> {
    let repository = repository();
    let data = tempfile::tempdir()?;
    let mut broker = fixture_broker(repository.path(), data.path());
    let (mut parent, first, _) = running_siblings(&mut broker).await?;
    let owner = first.owner().clone();
    let mut event = Vec::new();
    let update = completed_message(
        &child_address(&broker, &owner, &first.task.id),
        "final",
        crate::provider::TestMessageContent::Response,
        "Child final response",
    );
    broker
        .observe_child_fixture(owner.clone(), &first.task.id, update, &mut event)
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
            Err(crate::error::HarnessError::Rejected(
                "provider failed".to_owned(),
            )),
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
    start_child(&mut broker, &next).await?;
    let update = completed_message(
        &child_address(&broker, &owner, &next.task.id),
        "next-thought",
        crate::provider::TestMessageContent::Commentary,
        "New task thought",
    );
    broker
        .observe_child_fixture(owner.clone(), &next.task.id, update, &mut event)
        .await?;
    assert_eq!(
        broker.store.load_exchange(&next.task.id)?.unwrap().turn[0].messages()[0].text(),
        "New task thought"
    );
    let saved_next = broker.store.load_exchange(&next.task.id)?.unwrap();
    let update = completed_message(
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
            Err(crate::error::HarnessError::Rejected(
                "duplicate failure".to_owned(),
            )),
            Vec::new(),
            None,
            &mut event,
        )
        .await?;
    assert_eq!(
        broker.store.load_exchange(&next.task.id)?.unwrap(),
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

async fn running_siblings(
    broker: &mut HarnessBroker,
) -> Result<(Exchange, crate::agent::AgentWork, crate::agent::AgentWork)> {
    let mut parent = Exchange::agent_admission(&broker.session.id, 1, "Admission".into(), 100);
    broker
        .store
        .save_allocated_exchange_opening(&mut parent, None, None)?;
    let mut admit = |name| -> Result<crate::agent::AgentWork> {
        let admitted = super::test_support::reserve_child(broker, &parent, name)?;
        let task = broker
            .store
            .admit_agent_task(&admitted.agent, &admitted.task, &parent)?;
        parent.append_agent_task(&task)?;
        let admitted = match admitted.commit(task)? {
            crate::agent::AgentCommit::Admitted(work)
            | crate::agent::AgentCommit::Existing(work) => work,
        };
        broker.agent_registry.insert(admitted.agent.clone());
        Ok(admitted)
    };
    let first = admit("first")?;
    let sibling = admit("sibling")?;
    start_child(broker, &first).await?;
    start_child(broker, &sibling).await?;
    Ok((parent, first, sibling))
}

async fn start_child(broker: &mut HarnessBroker, child: &crate::agent::AgentWork) -> Result<()> {
    let owner = child.owner();
    let update = child_event(
        &child_address(broker, owner, &child.task.id),
        crate::provider::TurnEvent::Started(forge_provider_api::turn::TurnStarted::new(0)),
    );
    broker
        .observe_child_fixture(owner.clone(), &child.task.id, update, &mut Vec::new())
        .await
}

/// Supply a bridge for cleanup or rejected steering after the original native turn is gone.
fn idle_child_provider() -> std::sync::Arc<forge_test::provider::EventFixtureProvider> {
    let catalog = forge_test::provider::catalog();
    let descriptor = catalog
        .descriptor(&catalog.nonselectable_id().unwrap())
        .unwrap();
    forge_test::provider::held_provider(descriptor).0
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
                provider: forge_test::provider::catalog()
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
        _ => crate::error::bail!("fixture admits only spawns and follow-ups"),
    };
    let work = match broker.commit_agent_reservation(
        parent,
        admission,
        crate::storage::SqliteStore::admit_agent_with_history,
    )? {
        crate::agent::AgentCommit::Admitted(work) => work,
        crate::agent::AgentCommit::Existing(_) => {
            crate::error::bail!("fixture reused a child admission")
        }
    };
    broker.agent_registry.insert(work.agent.clone());
    Ok(work)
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
    let mut broker = fixture_broker(repository.path(), data.path());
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
        forge_protocol::message::Request::new(
            9,
            "session.active.prompt.submit",
            crate::broker::PromptParameters {
                text: "Inspect the sources",
            },
        )?,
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
            Err(crate::error::HarnessError::Rejected(
                "provider failed".to_owned(),
            )),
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

/// Inject the retained cleanup obligations directly. Native shutdown caches a terminal
/// failure, so a provider cannot independently script the broker's next cleanup result.
#[tokio::test]
async fn interrupt_all_retries_every_child_cleanup_after_one_fails() -> Result<()> {
    let repository = repository();
    let data = tempfile::tempdir()?;
    let mut broker = fixture_broker(repository.path(), data.path());
    let mut event = Vec::new();
    child_with_cleanup_obligation(&mut broker, "cleanup-first", &mut event).await?;
    child_with_cleanup_obligation(&mut broker, "cleanup-second", &mut event).await?;
    let ordered = broker
        .agent_coordinator
        .snapshot(None)
        .into_iter()
        .map(|(agent, _)| agent.id)
        .collect::<Vec<_>>();
    let failing = crate::provider::test_support::ProviderTestSession::from_native(
        idle_child_provider().with_shutdown(|| async {
            Err(crate::provider::ProviderError::failure(
                forge_provider_api::ProviderOperation::ThreadClose,
                forge_provider_api::ProviderFailureKind::Transport,
            ))
        }),
    )?;
    let succeeding =
        crate::provider::test_support::ProviderTestSession::from_native(idle_child_provider())?;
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
        "an adapter shutdown failure remains retryable"
    );
    assert!(
        broker.agent_coordinator.cleanup_task(&ordered[1]).is_none(),
        "a later child's cleanup runs after an earlier one fails"
    );
    assert_eq!(
        broker.agent_coordinator.resolve(&ordered[1])?.state,
        crate::agent::AgentState::Ready
    );
    // Cleanup diagnostics do not replace either assignment's original failure.
    let collected = broker.store.list_agent_task(&broker.session.id)?;
    for agent_id in &ordered {
        let task = collected
            .iter()
            .find(|task| task.agent_id == *agent_id)
            .context("collected child task retained")?;
        assert_eq!(task.error.as_deref(), Some("provider failed"));
        assert_eq!(task.state, ExchangeState::Failed);
    }
    let exchange = collected
        .iter()
        .find(|task| task.agent_id == ordered[1])
        .context("second child task retained")?;
    assert_eq!(
        broker
            .store
            .load_exchange(&exchange.id)?
            .context("collected child exchange retained")?
            .finalization_error,
        None
    );
    Ok(())
}
/// Exercise rollback of correlated host edits on the writer connection that owns the close.
#[tokio::test]
async fn managed_child_cleanup_commits_addressed_settlement_and_file_effects() -> Result<()> {
    use forge_provider_api::{InspectableArguments, ItemEvent, ItemId, ItemStart, ToolDescriptor};

    let workspace = repository();
    let data = tempfile::tempdir()?;
    let mut broker = fixture_broker(workspace.path(), data.path());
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
                        arguments: InspectableArguments::absent(),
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
    assert!(
        crate::broker::display_error_chain(&rejection)
            .contains("managed agent completion rejected")
    );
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

/// The mock provider cannot invalidate an existing checkpoint at a compaction boundary.
#[test]
fn child_fork_selection_disqualifies_a_checkpoint_after_compaction() -> Result<()> {
    let workspace = repository();
    let data = tempfile::tempdir()?;
    let mut broker = fixture_broker(workspace.path(), data.path());
    broker.capability.native_fork = true;
    broker.capability.conversation_rewind_stops_at_compaction = true;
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
    assert!(broker.settled_agent_fork_point()?.is_none());
    connection.execute(
        "UPDATE turn SET provider_boundary_id = 'first-checkpoint' WHERE id = 1",
        [],
    )?;
    let point = broker
        .settled_agent_fork_point()?
        .context("missing checkpoint")?;
    assert_eq!(point.checkpoint_id, "first-checkpoint");
    assert_eq!(point.provider_session_id.as_str(), "source-thread");
    connection.execute(
        "INSERT INTO compaction (session_id, item_id, provider_thread_id, provider_operation_id,
             display_at_ms, observed_at_ms, result_json, state, manual, turn_restarted)
         VALUES (?1, 'compact', 'source-thread', 'compact', 200, 200, '{}', 1, 0, 0)",
        [&broker.session.id],
    )?;
    assert!(broker.settled_agent_fork_point()?.is_none());
    Ok(())
}

/// Replay events already queued when Stop closed the native binding. A live adapter
/// can no longer send this backlog once the broker commits cancellation.
#[tokio::test]
async fn cancelled_child_keeps_committed_output_and_drops_late_publications() -> Result<()> {
    let repository = repository();
    let data = tempfile::tempdir()?;
    let mut broker = fixture_broker(repository.path(), data.path());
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
            completed_message(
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
            completed_message(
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
            Err(crate::error::HarnessError::Rejected(
                "interrupted".to_owned(),
            )),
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
