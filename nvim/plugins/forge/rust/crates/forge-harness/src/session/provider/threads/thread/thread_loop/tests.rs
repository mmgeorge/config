use super::*;
use crate::session::provider::threads::{CommittedMutation, MutationAdmission, SettlementCell, TurnMutationId, TurnMutationKind};

use crate::error::Context;
use crate::session::provider::{PromptMode, ProviderInput, ProviderLaunch, ProviderRequest};

mod stop_and_steering;

const BACKGROUND_SESSION: &str = "background-session";

/// Durable commit evidence repairs a lost acknowledgement without repeating mutation.
#[test]
fn terminal_record_reconciles_an_uncertain_update_once()
-> crate::error::Result<()> {
    let cell = Arc::new(SettlementCell::default());
    let id = TurnMutationId {
        batch_revision: 1,
        kind: TurnMutationKind::GoalEvidence,
        ordinal: 0,
    };
    let MutationAdmission::Apply(mut guard) = cell.reserve_mutation(id)? else {
        panic!("new mutation")
    };
    guard.begin_mutation();
    drop(guard);
    assert!(cell.reserve_mutation(id).is_err());
    cell.reconcile_mutation(id, None)?;
    let MutationAdmission::Apply(mut guard) = cell.reserve_mutation(id)? else {
        panic!("rolled back mutation")
    };
    guard.begin_mutation();
    drop(guard);
    let output = CommittedMutation {
        nodes: Vec::new(),
        events: Vec::new(),
        elicitation: None,
        awaiting_input: false,
        editor_updated: false,
        plan_document: None,
        plan_record: None,
    };
    cell.reconcile_mutation(id, Some(output.clone()))?;
    cell.reconcile_mutation(id, Some(output.clone()))?;
    assert!(matches!(
        cell.reserve_mutation(id)?,
        MutationAdmission::Applied(_)
    ));
    assert!(!cell.mutation_published(id)?);
    cell.acknowledge_mutation(id)?;
    cell.reconcile_mutation(id, Some(output))?;
    assert!(cell.mutation_published(id)?);
    Ok(())
}

/// Losing the provider after Stop aborts a start must still release the waiting caller.
#[tokio::test]
async fn stop_before_handoff_finishes_when_the_provider_disconnects() -> crate::error::Result<()> {
    let directory = tempfile::tempdir()?;
    let TestTurn { mut thread_loop, mut commands, .. } = TestTurn::new(directory.path())?;
    let turn = thread_loop.invocation.as_ref().context("turn was not admitted")?;
    let scope = turn.scope.clone();
    let task = turn.start.task.clone();
    let (reply, response) = oneshot::channel();
    thread_loop.command(Command::CancelExchange {
        scope: scope.clone(),
        input: forge_provider_api::operations::InterruptInput::Retain,
        progress: None,
        reply,
    });
    // Let the cancelled task exit without polling the normal submission branch.
    while !task.is_finished() {
        tokio::task::yield_now().await;
    }
    thread_loop.begin_binding_loss();
    assert!(thread_loop.submissions.is_empty());
    loop {
        let command = commands.recv().await.context("lost the Stop result")?;
        let stopped = matches!(command, Command::CancellationFinished { .. });
        thread_loop.command(command);
        if stopped {
            break;
        }
    }
    assert_eq!(response.await??.fence.as_ref(), &scope);
    Ok(())
}

/// Release Stop only after the terminal event reaches the session queue.
#[tokio::test]
async fn stopped_exchange_releases_after_terminal_event_is_queued() -> crate::error::Result<()> {
    for reject_output in [false, true] {
        let directory = tempfile::tempdir()?;
        let TestTurn { mut thread_loop, output, .. } = TestTurn::new(directory.path())?;
        thread_loop.submissions.abort_all();
        let start = thread_loop.submissions.join_next_with_id().await.context("missing start")?;
        assert!(matches!(&start, Err(error) if error.is_cancelled()));
        thread_loop.apply_submission(start);
        let turn = thread_loop.invocation.as_mut().context("turn was not admitted")?;
        let scope = turn.scope.clone();
        let submission = turn.start.input.submission.receipt_id().clone();
        let attempt = turn.start.input.attempt_id.clone();
        turn.callbacks = CallbackCollection::Settled;
        thread_loop.ledger.record_send(&scope, &submission, &attempt, SendState::Accepted)?;
        thread_loop.ledger.started(&scope, &scope.thread_id, &scope.turn_id)?;
        let completed = crate::session::provider::test_support::completed_turn(
            scope.clone(),
            forge_provider_api::TurnResult::new(
                forge_provider_api::turn::TurnOutcome::Completed {
                    stop_reason: forge_provider_api::turn::TurnEndReason::Normal,
                },
                1,
                None,
                vec![forge_provider_api::CoveredInput::new(submission, attempt)],
                vec![],
                None,
            )?,
        )?;
        let (admitted, admission) = oneshot::channel();
        let (reply, mut released) = oneshot::channel();
        thread_loop.command(Command::AbandonExchange {
            exchange: scope.exchange_id.clone(),
            admitted,
            reply,
        });
        admission.await??;
        let event = crate::session::provider::test_support::native_event(
            scope.clone(),
            NativeEvent::Turn {
                thread_id: scope.thread_id.clone(),
                turn_id: scope.turn_id.clone(),
                event: TurnEvent::Completed(completed),
            },
        );
        thread_loop.record_turn_event(&event)?;
        thread_loop.apply_root_event(event);
        assert!(matches!(released.try_recv(), Err(oneshot::error::TryRecvError::Empty)));

        let events = Arc::clone(&thread_loop.session_events);
        if reject_output {
            events.close();
        }
        let worker = tokio::spawn(forward_output(output, Arc::clone(&events)));
        let release = released.await?;
        if reject_output {
            assert!(matches!(release, Err(ProviderError::Execution(_))));
        } else {
            release?;
            let events = events.drain()?;
            let [QueueItem::Event(HarnessEvent::Native { event, .. })] = events.as_slice()
            else {
                crate::error::bail!("the stopped exchange's terminal event was not queued");
            };
            assert!(matches!(
                event.as_ref(),
                NativeEvent::Turn { event: TurnEvent::Completed(_), .. }
            ));
        }
        drop(thread_loop);
        assert_eq!(worker.await?.is_err(), reject_output);
    }
    Ok(())
}

/// Native results and confirmed no-start both wait for callback collection and acknowledgment.
#[tokio::test]
async fn native_terminal_waits_for_callback_collection_and_acknowledgment()
-> crate::error::Result<()> {
    for not_started in [false, true] {
        let directory = tempfile::tempdir()?;
        let TestTurn { mut thread_loop, mut output, response, callbacks, .. } =
            TestTurn::new(directory.path())?;
        // Supply the native result directly and collect the unused start before testing steering.
        thread_loop.submissions.abort_all();
        let start = thread_loop.submissions.join_next_with_id().await.context("missing start")?;
        assert!(matches!(&start, Err(error) if error.is_cancelled()));
        thread_loop.apply_submission(start);
        let turn = thread_loop.invocation.as_mut().context("turn was not admitted")?;
        let scope = turn.scope.clone();
        let submission = turn.start.input.submission.receipt_id().clone();
        let attempt = turn.start.input.attempt_id.clone();
        let updates = turn.updates.clone();
        let first = crate::session::provider::TurnAddress {
            scope: scope.clone(),
            thread_id: thread_loop.thread.thread_id(),
            turn_id: scope.turn_id.clone(),
        };
        let completed = if not_started {
            None
        } else {
            Some(crate::session::provider::test_support::completed_turn(
                scope.clone(),
                forge_provider_api::TurnResult::new(
                    forge_provider_api::turn::TurnOutcome::Completed {
                        stop_reason: forge_provider_api::turn::TurnEndReason::Normal,
                    },
                    1,
                    None,
                    vec![forge_provider_api::CoveredInput::new(
                        submission.clone(),
                        attempt.clone(),
                    )],
                    vec![],
                    None,
                )?,
            )?)
        };
        let ledger = &mut thread_loop.ledger;
        ledger.record_send(&scope, &submission, &attempt, SendState::Accepted)?;
        if let Some(completed) = &completed {
            ledger.started(&scope, &first.thread_id, &first.turn_id)?;
            ledger.completed(&scope, &first.thread_id, &first.turn_id, completed.clone())?;
        } else {
            assert!(ledger.cancel_unstarted(&scope)?);
        }
        turn.terminal = Some(completed.ok_or(ProviderError::Cancelled));
        turn.revision = 1;
        thread_loop.settle(&scope.turn_id);
        assert!(
            output.try_recv().is_err(),
            "terminal bypassed provider settlement"
        );
        updates.record(TurnReport {
            plan_submit: Some(crate::session::provider::PlanSubmitRequest {
                reason: None,
                plan_id: "garden-schedule".into(),
                expected_version: 1,
                authoring_snapshot: None,
                resolution_remaining: None,
            }),
            ..Default::default()
        })?;
        thread_loop.invocation.as_mut().unwrap().callbacks = CallbackCollection::Collecting;
        assert!(
            output.try_recv().is_err(),
            "native settlement bypassed host-owned collection"
        );
        let cancellation = cancelled_approval(&scope, "pruning")?;
        callbacks.send_host(cancellation.clone()).context("could not queue approval")?;
        thread_loop.command(Command::CallbacksCollected {
            scope: scope.clone(),
            result: Ok(()),
        });
        assert!(output.try_recv().is_err(), "the last approval must precede the reply");

        // Later events must not prolong the wait for the prefix already in the stream.
        callbacks.send_host(cancelled_approval(&scope, "harvest")?).context("could not queue later event")?;
        let queued = thread_loop.events.try_recv().context("missing queued approval")?;
        thread_loop.handle_event(queued).await;
        assert!(matches!(
            output.try_recv().context("missing approval event")?,
            ThreadOutput::Event {
                sink: Some(_), event: QueueItem::Event(HarnessEvent::Host { event, .. })
            } if event == cancellation
        ));
        let ThreadOutput::Reply { reply, result } = output
            .try_recv()
            .context("collected invocation did not enqueue its terminal result")?
        else {
            crate::error::bail!("collection enqueued an unexpected output");
        };
        assert!(reply.send(*result).is_ok());
        let PromptReply::Ready { report, revision, batches } = response.await?? else {
            crate::error::bail!("expected the completed native result");
        };
        assert_eq!(
            matches!(report.outcome, Err(ProviderError::Cancelled)),
            not_started
        );
        assert_eq!(
            batches[0]
                .report()
                .plan_submit
                .as_ref()
                .unwrap()
                .plan_id,
            "garden-schedule"
        );
        assert!(crate::session::provider::TurnUpdate::merge_reports(&updates.snapshot()?.1).is_some());

        let mut request = request(&thread_loop.thread, directory.path());
        let store = crate::session::provider::submission::SubmissionStore::open(directory.path())?;
        let receipt = store.prepare(&request, thread_loop.provider.descriptor().kind.clone())?;
        request.submission = Some(receipt.clone());
        let (sink, _events) = crate::session::provider::events::channel(scope.clone());
        let (reply, mut stale) = oneshot::channel();
        thread_loop.command(Command::StartTurn {
            prompt: Box::new(ProviderPrompt::new(request)),
            scope: scope.clone(),
            sink,
            prior_revision: Some(SettlementRevision {
                updates_revision: revision.updates_revision + 1,
                ..revision.clone()
            }),
            abandoned: Arc::default(),
            reply,
        });
        let PromptReply::Stale(turn) =
            stale.try_recv().context("stale prompt requires an immediate reply")??
        else {
            crate::error::bail!("prompt reused a different revision's updates");
        };
        assert!(Arc::ptr_eq(turn.request.submission.as_ref().unwrap(), &receipt));
        assert!(crate::session::provider::TurnUpdate::merge_reports(&updates.snapshot()?.1).is_some());

        let (reply, committed) = oneshot::channel();
        thread_loop.command(Command::AcknowledgeSettlement {
            revision: revision.clone(),
            reply,
        });
        committed.await??;
        assert!(crate::session::provider::TurnUpdate::merge_reports(&updates.snapshot()?.1).is_none());
        let mut wrong_exchange = scope.clone();
        wrong_exchange.exchange_id = "another-exchange".into();
        for (scope, nonce, committed) in [
            (scope.clone(), revision.nonce, true),
            (scope.clone(), 0, false),
            (wrong_exchange, revision.nonce, false),
        ] {
            let (reply, retried) = oneshot::channel();
            thread_loop.command(Command::AcknowledgeSettlement {
                revision: SettlementRevision {
                    scope,
                    nonce,
                    ..revision.clone()
                },
                reply,
            });
            if committed {
                retried.await??;
            } else {
                assert!(matches!(retried.await?, Err(SettlementError::Stale)));
            }
        }
        let (reply, response) = oneshot::channel();
        thread_loop.command(Command::Steer {
            scope: scope.clone(),
            submission: receipt,
            editor_ready: None,
            reply,
        });
        let response = response.await?;
        let Err(ProviderError::InputNotConsumed(Some(cause))) = response else {
            panic!("collected thread admitted stale steering: {response:?}");
        };
        assert!(
            matches!(cause.as_ref(), ProviderError::Failure { failure, .. }
        if failure.operation() == forge_provider_api::ProviderOperation::TurnSteer
            && failure.kind() == forge_provider_api::ProviderErrorKind::Rejected
            && failure.phase() == forge_provider_api::ProviderPhase::Admission
            && failure.disposition() == forge_provider_api::FailureDisposition::Unchanged)
        );
        assert!(
            thread_loop.submissions.is_empty(),
            "stale steer reached the provider"
        );
    }
    Ok(())
}

fn cancelled_approval(
    scope: &InvocationScope,
    request_id: &str,
) -> crate::error::Result<crate::session::provider::HostEvent> {
    use crate::session::provider::{
        ApprovalCancellationReason, ApprovalRequestId, ApprovalScope, ApprovalSource, HostEvent,
        PermissionApprovalCancellation, PermissionApprovalEvent,
    };
    Ok(HostEvent::PermissionApproval {
        approval_source: ApprovalSource::Managed,
        event: PermissionApprovalEvent::Cancelled(PermissionApprovalCancellation {
            request_id: ApprovalRequestId::new(request_id)?,
            scope: ApprovalScope::Turn {
                thread_id: scope.thread_id.clone(),
                turn_id: scope.turn_id.clone(),
            },
            reason: ApprovalCancellationReason::RequesterGone,
            cancelled_at_ms: 9,
        }),
    })
}

/// Admit a real prompt on the current thread before the provider task can run.
struct TestTurn {
    thread_loop: ThreadLoop,
    callbacks: HarnessEventSink,
    commands: mpsc::Receiver<Command>,
    output: mpsc::Receiver<ThreadOutput>,
    response: oneshot::Receiver<Result<PromptReply, ProviderError>>,
}

impl TestTurn {
    fn new(directory: &std::path::Path) -> crate::error::Result<Self> {
        let trace = Arc::new(crate::trace::open(directory)?);
        let registry = forge_provider_api::registry::ProviderInstanceRegistry::from(
            forge_provider_fixtures::catalog(),
        );
        let provider: Arc<Provider> = Provider::acquire(
            &registry,
            forge_provider_api::registry::ProviderPurpose::Session,
            ProviderLaunch {
                kind: forge_provider_fixtures::catalog()
                    .nonselectable_id()
                    .expect("registry supplies a nonselectable fixture identity"),
                command: Vec::new(),
            },
            crate::session::provider::approval::Approvals::load(
                directory.join("permissions.toml"),
                directory,
            )?,
            directory.into(),
            directory,
        )?;
        let thread = ThreadIdentity::root("idle-host-updates");
        let events = Arc::new(EventQueue::default());
        let scope = InvocationScope::new(thread.clone(), "exchange");
        let (callbacks, stream) = crate::session::provider::events::channel(scope.clone());
        let (commands, receive) = mpsc::channel(forge_protocol::MAX_PENDING_FRAMES);
        let (mut thread_loop, output) = ThreadLoop::new(
            thread.clone(),
            provider,
            trace,
            events,
            commands,
            stream,
            Default::default(),
        );
        let (sink, _events) = crate::session::provider::events::channel(scope.clone());
        let mut request = request(&thread, directory);
        let store = crate::session::provider::submission::SubmissionStore::open(directory)?;
        request.submission = Some(store.prepare(&request, thread_loop.provider.descriptor().kind.clone())?);
        let (reply, response) = oneshot::channel();
        thread_loop.command(Command::StartTurn {
            prompt: Box::new(ProviderPrompt::new(request)),
            scope,
            sink,
            prior_revision: None,
            abandoned: Arc::default(),
            reply,
        });
        Ok(Self { thread_loop, callbacks, commands: receive, output, response })
    }
}

/// Build the request for a root or background thread.
fn request(thread: &ThreadIdentity, directory: &std::path::Path) -> ProviderRequest {
    ProviderRequest {
        send_tracker: Default::default(),
        harness_session_id: thread.session_id().to_string(),
        workspace: directory.to_string_lossy().into_owned(),
        input: ProviderInput::from_user_text("inspect"),
        mode: if thread.session_id().as_str() == BACKGROUND_SESSION {
            PromptMode::Background
        } else {
            PromptMode::Chat
        },
        model: "mock".into(),
        effort: "low".into(),
        context_window: None,
        service_tier: Default::default(),
        access: Default::default(),
        approval_mode: crate::session::ApprovalMode::Ask,
        provider_session_id: None,
        submission: None,
        pending_inputs: Default::default(),
        pending_message_ids: Default::default(),
        check_shell: Default::default(),
    }
}
