use super::super::{HarnessBroker, SessionController, prepare_new_session, prompt};
use super::bootstrap::initialize;
use super::owner_fixture::owner_transition_fixture;
use crate::session::SessionStore;
use anyhow::{Context, Result};
use forge_protocol::message::Request;
use serde_json::json;
use std::sync::Arc;
use std::sync::atomic::Ordering;
use std::time::Duration;

#[tokio::test]
async fn idle_stop_discards_queued_drafts() -> Result<()> {
    stop_discards_queued_drafts(StopDrafts::Idle).await
}

#[tokio::test]
async fn active_stop_discards_queued_drafts() -> Result<()> {
    stop_discards_queued_drafts(StopDrafts::Queued).await
}

#[tokio::test]
async fn active_stop_retires_acknowledged_steer_without_an_echo() -> Result<()> {
    stop_discards_queued_drafts(StopDrafts::UnreadSteer).await
}

#[tokio::test]
async fn active_stop_keeps_a_steer_that_echoes_during_interrupt() -> Result<()> {
    stop_discards_queued_drafts(StopDrafts::LateEcho).await
}

#[tokio::test]
async fn active_stop_retires_a_dispatched_steer_without_an_acknowledgment() -> Result<()> {
    stop_discards_queued_drafts(StopDrafts::UnacknowledgedSteer).await
}

#[tokio::test]
async fn committed_question_reply_steers_past_a_paused_followup_without_a_queue_copy() -> Result<()>
{
    question_reply_uses_outbox(false).await
}

#[tokio::test]
async fn stop_preserves_committed_question_reply_for_the_next_native_turn() -> Result<()> {
    question_reply_uses_outbox(true).await
}

async fn question_reply_uses_outbox(stop_before_delivery: bool) -> Result<()> {
    use crate::provider::test_support::{EventFixtureProvider, host_fixture_provider};
    use crate::question::{
        QuestionAction, QuestionAnswer, QuestionCommand, QuestionDraft, QuestionOrigin,
        QuestionRequirement,
    };
    use forge_provider_api::turn::{TurnCompletionReason, TurnOutcome};

    let root = tempfile::tempdir()?;
    crate::checks::configure_fixture(root.path());
    let service = super::bootstrap::service();
    service.open_session(1, initialize(&root, "mock")).await?;
    let registry = service.registry().await?;
    let session = registry.initial_session_id().to_owned();
    let controller = registry.resolve(&session).await?;
    let (started, mut starts) = tokio::sync::mpsc::unbounded_channel();
    let (steered, mut steers) = tokio::sync::mpsc::unbounded_channel();
    let release = Arc::new(tokio::sync::Notify::new());
    let finished = release.clone();
    let coverage = Arc::new(std::sync::Mutex::new(Vec::new()));
    let delivered = coverage.clone();
    let mut descriptor = forge_provider_fixtures::catalog().descriptor(
        &forge_provider_fixtures::catalog()
            .nonselectable_id()
            .unwrap(),
    )?;
    descriptor.capability.native_conversation_rewind = false;
    let provider =
        EventFixtureProvider::new(descriptor, move |request, _, start, mut cancelled| {
            let started = started.clone();
            let finished = finished.clone();
            let delivered = delivered.clone();
            async move {
                start.observed(1).await?;
                let _ = started.send((
                    request.scope.exchange_id.clone(),
                    request.recovered_inputs.clone(),
                ));
                let outcome = tokio::select! {
                    _ = finished.notified() => TurnOutcome::Completed {
                        stop_reason: TurnCompletionReason::Normal,
                    },
                    _ = cancelled.wait_for(|cancelled| *cancelled) => TurnOutcome::Interrupted,
                };
                let mut input = request.input_coverage();
                input.extend(std::mem::take(&mut *delivered.lock().unwrap()));
                Ok(
                    forge_provider_api::TurnResult::new(outcome, 2, None, input, Vec::new(), None)
                        .expect("fixture coverage"),
                )
            }
        });
    provider.with_steering(move |request| {
        let steered = steered.clone();
        let coverage = coverage.clone();
        async move {
            let receipt = request
                .delivery
                .receipt()
                .expect("question delivery receipt");
            coverage
                .lock()
                .unwrap()
                .push(forge_provider_api::CoveredInput::new(
                    receipt.id().clone(),
                    receipt.attempt_id()?,
                ));
            let _ = steered.send((request.scope.exchange_id, request.input));
            Ok(())
        }
    });
    let provider = host_fixture_provider(
        &controller.data_root,
        controller.permission.clone(),
        controller.trace.clone(),
        provider,
    );
    *controller.provider.write().unwrap() = provider.clone();
    controller
        .broker
        .lock()
        .await
        .set_provider_for_test(provider);
    let (sink, mut frames) = forge_protocol::outbound::channel();
    let reader = tokio::spawn(async move {
        while frames.recv().await?.is_some() {}
        Ok::<(), anyhow::Error>(())
    });
    submit_input(
        &service,
        &controller,
        &session,
        1,
        "opening",
        "Opening prompt",
        &sink,
    )
    .await?;
    let (exchange, opening_inputs) = starts.recv().await.context("provider did not start")?;
    assert!(opening_inputs.is_empty());
    while !controller.parent_input.is_active() {
        tokio::task::yield_now().await;
    }
    let paused = controller.coordinator.submissions.suspend(true, None)?;
    controller.input_request(
        Request {
            id: 2, method: "session.active.input.apply".into(), params: json!({
                "id":"held-followup", "control_revision":paused.control_revision,
                "action":{"kind":"submit","message":{"id":"held-followup","text":"Later","intent":"queue"}}
            }),
        },
        crate::protocol::RuntimeMethod::SessionInputApply,
        &sink,
    ).await?;
    let questions = controller.questions.ask(
        "outbox-question",
        exchange.as_str(),
        QuestionOrigin::Tool(None),
        vec![QuestionDraft {
            header: "Scope".into(),
            question: "Which scope?".into(),
            requirement: QuestionRequirement::Optional,
            options: Vec::new(),
        }],
    )?;
    let control = if stop_before_delivery {
        Some(controller.coordinator.control.acquire().await?)
    } else {
        None
    };
    controller.questions.apply(QuestionCommand {
        operation_id: "outbox-answer".into(),
        attachments: Vec::new(),
        question_id: questions[0].clone(),
        revision: 1,
        action: QuestionAction::Answer {
            answer: QuestionAnswer::Other {
                text: "Workspace".into(),
            },
        },
    })?;
    let (receiving_exchange, target, reply) = if let Some(control) = control {
        let request = Request {
            id: 3,
            method: "session.active.turn.cancel".into(),
            params: json!({"operation_id":"stop-with-question", "restore_prompt_if_no_output":true}),
        };
        let mut stop = std::pin::pin!(super::super::cancellation::apply(
            &controller,
            &request,
            &sink
        ));
        assert!(futures_util::poll!(stop.as_mut()).is_pending());
        drop(control);
        stop.await?;
        assert_eq!(controller.questions.outbox()?[0].id, "outbox-answer");
        assert!(steers.try_recv().is_err());
        submit_input(
            &service,
            &controller,
            &session,
            4,
            "next-prompt",
            "Next prompt",
            &sink,
        )
        .await?;
        let (next, carried) = starts
            .recv()
            .await
            .context("provider did not start the next prompt")?;
        assert_ne!(next, exchange);
        let [carried] = carried.as_slice() else {
            anyhow::bail!("expected exactly one committed reply in the next native request");
        };
        (next.clone(), next, carried.input.clone())
    } else {
        let (target, reply) = steers
            .recv()
            .await
            .context("provider did not receive the outbox reply")?;
        (exchange, target, reply)
    };
    assert_eq!(target, receiving_exchange);
    assert!(matches!(
        reply.kind(),
        forge_provider_api::forge::TurnKind::QuestionResponse { response }
            if response.question_id == questions[0].as_str() && response.revision == 1
    ));
    assert_eq!(reply.label(), "Workspace");
    while !controller.questions.outbox()?.is_empty() {
        tokio::task::yield_now().await;
    }
    assert!(
        steers.try_recv().is_err(),
        "the accepted reply was sent again"
    );
    let queued = controller.coordinator.submissions.snapshot()?;
    assert!(!crate::input::has_admitted_input(
        &controller.coordinator.submissions,
        "outbox-answer"
    )?);
    if !stop_before_delivery {
        assert!(queued.suspended);
        assert_eq!(
            queued
                .messages
                .iter()
                .filter(|message| message.delivery() == crate::input::InputDelivery::Queued)
                .map(|message| message.id.as_str())
                .collect::<Vec<_>>(),
            ["held-followup"]
        );
    }
    release.notify_one();
    let history = crate::storage::HistoryReader::current(&controller.data_root)?;
    while !history
        .load_exchange(receiving_exchange.as_str())?
        .is_some_and(|exchange| exchange.is_finished())
    {
        tokio::task::yield_now().await;
    }
    controller.input_stopping.store(true, Ordering::Release);
    controller.coordinator.submissions.changed.notify_one();
    controller.finish_exchange_owner().await?;
    reader.abort();
    Ok(())
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum StopDrafts {
    Idle,
    Queued,
    UnreadSteer,
    UnacknowledgedSteer,
    LateEcho,
}

async fn stop_discards_queued_drafts(scenario: StopDrafts) -> Result<()> {
    use crate::provider::test_support::{EventFixtureProvider, host_fixture_provider, wait_gate};

    const BOUND: Duration = Duration::from_secs(3);
    let active = scenario != StopDrafts::Idle;
    let steer = matches!(
        scenario,
        StopDrafts::UnreadSteer | StopDrafts::UnacknowledgedSteer | StopDrafts::LateEcho
    );
    let root = tempfile::tempdir()?;
    crate::checks::configure_fixture(root.path());
    let service = super::bootstrap::service();
    service.open_session(1, initialize(&root, "mock")).await?;
    let registry = service.registry().await?;
    let session = registry.initial_session_id().to_owned();
    let controller = registry.resolve(&session).await?;
    let (sink, mut frames) = forge_protocol::outbound::channel();
    let release = Arc::new(tokio::sync::Semaphore::new(0));
    let release_steer = Arc::new(tokio::sync::Semaphore::new(0));
    let (interrupting, mut interrupts) = tokio::sync::mpsc::unbounded_channel();
    let (echo_sent, mut echoes) = tokio::sync::mpsc::unbounded_channel();
    if active {
        let (started, mut starts) = tokio::sync::mpsc::unbounded_channel();
        let (steering, mut sends) = tokio::sync::mpsc::unbounded_channel();
        let coverage = Arc::new(std::sync::Mutex::new(
            Vec::<forge_provider_api::CoveredInput>::new(),
        ));
        let covered = coverage.clone();
        let mut descriptor = forge_provider_fixtures::catalog().descriptor(
            &forge_provider_fixtures::catalog()
                .nonselectable_id()
                .unwrap(),
        )?;
        // This fixture implements native interruption and leaves the stopped exchange in history.
        descriptor.capability.native_conversation_rewind = false;
        let native =
            EventFixtureProvider::new(descriptor, move |request, sink, start, mut cancelled| {
                let started = started.clone();
                let covered = covered.clone();
                let echo_sent = echo_sent.clone();
                async move {
                    start.observed(1).await?;
                    let _ = started.send(request.scope.exchange_id.clone());
                    let _ = cancelled.wait_for(|cancelled| *cancelled).await;
                    let steered = std::mem::take(&mut *covered.lock().unwrap());
                    if scenario == StopDrafts::LateEcho {
                        let receipt = steered
                            .first()
                            .expect("acknowledged steer")
                            .submission_id()
                            .clone();
                        let echo = forge_provider_api::ProviderEvent::Item {
                            thread_id: request.thread_id.clone(),
                            turn_id: request.turn_id.clone(),
                            item_id: forge_provider_api::ItemId::new("late-user-steer")?,
                            event: forge_provider_api::ItemEvent::Started(
                                forge_provider_api::ItemStart::UserMessage(
                                    forge_provider_api::UserMessageStart {
                                        text: "Unread steer".into(),
                                        submission_id: Some(receipt),
                                    },
                                ),
                            ),
                        };
                        sink.send_wait(crate::provider::test_support::activity(echo)?)
                            .await?;
                        let _ = echo_sent.send(());
                    }
                    let mut input = request.input_coverage();
                    input.extend(steered);
                    Ok(forge_provider_api::TurnResult::new(
                        forge_provider_api::turn::TurnOutcome::Interrupted,
                        2,
                        None,
                        input,
                        Vec::new(),
                        None,
                    )
                    .expect("fixture coverage"))
                }
            });
        let steering_gate = release_steer.clone();
        native.with_steering(move |request| {
            let coverage = coverage.clone();
            let steering = steering.clone();
            let steering_gate = steering_gate.clone();
            async move {
                let receipt = request.delivery.receipt().expect("steering receipt");
                let _ = steering.send(receipt.id().clone());
                if scenario == StopDrafts::UnacknowledgedSteer {
                    wait_gate(&steering_gate).await?;
                    return Err(crate::provider::ProviderError::Observation(
                        forge_provider_api::ObservationFailure::Protocol,
                    ));
                }
                coverage
                    .lock()
                    .unwrap()
                    .push(forge_provider_api::CoveredInput::new(
                        receipt.id().clone(),
                        receipt.attempt_id()?,
                    ));
                Ok(())
            }
        });
        let gate = release.clone();
        native.with_interrupt_settlement(move |_| {
            let interrupting = interrupting.clone();
            let gate = gate.clone();
            async move {
                let _ = interrupting.send(());
                wait_gate(&gate).await
            }
        });
        let provider = host_fixture_provider(
            &controller.data_root,
            controller.permission.clone(),
            controller.trace.clone(),
            native,
        );
        *controller.provider.write().unwrap() = provider.clone();
        controller
            .broker
            .lock()
            .await
            .set_provider_for_test(provider);
        submit_input(
            &service,
            &controller,
            &session,
            1,
            "opening",
            "Opening prompt",
            &sink,
        )
        .await?;
        let exchange = tokio::time::timeout(BOUND, starts.recv())
            .await?
            .context("provider did not start the opening prompt")?;
        tokio::time::timeout(BOUND, async {
            while !controller.parent_input.is_active() {
                tokio::task::yield_now().await;
            }
        })
        .await
        .context("the opening did not expose its steering lane")?;
        if steer {
            submit_input(
                &service,
                &controller,
                &session,
                5,
                "unread-steer",
                "Unread steer",
                &sink,
            )
            .await?;
            let receipt = tokio::time::timeout(BOUND, sends.recv())
                .await?
                .context("provider did not receive the steer")?;
            if scenario != StopDrafts::UnacknowledgedSteer {
                let submission = controller.submission_store.submission(receipt.as_str())?;
                let mut acceptance = submission.acceptance();
                tokio::time::timeout(BOUND, acceptance.wait_for(|accepted| *accepted))
                    .await
                    .context("the native steer was never acknowledged")??;
                let record = submission.record()?;
                let (scope, _) = record
                    .steering_target()
                    .context("steer has no invocation")?;
                assert_eq!(scope.exchange_id, exchange);
            }
        }
    }
    let paused = controller.coordinator.submissions.suspend(true, None)?;
    for (index, id, text) in [
        (2, "first", "First queued draft"),
        (3, "second", "Second queued draft"),
    ] {
        controller.input_request(
            Request { id: index, method: "session.active.input.apply".into(), params: json!({
                "id": id, "control_revision": paused.control_revision,
                "action": {"kind": "submit", "message": {"id": id, "text": text, "intent": "queue"}}
            }) },
            crate::protocol::RuntimeMethod::SessionInputApply,
            &sink,
        ).await?;
    }
    let request = Request {
        id: 4,
        method: "session.active.turn.cancel".into(),
        params: json!({"operation_id": "idle-stop", "restore_prompt_if_no_output": true}),
    };
    let mut stop = std::pin::pin!(super::super::cancellation::apply(
        &controller,
        &request,
        &sink
    ));
    if active {
        // The committed Stop is acknowledged while the native interrupt remains held.
        tokio::time::timeout(BOUND, async {
            tokio::try_join!(stop.as_mut(), async {
                interrupts
                    .recv()
                    .await
                    .context("Stop did not interrupt the provider")
            })
        })
        .await
        .context("Stop did not acknowledge while the interrupt was held")??;
        if scenario == StopDrafts::LateEcho {
            tokio::time::timeout(BOUND, echoes.recv())
                .await?
                .context("provider did not publish its late echo")?;
        }
        release_steer.add_permits(1);
        release.add_permits(1);
    } else {
        stop.await?;
    }
    let response = loop {
        let frame = frames.recv().await?.context("Stop transport closed")?;
        let value: serde_json::Value = serde_json::from_slice(frame.bytes())?;
        if value["id"] == 4 {
            break value;
        }
    };
    assert!(response["result"]["restored_drafts"].is_null());
    assert!(response["result"]["restored_draft_ids"].is_null());
    let recovered = controller.coordinator.submissions.snapshot()?;
    assert!(recovered.restored_stop_drafts("idle-stop").next().is_none());
    assert!(
        recovered
            .messages
            .iter()
            .all(|draft| !matches!(draft.id.as_str(), "first" | "second" | "unread-steer"))
    );
    if !active {
        assert!(!controller.coordinator.submissions.has_pending()?.1);
    }
    if scenario == StopDrafts::LateEcho {
        // The echo can be recorded before the native interrupt has settled.
        // Keep the sink connected until the owner finishes the interrupted exchange.
        tokio::time::timeout(BOUND, settle_exchanges(&controller, &session, 1))
            .await
            .context("the interrupted exchange did not settle")??;
        let history = crate::storage::HistoryReader::current(&controller.data_root)?;
        assert!(
            history
                .list_exchange(&session)?
                .last()
                .and_then(|exchange| exchange.input_node("unread-steer"))
                .is_some_and(|input| input.consumption.is_consumed()),
            "late echo was not recorded in the interrupted exchange"
        );
    }
    // Disconnect without acknowledging the drafts, then end the owner that could update them.
    drop(frames);
    tokio::time::timeout(BOUND, controller.finish_exchange_owner())
        .await
        .context("the stopped owner did not shut down")??;
    let receipts = crate::provider::submission::SubmissionStore::open(
        &controller.data_root,
        controller.trace.clone(),
    )?;
    let reopened = crate::input::SessionInputQueue::open(
        &controller.data_root,
        &session,
        &receipts,
        controller.coordinator.submissions.workspace(),
    )?
    .snapshot()?;
    assert!(reopened.messages.is_empty());
    Ok(())
}

#[tokio::test]
async fn document_projects_admitted_inputs_while_the_exchange_owner_is_busy() -> Result<()> {
    use crate::buffer::session::PresentationRequest;
    use forge_buffer::{
        identity::{DocumentId, DocumentRevision, ViewId},
        width::WidthProfile,
    };
    use rusqlite::hooks::{AuthAction, AuthContext, Authorization};

    let fixture = owner_transition_fixture().await?;
    let document = DocumentId("pending-composer-input".into());
    let opened = fixture
        .service
        .document(
            Some(fixture.session.clone()),
            PresentationRequest::Open {
                document: document.clone(),
                view: ViewId("pending-composer-view".into()),
                width: WidthProfile::default(),
            },
            &fixture.sink,
        )
        .await?;
    let revision = DocumentRevision(
        opened["transcript"]["revision"]
            .as_u64()
            .context("transcript revision")?,
    );
    let (sink, mut frames) = forge_protocol::outbound::channel();
    let owner_busy = fixture.controller.broker.lock().await;
    let submit = |id, prompt: &'static str, intent| {
        fixture.controller.input_request(
        Request { id, method: "session.active.input.apply".into(), params: json!({
            "id": prompt, "action": {"kind":"submit","message":{"id":prompt,"text":prompt,"intent":intent}}
        }) },
        crate::protocol::RuntimeMethod::SessionInputApply,
        &sink,
    )
    };
    let mut first = std::pin::pin!(submit(3, "first follow-up", "queue"));
    let mut steer = std::pin::pin!(submit(4, "pending steer", "auto"));
    let mut follow_up = std::pin::pin!(submit(5, "pending follow-up", "queue"));
    for wait in [first.as_mut(), steer.as_mut(), follow_up.as_mut()] {
        assert!(futures_util::poll!(wait).is_pending());
        let frame = frames.recv().await?.context("admission transport closed")?;
        let event: serde_json::Value = serde_json::from_slice(frame.bytes())?;
        assert_eq!(event["event"], "input_received");
    }
    assert!(
        !fixture
            .controller
            .coordinator
            .submissions
            .snapshot()?
            .messages
            .iter()
            .any(|message| message.id == "pending follow-up")
    );
    let synced = fixture
        .service
        .document(
            Some(fixture.session.clone()),
            PresentationRequest::Sync { document, revision },
            &sink,
        )
        .await?;
    assert_eq!(synced["can_interrupt_steering"], true);
    let status = synced["status"]["block"]
        .as_array()
        .context("status blocks")?;
    let lines: Vec<_> = status
        .iter()
        .flat_map(|block| block["text"].as_array().into_iter().flatten())
        .filter_map(serde_json::Value::as_str)
        .collect();
    let steering = lines
        .iter()
        .position(|line| *line == "Steering active turn")
        .context("steering heading")?;
    let queue = lines
        .iter()
        .position(|line| *line == "Queued follow-up inputs")
        .context("follow-up heading")?;
    assert!(
        lines[steering + 1..queue]
            .iter()
            .any(|line| line.contains("pending steer")),
        "{lines:?}"
    );
    assert_eq!(
        lines[queue + 1..]
            .iter()
            .filter(|line| line.contains("pending follow-up"))
            .count(),
        1,
        "{lines:?}"
    );
    let data = &fixture.controller.data_root;
    {
        let reader = crate::storage::HistoryReader::current(data)?;
        let connection = crate::storage::test::fixture_connection(&reader);
        connection.flush_prepared_statement_cache();
        connection.authorizer(Some(|context: AuthContext<'_>| match context.action {
            AuthAction::Select => Authorization::Deny,
            _ => Authorization::Allow,
        }))?;
    }
    let interrupt = super::super::cancellation::capture_steering_interrupt(&fixture.controller);
    {
        let reader = crate::storage::HistoryReader::current(data)?;
        crate::storage::test::fixture_connection(&reader)
            .authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;
    }
    let interrupt =
        interrupt?.context("Ctrl-I could not find the admitted steer while the owner was busy")?;
    assert_eq!(
        interrupt
            .steering
            .iter()
            .map(|id| id.as_str())
            .collect::<Vec<_>>(),
        ["pending steer"]
    );
    drop(owner_busy);
    let (first, steer, follow_up) = tokio::join!(first, steer, follow_up);
    first?;
    steer?;
    follow_up?;
    fixture.service.shutdown(Duration::from_secs(5)).await?;
    fixture.reader.abort();
    Ok(())
}

/// A steer admitted during collection belongs to the replacement's initial input.
#[tokio::test]
async fn steering_interrupt_carries_input_admitted_during_collection() -> Result<()> {
    steering_interrupt_during_collection(ReplacementStart::Success).await
}

#[tokio::test]
async fn steering_interrupt_resumes_when_the_old_turn_echoes_every_steer() -> Result<()> {
    steering_interrupt_checks_steer_consumption(EchoTiming::DuringCollection).await
}

/// Leave the successor running when the previous turn already consumed the steer.
#[tokio::test]
async fn steering_interrupt_is_noop_after_echo_and_successor_start() -> Result<()> {
    steering_interrupt_checks_steer_consumption(EchoTiming::BeforeSuccessor).await
}

/// An echo can consume the selection while the original turn is still running.
#[tokio::test]
async fn steering_interrupt_is_noop_after_echo_on_the_same_turn() -> Result<()> {
    steering_interrupt_checks_steer_consumption(EchoTiming::BeforeInterrupt).await
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum EchoTiming {
    BeforeInterrupt,
    DuringCollection,
    BeforeSuccessor,
}

/// Deliver the selected echo on either side of the owner's interrupt decision.
async fn steering_interrupt_checks_steer_consumption(timing: EchoTiming) -> Result<()> {
    let turn_changes = timing == EchoTiming::BeforeSuccessor;
    use crate::exchange::command::{
        CancellationOutcome, Command, CommandId, CommandOutcome, CommandRequest, InputControl,
    };
    use crate::provider::test_support::{EventFixtureProvider, activity, host_fixture_provider};
    use forge_provider_api::{
        CoveredInput, ItemEvent, ItemId, ItemStart, ProviderEvent, UserMessageStart,
        turn::{TurnCompletionReason, TurnOutcome},
    };

    let root = tempfile::tempdir()?;
    crate::checks::configure_fixture(root.path());
    let service = super::bootstrap::service();
    service.open_session(1, initialize(&root, "mock")).await?;
    let registry = service.registry().await?;
    let session = registry.initial_session_id().to_owned();
    let controller = registry.resolve(&session).await?;
    let (started, mut starts) = tokio::sync::mpsc::unbounded_channel();
    let covered = Arc::new(std::sync::Mutex::new(Vec::<CoveredInput>::new()));
    let steering = covered.clone();
    let turn_count = std::sync::atomic::AtomicUsize::new(0);
    let finish_opening = Arc::new(tokio::sync::Notify::new());
    let finish = finish_opening.clone();
    let interrupt_received = Arc::new(tokio::sync::Notify::new());
    let interrupted = interrupt_received.clone();
    let native = EventFixtureProvider::new(
        forge_provider_fixtures::catalog().descriptor(
            &forge_provider_fixtures::catalog()
                .nonselectable_id()
                .unwrap(),
        )?,
        move |request, sink, start, mut cancelled| {
            let started = started.clone();
            let covered = covered.clone();
            let turn = turn_count.fetch_add(1, Ordering::AcqRel);
            let finish = finish.clone();
            let interrupted = interrupted.clone();
            async move {
                start.observed(1).await?;
                let _ = started.send(request.clone());
                let mut input = request.input_coverage();
                let outcome = if turn == 0 {
                    if timing != EchoTiming::DuringCollection {
                        finish.notified().await;
                    } else {
                        let _ = cancelled.wait_for(|cancelled| *cancelled).await;
                        interrupted.notify_one();
                    }
                    let received = std::mem::take(&mut *covered.lock().unwrap());
                    let receipt = received
                        .first()
                        .expect("old turn received the steer")
                        .submission_id();
                    sink.send_wait(activity(ProviderEvent::Item {
                        thread_id: request.thread_id.clone(),
                        turn_id: request.turn_id.clone(),
                        item_id: ItemId::new("echo-during-interrupt")?,
                        event: ItemEvent::Started(ItemStart::UserMessage(UserMessageStart {
                            text: "Use the verified approach".into(),
                            submission_id: Some(receipt.clone()),
                        })),
                    })?)
                    .await?;
                    input.extend(received);
                    if timing == EchoTiming::BeforeInterrupt {
                        tokio::select! {
                            _ = finish.notified() => {
                                input.extend(std::mem::take(&mut *covered.lock().unwrap()));
                                TurnOutcome::Completed {
                                    stop_reason: TurnCompletionReason::Normal,
                                }
                            },
                            _ = cancelled.wait_for(|cancelled| *cancelled) => {
                                interrupted.notify_one();
                                TurnOutcome::Interrupted
                            }
                        }
                    } else if turn_changes {
                        TurnOutcome::Completed {
                            stop_reason: TurnCompletionReason::Normal,
                        }
                    } else {
                        TurnOutcome::Interrupted
                    }
                } else if turn_changes && turn == 1 {
                    tokio::select! {
                        _ = finish.notified() => TurnOutcome::Completed {
                            stop_reason: TurnCompletionReason::Normal,
                        },
                        _ = cancelled.wait_for(|cancelled| *cancelled) => {
                            interrupted.notify_one();
                            TurnOutcome::Interrupted
                        }
                    }
                } else {
                    TurnOutcome::Completed {
                        stop_reason: TurnCompletionReason::Normal,
                    }
                };
                Ok(
                    forge_provider_api::TurnResult::new(outcome, 2, None, input, Vec::new(), None)
                        .expect("fixture coverage"),
                )
            }
        },
    );
    native.with_steering(move |request| {
        let steering = steering.clone();
        async move {
            let receipt = request.delivery.receipt().expect("steer receipt");
            steering.lock().unwrap().push(CoveredInput::new(
                receipt.id().clone(),
                receipt.attempt_id()?,
            ));
            Ok(())
        }
    });
    let provider = host_fixture_provider(
        &controller.data_root,
        controller.permission.clone(),
        controller.trace.clone(),
        native,
    );
    *controller.provider.write().unwrap() = provider.clone();
    controller
        .broker
        .lock()
        .await
        .set_provider_for_test(provider);
    let (sink, mut frames) = forge_protocol::outbound::channel();
    let reader = tokio::spawn(async move {
        while frames.recv().await?.is_some() {}
        Ok::<(), anyhow::Error>(())
    });
    submit_input(
        &service,
        &controller,
        &session,
        1,
        "opening",
        "Opening request",
        &sink,
    )
    .await?;
    let opening = starts.recv().await.context("opening turn did not start")?;
    while !controller.parent_input.is_active() {
        tokio::task::yield_now().await;
    }
    submit_input(
        &service,
        &controller,
        &session,
        2,
        "echoed-steer",
        "Use the verified approach",
        &sink,
    )
    .await?;
    while !controller
        .presentation
        .lock()
        .map_err(|_| anyhow::anyhow!("session presentation lock poisoned"))?
        .live_exchange(opening.scope.exchange_id.as_str())
        .is_some_and(|exchange| {
            exchange
                .awaiting_inputs()
                .any(|input| input.id == "echoed-steer")
        })
    {
        tokio::task::yield_now().await;
    }
    let captured = super::super::cancellation::capture_steering_interrupt(&controller)?
        .context("pending steer was not captured")?;
    if timing == EchoTiming::BeforeInterrupt {
        use crate::buffer::session::PresentationRequest;
        use forge_buffer::identity::{DocumentId, ViewId};

        let document = DocumentId("consumption".into());
        for _ in 0..2 {
            let opened = service
                .document(
                    Some(session.clone()),
                    PresentationRequest::Open {
                        document: document.clone(),
                        view: ViewId("consumption-view".into()),
                        width: Default::default(),
                    },
                    &sink,
                )
                .await?;
            assert_eq!(opened["can_interrupt_steering"], true);
            let selected = super::super::cancellation::capture_steering_interrupt(&controller)?
                .context("reconnected document lost the steer")?;
            assert_eq!(selected.steering, captured.steering);
            service
                .document(
                    Some(session.clone()),
                    PresentationRequest::Close {
                        document: document.clone(),
                    },
                    &sink,
                )
                .await?;
        }
        finish_opening.notify_one();
        while super::super::cancellation::capture_steering_interrupt(&controller)?.is_some() {
            tokio::task::yield_now().await;
        }
        // A fresh action can interrupt this steer, but the captured action cannot.
        submit_input(
            &service,
            &controller,
            &session,
            3,
            "later-steer",
            "More context",
            &sink,
        )
        .await?;
        while !controller
            .presentation
            .lock()
            .map_err(|_| anyhow::anyhow!("session presentation lock poisoned"))?
            .live_exchange(opening.scope.exchange_id.as_str())
            .is_some_and(|exchange| {
                exchange
                    .awaiting_inputs()
                    .any(|row| row.id == "later-steer")
            })
        {
            tokio::task::yield_now().await;
        }
        let later = super::super::cancellation::capture_steering_interrupt(&controller)?
            .context("missing newly accepted steer")?;
        assert_eq!(
            later
                .steering
                .iter()
                .map(|id| id.as_str())
                .collect::<Vec<_>>(),
            ["later-steer"]
        );
    }
    if turn_changes {
        controller
            .coordinator
            .submissions
            .apply(serde_json::from_value(json!({
                "id":"queued-successor",
                "action":{"kind":"submit","message":{
                    "id":"successor","text":"Run the next request","intent":"queue"
                }}
            }))?)?;
        finish_opening.notify_one();
        let successor = starts.recv().await.context("successor did not start")?;
        assert_ne!(successor.scope.exchange_id, opening.scope.exchange_id);
    }
    let control = controller.coordinator.control.acquire().await?;
    let mut interrupt = std::pin::pin!(controller.exchange_owner.execute_identified(
        CommandRequest {
            id: CommandId::new("interrupt-captured")?,
            command: Command::CancelExchange(captured),
            input_control: InputControl::default(),
        },
        sink.clone(),
    ));
    let outcome = tokio::select! {
        biased;
        _ = interrupt_received.notified() => None,
        response = &mut interrupt => Some(response?.outcome),
    };
    drop(control);
    if timing != EchoTiming::DuringCollection {
        assert!(matches!(
            outcome,
            Some(CommandOutcome::Cancelled(CancellationOutcome::NoWork))
        ));
        finish_opening.notify_one();
        if !turn_changes {
            settle_exchanges(&controller, &session, 1).await?;
        }
    } else {
        assert!(outcome.is_none(), "interrupt never reached the provider");
        assert!(matches!(
            interrupt.await?.outcome,
            CommandOutcome::Cancelled(CancellationOutcome::Stopped)
        ));
        let replacement = starts
            .recv()
            .await
            .context("interrupted exchange did not resume")?;
        assert_eq!(replacement.scope.exchange_id, opening.scope.exchange_id);
        assert!(replacement.input.restarted_steering_ids().next().is_none());
    }
    let exchange = crate::storage::HistoryReader::current(&controller.data_root)?
        .load_exchange(opening.scope.exchange_id.as_str())?
        .context("resumed exchange")?;
    let steer = exchange
        .input_node("echoed-steer")
        .context("original steer row disappeared")?;
    assert!(steer.consumption.is_consumed());
    assert_eq!(exchange.node_list.iter().filter(|node| {
        matches!(node, crate::exchange::ExchangeNode::ExchangeInput { prompt } if prompt.id == "echoed-steer")
    }).count(), 1);
    service.shutdown(Duration::from_secs(5)).await?;
    reader.abort();
    Ok(())
}

#[tokio::test]
async fn steering_interrupt_retains_drafts_when_replacement_fails_before_dispatch() -> Result<()> {
    steering_interrupt_during_collection(ReplacementStart::Rejected).await
}

#[tokio::test]
async fn steering_interrupt_does_not_resend_after_replacement_handoff() -> Result<()> {
    steering_interrupt_during_collection(ReplacementStart::Failed).await
}

#[tokio::test]
async fn active_stop_retires_steers_when_the_replacement_crossed_handoff() -> Result<()> {
    steering_interrupt_during_collection(ReplacementStart::Stopped).await
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum ReplacementStart {
    Success,
    Failed,
    Rejected,
    Stopped,
}

async fn steering_interrupt_during_collection(replacement_start: ReplacementStart) -> Result<()> {
    use crate::buffer::session::PresentationRequest;
    use crate::provider::test_support::{
        EventFixtureProvider, host_fixture_provider, native_result, wait_gate,
    };
    use forge_buffer::{
        identity::{DocumentId, DocumentRevision, ViewId},
        width::WidthProfile,
    };
    use forge_provider_api::turn::{TurnCompletionReason, TurnOutcome};

    let root = tempfile::tempdir()?;
    let workspace = tempfile::tempdir()?;
    if replacement_start == ReplacementStart::Success {
        forge_git::test_support::init_repository(workspace.path());
        forge_git::test_support::set_identity(workspace.path());
        std::fs::write(workspace.path().join("seed.txt"), "baseline\n")?;
        forge_git::test_support::stage_and_commit(workspace.path(), &["seed.txt"], "Seed");
    }
    crate::checks::configure_fixture(workspace.path());
    let service = super::bootstrap::service();
    let mut request = initialize(&root, "mock");
    request.workspace = workspace.path().to_string_lossy().into_owned();
    service.open_session(1, request).await?;
    let registry = service.registry().await?;
    let session = registry.initial_session_id().to_owned();
    let controller = registry.resolve(&session).await?;
    let (started, mut starts) = tokio::sync::mpsc::unbounded_channel();
    let (interrupting, mut interrupts) = tokio::sync::mpsc::unbounded_channel();
    let (replacement_pending, mut pending_starts) = tokio::sync::mpsc::unbounded_channel();
    let collect = Arc::new(tokio::sync::Semaphore::new(0));
    let start_replacement = Arc::new(tokio::sync::Semaphore::new(0));
    let replacement_gate = start_replacement.clone();
    let finish_replacement = Arc::new(tokio::sync::Semaphore::new(0));
    let replacement_completion = finish_replacement.clone();
    let before_dispatch = replacement_pending.clone();
    let pre_dispatch_gate = start_replacement.clone();
    let opened = std::sync::atomic::AtomicBool::new(false);
    let native = EventFixtureProvider::new(
        forge_provider_fixtures::catalog()
            .descriptor(
                &forge_provider_fixtures::catalog()
                    .nonselectable_id()
                    .unwrap(),
            )
            .unwrap(),
        move |request, _sink, start, mut cancelled| {
            let started = started.clone();
            let replacement_pending = replacement_pending.clone();
            let replacement_gate = replacement_gate.clone();
            let replacement_completion = replacement_completion.clone();
            let opening = !opened.swap(true, Ordering::AcqRel);
            async move {
                let replacement = request.input.restarted_steering_ids().next().is_some();
                if replacement {
                    let _ = replacement_pending.send(());
                    tokio::select! {
                        result = wait_gate(&replacement_gate) => result?,
                        _ = cancelled.wait_for(|cancelled| *cancelled) => {
                            return Err(crate::provider::ProviderError::NotConsumed);
                        }
                    }
                    if replacement_start == ReplacementStart::Failed {
                        return Err(crate::provider::ProviderError::NotConsumed);
                    }
                }
                start.observed(1).await?;
                let _ = started.send(request.clone());
                if replacement {
                    wait_gate(&replacement_completion).await?;
                }
                let outcome = if opening {
                    let _ = cancelled.wait_for(|cancelled| *cancelled).await;
                    TurnOutcome::Interrupted
                } else {
                    TurnOutcome::Completed {
                        stop_reason: TurnCompletionReason::Normal,
                    }
                };
                Ok(native_result(&request, outcome))
            }
        },
    );
    if replacement_start == ReplacementStart::Rejected {
        native.with_pre_dispatch(move |request| {
            let before_dispatch = before_dispatch.clone();
            let pre_dispatch_gate = pre_dispatch_gate.clone();
            async move {
                if request.input.restarted_steering_ids().next().is_none() {
                    return Ok(());
                }
                let _ = before_dispatch.send(());
                wait_gate(&pre_dispatch_gate).await?;
                Err(crate::provider::ProviderError::NotConsumed)
            }
        });
    }
    native.with_steering(|_| async { Err(crate::provider::ProviderError::NotConsumed) });
    let collect_after_interrupt = collect.clone();
    let interrupted = std::sync::atomic::AtomicBool::new(false);
    native.with_interrupt_settlement(move |_| {
        let interrupting = interrupting.clone();
        let collect = collect_after_interrupt.clone();
        let first = !interrupted.swap(true, Ordering::AcqRel);
        async move {
            if first {
                let _ = interrupting.send(());
                wait_gate(&collect).await?;
            }
            Ok(())
        }
    });
    let provider = host_fixture_provider(
        &controller.data_root,
        controller.permission.clone(),
        controller.trace.clone(),
        native,
    );
    *controller.provider.write().unwrap() = provider.clone();
    controller
        .broker
        .lock()
        .await
        .set_provider_for_test(provider);
    let (sink, mut frames) = forge_protocol::outbound::channel();
    let (errors, mut reported_errors) = tokio::sync::mpsc::unbounded_channel();
    let sink = sink.observe_responses(move |response| {
        if let Some(error) = response.error() {
            let _ = errors.send(error.message.clone());
        }
        Ok(())
    });
    let reader = tokio::spawn(async move {
        while frames.recv().await?.is_some() {}
        Ok::<_, anyhow::Error>(())
    });
    controller.attach_input(&sink).await?;
    submit_input(
        &service,
        &controller,
        &session,
        1,
        "opening",
        "Opening request",
        &sink,
    )
    .await?;
    let opening = starts
        .recv()
        .await
        .context("provider did not start the opening turn")?;
    while !controller.parent_input.is_active() {
        tokio::task::yield_now().await;
    }

    let document = DocumentId("replacement-pending".into());
    let opened = service
        .document(
            Some(session.clone()),
            PresentationRequest::Open {
                document: document.clone(),
                view: ViewId("replacement-pending-view".into()),
                width: WidthProfile::default(),
            },
            &sink,
        )
        .await?;
    let revision = DocumentRevision(
        opened["transcript"]["revision"]
            .as_u64()
            .context("transcript revision")?,
    );

    let (intake_sink, mut intake_frames) = forge_protocol::outbound::channel();
    let file = workspace.path().join("new-steer.txt");
    std::fs::write(&file, "attachment submitted during the interrupt")?;
    let attachment = file.clone();
    let attachment = serde_json::to_value(&attachment)?;
    let submit = |id, prompt: &'static str, intent| {
        controller.input_request(
        Request { id, method: "session.active.input.apply".into(), params: json!({
            "id":prompt, "action":{"kind":"submit","message":{"id":prompt,"text":prompt,"intent":intent,
                "attachments": if prompt == "during interrupt" { vec![attachment.clone()] } else { Vec::new() }
            }}
        }) },
        crate::protocol::RuntimeMethod::SessionInputApply,
        &intake_sink,
    )
    };
    let held_owner = controller.broker.lock().await;
    let mut first = std::pin::pin!(submit(2, "before interrupt", "auto"));
    assert!(futures_util::poll!(first.as_mut()).is_pending());
    let frame = intake_frames
        .recv()
        .await?
        .context("first steer intake closed")?;
    assert_eq!(
        serde_json::from_slice::<serde_json::Value>(frame.bytes())?["event"],
        "input_received"
    );
    let request = Request {
        id: 3,
        method: "session.active.turn.interrupt".into(),
        params: json!({}),
    };
    let mut interrupt = std::pin::pin!(super::super::cancellation::apply(
        &controller,
        &request,
        &sink
    ));
    assert!(futures_util::poll!(interrupt.as_mut()).is_pending());
    drop(held_owner);
    first.await?;
    interrupts
        .recv()
        .await
        .context("Ctrl-I did not reach native interrupt")?;

    let mut queued = std::pin::pin!(submit(4, "separate exchange", "queue"));
    let mut later = std::pin::pin!(submit(5, "during interrupt", "auto"));
    for input in [queued.as_mut(), later.as_mut()] {
        assert!(futures_util::poll!(input).is_pending());
        loop {
            let frame = intake_frames
                .recv()
                .await?
                .context("handoff intake closed")?;
            if serde_json::from_slice::<serde_json::Value>(frame.bytes())?["event"]
                == "input_received"
            {
                break;
            }
        }
    }
    collect.add_permits(1);
    pending_starts
        .recv()
        .await
        .context("provider did not receive a replacement")?;
    let pending = service
        .document(
            Some(session.clone()),
            PresentationRequest::Sync {
                document: document.clone(),
                revision,
            },
            &sink,
        )
        .await?;
    assert_ne!(
        pending["can_interrupt_steering"], true,
        "claimed steers are already in the replacement"
    );
    let status = pending["status"]["block"]
        .as_array()
        .context("status blocks")?;
    let lines: Vec<_> = status
        .iter()
        .flat_map(|block| block["text"].as_array().into_iter().flatten())
        .filter_map(serde_json::Value::as_str)
        .collect();
    for steer in ["before interrupt", "during interrupt"] {
        assert_eq!(
            lines.iter().filter(|line| line.contains(steer)).count(),
            1,
            "{lines:?}"
        );
    }
    if replacement_start == ReplacementStart::Stopped {
        let (stop_sink, mut stop_frames) = forge_protocol::outbound::channel();
        let request = Request {
            id: 6,
            method: "session.active.turn.cancel".into(),
            params: json!({"operation_id": "replacement-stop", "restore_prompt_if_no_output": true}),
        };
        let stop = super::super::cancellation::apply(&controller, &request, &stop_sink);
        let (interrupt, queued, later, stop) = tokio::join!(interrupt, queued, later, stop);
        interrupt?;
        queued?;
        later?;
        stop?;
        let response = loop {
            let frame = stop_frames
                .recv()
                .await?
                .context("replacement Stop response missing")?;
            let value: serde_json::Value = serde_json::from_slice(frame.bytes())?;
            if value["id"] == 6 {
                break value;
            }
        };
        assert!(response["result"]["restored_drafts"].is_null());
        service.shutdown(Duration::from_secs(5)).await?;
        reader.abort();
        return Ok(());
    }
    start_replacement.add_permits(1);
    if matches!(
        replacement_start,
        ReplacementStart::Failed | ReplacementStart::Rejected
    ) {
        let (interrupt, queued, later) = tokio::join!(interrupt, queued, later);
        interrupt?;
        queued?;
        later?;
        let history = crate::storage::HistoryReader::current(&controller.data_root)?;
        loop {
            if history
                .load_exchange(opening.scope.exchange_id.as_str())?
                .is_some_and(|exchange| exchange.is_finished())
            {
                break;
            }
            tokio::task::yield_now().await;
        }
        drop(controller.broker.lock().await);
        let snapshot = controller.coordinator.submissions.snapshot()?;
        let retained = snapshot
            .messages
            .iter()
            .filter(|message| {
                matches!(
                    message.text.as_str(),
                    "before interrupt" | "during interrupt"
                )
            })
            .collect::<Vec<_>>();
        if replacement_start == ReplacementStart::Rejected {
            assert_eq!(retained.len(), 2, "{retained:?}");
            assert!(retained.iter().all(|message| {
                message.delivery() == crate::input::InputDelivery::Failed
                    && message
                        .error()
                        .is_some_and(|error| error.contains("not sent"))
            }));
        } else {
            assert!(retained.is_empty(), "{retained:?}");
        }
        assert!(
            controller
                .observer
                .pending
                .pending_steer_ids(opening.scope.exchange_id.as_str())
                .is_empty(),
            "a failed replacement left steers eligible for another turn"
        );
        // The failed native owner has already closed its mock engine.
        reader.abort();
        return Ok(());
    }
    let (interrupt, queued, later, replacement) =
        tokio::join!(interrupt, queued, later, starts.recv());
    interrupt?;
    queued?;
    later?;
    let replacement = replacement.context("provider did not start a replacement")?;
    assert_eq!(replacement.scope.exchange_id, opening.scope.exchange_id);
    assert_eq!(
        replacement
            .input
            .restarted_steering_ids()
            .collect::<Vec<_>>(),
        ["before interrupt", "during interrupt"]
    );
    let [attachment] = replacement.attachments.as_ref() else {
        anyhow::bail!("replacement must retain the later steer's attachment once");
    };
    assert_eq!(
        std::fs::read_to_string(&attachment.path)?,
        "attachment submitted during the interrupt"
    );
    let history = crate::storage::HistoryReader::current(&controller.data_root)?;
    let exchange = loop {
        if let Some(exchange) = history.load_exchange(replacement.scope.exchange_id.as_str())?
            && exchange
                .turn
                .iter()
                .any(|turn| turn.provider().scope == replacement.scope)
        {
            break exchange;
        }
        tokio::task::yield_now().await;
    };
    for steer in ["before interrupt", "during interrupt"] {
        let prompt = exchange
            .input_node(steer)
            .context("replacement lost a steer row")?;
        assert!(
            prompt.consumption.is_consumed(),
            "{steer} is still pending after native start"
        );
    }
    // The owner can still be publishing the live projection after the history write.
    drop(controller.broker.lock().await);
    let started = service
        .document(
            Some(session.clone()),
            PresentationRequest::Sync { document, revision },
            &sink,
        )
        .await?;
    let status = started["status"]["block"]
        .as_array()
        .context("status blocks")?;
    let lines: Vec<_> = status
        .iter()
        .flat_map(|block| block["text"].as_array().into_iter().flatten())
        .filter_map(serde_json::Value::as_str)
        .collect();
    assert!(
        !lines
            .iter()
            .any(|line| line.contains("Steering active turn")),
        "{lines:?}"
    );
    let baseline = exchange
        .checkpoint_before
        .context("the opening checkpoint was not saved")?;
    finish_replacement.add_permits(1);
    let failed_close = async {
        loop {
            let current = history
                .load_exchange(opening.scope.exchange_id.as_str())?
                .context("the original exchange disappeared")?;
            if current.finalization_outcome() == Some(crate::exchange::ExchangeOutcome::Failed)
                || current.state() == crate::exchange::ExchangeState::Failed
            {
                anyhow::bail!("the replacement lost the opening checkpoint before it closed");
            }
            tokio::task::yield_now().await;
        }
    };
    let follow_up = tokio::select! {
        follow_up = starts.recv() => follow_up.context("the queued follow-up did not start")?,
        error = reported_errors.recv() => anyhow::bail!("the replacement did not close: {error:?}"),
        failure = failed_close => failure?,
    };
    assert_ne!(follow_up.scope.exchange_id, opening.scope.exchange_id);
    let closed = history
        .load_exchange(opening.scope.exchange_id.as_str())?
        .context("the original exchange disappeared")?;
    assert_eq!(closed.state(), crate::exchange::ExchangeState::Complete);
    assert_eq!(closed.checkpoint_before.as_deref(), Some(baseline.as_str()));
    assert!(closed.checkpoint_after.is_some());
    settle_exchanges(&controller, &session, 2).await?;
    service.shutdown(Duration::from_secs(5)).await?;
    reader.abort();
    Ok(())
}

/// A deferred follow-up opens its own exchange and owns its check requests.
#[tokio::test]
async fn deferred_followup_can_start_checks() -> Result<()> {
    let missing_check = || json!({"check":"missing","operation":"run","select":{"type":"all"}});
    let fixture = tempfile::tempdir()?;
    crate::checks::configure_fixture(fixture.path());
    let service = super::bootstrap::service();
    service
        .open_session(1, initialize(&fixture, "mock"))
        .await?;
    let registry = service.registry().await?;
    let session_id = registry.initial_session_id().to_owned();
    let controller = registry.resolve(&session_id).await?;
    let (started, mut starts) = tokio::sync::mpsc::unbounded_channel();
    let (checked, mut checks) = tokio::sync::mpsc::unbounded_channel();
    let (steered, mut steering) = tokio::sync::mpsc::unbounded_channel();
    let gate = Arc::new(tokio::sync::Semaphore::new(0));
    let provider_gate = gate.clone();
    let native = crate::provider::test_support::EventFixtureProvider::new(
        forge_provider_fixtures::catalog()
            .descriptor(
                &forge_provider_fixtures::catalog()
                    .nonselectable_id()
                    .unwrap(),
            )
            .unwrap(),
        move |request, _sink, start, _cancelled| {
            let started = started.clone();
            let checked = checked.clone();
            let gate = provider_gate.clone();
            async move {
                start.observed(1).await?;
                if request.input.user_input().is_some_and(|input| {
                    matches!(input, forge_provider_api::PromptInput::Text(text) if text == "Initial input")
                }) {
                    let _ = started.send(request.clone());
                    crate::provider::test_support::wait_gate(&gate).await?;
                } else {
                    // The owner rejects this ID after admission, without launching a process.
                    let result =
                        crate::provider::test_support::call_tool(&request, "check_run", missing_check())
                            .await;
                    let _ = checked.send((request.scope.clone(), result));
                }
                Ok(crate::provider::test_support::native_result(
                    &request,
                    forge_provider_api::turn::TurnOutcome::Completed {
                        stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                    },
                ))
            }
        },
    );
    native.with_steering(move |_| {
        let steered = steered.clone();
        async move {
            let _ = steered.send(());
            Err(crate::provider::ProviderError::NotConsumed)
        }
    });
    let provider = crate::provider::test_support::host_fixture_provider(
        &controller.data_root,
        controller.permission.clone(),
        controller.trace.clone(),
        native,
    );
    *controller.provider.write().unwrap() = provider.clone();
    controller
        .broker
        .lock()
        .await
        .set_provider_for_test(provider);
    let (sink, mut output) = forge_protocol::outbound::channel();
    let reader = tokio::spawn(async move {
        while output.recv().await?.is_some() {}
        Ok::<(), anyhow::Error>(())
    });
    controller.attach_input(&sink).await?;
    let scenario = async {
        submit_input(
            &service,
            &controller,
            &session_id,
            2,
            "initial",
            "Initial input",
            &sink,
        )
        .await?;
        let initial = starts.recv().await.context("initial invocation missing")?;
        while !controller.parent_input.is_active() {
            tokio::task::yield_now().await;
        }
        submit_input(
            &service,
            &controller,
            &session_id,
            3,
            "followup",
            "Continue with checks",
            &sink,
        )
        .await?;
        steering
            .recv()
            .await
            .context("follow-up was not offered as steering")?;
        gate.add_permits(1);
        let (scope, result) = checks
            .recv()
            .await
            .context("successor check result missing")?;
        assert_ne!(scope.exchange_id, initial.scope.exchange_id);
        assert_ne!(scope.turn_id, initial.scope.turn_id);
        let result = result?;
        assert!(
            result.to_string().contains("unknown check: missing"),
            "{result}"
        );
        assert!(initial.tools.iter().any(|tool| tool.name == "check_run"));
        let stale =
            crate::provider::test_support::call_tool(&initial, "check_run", missing_check()).await;
        assert!(stale.is_err(), "predecessor callback must remain revoked");
        Ok::<(), anyhow::Error>(())
    }
    .await;
    gate.add_permits(1);
    service.shutdown(Duration::from_secs(5)).await?;
    reader.abort();
    scenario
}

/// A fresh conversation must accept new input after cancellation proves its first input was unsent.
#[tokio::test]
async fn owner_cancel_before_first_acceptance_allows_immediate_new_input() -> Result<()> {
    use crate::exchange::command::{CancelExchangeRequest, CancelledInputPolicy, Command};
    let root = tempfile::tempdir()?;
    crate::checks::configure_fixture(root.path());
    let (prepared, mut preparation) = tokio::sync::mpsc::unbounded_channel();
    let (dispatched, mut dispatches) = tokio::sync::mpsc::unbounded_channel();
    let owner: Arc<std::sync::Mutex<std::sync::Weak<SessionController>>> = Arc::default();
    let descriptor = forge_provider_fixtures::catalog()
        .descriptor(
            &forge_provider_fixtures::catalog()
                .nonselectable_id()
                .unwrap(),
        )
        .unwrap();
    let native = crate::provider::test_support::EventFixtureProvider::new(
        descriptor,
        move |request, sink, start, _cancelled| {
            let dispatched = dispatched.clone();
            async move {
                let address = crate::provider::TurnAddress {
                    scope: request.scope.clone(),
                    thread_id: request.thread_id.clone(),
                    turn_id: request.turn_id.clone(),
                };
                start.observed(1).await?;

                let _ = dispatched.send(request.input.user_input().cloned());
                for event in crate::provider::test_support::message(
                    &address,
                    "reply",
                    Some(crate::provider::TestMessageContent::Response),
                    "New input completed",
                ) {
                    sink.send_wait(crate::provider::test_support::activity(event)?)
                        .await?;
                }

                Ok(crate::provider::test_support::native_result(
                    &request,
                    forge_provider_api::turn::TurnOutcome::Completed {
                        stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                    },
                ))
            }
        },
    );
    native.with_models(vec![serde_json::from_value(json!({
        "id":"fixture-model", "reasoning":["low","medium","high"],
        "context_window":[], "vision":false, "is_default":true,
    }))?]);
    let preparations = Arc::new(std::sync::atomic::AtomicUsize::new(0));
    native.with_pre_dispatch(move |_| {
        let first = preparations.fetch_add(1, Ordering::AcqRel) == 0;
        let prepared = prepared.clone();
        async move {
            if first {
                let _ = prepared.send(());
                return std::future::pending().await;
            }
            Ok(())
        }
    });
    let mut broker = HarnessBroker::initialize(
        forge_provider_fixtures::catalog(),
        initialize(&root, "mock"),
    )?;
    let provider = crate::provider::test_support::host_fixture_provider(
        &broker.data_root,
        broker.permission_coordinator(),
        broker.trace.clone(),
        native,
    );
    broker.set_provider_for_test(provider.clone());
    let controller = SessionController::new(broker).await?;
    *owner.lock().unwrap() = Arc::downgrade(&controller);
    let (sink, mut output) = forge_protocol::outbound::channel();
    let diagnostics = Arc::new(std::sync::Mutex::new(Vec::new()));
    let captured = diagnostics.clone();
    let reader = tokio::spawn(async move {
        while let Some(frame) = output.recv().await? {
            let event: serde_json::Value = serde_json::from_slice(frame.bytes())?;
            if event["event"] == "provider_event" && event["payload"]["kind"] == "error" {
                captured
                    .lock()
                    .unwrap()
                    .push(event["payload"]["text"].clone());
            }
        }
        Ok::<(), anyhow::Error>(())
    });
    let scenario = async {
        controller.start_provider(&sink).await;
        controller.attach_input(&sink).await?;
        prompt::apply(&controller, Request {
            id: 700, method: "session.active.prompt.submit".into(),
            params: json!({"operation_id":"first-before-acceptance","text":"First prompt"}),
        }, &sink).await?;
        preparation.recv().await
            .context("first input never reached pre-acceptance preparation")?;
        controller.exchange_owner.execute_command(Command::CancelExchange(CancelExchangeRequest {
            input: CancelledInputPolicy::RestoreIfUnconsumed,
            foreground: Default::default(),
            steering: Vec::new(),
        })).await?;
        prompt::apply(&controller, Request {
            id: 701, method: "session.active.prompt.submit".into(),
            params: json!({"operation_id":"new-after-early-cancel","text":"New prompt after cancellation"}),
        }, &sink).await?;
        let received = tokio::time::timeout(Duration::from_secs(2), dispatches.recv())
            .await
            .with_context(|| {
                format!(
                    "replacement input did not dispatch, input queue: {:?}, activity: {:?}, errors: {:?}",
                    controller.coordinator.submissions.snapshot(),
                    controller.observer.activity.read().unwrap(),
                    diagnostics.lock().unwrap(),
                )
            })?;
        assert!(matches!(received, Some(Some(forge_provider_api::input::PromptInput::Text(text)))
            if text == "New prompt after cancellation"));
        Ok::<(), anyhow::Error>(())
    }.await;
    controller.input_stopping.store(true, Ordering::Release);
    controller.coordinator.submissions.changed.notify_one();
    let shutdown = tokio::time::timeout(Duration::from_secs(2), async {
        controller.finish_exchange_owner().await?;
        provider.shutdown().await?;
        controller.finish_session_events().await
    })
    .await;
    reader.abort();
    scenario?;
    shutdown.context("early Stop test owner did not shut down")?
}

/// Closing one session must preserve a sibling invocation owned by the shared runtime.
#[tokio::test]
async fn owner_close_preserves_shared_runtime_sibling() -> Result<()> {
    use crate::provider::mock_response::MockResponseCommand;
    let fixture = owner_transition_fixture().await?;
    let registry = fixture.service.registry().await?;
    let sibling_record = prepare_new_session(
        forge_provider_fixtures::catalog(),
        std::path::Path::new(&registry.initialize.data_root),
        &registry.initialize.client_id,
        "mock",
        false,
        &fixture.session,
        &json!({"name":"shutdown sibling"}),
        1,
    )?;
    let sibling = registry.resolve(&sibling_record.id).await?;
    let sibling_registry = sibling.broker.lock().await.execution_registry();
    let sibling_engine = sibling_registry
        .owner(crate::provider::ThreadOwner::root(&sibling_record.id))
        .await?;
    assert!(Arc::ptr_eq(&fixture.provider, &sibling.provider_handle()));
    sibling.start_provider(&fixture.sink).await;
    let script = fixture.provider.mock_response_control().unwrap();
    let hold = script
        .dispatch(
            &sibling_record.id,
            MockResponseCommand::Hold {
                mode: None,
                any_session: false,
            },
        )
        .await?;
    sibling.attach_input(&fixture.sink).await?;
    prompt::apply(&sibling, Request { id: 701, method: "session.active.prompt.submit".into(),
        params: json!({"operation_id":"shared-sibling-input","text":"Keep running while another session closes"}) }, &fixture.sink).await?;
    let result = async {
        script
            .dispatch(
                &sibling_record.id,
                MockResponseCommand::Wait {
                    id: hold["id"].as_str().unwrap().into(),
                },
            )
            .await?;
        fixture
            .controller
            .input_stopping
            .store(true, Ordering::Release);
        fixture
            .controller
            .coordinator
            .submissions
            .changed
            .notify_one();
        fixture.controller.finish_exchange_owner().await?;
        anyhow::ensure!(
            sibling_engine.active_invocation_snapshot()?.is_some(),
            "closing one owner collected its sibling"
        );
        script
            .dispatch(
                &sibling_record.id,
                MockResponseCommand::Release {
                    id: hold["id"].as_str().unwrap().into(),
                },
            )
            .await?;
        while sibling_engine.active_invocation_snapshot()?.is_some()
            || sibling.coordinator.execution.available_permits() == 0
        {
            tokio::task::yield_now().await;
        }
        Ok::<(), anyhow::Error>(())
    }
    .await;
    result.context("shared sibling did not survive owner close")?;
    fixture
        .service
        .shutdown(Duration::from_secs(5))
        .await
        .context("shared runtime shutdown failed")?;
    fixture.reader.abort();
    Ok(())
}

/// Wait until every submitted input settled into a finished exchange and the owner is idle.
pub(super) async fn settle_exchanges(
    controller: &SessionController,
    session_id: &str,
    count: usize,
) -> Result<()> {
    loop {
        // Read storage only once execution is idle and the queue has drained. Opening a writable
        // store at every poll validated the schema each time and contended with the owner's own
        // writes, which cost most of half a second per settled exchange; the pooled read-only
        // handle sees every queued write without either cost.
        if controller.coordinator.execution.available_permits() == 1
            && controller
                .coordinator
                .submissions
                .snapshot()?
                .messages
                .is_empty()
        {
            let exchanges = crate::storage::HistoryReader::current(&controller.data_root)?
                .list_exchange(session_id)?;
            if exchanges.len() == count && exchanges.iter().all(|exchange| exchange.is_finished()) {
                return Ok(());
            }
        }
        tokio::task::yield_now().await;
    }
}

/// Submit one user input at the queue's current control revision, as the editor does, so input
/// submitted after a control operation such as undo resumes the suspended queue.
pub(super) async fn submit_input(
    service: &super::super::SessionFixture,
    controller: &SessionController,
    session_id: &str,
    request_id: u64,
    input_id: &str,
    text: &str,
    sink: &forge_protocol::outbound::MessageSender,
) -> Result<()> {
    let control_revision = controller
        .coordinator
        .submissions
        .snapshot()?
        .control_revision;
    service
        .dispatch(
            Some(session_id.to_owned()),
            Request {
                id: request_id,
                method: "session.active.input.apply".into(),
                params: json!({"id":input_id,"control_revision":control_revision,
                    "action":{"kind":"submit","message":{
                    "id":input_id,"text":text,"intent":"auto","attachments":[]}}}),
            },
            sink,
        )
        .await
}

/// Start a session's provider and finish its first exchange, so the session holds provider
/// history that a fork copies. A session that ran no turn has none, and its fork copies nothing.
pub(super) async fn finish_first_exchange(
    service: &super::super::SessionFixture,
    controller: &std::sync::Arc<SessionController>,
    session_id: &str,
    sink: &forge_protocol::outbound::MessageSender,
) -> Result<()> {
    controller.start_provider(sink).await;
    controller.attach_input(sink).await?;
    submit_input(
        service,
        controller,
        session_id,
        10,
        "settled-input",
        "Remember the word harbor",
        sink,
    )
    .await?;
    settle_exchanges(controller, session_id, 1).await
}

/// Conversation undo rewinds the provider's own history and keeps the provider session, so the
/// next prompt carries no replayed transcript.
#[tokio::test]
async fn conversation_undo_rewinds_native_history_and_keeps_provider_session() -> Result<()> {
    use crate::provider::mock_response::MockResponseCommand;
    let root = tempfile::tempdir()?;
    crate::checks::configure_fixture(root.path());
    let service = super::bootstrap::service();
    service.open_session(1, initialize(&root, "mock")).await?;
    let registry = service.registry().await?;
    let session_id = registry.initial_session_id().to_owned();
    let controller = registry.resolve(&session_id).await?;
    let script = controller
        .provider_handle()
        .mock_response_control()
        .context("mock controls missing")?;
    let (sink, mut output) = forge_protocol::outbound::channel();
    let responses = Arc::new(std::sync::Mutex::new(Vec::<serde_json::Value>::new()));
    let received = responses.clone();
    let reader = tokio::spawn(async move {
        while let Some(frame) = output.recv().await? {
            received
                .lock()
                .unwrap()
                .push(serde_json::from_slice(frame.bytes())?);
        }
        Ok::<(), anyhow::Error>(())
    });
    controller.start_provider(&sink).await;
    controller.attach_input(&sink).await?;
    let scenario = async {
        submit_input(&service, &controller, &session_id, 10, "kept-input", "Keep this exchange", &sink).await?;
        settle_exchanges(&controller, &session_id, 1).await?;
        submit_input(&service, &controller, &session_id, 11, "removed-input", "Roll back this exchange", &sink)
            .await?;
        settle_exchanges(&controller, &session_id, 2).await?;
        let store = crate::storage::SqliteStore::open(&controller.data_root)?;
        let exchanges = store.list_exchange(&session_id)?;
        let native = script
            .dispatch(&session_id, MockResponseCommand::History)
            .await?;
        let checkpoints = native["checkpoints"]
            .as_array()
            .context("history checkpoints missing")?
            .clone();
        assert_eq!(checkpoints.len(), 2, "{native}");
        assert_eq!(
            exchanges[0].native_checkpoint(),
            checkpoints[0].as_str()
        );
        let provider_session = store.load_session(&session_id)?.unwrap().provider_session_id;
        assert!(provider_session.is_some());

        let removed = exchanges[1].id.clone();
        service
            .dispatch(
                Some(session_id.clone()),
                Request {
                    id: 20,
                    method: "session.active.command.apply".into(),
                    params: json!({"operation_id":"rewind-undo","action":"undo","rollback":{
                        "scope":"conversation","exchange_id":removed,"latest_exchange_id":removed}}),
                },
                &sink,
            )
            .await?;
        let response = loop {
            let response = responses
                .lock()
                .unwrap()
                .iter()
                .find(|message| message["id"] == 20)
                .cloned();
            if let Some(response) = response {
                break response;
            }
            tokio::task::yield_now().await;
        };
        assert!(response["error"].is_null(), "{response}");

        let native = script
            .dispatch(&session_id, MockResponseCommand::History)
            .await?;
        assert_eq!(native["checkpoints"], json!([checkpoints[0]]));
        let store = crate::storage::SqliteStore::open(&controller.data_root)?;
        let session = store.load_session(&session_id)?.unwrap();
        assert_eq!(session.provider_session_id, provider_session);
        assert_eq!(
            session.provider_checkpoint_id.as_deref(),
            checkpoints[0].as_str()
        );
        assert_eq!(
            store.list_exchange(&session_id)?[1].disposition(),
            crate::exchange::HistoryDisposition::RolledBack
        );

        let hold = script
            .dispatch(
                &session_id,
                MockResponseCommand::Hold {
                    mode: None,
                    any_session: false,
                },
            )
            .await?;
        let hold_id = hold["id"].as_str().context("hold id missing")?.to_owned();
        submit_input(&service, &controller, &session_id, 30, "after-undo", "Continue after undo", &sink).await?;
        let pending = script
            .dispatch(
                &session_id,
                MockResponseCommand::Wait {
                    id: hold_id.clone(),
                },
            )
            .await?;
        let prompt = pending["prompt"].as_str().context("held prompt missing")?;
        assert!(prompt.contains("Continue after undo"), "{prompt}");
        assert!(
            !prompt.contains("Roll back this exchange") && !prompt.contains("Keep this exchange"),
            "the next prompt must not replay retained history: {prompt}"
        );
        script
            .dispatch(&session_id, MockResponseCommand::Release { id: hold_id })
            .await?;
        settle_exchanges(&controller, &session_id, 3).await
    }
    .await;
    service.shutdown(Duration::from_secs(5)).await?;
    reader.abort();
    scenario
}

/// A reconnect captured while a turn is still running carries a transcript revision no lower
/// than the newest `document_changed` wake already sent. Wakes are not retained, so the
/// snapshot's revision is the only thing that heals an editor that missed one.
#[tokio::test]
async fn reconnect_during_a_running_turn_covers_every_sent_document_wake() -> Result<()> {
    use crate::provider::mock_response::MockResponseCommand;
    let root = tempfile::tempdir()?;
    crate::checks::configure_fixture(root.path());
    let service = super::bootstrap::service();
    service.open_session(1, initialize(&root, "mock")).await?;
    let registry = service.registry().await?;
    let session_id = registry.initial_session_id().to_owned();
    let controller = registry.resolve(&session_id).await?;
    let script = controller
        .provider_handle()
        .mock_response_control()
        .context("mock controls missing")?;
    let (sink, mut output) = forge_protocol::outbound::channel();
    let frames = Arc::new(std::sync::Mutex::new(Vec::<serde_json::Value>::new()));
    let received = frames.clone();
    let reader = tokio::spawn(async move {
        while let Some(frame) = output.recv().await? {
            received
                .lock()
                .unwrap()
                .push(serde_json::from_slice(frame.bytes())?);
        }
        Ok::<(), anyhow::Error>(())
    });
    controller.start_provider(&sink).await;
    controller.attach_input(&sink).await?;
    let newest_wake = || {
        frames
            .lock()
            .unwrap()
            .iter()
            .filter(|frame| frame["event"] == "document_changed")
            .filter_map(|frame| {
                let payload = &frame["payload"];
                payload["revision"]
                    .as_u64()
                    .map(|revision| (revision, payload["_live_owner_epoch"].as_str()))
            })
            .max_by_key(|(revision, _)| *revision)
            .map(|(revision, epoch)| (revision, epoch.map(str::to_owned)))
    };
    let scenario = async {
        let hold = script
            .dispatch(
                &session_id,
                MockResponseCommand::Hold {
                    mode: None,
                    any_session: false,
                },
            )
            .await?;
        let hold_id = hold["id"].as_str().context("hold id missing")?.to_owned();
        submit_input(
            &service,
            &controller,
            &session_id,
            10,
            "running-input",
            "Stay running",
            &sink,
        )
        .await?;
        script
            .dispatch(
                &session_id,
                MockResponseCommand::Wait {
                    id: hold_id.clone(),
                },
            )
            .await?;
        while newest_wake().is_none() {
            tokio::task::yield_now().await;
        }

        let reconnect = controller.exchange_owner.reconnect_snapshot(None).await?;
        let (response, confirmation) = reconnect.into_parts();
        let captured = response["timeline_revision"]
            .as_u64()
            .context("reconnect snapshot carries no transcript revision")?;
        let (sent, wake_epoch) = newest_wake().context("the running turn sent no document wake")?;
        assert!(
            captured >= sent,
            "reconnect captured revision {captured} behind sent wake {sent}"
        );
        {
            let wake_epoch = wake_epoch
                .as_deref()
                .context("document wake has no owner epoch")?;
            assert_eq!(
                response["live_publication"]["epoch"].as_str(),
                Some(wake_epoch)
            );
            assert!(response["live_publication"]["sequence"].is_u64());
            assert!(response.get("owner_publication").is_none());
        }
        controller
            .exchange_owner
            .confirm_reconnect_to(confirmation, Some(sink.clone()))
            .await?;
        script
            .dispatch(&session_id, MockResponseCommand::Release { id: hold_id })
            .await?;
        settle_exchanges(&controller, &session_id, 1).await
    }
    .await;
    service.shutdown(Duration::from_secs(5)).await?;
    reader.abort();
    scenario
}
