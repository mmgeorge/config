use super::super::SessionController;
use super::bootstrap::initialize;
use super::owner_fixture::owner_transition_fixture;
use crate::error::{Context, Result};
use crate::protocol::input::{ApplyInput, CancelTurn, InputIntent};
use forge_protocol::RpcRequest;
use std::sync::Arc;
use std::sync::atomic::Ordering;
use std::time::Duration;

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
    let mut descriptor = forge_test::provider::catalog()
        .descriptor(&forge_test::provider::catalog().nonselectable_id().unwrap())?;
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
        provider,
    );
    *controller.provider.write().unwrap() = provider.clone();
    controller
        .broker
        .lock()
        .await
        .set_provider_for_test(provider);
    let (sink, frames) = forge_protocol::outbound::channel();
    let reader = super::bootstrap::drain_output(frames);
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
    controller
        .input_request(
            forge_protocol::RpcRequest::into_request(
                {
                    let mut input =
                        ApplyInput::submit("held-followup", "Later", InputIntent::Queue);
                    input.operation.control_revision = paused.control_revision;
                    input
                },
                2,
            )?,
            crate::protocol::RuntimeMethod::SessionInputApply,
            &sink,
        )
        .await?;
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
        let request = CancelTurn {
            operation_id: Some("stop-with-question".into()),
            restore_prompt_if_no_output: Some(true),
        }
        .into_request(3)?;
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
            crate::error::bail!("expected exactly one committed reply in the next native request");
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

#[tokio::test(start_paused = true)]
async fn document_projects_admitted_inputs_while_the_exchange_owner_is_busy() -> Result<()> {
    use crate::buffer::session::PresentationRequest;
    use forge_buffer::{
        identity::{DocumentId, ViewId},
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
    let revision = opened.into_open()?.transcript.revision;
    let (sink, mut frames) = forge_protocol::outbound::channel();
    let owner_busy = fixture.controller.broker.lock().await;
    let submit = |id, prompt: &'static str, intent| {
        fixture.controller.input_request(
            forge_protocol::RpcRequest::into_request(
                ApplyInput::submit(prompt, prompt, intent),
                id,
            )
            .unwrap(),
            crate::protocol::RuntimeMethod::SessionInputApply,
            &sink,
        )
    };
    let mut first = std::pin::pin!(submit(3, "first follow-up", InputIntent::Queue));
    let mut steer = std::pin::pin!(submit(4, "pending steer", InputIntent::Auto));
    let mut follow_up = std::pin::pin!(submit(5, "pending follow-up", InputIntent::Queue));
    for wait in [first.as_mut(), steer.as_mut(), follow_up.as_mut()] {
        assert!(futures_util::poll!(wait).is_pending());
        let frame = frames.recv().await?.context("admission transport closed")?;
        let event: forge_protocol::message::SessionEvent = frame.decode()?;
        assert_eq!(event.event, "input_received");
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
    let initial = fixture
        .service
        .document(
            Some(fixture.session.clone()),
            PresentationRequest::Sync {
                document: document.clone(),
                revision,
            },
            &sink,
        )
        .await?
        .into_sync()?;
    assert!(initial.can_interrupt_steering);
    let rows = initial
        .status
        .as_ref()
        .context("pending follow-up status")?
        .block
        .iter()
        .flat_map(|block| block.text.rows())
        .collect::<Vec<_>>();
    assert!(rows.iter().any(|row| row.contains("pending follow-up")));
    assert!(!rows.iter().any(|row| row.contains("pending steer")));
    tokio::time::advance(std::time::Duration::from_millis(64)).await;
    let synced = fixture
        .service
        .document(
            Some(fixture.session.clone()),
            PresentationRequest::Sync { document, revision },
            &sink,
        )
        .await?;
    let synced = synced.into_sync()?;
    assert!(synced.can_interrupt_steering);
    let lines: Vec<_> = synced
        .status
        .as_ref()
        .context("revealed steering status")?
        .block
        .iter()
        .flat_map(|block| block.text.rows())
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
    tokio::time::resume();
    drop(owner_busy);
    let (first, steer, follow_up) = tokio::join!(first, steer, follow_up);
    first?;
    steer?;
    follow_up?;
    fixture.service.shutdown(Duration::from_secs(5)).await?;
    fixture.reader.abort();
    Ok(())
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
        forge_test::provider::catalog()
            .descriptor(&forge_test::provider::catalog().nonselectable_id().unwrap())?,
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
                    finish.notified().await;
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
                    } else {
                        TurnOutcome::Completed {
                            stop_reason: TurnCompletionReason::Normal,
                        }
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
    let provider =
        host_fixture_provider(&controller.data_root, controller.permission.clone(), native);
    *controller.provider.write().unwrap() = provider.clone();
    controller
        .broker
        .lock()
        .await
        .set_provider_for_test(provider);
    let (sink, frames) = forge_protocol::outbound::channel();
    let reader = super::bootstrap::drain_output(frames);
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
        .map_err(|_| {
            crate::error::HarnessError::Rejected("session presentation lock poisoned".to_owned())
        })?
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
            assert!(opened.into_open()?.can_interrupt_steering);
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
            .map_err(|_| {
                crate::error::HarnessError::Rejected(
                    "session presentation lock poisoned".to_owned(),
                )
            })?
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
        controller.coordinator.submissions.apply({
            let mut input =
                ApplyInput::submit("successor", "Run the next request", InputIntent::Queue)
                    .operation;
            input.id = "queued-successor".into();
            input
        })?;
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
    assert!(matches!(
        outcome,
        Some(CommandOutcome::Cancelled(CancellationOutcome::NoWork))
    ));
    finish_opening.notify_one();
    if !turn_changes {
        settle_exchanges(&controller, &session, 1).await?;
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
            forge_protocol::RpcRequest::into_request(
                {
                    let mut input = ApplyInput::submit(input_id, text, InputIntent::Auto);
                    input.operation.control_revision = control_revision;
                    input
                },
                request_id,
            )?,
            sink,
        )
        .await
}
