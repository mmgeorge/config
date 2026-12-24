use super::super::*;
use super::bootstrap::{initialize, submit_input};
use super::input::{
    admit_fixture_turn, apply_fixture_turn_start, native_fixture_address, start_fixture_session,
};
use crate::protocol::input::{ApplyInput, InputIntent};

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

/// Vary when the provider echoes the steer relative to the interrupt.
async fn steering_interrupt_checks_steer_consumption(timing: EchoTiming) -> Result<()> {
    let turn_changes = timing == EchoTiming::BeforeSuccessor;
    use crate::session::command::{
        CancellationOutcome, Command, CommandId, CommandOutcome, CommandRequest,
    };
    use crate::session::provider::test_support::{
        EventFixtureProvider, activity, host_fixture_provider,
    };
    use forge_provider_api::{
        CoveredInput, ItemEvent, ItemId, ItemStart, ProviderEvent, UserMessageStart,
        turn::{TurnEndReason, TurnOutcome},
    };

    let root = tempfile::tempdir()?;
    crate::session::checks::configure_fixture(root.path());
    let service = super::bootstrap::service();
    service.open_session(1, initialize(&root, "mock")).await?;
    let registry = service.registry().await?;
    let session = registry.initial_session_id().to_owned();
    let handle = registry.resolve(&session).await?;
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
                start.publish_started(1).await?;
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
                                    stop_reason: TurnEndReason::Normal,
                                }
                            },
                            _ = cancelled.wait_for(|cancelled| *cancelled) => {
                                interrupted.notify_one();
                                TurnOutcome::Interrupted
                            }
                        }
                    } else {
                        TurnOutcome::Completed {
                            stop_reason: TurnEndReason::Normal,
                        }
                    }
                } else if turn_changes && turn == 1 {
                    tokio::select! {
                        _ = finish.notified() => TurnOutcome::Completed {
                            stop_reason: TurnEndReason::Normal,
                        },
                        _ = cancelled.wait_for(|cancelled| *cancelled) => {
                            interrupted.notify_one();
                            TurnOutcome::Interrupted
                        }
                    }
                } else {
                    TurnOutcome::Completed {
                        stop_reason: TurnEndReason::Normal,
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
            let receipt = request.source.receipt().expect("steer receipt");
            steering.lock().unwrap().push(CoveredInput::new(
                receipt.id().clone(),
                receipt.attempt_id()?,
            ));
            Ok(())
        }
    });
    let provider =
        host_fixture_provider(&handle.services.observer.data_root, handle.services.observer.approvals.clone(), native);
    handle.services.provider.replace(provider.clone());
    handle
        .session
        .lock()
        .await
        .set_provider_for_test(provider);
    let (sink, frames) = forge_protocol::outbound::channel();
    let reader = super::bootstrap::drain_output(frames);
    submit_input(
        &service,
        &handle,
        &session,
        1,
        "opening",
        "Opening request",
        &sink,
    )
    .await?;
    let opening = starts.recv().await.context("opening turn did not start")?;
    while !handle.parent_input.is_active() {
        tokio::task::yield_now().await;
    }
    submit_input(
        &service,
        &handle,
        &session,
        2,
        "echoed-steer",
        "Use the verified approach",
        &sink,
    )
    .await?;
    while !handle
        .services.observer.timeline
        .lock()
        .map_err(|_| {
            crate::error::HarnessError::Rejected("session timeline lock poisoned".to_owned())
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
    let captured = super::super::cancellation::capture_steering_interrupt(&handle)?
        .context("pending steer was not captured")?;
    if timing == EchoTiming::BeforeInterrupt {
        use crate::session::timeline::ViewRequest;
        use forge_buffer::identity::{DocumentId, ViewId};

        let document = DocumentId("consumption".into());
        for _ in 0..2 {
            let opened = service
                .document(
                    Some(session.clone()),
                    ViewRequest::Open {
                        document: document.clone(),
                        view: ViewId("consumption-view".into()),
                        width: Default::default(),
                    },
                    &sink,
                )
                .await?;
            assert!(opened.into_open()?.can_interrupt_steering);
            let selected = super::super::cancellation::capture_steering_interrupt(&handle)?
                .context("reconnected document lost the steer")?;
            assert_eq!(selected.steering, captured.steering);
            service
                .document(
                    Some(session.clone()),
                    ViewRequest::Close {
                        document: document.clone(),
                    },
                    &sink,
                )
                .await?;
        }
        finish_opening.notify_one();
        while super::super::cancellation::capture_steering_interrupt(&handle)?.is_some() {
            tokio::task::yield_now().await;
        }
        // A fresh action can interrupt this steer, but the captured action cannot.
        submit_input(
            &service,
            &handle,
            &session,
            3,
            "later-steer",
            "More context",
            &sink,
        )
        .await?;
        while !handle
            .services.observer.timeline
            .lock()
            .map_err(|_| {
                crate::error::HarnessError::Rejected(
                    "session timeline lock poisoned".to_owned(),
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
        let later = super::super::cancellation::capture_steering_interrupt(&handle)?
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
        handle.services.observer.input.apply({
            let mut input =
                ApplyInput::submit("successor", "Run the next request", InputIntent::Queue)?
                    .operation;
            input.id = "queued-successor".into();
            input
        })?;
        finish_opening.notify_one();
        let successor = starts.recv().await.context("successor did not start")?;
        assert_ne!(successor.scope.exchange_id, opening.scope.exchange_id);
    }
    let control = handle.services.control.acquire().await?;
    let mut interrupt = std::pin::pin!(handle.sender.execute_identified(
        CommandRequest {
            id: CommandId::new("interrupt-captured")?,
            command: Command::CancelExchange(captured),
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
        settle_exchanges(&handle, &session, 1).await?;
    }
    let exchange = crate::history::ReadStore::current(&handle.services.observer.data_root)?
        .load_exchange(opening.scope.exchange_id.as_str())?
        .context("resumed exchange")?;
    let steer = exchange
        .input_node("echoed-steer")
        .context("original steer row disappeared")?;
    assert!(steer.consumption.is_consumed());
    assert_eq!(exchange.node_list.iter().filter(|node| {
        matches!(node, crate::session::ExchangeNode::ExchangeInput { prompt } if prompt.id == "echoed-steer")
    }).count(), 1);
    service.shutdown(Duration::from_secs(5)).await?;
    reader.abort();
    Ok(())
}

/// Wait until the session is idle and every submitted prompt has settled.
async fn settle_exchanges(
    handle: &SessionHandle,
    session_id: &str,
    count: usize,
) -> Result<()> {
    loop {
        // Read history after the queue drains to avoid contending with the session's writes.
        if handle.services.provider_slot.available_permits() == 1
            && handle.services.observer.input.snapshot()?.messages.is_empty()
        {
            let exchanges = crate::history::ReadStore::current(&handle.services.observer.data_root)?
                .list_exchange(session_id)?;
            if exchanges.len() == count && exchanges.iter().all(|exchange| exchange.is_finished()) {
                return Ok(());
            }
        }
        tokio::task::yield_now().await;
    }
}

/// steer before it acknowledges the first one.
#[tokio::test]
async fn steering_survives_a_dropped_scheduling_request() -> Result<()> {
    use crate::session::input::ScheduleResult;

    #[derive(Debug)]
    enum ControlChange {
        Unchanged,
        Cancellation,
    }
    for change in [ControlChange::Unchanged, ControlChange::Cancellation] {
        let root = tempfile::tempdir()?;
        let handle = start_fixture_session(root.path(), "steering-restart", None)?;
        let input_id = "first-steer";
        queue_prompt(&handle, input_id, "Keep the captured target")?;
        let permit = handle.services.provider_slot.acquire().await?;
        let mut steering = SteeringReceiptFixture::start(&handle).await?;
        let (sink, mut output) = forge_protocol::outbound::channel();
        let mut schedule = Box::pin(handle.sender.schedule_next_message(sink.clone()));
        assert!(futures_util::poll!(schedule.as_mut()).is_pending());
        drop(schedule);
        let command = steering
            .active
            .receive()
            .await
            .context("provider did not receive steering")?;
        let receipt = command
            .input
            .submission()
            .context("steering has no durable receipt")?;
        assert_eq!(
            receipt.record()?.input_message_id.as_deref(),
            Some(input_id)
        );
        let next_id = "next-steer";
        queue_prompt(&handle, next_id, "Use the same active turn")?;
        loop {
            let changed = handle.services.observer.input.changed.notified();
            match handle
                .sender
                .schedule_next_message(sink.clone())
                .await?
            {
                ScheduleResult::Started => break,
                ScheduleResult::Waiting => changed.await,
                ScheduleResult::QueueEmpty | ScheduleResult::WaitForTurn => {
                    crate::error::bail!("the queued steer lost its active turn");
                }
            }
        }
        let next = steering
            .active
            .receive()
            .await
            .context("the next steer did not reach the active turn")?;
        let next_receipt = next
            .input
            .submission()
            .context("the next steer has no receipt")?;
        assert_eq!(
            next_receipt.record()?.input_message_id.as_deref(),
            Some(next_id)
        );
        assert_eq!(
            receipt.record()?.send_state,
            crate::session::provider::submission::SubmissionStatus::Prepared
        );
        steering.accept(&handle, &receipt).await?;
        async {
            loop {
                let changed = handle.services.observer.input.changed.notified();
                if handle.services.observer.input.snapshot()?.messages.iter().any(|message| {
                    message.id.as_str() == input_id
                        && message.status() == crate::session::input::InputStatus::Accepted
                }) {
                    return Ok::<(), crate::error::HarnessError>(());
                }
                changed.await;
            }
        }
        .await?;
        // The original receipt remains observable after dispatch authority changes.
        match change {
            ControlChange::Unchanged => {}
            ControlChange::Cancellation => handle.services.cancellation.request_native_cancel(),
        }
        steering.complete(&handle, command).await?;
        async {
            loop {
                let changed = handle.services.observer.input.changed.notified();
                let snapshot = handle.services.observer.input.snapshot()?;
                assert!(
                    snapshot.messages.iter().all(|message| message.status()
                        != crate::session::input::InputStatus::Failed),
                    "processing an accepted receipt failed its input"
                );
                if snapshot
                    .messages
                    .iter()
                    .all(|message| message.id.as_str() != input_id)
                {
                    return Ok::<(), crate::error::HarnessError>(());
                }
                changed.await;
            }
        }
        .await?;
        handle.services.cancellation.arm();

        steering.accept(&handle, &next_receipt).await?;
        loop {
            let changed = handle.services.observer.input.changed.notified();
            if handle.services.observer.input.snapshot()?.messages.iter().any(|message| {
                message.id.as_str() == next_id
                    && message.status() == crate::session::input::InputStatus::Accepted
            }) {
                break;
            }
            changed.await;
        }
        steering.complete(&handle, next).await?;
        async {
            loop {
                let changed = handle.services.observer.input.changed.notified();
                let snapshot = handle.services.observer.input.snapshot()?;
                assert!(
                    snapshot.messages.iter().all(|message| message.status()
                        != crate::session::input::InputStatus::Failed)
                );
                if snapshot.messages.is_empty() {
                    return Ok::<(), crate::error::HarnessError>(());
                }
                changed.await;
            }
        }
        .await?;
        handle
            .sender
            .command_status(crate::session::command::CommandId::new(
                "settled-receipt-barrier",
            )?)
            .await?;
        while let Ok(frame) = output.try_recv() {
            if let forge_protocol::message::Message::Event(event) = frame.decode()? {
                assert!(
                    super::output::diagnostic(&event).is_none(),
                    "processing a successful receipt published failure: {:?}",
                    event
                );
            }
        }
        let exchanges = HistoryStore::read_only(&handle.services.observer.data_root)?
            .list_exchange(handle.services.observer.session_id())?;
        assert_eq!(
            exchanges.len(),
            1,
            "steering must not open another exchange"
        );
        assert_eq!(exchanges[0].id, steering.scope.exchange_id.as_str());
        steering.finish_turn(&handle)?;
        drop(steering);
        drop(permit);
        handle.finish_session_task().await?;
        let runtime = handle.session.lock().await.provider_threads();
        runtime.shutdown().await?;
    }
    Ok(())
}

struct SteeringReceiptFixture {
    active: crate::session::provider::ActiveSteering,
    scope: crate::session::provider::InvocationScope,
    stream: crate::session::provider::events::HarnessEventStream,
}

impl SteeringReceiptFixture {
    async fn start(handle: &SessionHandle) -> Result<Self> {
        let mut store = HistoryStore::open(&handle.services.observer.data_root)?;
        let (sender, scope, stream) = {
            let session = handle.services.observer.session_id();
            let mut exchange = crate::history::test::running_exchange("steering-restart");
            exchange.session_id = session.to_owned();
            exchange.agent_id = forge_thread_identity::primary_agent_id(session);
            let scope = start_steering_turn(handle, &mut store, &mut exchange).await?;
            let status = crate::session::phase::SessionPhase::Working {
                duration_ms: 0,
                started_at_ms: Some(30),
                activity: crate::session::phase::WorkflowActivity::Working,
                reasoning_summary: None,
                running_tool: None,
                execution: None,
            };
            handle
                .services.observer.timeline
                .lock()
                .map_err(|_| {
                    crate::error::HarnessError::Rejected(
                        "session timeline lock poisoned".to_owned(),
                    )
                })?
                .update_live(Some(exchange), status, false)?;
            let (sender, stream) = crate::session::provider::events::channel(scope.clone());
            (Some(sender), scope, stream)
        };
        Ok(Self {
            active: handle.parent_input.activate(sender)?,
            scope,
            stream,
        })
    }

    async fn accept(
        &self,
        handle: &SessionHandle,
        receipt: &Arc<crate::session::provider::submission::Submission>,
    ) -> Result<()> {
        let scope = &self.scope;
        let attempt = receipt.record()?.attempt_id.clone();
        receipt.bind_steering_scope(attempt.clone(), scope.clone())?;
        receipt.claim_steering(&handle.services.observer.data_root, scope.clone(), attempt).await?;
        receipt.sending(None)?;
        receipt.accepted(None)?;
        Ok(())
    }

    async fn complete(
        &mut self,
        handle: &SessionHandle,
        command: crate::session::provider::SteerCommand,
    ) -> Result<()> {
        command.complete(Ok(())).await;

        handle
            .services.observer
            .session_events()
            .push_observation(self.stream.try_recv()?)?;
        handle.sender.apply_provider_events(None).await?;
        Ok(())
    }

    /// Publish the provider result before stopping the session.
    fn finish_turn(&self, handle: &SessionHandle) -> Result<()> {
        let scope = &self.scope;
        let mut store = HistoryStore::open(&handle.services.observer.data_root)?;
        let mut timeline = handle.services.observer.timeline.lock().map_err(|_| {
            crate::error::HarnessError::Rejected("session timeline lock poisoned".to_owned())
        })?;
        let mut exchange = timeline
            .unfinished_exchange()
            .context("the fixture steering exchange disappeared")?
            .as_ref()
            .clone();
        let address = exchange
            .turn
            .last()
            .context("the fixture steering turn disappeared")?
            .provider()
            .clone();
        assert_eq!(&address.scope, scope);
        let now_ms = crate::session::provider::retry::now_ms();
        let result = forge_provider_api::TurnResult::new(
            forge_exchange::turn::TurnOutcome::Completed {
                stop_reason: forge_provider_api::turn::TurnEndReason::Normal,
            },
            now_ms,
            None,
            Vec::new(),
            Vec::new(),
            None,
        )?;
        let receipt =
            crate::session::provider::test_support::completed_turn(scope.clone(), result)?;
        let terminal = exchange
            .prepare_terminal_turn(&address, &receipt, now_ms)?
            .context("the fixture steering turn has no terminal evidence")?;
        exchange.apply_terminal_turn(&terminal);
        exchange.finish(crate::session::ExchangeOutcome::Complete, now_ms)?;
        store.save_exchange_close(&exchange, &[])?;
        timeline.update_live(
            Some(exchange.clone()),
            crate::session::phase::SessionPhase::Idle,
            false,
        )?;
        assert!(timeline.unfinished_exchange().is_none());
        assert_eq!(
            store
                .load_exchange(&exchange.id)?
                .context("the fixture steering close disappeared")?
                .state(),
            crate::session::ExchangeState::Complete,
        );
        Ok(())
    }
}

/// Losing the session preserves the original admitted turn.
#[tokio::test]
async fn session_loss_after_steering_acceptance_keeps_one_interrupted_turn() -> Result<()> {
    use crate::session::provider::mock_response::MockResponseCommand;
    use crate::session::provider::submission::SubmissionStatus;
    use forge_provider_api::testing::{
        TestHoldId, TestInputAcceptance, TestPromptScript, TestPromptStep, TestPromptTerminal,
    };

    let root = tempfile::tempdir()?;
    crate::session::checks::configure_fixture(root.path());
    let handle = start_fixture_session(root.path(), "steering-restart", None)?;
    let session = handle.services.observer.session_id().to_owned();
    let mock = handle
        .provider_handle()
        .mock_response_control()
        .context("mock control")?;
    let hold = TestHoldId::new("before-acceptance")?;
    mock.apply_command(
        &session,
        MockResponseCommand::Script {
            script: TestPromptScript {
                acceptance: TestInputAcceptance::AfterResponse,
                steps: vec![TestPromptStep::Barrier { id: hold.clone() }],
                terminal: TestPromptTerminal::Completed,
            },
        },
    )
    .await?;
    let (sink, mut output) = forge_protocol::outbound::channel();
    let reader = tokio::spawn(async move {
        while output.recv().await?.is_some() {}
        Ok::<(), crate::error::HarnessError>(())
    });
    handle.attach_input(&sink).await?;
    queue_prompt(&handle, "recover", "Keep the accepted prompt")?;
    mock.apply_command(
        &session,
        MockResponseCommand::Wait {
            id: hold.as_str().into(),
        },
    )
    .await?;

    let history = crate::history::test::raw_connection(&handle.services.observer.data_root)?;
    let (exchange, turn): (i64, i64) = history.query_row(
        "SELECT exchange.id, turn.id FROM exchange
         JOIN turn ON turn.exchange_id = exchange.id
         WHERE exchange.session_id = ?1 AND exchange.opening_input_id = 'recover'",
        [&session],
        |row| Ok((row.get(0)?, row.get(1)?)),
    )?;
    let attempt = handle
        .services.submissions
        .latest_input_record(&session, "recover")?
        .context("admitted input has no live send attempt")?;
    assert!(matches!(attempt.send_state, SubmissionStatus::Sending { .. }));
    let submission = handle.services.submissions.submission(&attempt.id)?;
    let exchange_id = exchange.to_string();
    loop {
        let started = handle
            .services.observer.timeline
            .lock()
            .expect("timeline lock")
            .live_exchange(&exchange_id)
            .is_some_and(|live| {
                live.turn
                    .iter()
                    .any(|t| t.provider().scope.turn_id.as_str() == turn.to_string())
            });
        if started {
            break;
        }
        tokio::task::yield_now().await;
    }

    // Hold the session state while the native acknowledgment reaches the live attempt.
    // The session exits before it processes the next provider event.
    let live = handle.session.lock().await;
    let mut acceptance = submission.acceptance();
    mock.apply_command(
        &session,
        MockResponseCommand::Release {
            id: hold.as_str().into(),
        },
    )
    .await?;
    acceptance.wait_for(|accepted| *accepted).await?;
    assert!(matches!(
        submission.record()?.send_state,
        SubmissionStatus::Accepted { .. }
    ));
    handle.input_stopping.store(true, Ordering::Release);
    handle.services.observer.input.changed.notify_one();
    let session_task = handle
        .session_task
        .lock()
        .await
        .take()
        .context("missing session task")?;
    session_task.abort();
    assert!(session_task.await.is_err_and(|error| error.is_cancelled()));
    let runtime = live.provider_threads();
    drop(live);
    handle
        .stop_session_tasks("after losing the session")
        .await?;
    runtime.shutdown().await?;
    drop(submission);
    drop(handle);
    reader.abort();

    let reopened = start_fixture_session(root.path(), "steering-restart", Some(&session))?;
    assert!(reopened.services.observer.input.snapshot()?.messages.is_empty());
    let exchanges = HistoryStore::read_only(&reopened.services.observer.data_root)?.list_exchange(&session)?;
    let [recovered] = exchanges.as_slice() else {
        crate::error::bail!("acceptance recovery changed the exchange count");
    };
    assert_eq!(recovered.id, exchange.to_string());
    assert_eq!(recovered.prompt, "Keep the accepted prompt");
    assert_eq!(recovered.state(), crate::session::ExchangeState::Running);
    // Settlement saves turn output,
    // so an interrupted session retains the allocated turn row without saved output.
    let turn_count: i64 = crate::history::test::raw_connection(&reopened.services.observer.data_root)?.query_row(
        "SELECT COUNT(*) FROM turn WHERE exchange_id = ?1 AND id = ?2",
        rusqlite::params![exchange, turn],
        |row| row.get(0),
    )?;
    assert_eq!(turn_count, 1);
    reopened.finish_session_task().await?;
    Ok(())
}

/// An uncommitted steer cannot add a transcript row when the session reopens.
#[tokio::test]
async fn session_loss_drops_uncommitted_steering() -> Result<()> {
    let root = tempfile::tempdir()?;
    let handle = start_fixture_session(root.path(), "steering-restart", None)?;
    let session = handle.session.lock().await.snapshot()?.session;
    let mut exchange = crate::history::test::running_exchange("steering-restart");
    exchange.session_id = session.id.clone();
    exchange.agent_id = session.primary_agent_id;
    let mut store = HistoryStore::open(&handle.services.observer.data_root)?;

    let (input, submission) = claim_steering_input(&handle, &mut store, &mut exchange).await?;
    submission.sending(None)?;
    submission.accepted(None)?;
    {
        // Stop the session before it can process the receipt or finish the seeded turn.
        handle.input_stopping.store(true, Ordering::Release);
        handle.services.observer.input.changed.notify_one();
        let session_task = handle
            .session_task
            .lock()
            .await
            .take()
            .context("missing session task")?;
        session_task.abort();
        assert!(session_task.await.is_err_and(|error| error.is_cancelled()));
        handle
            .stop_session_tasks("after losing the session")
            .await?;
        let retained = store
            .load_exchange(&exchange.id)?
            .context("original steering exchange")?;
        assert!(retained.input_node(input.as_str()).is_none());
        assert!(handle.services.observer.input.pending.get(input.as_str()).is_none());
    }
    drop(submission);
    drop(handle);
    drop(store);

    for _ in 0..2 {
        let reopened = start_fixture_session(root.path(), "steering-restart", Some(&session.id))?;
        let history = HistoryStore::read_only(&reopened.services.observer.data_root)?.list_exchange(&session.id)?;
        assert_eq!(
            history.len(),
            1,
            "reopening the session started a new provider exchange"
        );
        assert_eq!(history[0].id, exchange.id);
        // Settlement saves turn output. The interrupted session retains the exchange opening.
        assert!(history[0].turn.is_empty());
        assert!(history[0].input_node(input.as_str()).is_none());
        assert!(reopened.services.observer.input.pending.get(input.as_str()).is_none());
        assert!(reopened.services.observer.input.snapshot()?.messages.is_empty());
        reopened.finish_session_task().await?;
    }
    Ok(())
}

/// Bind the prompt to its provider turn without registering for its receipt.
async fn claim_steering_input(
    handle: &SessionHandle,
    store: &mut HistoryStore,
    exchange: &mut crate::session::Exchange,
) -> Result<(
    crate::session::command::InputId,
    Arc<crate::session::provider::submission::Submission>,
)> {
    use crate::session::input::{InputStatus, InputRoute};
    use crate::session::provider::submission::SubmissionPolicy;
    let scope = start_steering_turn(handle, store, exchange).await?;
    let input = queue_prompt(handle, "accepted-steer", "Keep the accepted prompt")?;
    let queue = &handle.services.observer.input;
    let message = queue
        .claim(input.id.as_str(), input.revision, InputRoute::Steering)?
        .context("claimed steering input")?
        .message;
    let request = handle
        .session
        .lock()
        .await
        .input_submission_request(
            crate::session::provider::ProviderInput::from_message(&message),
            crate::session::provider::PromptMode::Chat,
        )?;
    let submission = handle.services.submissions.prepare_input_request(
        &request,
        handle.provider_handle().descriptor().kind.clone(),
        SubmissionPolicy::Editable(input.id.clone()),
    )?;
    queue.set_status(
        input.id.as_str(),
        Some(InputStatus::Sending),
        Some(submission.id().into()),
        None,
    )?;
    let attempt = submission.record()?.attempt_id.clone();
    submission.bind_steering_scope(attempt.clone(), scope.clone())?;
    submission.claim_steering(&handle.services.observer.data_root, scope.clone(), attempt).await?;
    Ok((input.id, submission))
}

async fn start_steering_turn(
    handle: &SessionHandle,
    store: &mut HistoryStore,
    exchange: &mut crate::session::Exchange,
) -> Result<crate::session::provider::InvocationScope> {
    store.save_allocated_exchange_opening(exchange, None, None)?;
    let scope = admit_fixture_turn(store, &*handle.session.lock().await, exchange, 29)?;
    let address = native_fixture_address(scope);
    apply_fixture_turn_start(store, exchange, &address, 30)?;
    Ok(address.scope)
}


/// Accept a draft into the actual queue without starting its legacy readiness listener.
fn queue_prompt(
    handle: &SessionHandle,
    id: &str,
    text: &str,
) -> Result<crate::session::command::InputRevision> {
    let mut operation = ApplyInput::submit(id, text, InputIntent::Auto)?.operation;
    operation.id = format!("submit-{id}");
    handle.services.observer.input.apply(operation)?;
    let message = handle
        .services.observer.input
        .snapshot()?
        .messages
        .into_iter()
        .find(|message| message.id.as_str() == id)
        .unwrap();
    Ok(crate::session::command::InputRevision {
        id: message.id,
        revision: message.revision,
    })
}
