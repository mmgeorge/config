use super::*;

/// Reopen without replay, then attach the saved check to the next opening input.
#[tokio::test]
async fn detached_recovery_delivers_completed_check_on_next_exchange() -> Result<()> {
    let root = tempfile::tempdir()?;
    crate::checks::configure_fixture(root.path());
    let broker = HarnessBroker::initialize(
        forge_test::provider::catalog(),
        mock_session(root.path(), "check-results"),
    )?;
    let session_record = broker.snapshot()?.session;
    let session = session_record.id.clone();
    let mut exchange = crate::storage::test::running_exchange("check-owner");
    exchange.session_id = session.clone();
    exchange.agent_id = session_record.primary_agent_id;
    let mut run = completed_check_fixture(&session, "completed-check");
    run.workspace = root.path().display().to_string();
    run.state = crate::checks::CheckState::Failed;
    run.commands.push(crate::checks::CommandCheck {
        id: "command".into(),
        command: "fixture".into(),
        selected: true,
        state: crate::checks::CheckState::Failed,
        started_at_ms: Some(1),
        completed_at_ms: Some(2),
        exit_code: Some(1),
        error: Some("fixture failure".into()),
        evidence: None,
        reused_from: None,
        context: None,
        output_bytes: 0,
        live_output: Default::default(),
        preview: String::new(),
        result: None,
        adapter_progress: None,
    });
    let mut store = SqliteStore::open(&broker.data_root)?;
    store.save_allocated_exchange_opening(&mut exchange, None, None)?;
    let scope = admit_fixture_turn(&mut store, &broker, &exchange, 1)?;
    retain_completed_check_fixture(&mut store, &broker.data_root, &exchange, &scope, run)?;
    for id in ["second", "third"] {
        let run = completed_check_fixture(&session, id);
        retain_completed_check_fixture(&mut store, &broker.data_root, &exchange, &scope, run)?;
    }
    exchange.pause(100);
    drop(store);
    let user_input = &broker.observer().input;
    {
        let mut draft = crate::protocol::input::ApplyInput::submit(
            "draft",
            "Keep this unrelated draft paused",
            crate::input::InputIntent::Queue,
        )
        .operation;
        draft.id = "queued-draft".into();
        let update = user_input.apply(draft)?;
        assert!(update.error.is_none());
    }
    user_input.suspend(true, None)?;
    drop(broker);
    {
        let controller = receipt_test_controller_with_session(root.path(), &session).await?;
        controller
            .exchange_owner
            .command_status(crate::exchange::command::CommandId::new("replay-barrier")?)
            .await?;
        let pending = controller.observer.pending.snapshot();
        let runs: Vec<_> = pending.iter().map(|message| message.id.as_str()).collect();
        assert_eq!(
            runs,
            [
                "check-result:completed-check",
                "check-result:second",
                "check-result:third",
            ]
        );
        assert!(
            controller
                .coordinator
                .submissions
                .snapshot()?
                .messages
                .is_empty()
        );
        let retained = crate::storage::HistoryReader::current(&controller.data_root)?
            .load_exchange(&exchange.id)?
            .context("parked result owner after shutdown")?;
        assert_eq!(
            retained.state(),
            crate::exchange::ExchangeState::Interrupted
        );
        controller.finish_exchange_owner().await?;
    }
    let controller = receipt_test_controller_with_session(root.path(), &session).await?;
    let mock = controller
        .provider_handle()
        .mock_response_control()
        .context("mock control")?;
    use crate::provider::mock_response::MockResponseCommand;
    let held = mock
        .dispatch(
            &session,
            MockResponseCommand::Hold {
                mode: None,
                any_session: false,
            },
        )
        .await?;
    let (sink, mut output) = forge_protocol::outbound::channel();
    let reader = tokio::spawn(async move {
        while output.recv().await?.is_some() {}
        Ok::<(), crate::error::HarnessError>(())
    });
    controller.attach_input(&sink).await?;
    queued_offer_input(&controller, "fresh", "A new request")?;
    let crate::provider::mock_response::MockReply::Held { id: hold } = held else {
        crate::error::bail!("mock hold identity")
    };
    let delivered = mock
        .dispatch(&session, MockResponseCommand::Wait { id: hold.clone() })
        .await?;
    let crate::provider::mock_response::MockReply::Pending { prompt, .. } = delivered else {
        crate::error::bail!("delivered prompt missing")
    };
    assert_eq!(
        prompt
            .matches("<check_result run_id=\"completed-check\"")
            .count(),
        1,
        "{prompt}"
    );
    assert!(prompt.ends_with("A new request"), "{prompt}");
    let history = SqliteStore::read_only(&controller.data_root)?;
    let fresh = history.latest_exchange(&session)?.context("new exchange")?;
    assert_ne!(fresh.id, exchange.id);
    let db = crate::storage::test::raw_connection(&controller.data_root)?;
    mock.dispatch(&session, MockResponseCommand::Release { id: hold })
        .await?;
    let permit = controller
        .coordinator
        .execution
        .clone()
        .acquire_owned()
        .await?;
    drop(permit);
    let remaining: usize = db.query_row(
        "SELECT count(*) FROM pending_messages WHERE recipient_session_id = ?1",
        [&session],
        |row| row.get(0),
    )?;
    assert_eq!(remaining, 0);
    controller.finish_exchange_owner().await?;
    reader.abort();
    Ok(())
}

/// Commit a completed tool run and its admission through the active history boundary.
fn retain_completed_check_fixture(
    store: &mut SqliteStore,
    data_root: &std::path::Path,
    exchange: &crate::exchange::Exchange,
    scope: &crate::provider::InvocationScope,
    mut run: crate::checks::CheckRun,
) -> Result<()> {
    #[derive(serde::Serialize)]
    #[serde(tag = "state", rename_all = "snake_case")]
    enum Receipt<'a> {
        Admitted {
            scope: &'a crate::provider::InvocationScope,
            call_id: &'a str,
            request: crate::checks::RunRequest,
            run_id: &'a str,
        },
    }
    let receipt = Receipt::Admitted {
        scope,
        call_id: &run.id,
        request: Default::default(),
        run_id: &run.id,
    };
    *run.owner = crate::timeline::TimelineOwner::exchange(exchange);
    let pending = store
        .event_check_write(&run, Some(&crate::codec::to_vec(&receipt)?))?
        .context("check fixture has no exchange owner")?;
    let writer = crate::storage::writer::HistoryWriter::for_root(data_root)?;
    for message in pending {
        writer.publish_pending(message);
    }
    Ok(())
}

/// Create deterministic successful check evidence without executing a command.
fn completed_check_fixture(session: &str, id: &str) -> crate::checks::CheckRun {
    crate::checks::CheckRun {
        id: id.into(),
        owner: Box::new(crate::timeline::TimelineOwner::session(session)),
        revision: 0,
        context: None,
        lifecycle: Vec::new(),
        shell: forge_checks::CheckShell::System,
        executable: None,
        workspace: ".".into(),
        environment_digest: "fixture".into(),
        started_at_ms: 1,
        completed_at_ms: Some(2),
        cancelled_inputs: None,
        cancelled_run_id: None,
        state: crate::checks::CheckState::Passed,
        progress: Default::default(),
        planned_tests: None,
        workspace_identity: None,
        workspace_digest: Default::default(),
        commands: Vec::new(),
    }
}

/// Reopen the same mock session so the real owner recovers its persisted check result.
async fn receipt_test_controller_with_session(
    root: &std::path::Path,
    session: &str,
) -> Result<Arc<SessionController>> {
    SessionController::new(HarnessBroker::initialize(
        forge_test::provider::catalog(),
        InitializeRequest {
            session_id: Some(session.into()),
            ..mock_session(root, "check-results")
        },
    )?)
    .await
}

/// Steering remains owner-controlled after its offer waiter drops, and handoff precedes acknowledgment.
#[tokio::test]
async fn steering_owner_retains_dropped_offer_and_settles_receipt_after_handoff() -> Result<()> {
    #[derive(Debug)]
    enum ControlChange {
        Unchanged,
        Cancellation,
    }
    for change in [ControlChange::Unchanged, ControlChange::Cancellation] {
        let root = tempfile::tempdir()?;
        let controller = receipt_test_controller(root.path()).await?;
        let input_id = "owned-steering";
        let input = queued_offer_input(&controller, input_id, "Keep the captured target")?;
        let execution = controller.coordinator.execution.acquire().await?;
        let mut steering = SteeringReceiptFixture::start(&controller).await?;
        let ordering = Arc::new(tokio::sync::Semaphore::new(1));
        let control = controller
            .coordinator
            .control
            .clone()
            .acquire_owned()
            .await?;
        let order = ordering.clone().acquire_owned().await?;
        let (sink, mut output) = forge_protocol::outbound::channel();
        let mut offered = Box::pin(controller.exchange_owner.offer_steering(
            crate::exchange::SteeringDeliveryOffer {
                direct: None,
                input,
                control,
                order,
            },
            sink.clone(),
        ));
        assert!(futures_util::poll!(offered.as_mut()).is_pending());
        drop(offered);
        let command = steering
            .active
            .receive()
            .await
            .context("owned steering was not delivered")?;
        let receipt = command
            .input
            .submission()
            .context("steering has no durable receipt")?;
        assert_eq!(
            receipt.record()?.input_message_id.as_deref(),
            Some(input_id)
        );
        let handoff = ordering.clone().acquire_owned().await?;
        assert_eq!(
            receipt.record()?.delivery,
            crate::provider::submission::SendAttemptState::Prepared
        );
        drop(handoff);
        steering.accept(&controller, &receipt).await?;
        async {
            loop {
                let changed = controller.coordinator.submissions.changed.notified();
                if controller
                    .coordinator
                    .submissions
                    .snapshot()?
                    .messages
                    .iter()
                    .any(|message| {
                        message.id == input_id
                            && message.delivery() == crate::input::InputDelivery::Accepted
                    })
                {
                    return Ok::<(), crate::error::HarnessError>(());
                }
                changed.await;
            }
        }
        .await?;
        // The original receipt remains observable after dispatch authority changes.
        match change {
            ControlChange::Unchanged => {}
            ControlChange::Cancellation => controller.cancellation.request_native_cancel(),
        }
        steering.complete(&controller, command).await?;
        async {
            loop {
                let changed = controller.coordinator.submissions.changed.notified();
                let snapshot = controller.coordinator.submissions.snapshot()?;
                assert!(
                    snapshot
                        .messages
                        .iter()
                        .all(|message| message.delivery() != crate::input::InputDelivery::Failed),
                    "accepted receipt completion failed its input"
                );
                if snapshot.messages.is_empty() {
                    return Ok::<(), crate::error::HarnessError>(());
                }
                changed.await;
            }
        }
        .await?;
        controller.cancellation.arm();

        // Reuse the same captured lane after receipt settlement, rather than recovering a fenced owner.
        let input = queued_offer_input(&controller, "reused-steering", "Use the same owner again")?;
        assert!(
            controller
                .exchange_owner
                .offer_steering(
                    crate::exchange::SteeringDeliveryOffer {
                        direct: None,
                        input,
                        control: controller
                            .coordinator
                            .control
                            .clone()
                            .acquire_owned()
                            .await?,
                        order: ordering.clone().acquire_owned().await?,
                    },
                    sink.clone()
                )
                .await?
        );
        let reused = steering
            .active
            .receive()
            .await
            .context("receipt settlement fenced subsequent steering")?;
        let reused_receipt = reused
            .input
            .submission()
            .context("reused steering has no receipt")?;
        steering.accept(&controller, &reused_receipt).await?;
        controller
            .exchange_owner
            .observe_input_receipt(
                crate::exchange::InputReceiptFact::Acceptance {
                    submission: reused_receipt.receipt_id().clone(),
                },
                None,
            )
            .await?;
        steering.complete(&controller, reused).await?;
        async {
            loop {
                let changed = controller.coordinator.submissions.changed.notified();
                let snapshot = controller.coordinator.submissions.snapshot()?;
                assert!(
                    snapshot
                        .messages
                        .iter()
                        .all(|message| message.delivery() != crate::input::InputDelivery::Failed)
                );
                if snapshot.messages.is_empty() {
                    return Ok::<(), crate::error::HarnessError>(());
                }
                changed.await;
            }
        }
        .await?;
        controller
            .exchange_owner
            .command_status(crate::exchange::command::CommandId::new(
                "settled-receipt-barrier",
            )?)
            .await?;
        while let Ok(frame) = output.try_recv() {
            if let forge_protocol::message::Message::Event(event) = frame.decode()? {
                assert!(
                    super::tests::output::diagnostic(&event).is_none(),
                    "successful receipt completion published failure: {:?}",
                    event
                );
            }
        }
        let exchanges = SqliteStore::read_only(&controller.data_root)?
            .list_exchange(controller.observer.session_id())?;
        let original = steering
            .observation
            .as_ref()
            .map(|(scope, _)| scope.exchange_id.as_str());
        assert_eq!(
            exchanges
                .iter()
                .map(|exchange| exchange.id.as_str())
                .collect::<Vec<_>>(),
            original.into_iter().collect::<Vec<_>>(),
            "steering must not manufacture a new foreground exchange"
        );
        steering.finish_turn(&controller)?;
        drop(steering);
        drop(execution);
        controller.finish_exchange_owner().await?;
        let registry = controller.broker.lock().await.execution_registry();
        registry.close().await?;
    }
    Ok(())
}

struct SteeringReceiptFixture {
    active: crate::provider::ActiveSteering,
    observation: Option<(
        crate::provider::InvocationScope,
        crate::provider::events::HarnessEventStream,
    )>,
}

impl SteeringReceiptFixture {
    async fn start(controller: &SessionController) -> Result<Self> {
        let mut store = SqliteStore::open(&controller.data_root)?;
        let (sender, observation) = {
            let session = controller.observer.session_id();
            let mut exchange = crate::storage::test::running_exchange("steering-owner");
            exchange.session_id = session.to_owned();
            exchange.agent_id = forge_thread_identity::primary_agent_id(session);
            let scope = seed_indexed_steering_turn(controller, &mut store, &mut exchange).await?;
            let status = crate::session::state_machine::SessionPhase::Working {
                duration_ms: 0,
                started_at_ms: Some(30),
                activity: crate::session::state_machine::WorkflowActivity::Working,
                reasoning_summary: None,
                running_tool: None,
                execution: None,
            };
            controller
                .presentation
                .lock()
                .map_err(|_| {
                    crate::error::HarnessError::Rejected(
                        "session presentation lock poisoned".to_owned(),
                    )
                })?
                .update_live_with_questions(Some(exchange), status, false, None)?;
            let (sender, stream) = crate::provider::events::channel(scope.clone());
            (Some(sender), Some((scope, stream)))
        };
        Ok(Self {
            active: controller.parent_input.activate(sender)?,
            observation,
        })
    }

    async fn accept(
        &self,
        controller: &SessionController,
        receipt: &Arc<crate::provider::submission::Submission>,
    ) -> Result<()> {
        if let Some((scope, _)) = &self.observation {
            let attempt = receipt.record()?.attempt_id;
            receipt.bind_steering_scope(attempt.clone(), scope.clone())?;
            SqliteStore::persist_provider_steering_claim(
                &controller.data_root,
                scope.clone(),
                receipt.clone(),
                attempt,
            )
            .await?;
        }
        receipt.sending(None)?;
        receipt.accepted(None)?;
        Ok(())
    }

    async fn complete(
        &mut self,
        controller: &SessionController,
        command: crate::provider::SteerCommand,
    ) -> Result<()> {
        command.complete(Ok(())).await;
        if let Some((_, stream)) = &mut self.observation {
            controller
                .observer
                .session_events()
                .push_observation(stream.try_recv()?)?;
            controller
                .exchange_owner
                .observe_provider_retained(None)
                .await?;
        }
        Ok(())
    }

    /// Give the synthetic native turn its terminal before owner shutdown begins.
    fn finish_turn(&self, controller: &SessionController) -> Result<()> {
        let Some((scope, _)) = &self.observation else {
            return Ok(());
        };
        let mut store = SqliteStore::open(&controller.data_root)?;
        let mut exchange = store
            .load_exchange(scope.exchange_id.as_str())?
            .context("the fixture steering exchange disappeared")?;
        let address = exchange
            .turn
            .last()
            .context("the fixture steering turn disappeared")?
            .provider()
            .clone();
        assert_eq!(&address.scope, scope);
        let now_ms = crate::provider::retry::now_ms();
        let result = forge_provider_api::TurnResult::new(
            crate::turn::TurnOutcome::Completed {
                stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
            },
            now_ms,
            None,
            Vec::new(),
            Vec::new(),
            None,
        )?;
        let receipt = crate::provider::test_support::completed_turn(scope.clone(), result)?;
        let terminal = exchange
            .prepare_terminal_turn(&address, &receipt, now_ms)?
            .context("the fixture steering turn has no terminal evidence")?;
        store.save_terminal_turn(&exchange, &terminal, &[])?;
        exchange.apply_terminal_turn(&terminal);
        exchange.finish(crate::exchange::ExchangeOutcome::Complete, now_ms)?;
        store.save_event_exchange_close(&exchange)?;
        let mut presentation = controller.presentation.lock().map_err(|_| {
            crate::error::HarnessError::Rejected("session presentation lock poisoned".to_owned())
        })?;
        presentation.update_live(
            Some(exchange.clone()),
            crate::session::state_machine::SessionPhase::Idle,
            false,
        )?;
        assert!(presentation.unfinished_exchange().is_none());
        assert_eq!(
            store
                .load_exchange(&exchange.id)?
                .context("the fixture steering close disappeared")?
                .state(),
            crate::exchange::ExchangeState::Complete,
        );
        Ok(())
    }
}

/// Owner loss with only a live acceptance settles the original admitted turn.
#[tokio::test]
async fn owner_loss_after_live_acceptance_keeps_one_interrupted_turn() -> Result<()> {
    use crate::provider::mock_response::MockResponseCommand;
    use crate::provider::submission::SendAttemptState;
    use forge_provider_api::testing::{
        TestHoldId, TestInputAcceptance, TestPromptScript, TestPromptStep, TestPromptTerminal,
    };

    let root = tempfile::tempdir()?;
    crate::checks::configure_fixture(root.path());
    let controller = receipt_test_controller(root.path()).await?;
    let session = controller.observer.session_id().to_owned();
    let mock = controller
        .provider_handle()
        .mock_response_control()
        .context("mock control")?;
    let hold = TestHoldId::new("before-acceptance")?;
    mock.dispatch(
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
    controller.attach_input(&sink).await?;
    queued_offer_input(&controller, "recover", "Owned receipt")?;
    mock.dispatch(
        &session,
        MockResponseCommand::Wait {
            id: hold.as_str().into(),
        },
    )
    .await?;

    let history = crate::storage::test::raw_connection(&controller.data_root)?;
    let (exchange, turn): (i64, i64) = history.query_row(
        "SELECT exchange.id, turn.id FROM exchange
         JOIN turn ON turn.exchange_id = exchange.id
         WHERE exchange.session_id = ?1 AND exchange.opening_input_id = 'recover'",
        [&session],
        |row| Ok((row.get(0)?, row.get(1)?)),
    )?;
    let attempt = controller
        .submission_store
        .latest_input_record(&session, "recover")?
        .context("admitted input has no live send attempt")?;
    assert!(matches!(attempt.delivery, SendAttemptState::Sending { .. }));
    let submission = controller.submission_store.submission(&attempt.id)?;
    while !history.query_row(
        "SELECT EXISTS(SELECT 1 FROM turn JOIN exchange ON exchange.id = turn.exchange_id
         WHERE exchange.session_id = ?1 AND exchange.id = ?2 AND turn.id = ?3 AND started_at_ms IS NOT NULL)",
        rusqlite::params![session, exchange, turn],
        |row| row.get::<_, bool>(0),
    )? {
        tokio::task::yield_now().await;
    }

    // Hold the broker while the native acknowledgment reaches the live attempt.
    // The owner is then lost before the broker applies any subsequent native observation.
    let mut broker = controller.broker.lock().await;
    let mut acceptance = submission.acceptance();
    mock.dispatch(
        &session,
        MockResponseCommand::Release {
            id: hold.as_str().into(),
        },
    )
    .await?;
    acceptance.wait_for(|accepted| *accepted).await?;
    assert!(matches!(
        submission.record()?.delivery,
        SendAttemptState::Accepted { .. }
    ));
    controller.input_stopping.store(true, Ordering::Release);
    controller.coordinator.submissions.changed.notify_one();
    let owner = controller
        .exchange_task
        .lock()
        .await
        .take()
        .context("missing owner task")?;
    owner.abort();
    assert!(owner.await.is_err_and(|error| error.is_cancelled()));
    let execution = broker.execution_registry();
    drop(broker);
    controller
        .stop_session_tasks("after losing the acceptance owner")
        .await?;
    execution.close().await?;
    drop(submission);
    drop(controller);
    reader.abort();

    let reopened = receipt_test_controller_with_session(root.path(), &session).await?;
    assert!(
        reopened
            .coordinator
            .submissions
            .snapshot()?
            .messages
            .is_empty()
    );
    let exchanges = SqliteStore::read_only(&reopened.data_root)?.list_exchange(&session)?;
    let [recovered] = exchanges.as_slice() else {
        crate::error::bail!("acceptance recovery changed the exchange count");
    };
    assert_eq!(recovered.id, exchange.to_string());
    assert_eq!(recovered.prompt, "Owned receipt");
    assert_eq!(recovered.turn.len(), 1);
    assert_eq!(
        recovered.turn[0].provider().scope.turn_id.as_str(),
        turn.to_string()
    );
    assert_eq!(
        recovered.turn[0].state(),
        crate::turn::TurnState::Finished {
            outcome: forge_provider_api::turn::TurnOutcome::Interrupted,
        }
    );
    reopened.finish_exchange_owner().await?;
    Ok(())
}

/// An unobserved steer acceptance cannot create a display row after owner loss.
#[tokio::test]
async fn owner_loss_keeps_a_steer_whose_acceptance_did_not_commit() -> Result<()> {
    let root = tempfile::tempdir()?;
    let controller = receipt_test_controller(root.path()).await?;
    let session = controller.broker.lock().await.snapshot()?.session;
    let mut exchange = crate::storage::test::running_exchange("steering-owner");
    exchange.session_id = session.id.clone();
    exchange.agent_id = session.primary_agent_id;
    let mut store = SqliteStore::open(&controller.data_root)?;

    let (input, submission, scope) =
        prepare_indexed_accepted_steer(&controller, &mut store, &mut exchange).await?;
    submission.sending(None)?;
    submission.accepted(None)?;
    {
        // Lose the old owner before it can observe the receipt or collect the seeded turn.
        controller.input_stopping.store(true, Ordering::Release);
        controller.coordinator.submissions.changed.notify_one();
        let owner = controller
            .exchange_task
            .lock()
            .await
            .take()
            .context("steering exchange owner")?;
        owner.abort();
        assert!(owner.await.is_err_and(|error| error.is_cancelled()));
        controller
            .stop_session_tasks("after losing the steering receipt owner")
            .await?;
        let retained = store
            .load_exchange(&exchange.id)?
            .context("original steering exchange")?;
        assert!(retained.input_node(input.as_str()).is_none());
        let history = crate::storage::test::raw_connection(&controller.data_root)?;
        assert!(
            crate::storage::pending_messages::load(&history, &session.id, input.as_str())?
                .is_some()
        );
    }
    drop(submission);
    drop(controller);
    drop(store);

    for _ in 0..2 {
        let reopened = receipt_test_controller_with_session(root.path(), &session.id).await?;
        let history = SqliteStore::read_only(&reopened.data_root)?.list_exchange(&session.id)?;
        assert_eq!(
            history.len(),
            1,
            "owner attachment started a new provider exchange"
        );
        assert_eq!(history[0].id, exchange.id);
        let [turn] = history[0].turn.as_slice() else {
            crate::error::bail!("owner recovery must keep the one original turn");
        };
        assert_eq!(turn.provider().scope, scope);
        assert_eq!(
            turn.state(),
            crate::turn::TurnState::Finished {
                outcome: forge_provider_api::turn::TurnOutcome::Interrupted,
            }
        );
        assert!(history[0].input_node(input.as_str()).is_none());
        let queued = reopened
            .observer
            .pending
            .get(input.as_str())
            .context("owed steer on reopen")?;
        let (prepared, source) = queued.decode()?.into_input_and_source()?;
        assert_eq!(prepared.text(), "Owned receipt");
        assert!(
            matches!(source, crate::storage::pending_messages::PendingSource::Steering { exchange_id } if exchange_id == exchange.id)
        );
        assert!(
            reopened
                .coordinator
                .submissions
                .snapshot()?
                .messages
                .is_empty()
        );
        reopened.finish_exchange_owner().await?;
    }
    Ok(())
}

/// Bind a claimed prompt to the original native turn without registering an acceptance observer.
async fn prepare_indexed_accepted_steer(
    controller: &SessionController,
    store: &mut SqliteStore,
    exchange: &mut crate::exchange::Exchange,
) -> Result<(
    crate::exchange::command::InputId,
    Arc<crate::provider::submission::Submission>,
    crate::provider::InvocationScope,
)> {
    use crate::input::{InputDelivery, InputRoute};
    use crate::provider::submission::SubmissionPolicy;
    let scope = seed_indexed_steering_turn(controller, store, exchange).await?;
    let input = queued_offer_input(controller, "accepted-steer", "Owned receipt")?;
    let queue = &controller.coordinator.submissions;
    let message = queue
        .claim(input.id.as_str(), input.revision, InputRoute::Steering)?
        .context("claimed steering input")?
        .message;
    let request = controller.broker.lock().await.input_submission_request(
        crate::provider::ProviderInput::from_message(&message),
        crate::provider::PromptMode::Chat,
    )?;
    let submission = controller.submission_store.prepare_input_request(
        &request,
        controller.provider_handle().descriptor().kind.clone(),
        SubmissionPolicy::Editable(input.id.clone()),
    )?;
    queue.delivery(
        input.id.as_str(),
        Some(InputDelivery::Delivering),
        Some(submission.id().into()),
        None,
    )?;
    let attempt = submission.record()?.attempt_id;
    submission.bind_steering_scope(attempt.clone(), scope.clone())?;
    SqliteStore::persist_provider_steering_claim(
        &controller.data_root,
        scope.clone(),
        submission.clone(),
        attempt,
    )
    .await?;
    Ok((input.id, submission, scope))
}

async fn seed_indexed_steering_turn(
    controller: &SessionController,
    store: &mut SqliteStore,
    exchange: &mut crate::exchange::Exchange,
) -> Result<crate::provider::InvocationScope> {
    store.save_allocated_exchange_opening(exchange, None, None)?;
    let scope = admit_fixture_turn(store, &*controller.broker.lock().await, exchange, 29)?;
    let address = native_fixture_address(scope)?;
    retain_admitted_fixture_native_turn_start(store, exchange, &address, 30)?;
    Ok(address.scope)
}

fn admit_fixture_turn(
    store: &mut SqliteStore,
    broker: &HarnessBroker,
    exchange: &crate::exchange::Exchange,
    requested_at: i64,
) -> Result<crate::provider::InvocationScope> {
    let request = broker.input_submission_request(
        crate::provider::ProviderInput::from_user_text(exchange.prompt.clone()),
        crate::provider::PromptMode::Chat,
    )?;
    store.admit_provider_scope(
        &request,
        "mock",
        exchange.id.as_str().into(),
        None,
        requested_at,
    )
}

fn native_fixture_address(
    scope: crate::provider::InvocationScope,
) -> Result<crate::provider::TurnAddress> {
    Ok(crate::provider::TurnAddress {
        thread_id: scope.thread_id.clone(),
        turn_id: scope.turn_id()?,
        scope,
    })
}

fn retain_admitted_fixture_native_turn_start(
    store: &mut SqliteStore,
    exchange: &mut crate::exchange::Exchange,
    address: &crate::provider::TurnAddress,
    at: i64,
) -> Result<()> {
    use forge_provider_api::{ProviderEvent, TurnEvent, turn::TurnStarted};
    let event = ProviderEvent::Turn {
        thread_id: address.thread_id.clone(),
        turn_id: address.turn_id.clone(),
        event: TurnEvent::Started(TurnStarted::new(at)),
    };
    let start = crate::exchange::fixture::start(exchange, &address.scope.clone().into(), &event)?
        .context("fixture native turn start")?;
    assert!(store.save_native_turn_start(exchange, &start, &[])?);
    Ok(())
}

/// Accept a draft into the actual queue without starting its legacy readiness listener.
fn queued_offer_input(
    controller: &SessionController,
    id: &str,
    text: &str,
) -> Result<crate::exchange::command::InputRevision> {
    let mut operation =
        crate::protocol::input::ApplyInput::submit(id, text, crate::input::InputIntent::Auto)
            .operation;
    operation.id = format!("submit-{id}");
    controller.coordinator.submissions.apply(operation)?;
    let message = controller
        .coordinator
        .submissions
        .snapshot()?
        .messages
        .into_iter()
        .find(|message| message.id == id)
        .unwrap();
    Ok(crate::exchange::command::InputRevision {
        id: crate::exchange::command::InputId::new(id)?,
        revision: message.revision,
    })
}

/// Create the real session owner without starting input dispatch or a live native process.
async fn receipt_test_controller(root: &std::path::Path) -> Result<Arc<SessionController>> {
    SessionController::new(HarnessBroker::initialize(
        forge_test::provider::catalog(),
        mock_session(root, "owner-receipts"),
    )?)
    .await
}

/// Own one mock-provider session with the agent tools enabled, for prompts that arrive while
/// the parent exchange delegates to children.
struct DelegatingSession {
    controller: Arc<SessionController>,
    session: String,
    sink: MessageSender,
    reader: tokio::task::JoinHandle<Result<()>>,
    // Declared last: fields drop in order, and Windows cannot delete files still open.
    _root: tempfile::TempDir,
}

impl DelegatingSession {
    async fn start(client_id: &str) -> Result<Self> {
        let root = tempfile::tempdir()?;
        crate::checks::configure_fixture(root.path());
        let controller = SessionController::new(HarnessBroker::initialize(
            forge_test::provider::catalog(),
            mock_session(root.path(), client_id),
        )?)
        .await?;
        let session = controller.observer.session_id().to_owned();
        controller.agent_coordinator.set_enabled(true);
        let (sink, mut output) = forge_protocol::outbound::channel();
        let reader = tokio::spawn(async move {
            while output.recv().await?.is_some() {}
            Ok::<_, crate::error::HarnessError>(())
        });
        controller.attach_input(&sink).await?;
        Ok(Self {
            controller,
            session,
            sink,
            reader,
            _root: root,
        })
    }

    async fn control(
        &self,
        command: crate::provider::mock_response::MockResponseCommand,
    ) -> Result<crate::provider::mock_response::MockReply> {
        self.controller
            .provider_handle()
            .mock_response_control()
            .context("mock control")?
            .dispatch(&self.session, command)
            .await
    }

    async fn held_reply(&self, id: &str, text: &str) -> Result<()> {
        use forge_provider_api::testing::{TestPromptScript, TestPromptTerminal};
        use forge_test::provider::step::{barrier, response};
        let script = TestPromptScript {
            acceptance: Default::default(),
            steps: vec![barrier(id), response(text)],
            terminal: TestPromptTerminal::Completed,
        };
        self.control(crate::provider::mock_response::MockResponseCommand::Script { script })
            .await?;
        Ok(())
    }

    async fn hold(&self) -> Result<String> {
        let held = self
            .control(crate::provider::mock_response::MockResponseCommand::Hold {
                mode: None,
                any_session: false,
            })
            .await?;
        let crate::provider::mock_response::MockReply::Held { id } = held else {
            crate::error::bail!("missing provider hold")
        };
        Ok(id)
    }

    async fn wait(&self, id: &str) -> Result<()> {
        self.control(crate::provider::mock_response::MockResponseCommand::Wait {
            id: id.to_owned(),
        })
        .await
        .with_context(|| format!("provider did not reach hold {id}"))?;
        Ok(())
    }

    async fn release(&self, id: &str) -> Result<()> {
        self.control(
            crate::provider::mock_response::MockResponseCommand::Release { id: id.to_owned() },
        )
        .await?;
        Ok(())
    }

    /// A provider barrier observes dispatch before the owner commits the native turn.
    async fn started_exchange(&self, history: &SqliteStore) -> Result<crate::exchange::Exchange> {
        loop {
            if let Some(exchange) = history.latest_exchange(&self.session)?
                && !exchange.turn.is_empty()
            {
                return Ok(exchange);
            }
            tokio::task::yield_now().await;
        }
    }

    /// Keep queued inputs parked while the caller inspects the just-settled turn.
    async fn park_after_reply(&self, id: &str) -> Result<crate::command::ExecutionPermit> {
        self.release(id).await?;
        Ok(self
            .controller
            .coordinator
            .execution
            .clone()
            .acquire_owned()
            .await?)
    }

    /// Queue one user prompt, as the editor's composer does.
    fn submit(&self, id: &str, text: &str) -> Result<()> {
        self.controller
            .coordinator
            .submissions
            .apply(Self::submission(id, text, crate::input::InputIntent::Auto))?;
        Ok(())
    }

    fn submission(
        id: &str,
        text: &str,
        intent: crate::input::InputIntent,
    ) -> crate::input::InputOperation {
        use crate::input::{InputAction, InputMessage, InputOperation};
        InputOperation {
            id: format!("submit-{id}"),
            control_revision: 0,
            after_control: None,
            action: InputAction::Submit {
                message: Box::new(InputMessage::queued(crate::input::InputDraft {
                    id: id.into(),
                    text: text.into(),
                    purpose: crate::input::InputPurpose::User,
                    attachments: Vec::new(),
                    config: None,
                    intent,
                })),
            },
        }
    }

    /// Wait until execution is idle, the queue is empty, and at least `count` exchanges exist,
    /// all of them settled.
    async fn settled_exchanges(&self, count: usize) -> Result<Vec<crate::exchange::Exchange>> {
        loop {
            if self.controller.coordinator.execution.available_permits() == 1
                && self
                    .controller
                    .coordinator
                    .submissions
                    .snapshot()?
                    .messages
                    .is_empty()
            {
                let exchanges = crate::storage::HistoryReader::current(&self.controller.data_root)?
                    .list_exchange(&self.session)?;
                if exchanges.len() >= count
                    && exchanges.iter().all(|exchange| exchange.is_finished())
                {
                    return Ok(exchanges);
                }
            }
            tokio::task::yield_now().await;
        }
    }

    async fn finish(self) -> Result<()> {
        self.controller.finish_exchange_owner().await?;
        drop(self.sink);
        self.reader.abort();
        Ok(())
    }
}

/// Commit a completed run at the same inbox boundary used by check collection.
fn submit_check_result(controller: &SessionController, owner: &str, run: &str) -> Result<()> {
    let result = forge_provider_api::forge::CheckResult {
        run_id: run.into(),
        exchange_id: owner.into(),
        state: forge_provider_api::forge::CheckResultState::Failed,
        complete: true,
        checks: Vec::new(),
    };
    enqueue_check_result(controller, result)
}

fn enqueue_check_result(
    controller: &SessionController,
    result: forge_provider_api::forge::CheckResult,
) -> Result<()> {
    use crate::storage::pending_messages;
    use forge_provider_api::forge::TurnKind;
    let id = crate::checks::completion::result_message_id(&result.run_id);
    let session_id = controller.observer.session_id();
    let message = pending_messages::PendingMessage::prepare(
        id,
        session_id.to_owned(),
        &crate::provider::ProviderInput::kind(TurnKind::CheckResult { result }),
    )?;
    let writer = crate::storage::writer::HistoryWriter::for_root(&controller.data_root)?;
    writer.exclusive(|_| {
        let mut connection = crate::storage::test::raw_connection(&controller.data_root)?;
        let transaction = connection.transaction()?;
        let already_queued = pending_messages::load_for_recipient(&transaction, session_id)?
            .into_iter()
            .any(|queued| queued.id == message.id);
        if !already_queued {
            pending_messages::enqueue(&transaction, &message)?;
        }
        transaction.commit()?;
        if !already_queued {
            writer.publish_pending(message);
        }
        Ok(())
    })?
}

/// Keep the exact pending result when the owner's Stop transaction rolls back.
#[tokio::test]
async fn failed_stop_keeps_the_parked_exchange_check_delivery() -> Result<()> {
    use crate::exchange::command::{
        CancelExchangeRequest, Command, CommandId, CommandRequest, InputControl,
    };

    let root = tempfile::tempdir()?;
    let controller = receipt_test_controller(root.path()).await?;
    let session = controller.observer.snapshot()?.session;
    let mut exchange = crate::storage::test::running_exchange("parked-for-check");
    exchange.session_id = session.id;
    exchange.agent_id = session.primary_agent_id;
    let mut store = SqliteStore::open(&controller.data_root)?;
    store.save_allocated_exchange_opening(&mut exchange, None, None)?;
    let scope = admit_fixture_turn(&mut store, &*controller.broker.lock().await, &exchange, 0)?;
    let address = native_fixture_address(scope)?;
    retain_admitted_fixture_native_turn_start(&mut store, &mut exchange, &address, 1)?;
    let run = "collected-before-stop";
    let checks_root = controller.data_root.clone();
    let collected = completed_check_fixture(&exchange.session_id, run);
    retain_completed_check_fixture(
        &mut store,
        &checks_root,
        &exchange,
        &address.scope,
        collected,
    )?;
    let result = forge_provider_api::TurnResult::new(
        crate::turn::TurnOutcome::Completed {
            stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
        },
        3,
        None,
        Vec::new(),
        Vec::new(),
        None,
    )?;
    let completed = crate::provider::test_support::completed_turn(address.scope.clone(), result)?;
    let terminal = exchange
        .prepare_terminal_turn(&address, &completed, 3)?
        .context("native completion")?;
    store.save_terminal_turn(&exchange, &terminal, &[])?;
    exchange.apply_terminal_turn(&terminal);
    exchange.pause(100);
    let writer = crate::storage::writer::HistoryWriter::for_root(&controller.data_root)?;
    {
        let mut broker = controller.broker.lock().await;
        crate::broker::test::park_fixture_exchange(&mut broker, &exchange)?;
        writer.exclusive(|store| {
            crate::storage::test::execute_fixture_sql(
                store,
                &format!(
                "CREATE TEMP TRIGGER reject_parked_stop BEFORE UPDATE OF close_cause ON exchange
             WHEN NEW.close_cause='stopped' AND OLD.id={}
             BEGIN SELECT RAISE(ABORT,'mock parked Stop commit failure'); END;",
                exchange.id
            ),
            )
        })??;
    }

    let (sink, _output) = forge_protocol::outbound::channel();
    let stopped = controller
        .exchange_owner
        .execute_identified(
            CommandRequest {
                id: CommandId::new("stop-with-uncommitted-close")?,
                command: Command::CancelExchange(CancelExchangeRequest::default()),
                input_control: InputControl::AtExecution,
            },
            sink,
        )
        .await;
    writer.exclusive(|store| {
        crate::storage::test::execute_fixture_sql(store, "DROP TRIGGER reject_parked_stop")
    })??;
    assert!(
        stopped.is_err(),
        "Stop committed its rejected close: {stopped:?}"
    );
    let retained = store
        .load_exchange(&exchange.id)?
        .context("retained check owner")?;
    assert!(retained.is_waiting());
    assert!(
        controller
            .observer
            .pending
            .contains(&crate::checks::completion::result_message_id(run)),
        "the failed Stop retired the pending result"
    );
    controller.finish_exchange_owner().await
}

/// Charge the goal once after its opening turn and check response settle in one exchange.
#[tokio::test]
async fn goal_budget_waits_for_its_exchange_to_close() -> Result<()> {
    use crate::provider::mock_response::MockResponseCommand;
    use crate::task::WorkflowSnapshot;

    let fixture = DelegatingSession::start("goal-budget").await?;
    let controller = &fixture.controller;
    let session = &fixture.session;
    let budget = || {
        let task = controller
            .task_controller
            .current()?
            .context("missing goal task")?;
        let WorkflowSnapshot::Goal { goal } = &task.workflow else {
            crate::error::bail!("task is not a goal");
        };
        Ok::<_, crate::error::HarnessError>((goal.continuation.turn_count, task.turn.clone()))
    };
    let initial = fixture.hold().await?;
    let request = forge_protocol::message::Request::new(
        2,
        "session.active.goal.set",
        GoalFixture {
            operation_id: "goal-budget",
            objective: "Review the check result",
        },
    )?;
    assert!(super::task_state::apply(controller, session, &request, 30, &fixture.sink).await?);
    fixture.wait(&initial).await?;
    let history = crate::storage::HistoryReader::current(&controller.data_root)?;
    let original = fixture.started_exchange(&history).await?;
    let check = "goal-budget-check";
    let finish_check = crate::checks::hold_tool_check(
        controller.checks.clone(),
        &original,
        &original.turn[0].provider().scope,
        check,
    )?;

    let answer = fixture.hold().await?;
    let successor = fixture.hold().await?;
    let execution = fixture.park_after_reply(&initial).await?;
    let parked = history
        .load_exchange(&original.id)?
        .context("parked goal exchange")?;
    assert!(parked.is_waiting());
    let (charged, turn) = budget()?;
    assert_eq!(charged, 0, "an open exchange spent goal allowance");
    assert!(
        turn.is_none_or(|turn| turn.continuation.is_none()),
        "an open exchange reserved a task successor"
    );
    finish_check()?;
    drop(execution);
    controller
        .exchange_owner
        .input_ready(fixture.sink.clone())
        .await?;
    fixture.wait(&answer).await?;
    assert_eq!(
        budget()?.0,
        0,
        "the check follow-up spent allowance before close"
    );
    assert_eq!(
        history
            .latest_exchange(session)?
            .context("check exchange")?
            .id,
        original.id
    );
    fixture.release(&answer).await?;
    fixture.wait(&successor).await?;
    let closed = history
        .load_exchange(&original.id)?
        .context("closed goal exchange")?;
    assert_eq!(closed.state(), crate::exchange::ExchangeState::Complete);
    assert_eq!(closed.turn.len(), 2);
    assert_eq!(
        budget()?.0,
        1,
        "the two-turn exchange charged more than one allowance"
    );
    let mut store = SqliteStore::open(&controller.data_root)?;
    assert!(
        store
            .exchange_close_commit(&closed, None, None, None)?
            .is_none()
    );
    assert_eq!(
        budget()?.0,
        1,
        "replaying the same exchange close charged allowance again"
    );
    drop(store);
    fixture
        .control(MockResponseCommand::Cancel { id: successor })
        .await?;
    fixture.finish().await
}

/// Keep the first exchange open through check delivery and its answering turn.
#[tokio::test]
async fn check_follow_up_finishes_before_the_next_exchange_opens() -> Result<()> {
    use crate::exchange::ExchangeState;
    use crate::input::InputIntent;
    use forge_buffer::{
        identity::{DocumentId, ViewId},
        width::WidthProfile,
    };
    const STEER: &str = "Review the output when it arrives";

    let final_response = |block: &forge_buffer::block::BufferBlock| {
        block
            .metadata
            .layout
            .as_ref()
            .and_then(|layout| layout.marker.as_ref())
            .is_some_and(|marker| marker.capture == "ForgeHarnessResponse")
    };
    let steer_count = |blocks: &[forge_buffer::block::BufferBlock]| {
        blocks
            .iter()
            .filter(|block| block.text.rows().any(|row| row.contains(STEER)))
            .count()
    };
    let fixture = DelegatingSession::start("check-before-next-exchange").await?;
    let controller = &fixture.controller;
    let history = crate::storage::HistoryReader::current(&controller.data_root)?;
    let presentation = controller.broker.lock().await.presentation();
    let document = DocumentId("check-response-document".into());
    presentation.lock().expect("transcript lock").open(
        document.clone(),
        ViewId("check-response-view".into()),
        WidthProfile::default(),
    )?;
    let initial = "check-owner-before-reply";
    let steering = "check-owner-steering-turn";
    let follow_up = "check-follow-up-before-reply";
    let interim = "The check is still being collected.";
    let steering_reply = "I will review the output when the check completes.";
    let final_reply = "The check passed.";
    fixture.held_reply(initial, interim).await?;
    fixture.held_reply(steering, steering_reply).await?;
    fixture.held_reply(follow_up, final_reply).await?;
    fixture.submit("first", "Run the check")?;
    fixture.wait(initial).await?;
    let original = fixture.started_exchange(&history).await?;
    let scope = &original.turn[0].provider().scope;
    let check = "verify-first-exchange";
    let finish_check =
        crate::checks::hold_tool_check(controller.checks.clone(), &original, scope, check)?;

    // Keep collection and input delivery separate while the first native turn settles.
    let execution = fixture.park_after_reply(initial).await?;
    let parked = history
        .load_exchange(&original.id)?
        .context("parked check owner")?;
    assert!(
        parked.is_waiting(),
        "check delivery was outstanding at {:?}",
        parked.state()
    );
    let interim_message = parked.turn[0]
        .messages()
        .iter()
        .find(|message| message.text() == interim)
        .context("missing interim reply")?;
    assert_eq!(interim_message.pending_check_results, [check]);
    assert!(
        parked.response().is_none(),
        "the interim reply became the exchange response"
    );
    let live = presentation
        .lock()
        .expect("transcript lock")
        .snapshot(&document)?;
    assert!(
        !live.block.iter().any(final_response),
        "interim reply presented as final"
    );

    // The native turn released execution. Wait for its input receipt to retire too.
    let submissions = &controller.coordinator.submissions;
    loop {
        let changed = submissions.changed.notified();
        if submissions
            .snapshot()?
            .messages
            .iter()
            .all(|message| message.id != "first")
        {
            break;
        }
        changed.await;
    }

    // Queue a new exchange, then submit a steer while the original exchange owns the result.
    let next = DelegatingSession::submission("next", "Start the next exchange", InputIntent::Queue);
    submissions.apply(next)?;
    let steer = DelegatingSession::submission("steer", STEER, InputIntent::Auto);
    controller
        .input_request(
            forge_protocol::message::Request::new(2, "session.active.input.apply", steer)?,
            crate::protocol::RuntimeMethod::SessionInputApply,
            &fixture.sink,
        )
        .await?;
    drop(execution);
    controller
        .exchange_owner
        .input_ready(fixture.sink.clone())
        .await?;
    // Readiness only wakes the owner. The provider's barrier establishes that dispatch ran.
    fixture.wait(steering).await?;
    assert!(
        !submissions.snapshot()?.messages.iter().any(|message| {
            message.id == "steer" && message.delivery() == crate::input::InputDelivery::Queued
        }),
        "Ctrl-S stayed queued while its exchange waited for the check"
    );
    // Wait for the owner's native start, then synchronize the pending visual batch.
    let live = loop {
        let broker = controller.broker.lock().await;
        let started = history
            .load_exchange(&original.id)?
            .is_some_and(|exchange| {
                exchange.turn.len() == 2
                    && exchange.turn[1].state() == crate::turn::TurnState::Running
            });
        if started {
            let mut presentation = presentation.lock().expect("transcript lock");
            presentation.flush_document()?;
            let thinking = presentation
                .snapshot(&document)?
                .block
                .into_iter()
                .filter_map(|block| block.metadata.node)
                .find(|node| node.id.0 == format!("{}:exchange", original.id))
                .context("live Thinking heading")?;
            assert_eq!(thinking.display, forge_buffer::node::NodeDisplay::Heading);
            presentation.dispatch(crate::buffer::session::PresentationRequest::Node {
                request: crate::buffer::NodeRequest {
                    document: document.clone(),
                    view: ViewId("check-response-view".into()),
                    sequence: 1,
                    node: thinking.id.0,
                    generation: thinking.generation,
                    action: crate::buffer::NodeAction::SetExpansion { expanded: true },
                    rows: 64,
                    width: WidthProfile::default(),
                },
            })?;
            presentation.flush_document()?;
            break presentation.snapshot(&document)?;
        }
        drop(broker);
        tokio::task::yield_now().await;
    };
    assert_eq!(
        steer_count(&live.block),
        1,
        "the live steer should appear once"
    );
    let execution = fixture.park_after_reply(steering).await?;
    let parked = history
        .load_exchange(&original.id)?
        .context("steered check owner")?;
    assert!(parked.is_waiting());
    assert_eq!(parked.turn.len(), 2);
    assert!(
        parked.response().is_none(),
        "the steering reply became the exchange response"
    );
    assert_eq!(history.list_exchange(&fixture.session)?.len(), 1);

    // Deliver the final result to the same exchange before allowing the queued exchange.
    finish_check()?;
    controller
        .exchange_owner
        .input_ready(fixture.sink.clone())
        .await?;
    drop(execution);
    fixture.wait(follow_up).await?;
    let exchanges = loop {
        let exchanges = history.list_exchange(&fixture.session)?;
        if exchanges.len() != 1 || exchanges[0].turn.len() == 3 {
            break exchanges;
        }
        tokio::task::yield_now().await;
    };
    assert_eq!(
        exchanges.len(),
        1,
        "the next exchange opened before check settlement"
    );
    assert_eq!(exchanges[0].id, original.id);
    assert_eq!(
        exchanges[0].turn.len(),
        3,
        "the result did not continue its check owner"
    );
    assert_eq!(exchanges[0].state(), ExchangeState::Running);
    let queued = controller.coordinator.submissions.snapshot()?;
    let next = queued
        .messages
        .iter()
        .find(|message| message.id == "next")
        .context("next input")?;
    assert_eq!(next.delivery(), crate::input::InputDelivery::Queued);

    // The provider barrier observes dispatch. Wait for the owner's acceptance before
    // releasing the reply that this case expects to follow the delivered result.
    while !controller
        .observer
        .pending
        .pending_complete_check_ids(&original.id)
        .is_empty()
    {
        tokio::task::yield_now().await;
    }
    fixture.release(follow_up).await?;
    let exchanges = fixture.settled_exchanges(2).await?;
    let [checked, next] = exchanges.as_slice() else {
        crate::error::bail!("expected exactly the check exchange and its successor");
    };
    assert_eq!(checked.id, original.id);
    assert_eq!(checked.state(), ExchangeState::Complete);
    assert_eq!(checked.turn.len(), 3);
    assert_eq!(
        checked.input_node("steer").map(|input| input.text.as_str()),
        Some(STEER),
        "reopened history should retain the resumed steer"
    );
    let (_, answer) = checked.response().context("missing final reply")?;
    assert_eq!(answer.text(), final_reply);
    assert_eq!(next.prompt, "Start the next exchange");
    let page = history
        .indexed_transcript_page(&fixture.session, None, 8, &WidthProfile::default())?
        .context("indexed transcript")?;
    let check_entry = page
        .entries
        .iter()
        .find(|entry| entry.entry.id == checked.id)
        .context("check exchange document entry")?;
    let finals = check_entry
        .entry
        .block
        .iter()
        .filter(|block| final_response(block))
        .collect::<Vec<_>>();
    assert_eq!(
        finals.len(),
        1,
        "saved check exchange needs its final response"
    );
    assert!(finals[0].text.rows().any(|row| row.contains(final_reply)));
    let with_thoughts = history
        .indexed_transcript_expansion(
            &fixture.session,
            &checked.id,
            &WidthProfile::default(),
            &std::collections::HashSet::from([forge_buffer::identity::FoldId(format!(
                "{}:exchange",
                checked.id,
            ))]),
        )?
        .context("expanded check exchange")?;
    let blocks = &with_thoughts.entry.block;
    assert!(
        blocks
            .iter()
            .any(|block| block.text.rows().any(|row| row.contains(interim)))
    );
    assert_eq!(steer_count(blocks), 1, "the saved steer should appear once");
    let close = checked
        .completed_at_ms()
        .context("missing check close time")?;
    let start = next
        .turn
        .iter()
        .map(|turn| turn.started_at_ms())
        .min()
        .context("missing successor turn")?;
    assert!(
        close <= start,
        "the next native turn began before the check exchange closed"
    );
    fixture.finish().await
}

/// A result addressed to a closed exchange cannot reach another exchange's provider turn.
#[tokio::test]
async fn check_result_waits_for_its_own_exchange() -> Result<()> {
    let fixture = DelegatingSession::start("other-check-owner").await?;
    fixture.submit("original", "Start checks")?;
    let origin = fixture.settled_exchanges(1).await?[0].id.clone();
    let barrier = fixture.hold().await?;
    fixture.submit("question", "What command ran?")?;
    fixture.wait(&barrier).await?;
    let controller = &fixture.controller;
    let control = controller
        .coordinator
        .control
        .clone()
        .acquire_owned()
        .await?;
    submit_check_result(controller, &origin, "deferred")?;
    let inbox = &controller.observer.pending;
    drop(control);
    fixture.release(&barrier).await?;
    let exchanges = fixture.settled_exchanges(2).await?;
    assert_eq!(exchanges[0].id, origin);
    assert_eq!(exchanges[0].turn.len(), 1);
    assert_eq!(exchanges[1].turn.len(), 1);
    assert!(inbox.contains("check-result:deferred"));
    fixture.finish().await
}
