use super::*;

#[tokio::test]
async fn submit_warns_about_missing_attachment_and_keeps_available_input() -> Result<()> {
    let root = tempfile::tempdir()?;
    let controller = receipt_test_controller(root.path()).await?;
    let (sink, mut output) = forge_protocol::outbound::channel();
    let missing = root.path().join("missing.txt");
    let retained = root.path().join("retained.txt");
    std::fs::write(&retained, "attachment")?;
    controller
        .input_request(
            Request {
                id: 1,
                method: "session.active.input.apply".into(),
                params: json!({"id":"attach","action":{"kind":"submit","message":{
                    "id":"draft","text":"Retain the text","intent":"queue","attachments":[missing,retained]
                }}}),
            },
            RuntimeMethod::SessionInputApply,
            &sink,
        )
        .await?;
    let snapshot = controller.coordinator.submissions.snapshot()?;
    let [draft] = snapshot.messages.as_slice() else {
        anyhow::bail!("the submit did not retain one draft");
    };
    assert_eq!(draft.text, "Retain the text");
    assert_eq!(draft.attachments, [json!(retained)]);
    loop {
        let frame = output.recv().await?.context("missing attachment warning")?;
        let message: Value = serde_json::from_slice(frame.bytes())?;
        if message.get("event") == Some(&json!("provider_event")) {
            assert_eq!(message["payload"]["data"]["severity"], "warning");
            let warning = message["payload"]["text"]
                .as_str()
                .context("warning text")?;
            assert!(warning.contains("missing.txt not attached:"), "{warning}");
            break;
        }
    }
    controller.finish_exchange_owner().await
}

/// A fresh operation cannot reuse an already submitted input ID or remove an absent draft.
#[tokio::test]
async fn removed_prompt_id_cannot_requeue_in_the_same_owner() -> Result<()> {
    let root = tempfile::tempdir()?;
    let controller = receipt_test_controller(root.path()).await?;
    let (first, unread) = forge_protocol::outbound::channel();
    let submit = |request, operation| Request {
        id: request,
        method: "session.active.input.apply".into(),
        params: json!({"id":operation,"action":{"kind":"submit","message":{
            "id":"original-prompt","text":"Retain this draft","intent":"queue"
        }}}),
    };
    controller
        .input_request(
            submit(1, "first-send"),
            RuntimeMethod::SessionInputApply,
            &first,
        )
        .await?;
    drop(unread);
    let initial = controller.coordinator.submissions.snapshot()?;
    let revision = initial.messages[0].revision;
    // Retry the committed operation after its original caller has disconnected.
    let (sink, mut output) = forge_protocol::outbound::channel();
    controller
        .input_request(
            submit(5, "first-send"),
            RuntimeMethod::SessionInputApply,
            &sink,
        )
        .await?;
    let replayed = controller.coordinator.submissions.snapshot()?;
    assert_eq!(replayed.revision, initial.revision);
    assert_eq!(replayed.messages.len(), 1);
    assert_eq!(replayed.messages[0].revision, revision);
    let remove = |request, operation| Request {
        id: request,
        method: "session.active.input.apply".into(),
        params: json!({"id":operation,"action":{"kind":"remove","id":"original-prompt","revision":revision}}),
    };
    controller
        .input_request(
            remove(2, "first-remove"),
            RuntimeMethod::SessionInputApply,
            &sink,
        )
        .await?;
    assert!(
        controller
            .coordinator
            .submissions
            .snapshot()?
            .messages
            .is_empty()
    );
    controller
        .input_request(
            submit(3, "repeat-send"),
            RuntimeMethod::SessionInputApply,
            &sink,
        )
        .await?;
    controller
        .input_request(
            remove(4, "repeat-remove"),
            RuntimeMethod::SessionInputApply,
            &sink,
        )
        .await?;

    for (request, operation) in [(3, "repeat-send"), (4, "repeat-remove")] {
        loop {
            let frame = output
                .recv()
                .await?
                .context("the host closed before replying to the replay")?;
            let response: Value = serde_json::from_slice(frame.bytes())?;
            if response.get("id") == Some(&json!(request)) {
                assert!(response.get("error").is_none(), "{response}");
                assert!(response["result"]["error"].is_string(), "{response}");
                assert_eq!(response["result"]["operation_id"], operation);
                assert_eq!(response["result"]["snapshot"]["messages"], json!([]));
                break;
            }
        }
    }
    assert!(
        controller
            .coordinator
            .submissions
            .snapshot()?
            .messages
            .is_empty()
    );
    assert_eq!(
        SqliteStore::read_only(&controller.data_root)?
            .list_prompt_history()?
            .len(),
        1
    );
    controller.finish_exchange_owner().await?;
    Ok(())
}

/// Keep the pending claim and accepted steer on the same active exchange.
#[tokio::test]
async fn steering_claim_and_acceptance_remain_on_the_active_exchange() -> Result<()> {
    use crate::provider::mock_response::MockResponseCommand;

    let root = tempfile::tempdir()?;
    crate::checks::configure_fixture(root.path());
    let controller = receipt_test_controller(root.path()).await?;
    let session = controller.observer.session_id();
    let mock = controller
        .provider_handle()
        .mock_response_control()
        .context("mock control")?;
    let hold = mock
        .dispatch(
            session,
            MockResponseCommand::Hold {
                mode: None,
                any_session: false,
            },
        )
        .await?;
    let hold = hold["id"].as_str().context("hold identity")?.to_owned();
    let (sink, mut output) = forge_protocol::outbound::channel();
    let reader = tokio::spawn(async move {
        while output.recv().await?.is_some() {}
        Ok::<(), anyhow::Error>(())
    });
    controller.attach_input(&sink).await?;
    let submit = |request, id, text| Request {
        id: request,
        method: "session.active.input.apply".into(),
        params: json!({"id":id,"action":{"kind":"submit","message":{
            "id":id,"text":text,"intent":"auto"
        }}}),
    };
    controller
        .input_request(
            submit(1, "held-opening", "Await a user steer"),
            RuntimeMethod::SessionInputApply,
            &sink,
        )
        .await?;
    mock.dispatch(session, MockResponseCommand::Wait { id: hold.clone() })
        .await?;
    let exchange = SqliteStore::read_only(&controller.data_root)?
        .latest_exchange(session)?
        .context("held turn has no committed exchange")?;
    tokio::time::timeout(Duration::from_secs(3), async {
        while !controller.parent_input.is_active() {
            tokio::task::yield_now().await;
        }
    })
    .await
    .context("the held opening never exposed its steering lane")?;
    controller
        .input_request(
            submit(2, "held-steer", "Use the captured turn"),
            RuntimeMethod::SessionInputApply,
            &sink,
        )
        .await?;

    let history = crate::storage::test::raw_connection(&controller.data_root)?;
    let binding = tokio::time::timeout(Duration::from_secs(3), async {
        use rusqlite::OptionalExtension;

        loop {
            let binding: Option<i64> = history.query_row(
                "SELECT exchange_id FROM steer WHERE session_id = ?1 AND input_id = 'held-steer'
                 UNION ALL
                 SELECT CAST(json_extract(payload, '$.provider.source.steering.exchange_id') AS INTEGER)
                 FROM pending_messages WHERE recipient_session_id = ?1 AND id = 'held-steer'",
                [session],
                |row| row.get(0),
            ).optional()?;
            if let Some(binding) = binding {
                return Ok::<_, anyhow::Error>(binding);
            }
            tokio::task::yield_now().await;
        }
    })
    .await
    .context("the live steer had no admitted turn")??;
    mock.dispatch(session, MockResponseCommand::Release { id: hold })
        .await?;
    assert_eq!(binding.to_string(), exchange.id);
    controller.finish_exchange_owner().await?;
    reader.abort();
    Ok(())
}

/// Reopen without replay, then attach the saved check to the next opening input.
#[tokio::test]
async fn detached_recovery_delivers_completed_check_on_next_exchange() -> Result<()> {
    let root = tempfile::tempdir()?;
    crate::checks::configure_fixture(root.path());
    let broker = HarnessBroker::initialize(
        forge_provider_fixtures::catalog(),
        serde_json::from_value(json!({
            "workspace":root.path(),"data_root":root.path().join("data"),"client_id":"check-results",
            "provider":{"kind":"mock","command":[]},
        }))?,
    )?;
    let session_record = broker.snapshot()?.session;
    let session = session_record.id.clone();
    let mut exchange = crate::storage::test::running_exchange("check-owner");
    exchange.session_id = session.clone();
    exchange.agent_id = session_record.primary_agent_id;
    let run: crate::checks::CheckRun = serde_json::from_value(json!({
        "id":"completed-check","owner":{"kind":"session","session_id":session},"revision":0,
        "shell":"system","executable":null,"workspace":root.path(),"environment_digest":"fixture",
        "started_at_ms":1,"completed_at_ms":2,"state":"failed",
        "progress":crate::plan::execution::SemanticProgress::default(),"workspace_identity":null,"workspace_digest":{},
        "commands":[{"id":"command","command":"fixture","state":"failed","selected":true,
            "started_at_ms":1,"completed_at_ms":2,"exit_code":1,"error":"fixture failure",
            "stdout":"unused","stderr":"unused","output":"unused","output_bytes":0,"preview":""}]
    }))?;
    let mut store = SqliteStore::open(&broker.data_root)?;
    store.save_allocated_exchange_opening(&mut exchange, None, None)?;
    let scope = admit_fixture_turn(&mut store, &broker, &exchange, 1)?;
    retain_completed_check_fixture(&mut store, &broker.data_root, &exchange, &scope, run)?;
    exchange.pause(100);
    drop(store);
    let user_input = &broker.observer().input;
    {
        let update = user_input.apply(serde_json::from_value(json!({
            "id":"queued-draft","action":{"kind":"submit","message":{
                "id":"draft","text":"Keep this unrelated draft paused","intent":"queue"
            }}
        }))?)?;
        assert!(update.error.is_none());
    }
    user_input.suspend(true, None)?;
    drop(broker);
    for _ in 0..2 {
        let controller = receipt_test_controller_with_session(root.path(), &session).await?;
        assert!(
            controller
                .observer
                .pending
                .contains("check-result:completed-check")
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
        Ok::<(), anyhow::Error>(())
    });
    controller.attach_input(&sink).await?;
    queued_offer_input(&controller, "fresh", "A new request", None)?;
    let hold = held["id"].as_str().context("mock hold identity")?;
    let delivered = mock
        .dispatch(&session, MockResponseCommand::Wait { id: hold.into() })
        .await?;
    let prompt = delivered["prompt"].as_str().context("delivered prompt")?;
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
    mock.dispatch(&session, MockResponseCommand::Release { id: hold.into() })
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
    let receipt = json!({
        "scope":scope,"call_id":run.id,"request":crate::checks::RunRequest::default(),
        "run_id":run.id,"state":"admitted"
    });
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

/// Recovery retains collected results in the order they reached the recipient queue.
#[tokio::test]
async fn detached_recovery_collects_check_results_in_order() -> Result<()> {
    let root = tempfile::tempdir()?;
    crate::checks::configure_fixture(root.path());
    let broker = HarnessBroker::initialize(
        forge_provider_fixtures::catalog(),
        serde_json::from_value(json!({
            "workspace":root.path(),"data_root":root.path().join("data"),"client_id":"check-replay",
            "provider":{"kind":"mock","command":[]},
        }))?,
    )?;
    let session = broker.snapshot()?.session;
    let mut exchange = crate::storage::test::running_exchange("check-owner");
    exchange.session_id = session.id.clone();
    exchange.agent_id = session.primary_agent_id;
    let checks_root = broker.data_root.clone();
    let mut store = SqliteStore::open(&broker.data_root)?;
    store.save_allocated_exchange_opening(&mut exchange, None, None)?;
    let scope = admit_fixture_turn(&mut store, &broker, &exchange, 1)?;

    {
        // Commit the first result before collecting the later runs in this exchange.
        let first = completed_check_fixture(&session.id, "first")?;
        retain_completed_check_fixture(&mut store, &checks_root, &exchange, &scope, first)?;
        for id in ["second", "third"] {
            let run = completed_check_fixture(&session.id, id)?;
            retain_completed_check_fixture(&mut store, &checks_root, &exchange, &scope, run)?;
        }
    }
    exchange.pause(100);
    drop(store);
    broker.observer().input.suspend(true, None)?;
    drop(broker);

    let reopened = receipt_test_controller_with_session(root.path(), &session.id).await?;
    reopened
        .exchange_owner
        .command_status(crate::exchange::command::CommandId::new("replay-barrier")?)
        .await?;
    let runs: Vec<_> = reopened
        .observer
        .pending
        .snapshot()
        .iter()
        .map(|message| message.id.clone())
        .collect();
    assert_eq!(
        runs,
        [
            "check-result:first",
            "check-result:second",
            "check-result:third"
        ]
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
    Ok(())
}

/// Deliver an owned result while another check runs and user drafts wait.
#[tokio::test]
async fn check_result_reaches_mock_provider_while_other_checks_run() -> Result<()> {
    use crate::checks::CheckState;
    use crate::exchange::ExchangeState;
    use crate::provider::mock_response::MockResponseCommand;

    let fixture = DelegatingSession::start("check-result-live").await?;
    let controller = &fixture.controller;
    let hold = fixture
        .control(MockResponseCommand::Hold {
            mode: None,
            any_session: false,
        })
        .await?;
    let barrier = hold["id"].as_str().context("mock hold")?.to_owned();
    fixture.submit("initial", "Review the check results")?;
    fixture
        .control(MockResponseCommand::Wait {
            id: barrier.clone(),
        })
        .await?;
    let history = crate::storage::HistoryReader::current(&controller.data_root)?;
    let exchange = loop {
        if let Some(exchange) = history.latest_exchange(&fixture.session)?
            && !exchange.turn.is_empty()
        {
            break exchange;
        }
        tokio::task::yield_now().await;
    };
    let finish_check = crate::checks::hold_verification(controller.checks.clone())?;
    controller.coordinator.submissions.suspend(true, None)?;
    fixture.submit("queued-draft", "Keep this follow-up paused")?;
    let run = completed_check_fixture(&fixture.session, "ready-check")?;
    retain_completed_check_fixture(
        &mut SqliteStore::open(&controller.data_root)?,
        &controller.data_root,
        &exchange,
        &exchange.turn[0].provider().scope,
        run,
    )?;
    controller
        .exchange_owner
        .input_ready(fixture.sink.clone())
        .await?;
    while controller
        .observer
        .pending
        .contains("check-result:ready-check")
    {
        tokio::task::yield_now().await;
    }
    assert!(
        controller
            .checks
            .snapshot()?
            .history
            .iter()
            .any(|run| run.state == CheckState::Running)
    );
    assert!(
        controller
            .coordinator
            .submissions
            .snapshot()?
            .messages
            .iter()
            .any(|message| message.id == "queued-draft")
    );
    let still_active = history
        .load_exchange(&exchange.id)?
        .context("check owner")?;
    assert_eq!(still_active.state(), ExchangeState::Running);
    assert_eq!(still_active.turn.len(), 1);

    finish_check()?;
    fixture
        .control(MockResponseCommand::Release { id: barrier })
        .await?;
    loop {
        if history
            .load_exchange(&exchange.id)?
            .is_some_and(|saved| saved.is_finished())
        {
            break;
        }
        tokio::task::yield_now().await;
    }
    fixture.finish().await
}

/// Create deterministic successful check evidence without executing a command.
fn completed_check_fixture(session: &str, id: &str) -> Result<crate::checks::CheckRun> {
    Ok(serde_json::from_value(json!({
        "id":id,"owner":{"kind":"session","session_id":session},"revision":0,
        "shell":"system","executable":null,"workspace":".","environment_digest":"fixture",
        "started_at_ms":1,"completed_at_ms":2,"state":"passed",
        "progress":crate::plan::execution::SemanticProgress::default(),
        "workspace_identity":null,"workspace_digest":{},"commands":[]
    }))?)
}

/// Reopen the same mock session so the real owner recovers its persisted check result.
async fn receipt_test_controller_with_session(
    root: &std::path::Path,
    session: &str,
) -> Result<Arc<SessionController>> {
    SessionController::new(HarnessBroker::initialize(forge_provider_fixtures::catalog(), serde_json::from_value(json!({
        "workspace":root,"data_root":root.join("data"),"client_id":"check-results","session_id":session,
        "provider":{"kind":"mock","command":[]},
    }))?)?).await
}

/// Committing an answer must retain it even without an editor or a free dispatch lane.
#[tokio::test]
async fn question_outbox_retains_headless_answers_while_dispatch_is_blocked() -> Result<()> {
    let root = tempfile::tempdir()?;
    let controller = receipt_test_controller(root.path()).await?;
    let mut store = SqliteStore::open(&controller.data_root)?;
    let exchange_id = {
        let session = controller.broker.lock().await.snapshot()?.session;
        let mut exchange = crate::storage::test::running_exchange("question-exchange");
        exchange.session_id = session.id;
        exchange.agent_id = session.primary_agent_id;
        store.save_allocated_exchange_opening(&mut exchange, None, None)?;
        exchange.finish(crate::exchange::ExchangeOutcome::Complete, 100)?;
        store.save_event_exchange_close(&exchange)?;
        exchange.id
    };
    drop(store);
    let execution = controller.coordinator.execution.acquire().await?;
    let control = controller.coordinator.control.acquire().await?;
    let broker = controller.broker.lock().await;
    let questions = controller.questions.ask(
        "headless-question",
        &exchange_id,
        crate::question::QuestionOrigin::Discussion(None),
        vec![crate::question::QuestionDraft {
            header: "Scope".into(),
            question: "Which scope?".into(),
            requirement: crate::question::QuestionRequirement::Optional,
            options: Vec::new(),
        }],
    )?;
    controller
        .questions
        .apply(crate::question::QuestionCommand {
            operation_id: "headless-answer".into(),
            attachments: Vec::new(),
            question_id: questions[0].clone(),
            revision: 1,
            action: crate::question::QuestionAction::Answer {
                answer: crate::question::QuestionAnswer::Other {
                    text: "Workspace".into(),
                },
            },
        })?;
    let message = controller.questions.outbox()?[0].clone();
    controller.exchange_owner.reconcile_questions(None).await?;
    let queued = controller.coordinator.submissions.snapshot()?;
    assert!(queued.messages.is_empty());
    let retained = controller.questions.outbox()?;
    assert_eq!(retained.len(), 1);
    assert_eq!(retained[0].id, message.id);
    assert_eq!(retained[0].question_id, questions[0]);
    assert_eq!(retained[0].reply, message.reply);
    assert!(controller.coordinator.execution.try_acquire().is_err());
    assert!(
        controller
            .coordinator
            .control
            .clone()
            .try_acquire_owned()
            .is_err()
    );
    drop(broker);
    drop(control);
    drop(execution);
    controller.finish_exchange_owner().await?;
    Ok(())
}

/// Policy updates neither wait for native lanes nor let a replay overwrite a later committed policy.
#[tokio::test]
async fn task_policy_commits_with_control_and_execution_held_without_replaying_later_policy()
-> Result<()> {
    use crate::exchange::command::{
        Command, CommandId, CommandOutcome, CommandRequest, InputControl, PlanAcceptancePolicy,
        TaskCommand, TaskCommandOutcome, TaskSelection,
    };
    let root = tempfile::tempdir()?;
    let controller = receipt_test_controller(root.path()).await?;
    let plan: crate::plan::PlanRecord = serde_json::from_value(json!({
        "id":"owned-policy-plan","session_id":controller.observer.session_id(),"request":"Plan a change",
        "state":"configuring_checks","working_path":"working.json","model_revision":0,"user_revision":0,"created_at_ms":1,"updated_at_ms":1,
    }))?;
    let task = controller
        .task_controller
        .change(
            &mut SqliteStore::open(&controller.data_root)?,
            None,
            crate::task::TaskChange::Install(Box::new(crate::task::Task::plan(plan, 1)?)),
            1,
        )?
        .unwrap();
    let execution = controller.coordinator.execution.acquire().await?;
    let control = controller
        .coordinator
        .control
        .clone()
        .acquire_owned()
        .await?;
    let (sink, _output) = forge_protocol::outbound::channel();
    let request = CommandRequest {
        id: CommandId::new("accept-policy-on")?,
        command: Command::Task(TaskCommand::SetAutoAccept(PlanAcceptancePolicy {
            target: TaskSelection::capture(&task),
            enabled: true,
        })),
        input_control: InputControl::AtExecution,
    };
    let committed = controller
        .exchange_owner
        .execute_identified(request.clone(), sink.clone())
        .await?;
    assert!(matches!(
        committed.outcome,
        CommandOutcome::Task(TaskCommandOutcome::AutoAcceptChanged { enabled: true, .. })
    ));
    controller
        .exchange_owner
        .execute_command(Command::Task(TaskCommand::SetAutoAccept(
            PlanAcceptancePolicy {
                target: TaskSelection::capture(&task),
                enabled: false,
            },
        )))
        .await?;
    let replay = controller
        .exchange_owner
        .execute_identified(request, sink)
        .await?;
    assert_eq!(replay.sequence, committed.sequence);
    assert!(
        !controller
            .task_controller
            .current()?
            .unwrap()
            .auto_accept_plan
    );
    assert_eq!(
        controller.task_controller.current()?.unwrap().revision,
        task.revision
    );
    assert_eq!(controller.coordinator.control.available_permits(), 0);
    assert_eq!(controller.coordinator.execution.available_permits(), 0);
    drop(control);
    drop(execution);
    controller.finish_exchange_owner().await?;
    Ok(())
}

/// Readiness selects current input, bypasses queued drafts, and retains sends after a waiter drops.
#[tokio::test]
async fn input_readiness_owns_steering_burst_without_waiting_for_acknowledgments() -> Result<()> {
    let root = tempfile::tempdir()?;
    let controller = receipt_test_controller(root.path()).await?;
    controller.coordinator.submissions.apply(serde_json::from_value(json!({
        "id":"submit-draft","action":{"kind":"submit","message":{"id":"draft","text":"Wait for a new turn","intent":"queue"}},
    }))?)?;
    queued_offer_input(&controller, "first", "First immediate input", None)?;
    queued_offer_input(&controller, "second", "Second immediate input", None)?;
    let execution = controller.coordinator.execution.acquire().await?;
    let mut steering = SteeringReceiptFixture::start(&controller).await?;
    let (sink, _output) = forge_protocol::outbound::channel();
    let mut readiness = Box::pin(controller.exchange_owner.input_ready(sink.clone()));
    assert!(futures_util::poll!(readiness.as_mut()).is_pending());
    drop(readiness);
    let first = steering
        .active
        .receive()
        .await
        .context("dropped readiness waiter cancelled its admitted send")?;
    assert_eq!(first.input.text(), "First immediate input");
    let first_receipt = first
        .input
        .submission()
        .context("first input has no receipt")?;
    async {
        loop {
            let changed = controller.coordinator.submissions.changed.notified();
            match controller.exchange_owner.input_ready(sink.clone()).await? {
                crate::input::InputReadiness::Started => return Ok::<(), anyhow::Error>(()),
                crate::input::InputReadiness::Waiting => changed.await,
                crate::input::InputReadiness::WaitExecution => {
                    anyhow::bail!("second immediate input waited for native acknowledgment")
                }
            }
        }
    }
    .await?;
    let second = steering
        .active
        .receive()
        .await
        .context("second immediate input was not handed off")?;
    assert_eq!(second.input.text(), "Second immediate input");
    let second_receipt = second
        .input
        .submission()
        .context("second input has no receipt")?;
    assert_eq!(
        first_receipt.record()?.delivery,
        crate::provider::submission::SendAttemptState::Prepared
    );
    assert_ne!(first_receipt.receipt_id(), second_receipt.receipt_id());
    steering.accept(&controller, &second_receipt).await?;
    steering.complete(&controller, second).await?;
    steering.accept(&controller, &first_receipt).await?;
    steering.complete(&controller, first).await?;
    async {
        loop {
            let changed = controller.coordinator.submissions.changed.notified();
            let queue = controller.coordinator.submissions.snapshot()?;
            if queue.messages.len() == 1 {
                assert_eq!(queue.messages[0].id, "draft");
                assert_eq!(
                    queue.messages[0].delivery(),
                    crate::input::InputDelivery::Queued
                );
                return Ok::<(), anyhow::Error>(());
            }
            changed.await;
        }
    }
    .await?;
    steering.finish_turn(&controller)?;
    drop(steering);
    drop(execution);
    controller.finish_exchange_owner().await?;
    let registry = controller.broker.lock().await.execution_registry();
    registry.close().await?;
    Ok(())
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
        let input = queued_offer_input(&controller, input_id, "Keep the captured target", None)?;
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
                    return Ok::<(), anyhow::Error>(());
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
                    return Ok::<(), anyhow::Error>(());
                }
                changed.await;
            }
        }
        .await?;
        controller.cancellation.arm();

        // Reuse the same captured lane after receipt settlement, rather than recovering a fenced owner.
        let input = queued_offer_input(
            &controller,
            "reused-steering",
            "Use the same owner again",
            None,
        )?;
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
                    return Ok::<(), anyhow::Error>(());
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
            if let forge_protocol::message::Message::Event(event) =
                serde_json::from_slice(frame.bytes())?
            {
                assert!(
                    !(event.event == "provider_event" && event.payload["kind"] == "error"),
                    "successful receipt completion published failure: {:?}",
                    event.payload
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
                .map_err(|_| anyhow::anyhow!("session presentation lock poisoned"))?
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
        let mut presentation = controller
            .presentation
            .lock()
            .map_err(|_| anyhow::anyhow!("session presentation lock poisoned"))?;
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
        Ok::<(), anyhow::Error>(())
    });
    controller.attach_input(&sink).await?;
    queued_offer_input(&controller, "recover", "Owned receipt", None)?;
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
        anyhow::bail!("acceptance recovery changed the exchange count");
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
            anyhow::bail!("owner recovery must keep the one original turn");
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
    let input = queued_offer_input(controller, "accepted-steer", "Owned receipt", None)?;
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

/// Close the exchange owner while it waits for catalog evidence for an unapplied queued choice.
#[tokio::test]
async fn closing_owner_keeps_queued_settings_after_catalog_returns() -> Result<()> {
    use crate::input::InputDelivery;
    let root = tempfile::tempdir()?;
    let descriptor = forge_provider_fixtures::catalog()
        .descriptor(
            &forge_provider_fixtures::catalog()
                .nonselectable_id()
                .context("fixture provider missing")?,
        )
        .context("fixture descriptor missing")?;
    let queried = Arc::new(tokio::sync::Notify::new());
    let release = Arc::new(tokio::sync::Notify::new());
    let native = crate::provider::test_support::EventFixtureProvider::new(
        descriptor,
        |_request, _sink, _start, _cancelled| async {
            Err(crate::provider::ProviderError::Cancelled)
        },
    )
    .with_models(vec![serde_json::from_value(json!({
        "id":"fixture-model", "reasoning":["low","high"],
        "context_window":[], "vision":false, "is_default":true,
    }))?])
    .with_model_list_answer({
        let queried = queried.clone();
        let release = release.clone();
        move || {
            let queried = queried.clone();
            let release = release.clone();
            async move {
                queried.notify_one();
                release.notified().await;
                Ok(())
            }
        }
    });
    let provider = crate::provider::test_support::ProviderTestSession::from_native(native)?;
    let mut broker = HarnessBroker::initialize(
        forge_provider_fixtures::catalog(),
        serde_json::from_value(json!({
            "workspace":root.path(),"data_root":root.path().join("data"),"client_id":"closing-settings",
            "provider":{"kind":"mock","command":[]},
        }))?,
    )?;
    broker.set_provider_for_test(provider.provider_handle());
    let initial_model = broker.snapshot()?.session.model;
    let controller = SessionController::new(broker).await?;
    let (sink, _output) = forge_protocol::outbound::channel();
    let input = queued_offer_input(
        &controller,
        "queued-settings",
        "",
        Some(json!({
            "model":"fixture-model", "effort":"high",
        })),
    )?;
    controller.attach_input(&sink).await?;
    queried.notified().await;
    controller.input_stopping.store(true, Ordering::Release);
    controller.coordinator.submissions.changed.notify_one();
    controller.exchange_owner.close().await;
    while controller
        .exchange_owner
        .input_ready(sink.clone())
        .await
        .is_ok()
    {}
    release.notify_one();
    controller.finish_exchange_owner().await?;

    let snapshot = controller.coordinator.submissions.snapshot()?;
    let [message] = snapshot.messages.as_slice() else {
        anyhow::bail!("shutdown consumed queued settings");
    };
    assert_eq!(message.id, input.id.as_str());
    assert_eq!(message.delivery(), InputDelivery::Queued);
    assert!(snapshot.suspended);
    assert_eq!(
        controller.broker.lock().await.snapshot()?.session.model,
        initial_model
    );
    provider.provider_handle().shutdown().await?;
    Ok(())
}

/// Retire a staged steer while its captured foreground receiver is still open.
#[tokio::test]
async fn stopped_staged_steering_returns_to_the_paused_queue() -> Result<()> {
    use crate::input::InputDelivery;
    let root = tempfile::tempdir()?;
    let controller = receipt_test_controller(root.path()).await?;
    let input = queued_offer_input(&controller, "staged-steer", "Preserve this text", None)?;
    let execution = controller.coordinator.execution.acquire().await?;
    let mut active = controller.parent_input.activate(None)?;
    let (sink, _output) = forge_protocol::outbound::channel();
    assert!(
        controller
            .exchange_owner
            .offer_steering(
                crate::exchange::SteeringDeliveryOffer {
                    direct: None,
                    input: input.clone(),
                    control: controller
                        .coordinator
                        .control
                        .clone()
                        .acquire_owned()
                        .await?,
                    order: Arc::new(tokio::sync::Semaphore::new(1))
                        .acquire_owned()
                        .await?,
                },
                sink,
            )
            .await?
    );
    let command = active
        .receive()
        .await
        .context("steering was never staged")?;
    let queue = &controller.coordinator.submissions;
    queue.suspend(true, None)?;
    // The foreground effect gate drops this command before running it and waits for the
    // provider's separate collection to close the lane.
    drop(command);
    loop {
        let changed = queue.changed.notified();
        let snapshot = queue.snapshot()?;
        let [message] = snapshot.messages.as_slice() else {
            anyhow::bail!("stopping removed the unsent steer");
        };
        if message.delivery() != InputDelivery::Delivering {
            assert_eq!(message.id, input.id.as_str());
            assert_eq!(message.text, "Preserve this text");
            assert_eq!(message.delivery(), InputDelivery::Queued);
            assert!(snapshot.suspended);
            break;
        }
        changed.await;
    }
    drop(active);
    drop(execution);
    controller.finish_exchange_owner().await?;
    Ok(())
}

/// Accept a draft into the actual queue without starting its legacy readiness listener.
fn queued_offer_input(
    controller: &SessionController,
    id: &str,
    text: &str,
    config: Option<Value>,
) -> Result<crate::exchange::command::InputRevision> {
    controller.coordinator.submissions.apply(serde_json::from_value(json!({
        "id":format!("submit-{id}"),"action":{"kind":"submit","message":{"id":id,"text":text,"intent":"auto","config":config}},
    }))?)?;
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
        forge_provider_fixtures::catalog(),
        serde_json::from_value(json!({
            "workspace":root,"data_root":root.join("data"),"client_id":"owner-receipts",
            "provider":{"kind":"mock","command":[]},
        }))?,
    )?)
    .await
}

/// Keep pending drafts on their live owner and recover only their authored history.
#[tokio::test]
async fn controller_reopens_with_recall_and_an_empty_user_queue() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    let initialize: InitializeRequest = serde_json::from_value(json!({
        "workspace":fixture.path(), "data_root":fixture.path().join("data"),
        "client_id":"input-durability", "provider":{"kind":"mock","command":[]},
    }))?;
    let controller = SessionController::new(HarnessBroker::initialize(
        forge_provider_fixtures::catalog(),
        initialize.clone(),
    )?)
    .await?;
    let session_id = controller.observer.session_id().to_owned();
    let (sink, mut output) = forge_protocol::outbound::channel();
    let source = fixture.path().join("資料.txt");
    std::fs::write(&source, "retained notes")?;
    for (request_id, message_id) in [(1, "first"), (2, "second")] {
        controller.input_request(Request {
            id: request_id, method: "session.active.input.apply".into(),
            params: json!({"id":format!("submit-{message_id}"), "action":{"kind":"submit","message":{
                "id":message_id,"text":format!("draft {message_id}"),"intent":"queue",
                "attachments":[source],"config":{"model":"mock"}
            }}}),
        }, RuntimeMethod::SessionInputApply, &sink).await?;
        loop {
            let frame = output
                .recv()
                .await?
                .context("input acknowledgment channel closed")?;
            let response: Value = serde_json::from_slice(frame.bytes())?;
            if response["id"] == request_id {
                assert!(response["error"].is_null());
                break;
            }
        }
    }
    let before = controller.coordinator.submissions.snapshot()?;
    assert_eq!(before.messages.len(), 2);
    for message in &before.messages {
        assert!(message.prompt_id().is_some());
        assert_eq!(message.attachments, [serde_json::to_value(&source)?]);
    }
    controller.finish_exchange_owner().await?;
    drop(controller);
    std::fs::remove_file(&source)?;
    let mut reopened = initialize;
    reopened.session_id = Some(session_id);
    let controller = SessionController::new(HarnessBroker::initialize(
        forge_provider_fixtures::catalog(),
        reopened,
    )?)
    .await?;
    let restored = controller.coordinator.submissions.snapshot()?;
    assert!(restored.messages.is_empty());
    let reader = crate::storage::HistoryReader::current(&controller.data_root)?;
    let (newest, draft) = reader.recall_event_prompt(None)?.context("newest prompt")?;
    assert_eq!(draft.text, "draft second");
    assert_eq!(draft.attachments.as_slice(), std::slice::from_ref(&source));
    let (_, draft) = reader
        .recall_event_prompt(Some(newest))?
        .context("older prompt")?;
    assert_eq!(draft.text, "draft first");
    assert_eq!(draft.attachments, [source]);
    Ok(())
}

/// A live owner reuses a prepared attempt before the queue links its ID.
#[tokio::test]
async fn live_queue_claim_preparation_gap_reuses_one_attempt() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    let initialize: InitializeRequest = serde_json::from_value(json!({
        "workspace":fixture.path(), "data_root":fixture.path().join("data"),
        "client_id":"input-gap", "provider":{"kind":"mock","command":[]},
    }))?;
    let controller = SessionController::new(HarnessBroker::initialize(
        forge_provider_fixtures::catalog(),
        initialize.clone(),
    )?)
    .await?;
    controller.coordinator.submissions.apply(serde_json::from_value(json!({
        "id":"submit-gap", "action":{"kind":"submit","message":{"id":"gap","text":"once","intent":"queue"}}
    }))?)?;
    controller
        .coordinator
        .submissions
        .claim("gap", 1, crate::input::InputRoute::Turn)?
        .context("claim failed")?;
    let catalog = controller.catalog_request.read().await.clone();
    let journal = controller.submission_store.clone();
    let prepared = journal.prepare_input(
        &catalog,
        crate::provider::ProviderInput::from_user_text("once"),
        forge_provider_fixtures::catalog()
            .nonselectable_id()
            .expect("registry supplies a nonselectable fixture identity"),
        Some("gap".into()),
    )?;
    let again = journal.prepare_input(
        &catalog,
        crate::provider::ProviderInput::from_user_text("once"),
        forge_provider_fixtures::catalog()
            .nonselectable_id()
            .expect("registry supplies a nonselectable fixture identity"),
        Some("gap".into()),
    )?;
    assert_eq!(prepared.id(), again.id());
    let edited = journal.prepare_input(
        &catalog,
        crate::provider::ProviderInput::from_user_text("edited"),
        forge_provider_fixtures::catalog()
            .nonselectable_id()
            .expect("registry supplies a nonselectable fixture identity"),
        Some("gap".into()),
    )?;
    assert_ne!(prepared.id(), edited.id());
    assert!(matches!(
        prepared.record()?.delivery,
        crate::provider::submission::SendAttemptState::Cancelled
    ));
    assert_eq!(
        journal
            .pending(
                &edited.record()?.request,
                forge_provider_fixtures::catalog()
                    .nonselectable_id()
                    .expect("registry supplies a nonselectable fixture identity"),
                None
            )?
            .len(),
        1
    );
    controller.finish_exchange_owner().await?;
    Ok(())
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
            forge_provider_fixtures::catalog(),
            serde_json::from_value(json!({
                "workspace":root.path(),"data_root":root.path().join("data"),"client_id":client_id,
                "provider":{"kind":"mock","command":[]},
            }))?,
        )?)
        .await?;
        let session = controller.observer.session_id().to_owned();
        controller.agent_coordinator.set_enabled(true);
        let (sink, mut output) = forge_protocol::outbound::channel();
        let reader = tokio::spawn(async move {
            while output.recv().await?.is_some() {}
            Ok::<_, anyhow::Error>(())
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
    ) -> Result<Value> {
        self.controller
            .provider_handle()
            .mock_response_control()
            .context("mock control")?
            .dispatch(&self.session, command)
            .await
    }

    async fn script(&self, script: forge_provider_api::testing::TestPromptScript) -> Result<()> {
        self.control(crate::provider::mock_response::MockResponseCommand::Script { script })
            .await?;
        Ok(())
    }

    /// Queue one user prompt, as the editor's composer does.
    fn submit(&self, id: &str, text: &str) -> Result<()> {
        use crate::input::{InputAction, InputIntent, InputMessage, InputOperation};
        self.controller
            .coordinator
            .submissions
            .apply(InputOperation {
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
                        intent: InputIntent::Auto,
                    })),
                },
            })?;
        Ok(())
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
    let result = serde_json::from_value(json!({
        "run_id":run,"exchange_id":owner,"state":"failed","complete":true,"checks":[]
    }))?;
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
    let collected = completed_check_fixture(&exchange.session_id, run)?;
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
    let hold = || async {
        let held = fixture
            .control(MockResponseCommand::Hold {
                mode: None,
                any_session: false,
            })
            .await?;
        Ok::<_, anyhow::Error>(held["id"].as_str().context("provider hold")?.to_owned())
    };
    let budget = || {
        let task = controller
            .task_controller
            .current()?
            .context("missing goal task")?;
        let WorkflowSnapshot::Goal { goal } = &task.workflow else {
            anyhow::bail!("task is not a goal");
        };
        Ok::<_, anyhow::Error>((goal.continuation.turn_count, task.turn.clone()))
    };
    let initial = hold().await?;
    let request = forge_protocol::message::Request {
        id: 2,
        method: "session.active.goal.set".into(),
        params: json!({"operation_id":"goal-budget","objective":"Review the check result"}),
    };
    assert!(super::task_state::apply(controller, session, &request, 30, &fixture.sink).await?);
    fixture
        .control(MockResponseCommand::Wait {
            id: initial.clone(),
        })
        .await
        .context("initial goal turn did not reach the provider hold")?;
    let history = crate::storage::HistoryReader::current(&controller.data_root)?;
    let original = loop {
        if let Some(exchange) = history.latest_exchange(session)?
            && !exchange.turn.is_empty()
        {
            break exchange;
        }
        tokio::task::yield_now().await;
    };
    let check = "goal-budget-check";
    let finish_check = crate::checks::hold_tool_check(
        controller.checks.clone(),
        &original,
        &original.turn[0].provider().scope,
        check,
    )?;

    let answer = hold().await?;
    let successor = hold().await?;
    fixture
        .control(MockResponseCommand::Release { id: initial })
        .await?;
    let execution = controller
        .coordinator
        .execution
        .clone()
        .acquire_owned()
        .await?;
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
    fixture
        .control(MockResponseCommand::Wait { id: answer.clone() })
        .await
        .context("goal check continuation did not reach the provider hold")?;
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

    fixture
        .control(MockResponseCommand::Release { id: answer })
        .await?;
    fixture
        .control(MockResponseCommand::Wait {
            id: successor.clone(),
        })
        .await
        .context("next goal exchange did not reach the provider hold")?;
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

/// Apply a blocked request at the owning exchange's close without reserving more work.
#[tokio::test]
async fn goal_disposition_and_successor_commit_at_exchange_close() -> Result<()> {
    use crate::provider::mock_response::MockResponseCommand;
    use forge_provider_api::testing::{
        TestHoldId, TestInputAcceptance, TestPromptScript, TestPromptStep, TestPromptTerminal,
    };

    let fixture = DelegatingSession::start("goal-close").await?;
    let controller = &fixture.controller;
    let session = &fixture.session;
    fixture
        .control(MockResponseCommand::Script {
            script: TestPromptScript {
                acceptance: TestInputAcceptance::BeforeResponse,
                steps: vec![
                    TestPromptStep::ToolCall {
                        name: "goal_blocked".into(),
                        arguments: json!({"reason":"The reviewer must supply the missing input"}),
                    },
                    TestPromptStep::CollectionBarrier {
                        id: TestHoldId::new("goal-close")?,
                    },
                ],
                terminal: TestPromptTerminal::Completed,
            },
        })
        .await?;
    let request = forge_protocol::message::Request {
        id: 2,
        method: "session.active.goal.set".into(),
        params: json!({"operation_id":"goal-close","objective":"Review the input"}),
    };
    assert!(super::task_state::apply(controller, session, &request, 30, &fixture.sink).await?);
    fixture
        .control(MockResponseCommand::Wait {
            id: "goal-close".into(),
        })
        .await?;
    let task = controller
        .task_controller
        .current()?
        .context("active Goal")?;
    assert_eq!(task.status(), crate::task::TaskStatus::Running);
    fixture
        .control(MockResponseCommand::Release {
            id: "goal-close".into(),
        })
        .await?;
    let exchanges = fixture.settled_exchanges(1).await?;
    assert_eq!(exchanges.len(), 1);
    assert_eq!(
        exchanges[0].state(),
        crate::exchange::ExchangeState::Complete
    );
    let task = controller
        .task_controller
        .current()?
        .context("blocked Goal")?;
    assert_eq!(task.status(), crate::task::TaskStatus::Blocked);
    assert!(
        task.turn
            .as_ref()
            .is_none_or(|turn| turn.continuation.is_none())
    );
    assert!(
        task.blocked_cause()
            .is_some_and(|cause| cause.contains("missing input"))
    );
    fixture.finish().await
}

/// Deliver a required answer once without reserving a successor while the question is open.
#[tokio::test]
async fn required_answer_releases_one_exchange_successor() -> Result<()> {
    use crate::provider::mock_response::MockResponseCommand;
    use forge_provider_api::testing::{
        TestHoldId, TestInputAcceptance, TestPromptScript, TestPromptStep, TestPromptTerminal,
    };

    let fixture = DelegatingSession::start("required-answer").await?;
    let controller = &fixture.controller;
    let script = |steps| MockResponseCommand::Script {
        script: TestPromptScript {
            acceptance: TestInputAcceptance::BeforeResponse,
            steps,
            terminal: TestPromptTerminal::Completed,
        },
    };
    fixture
        .control(script(vec![TestPromptStep::ToolCall {
            name: "question_ask".into(),
            arguments: json!({"wait":true,"questions":[{"header":"Scope","question":"Which scope should I use?",
                "options":[{"label":"Workspace","description":"Use the current workspace."}]}]}),
        }]))
        .await?;
    let request = forge_protocol::message::Request {
        id: 2,
        method: "session.active.goal.set".into(),
        params: json!({"operation_id":"goal-required-answer","objective":"Review the input"}),
    };
    assert!(
        super::task_state::apply(controller, &fixture.session, &request, 30, &fixture.sink).await?
    );
    let question = tokio::time::timeout(Duration::from_secs(2), async {
        loop {
            let snapshot = controller.questions.snapshot()?;
            if let Some(question) = snapshot
                .questions
                .into_iter()
                .find(|question| question.pending())
            {
                break Ok::<_, anyhow::Error>(question);
            }
            tokio::task::yield_now().await;
        }
    })
    .await
    .context("the required question did not reach the owner")??;
    let task = controller
        .task_controller
        .current()?
        .context("active Goal")?;
    assert!(
        task.turn
            .as_ref()
            .is_none_or(|turn| turn.continuation.is_none())
    );
    fixture
        .control(script(vec![
            TestPromptStep::Barrier {
                id: TestHoldId::new("answer-successor")?,
            },
            TestPromptStep::ToolCall {
                name: "goal_blocked".into(),
                arguments: json!({"reason":"Scope received"}),
            },
        ]))
        .await?;
    let answer = || {
        crate::exchange::QuestionChange::user(crate::question::QuestionCommand {
            operation_id: "answer-required-scope".into(),
            attachments: Vec::new(),
            question_id: question.id.clone(),
            revision: question.content.revision,
            action: crate::question::QuestionAction::Answer {
                answer: crate::question::QuestionAnswer::Other {
                    text: "Workspace".into(),
                },
            },
        })
    };
    let questions = controller.exchange_owner.question_events();
    questions.change(answer()?).await?;
    questions.change(answer()?).await?;
    tokio::time::timeout(
        Duration::from_secs(2),
        fixture.control(MockResponseCommand::Wait {
            id: "answer-successor".into(),
        }),
    )
    .await
    .context("the answered Goal did not reach its successor")??;
    fixture
        .control(MockResponseCommand::Release {
            id: "answer-successor".into(),
        })
        .await?;
    let exchanges = fixture.settled_exchanges(1).await?;
    assert_eq!(
        exchanges
            .iter()
            .map(|exchange| exchange.turn.len())
            .sum::<usize>(),
        2,
        "replaying the answer must not start a second successor"
    );
    let task = controller
        .task_controller
        .current()?
        .context("blocked Goal")?;
    assert_eq!(task.status(), crate::task::TaskStatus::Blocked);
    fixture.finish().await
}

/// Settle an exchange once after two check results arrive on separate continuations.
#[tokio::test]
async fn separate_check_results_keep_one_exchange_open_across_three_turns() -> Result<()> {
    use crate::exchange::ExchangeState;
    use crate::provider::mock_response::MockResponseCommand;
    use forge_provider_api::testing::{
        TestHoldId, TestInputAcceptance, TestMessageContent, TestPromptScript, TestPromptStep,
        TestPromptTerminal,
    };

    let fixture = DelegatingSession::start("separate-check-results").await?;
    let controller = &fixture.controller;
    let history = crate::storage::HistoryReader::current(&controller.data_root)?;
    let holds = [
        TestHoldId::new("check-origin")?,
        TestHoldId::new("check-result-first")?,
        TestHoldId::new("check-result-second")?,
    ];
    for (hold, text) in holds
        .iter()
        .zip(["Started checks", "Saw first check", "Saw both checks"])
    {
        fixture
            .script(TestPromptScript {
                acceptance: TestInputAcceptance::BeforeResponse,
                steps: vec![
                    TestPromptStep::Barrier { id: hold.clone() },
                    TestPromptStep::Message {
                        content: TestMessageContent::Response,
                        text: text.into(),
                    },
                ],
                terminal: TestPromptTerminal::Completed,
            })
            .await?;
    }
    fixture.submit("start", "Run both checks")?;
    fixture
        .control(MockResponseCommand::Wait {
            id: holds[0].as_str().to_owned(),
        })
        .await?;
    let original = loop {
        if let Some(exchange) = history.latest_exchange(&fixture.session)?
            && !exchange.turn.is_empty()
        {
            break exchange;
        }
        tokio::task::yield_now().await;
    };
    let scope = &original.turn[0].provider().scope;
    let finishes = ["check-first", "check-second"]
        .into_iter()
        .map(|run_id| {
            crate::checks::hold_tool_check(controller.checks.clone(), &original, scope, run_id)
        })
        .collect::<Result<Vec<_>>>()?;

    for (position, finish_check) in finishes.into_iter().enumerate() {
        fixture
            .control(MockResponseCommand::Release {
                id: holds[position].as_str().to_owned(),
            })
            .await?;
        let execution = controller
            .coordinator
            .execution
            .clone()
            .acquire_owned()
            .await?;
        let retained = history
            .load_exchange(&original.id)?
            .context("original check exchange")?;
        assert!(retained.is_waiting());
        assert_eq!(retained.turn.len(), position + 1);
        assert_eq!(history.list_exchange(&fixture.session)?.len(), 1);
        finish_check()?;
        controller
            .exchange_owner
            .input_ready(fixture.sink.clone())
            .await?;
        drop(execution);
        fixture
            .control(MockResponseCommand::Wait {
                id: holds[position + 1].as_str().to_owned(),
            })
            .await?;
    }
    fixture
        .control(MockResponseCommand::Release {
            id: holds[2].as_str().to_owned(),
        })
        .await?;
    let exchanges = fixture.settled_exchanges(1).await?;
    let [settled] = exchanges.as_slice() else {
        anyhow::bail!("check continuations opened another exchange");
    };
    assert_eq!(settled.id, original.id);
    assert_eq!(settled.state(), ExchangeState::Complete);
    assert_eq!(settled.turn.len(), 3);
    assert!(
        settled
            .turn
            .iter()
            .all(|turn| turn.provider().scope.exchange_id.as_str() == settled.id)
    );
    assert_eq!(
        settled.response().context("final check response")?.1.text(),
        "Saw both checks"
    );
    let connection = crate::storage::test::raw_connection(&controller.data_root)?;
    let summary_count: i64 = connection.query_row(
        "SELECT count(*) FROM exchange_summary WHERE exchange_id = ?1",
        [&settled.id],
        |row| row.get(0),
    )?;
    assert_eq!(summary_count, 1);
    fixture.finish().await
}

/// Keep the first exchange open through check delivery and its answering turn.
#[tokio::test]
async fn check_follow_up_finishes_before_the_next_exchange_opens() -> Result<()> {
    use crate::exchange::ExchangeState;
    use crate::provider::mock_response::MockResponseCommand;
    use forge_buffer::{
        identity::{DocumentId, ViewId},
        width::WidthProfile,
    };
    use forge_provider_api::testing::{
        TestHoldId, TestInputAcceptance, TestMessageContent, TestPromptScript, TestPromptStep,
        TestPromptTerminal,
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
    let initial = TestHoldId::new("check-owner-before-reply")?;
    let steering = TestHoldId::new("check-owner-steering-turn")?;
    let follow_up = TestHoldId::new("check-follow-up-before-reply")?;
    let interim = "The check is still being collected.";
    let steering_reply = "I will review the output when the check completes.";
    let final_reply = "The check passed.";
    for (barrier, reply) in [
        (&initial, interim),
        (&steering, steering_reply),
        (&follow_up, final_reply),
    ] {
        fixture
            .script(TestPromptScript {
                acceptance: TestInputAcceptance::BeforeResponse,
                steps: vec![
                    TestPromptStep::Barrier {
                        id: barrier.clone(),
                    },
                    TestPromptStep::Message {
                        content: TestMessageContent::Response,
                        text: reply.into(),
                    },
                ],
                terminal: TestPromptTerminal::Completed,
            })
            .await?;
    }
    fixture.submit("first", "Run the check")?;
    fixture
        .control(MockResponseCommand::Wait {
            id: initial.as_str().to_owned(),
        })
        .await?;
    // MockProvider has started, but the owner still needs to commit its start observation.
    let original = loop {
        if let Some(exchange) = history.latest_exchange(&fixture.session)?
            && !exchange.turn.is_empty()
        {
            break exchange;
        }
        tokio::task::yield_now().await;
    };
    let scope = &original.turn[0].provider().scope;
    let check = "verify-first-exchange";
    let finish_check =
        crate::checks::hold_tool_check(controller.checks.clone(), &original, scope, check)?;

    // Keep collection and input delivery separate while the first native turn settles.
    fixture
        .control(MockResponseCommand::Release {
            id: initial.as_str().to_owned(),
        })
        .await?;
    let execution = controller
        .coordinator
        .execution
        .clone()
        .acquire_owned()
        .await?;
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
        !live.block.iter().any(|block| block
            .metadata
            .layout
            .as_ref()
            .and_then(|layout| layout.marker.as_ref())
            .is_some_and(|marker| marker.capture == "ForgeHarnessResponse")),
        "the open transcript presented the interim reply as final"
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
    controller
        .coordinator
        .submissions
        .apply(serde_json::from_value(json!({
            "id":"submit-next", "action":{"kind":"submit", "message":{
                "id":"next", "text":"Start the next exchange", "intent":"queue"
            }}
        }))?)?;
    controller
        .input_request(
            forge_protocol::message::Request {
                id: 2,
                method: "session.active.input.apply".into(),
                params: json!({
                    "id":"submit-steer", "action":{"kind":"submit", "message":{
                        "id":"steer", "text":"Review the output when it arrives", "intent":"auto"
                    }}
                }),
            },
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
    fixture
        .control(MockResponseCommand::Wait {
            id: steering.as_str().to_owned(),
        })
        .await?;
    assert!(
        !controller
            .coordinator
            .submissions
            .snapshot()?
            .messages
            .iter()
            .any(|message| {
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
            break presentation.snapshot(&document)?;
        }
        drop(broker);
        tokio::task::yield_now().await;
    };
    assert_eq!(
        live.block
            .iter()
            .filter(|block| block
                .text
                .rows()
                .any(|row| row.contains("Review the output when it arrives")))
            .count(),
        1,
        "the resumed steer should appear once while its turn is running"
    );
    fixture
        .control(MockResponseCommand::Release {
            id: steering.as_str().to_owned(),
        })
        .await?;
    let execution = controller
        .coordinator
        .execution
        .clone()
        .acquire_owned()
        .await?;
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
    fixture
        .control(MockResponseCommand::Wait {
            id: follow_up.as_str().to_owned(),
        })
        .await?;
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
    fixture
        .control(MockResponseCommand::Release {
            id: follow_up.as_str().to_owned(),
        })
        .await?;
    let exchanges = fixture.settled_exchanges(2).await?;
    let [checked, next] = exchanges.as_slice() else {
        anyhow::bail!("expected exactly the check exchange and its successor");
    };
    assert_eq!(checked.id, original.id);
    assert_eq!(checked.state(), ExchangeState::Complete);
    assert_eq!(checked.turn.len(), 3);
    assert_eq!(
        checked.input_node("steer").map(|input| input.text.as_str()),
        Some("Review the output when it arrives"),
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
    let blocks = &check_entry.entry.block;
    let finals: Vec<_> = blocks
        .iter()
        .filter(|block| {
            block
                .metadata
                .layout
                .as_ref()
                .and_then(|layout| layout.marker.as_ref())
                .is_some_and(|marker| marker.capture == "ForgeHarnessResponse")
        })
        .collect();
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
    assert_eq!(
        blocks
            .iter()
            .filter(|block| block
                .text
                .rows()
                .any(|row| row.contains("Review the output when it arrives")))
            .count(),
        1
    );
    let connection = crate::storage::test::raw_connection(&controller.data_root)?;
    let (close, start): (i64, i64) = connection.query_row(
        "SELECT
           (SELECT closed_at_ms FROM exchange WHERE id = ?1),
           (SELECT MIN(started_at_ms) FROM turn WHERE exchange_id = ?2)",
        (&checked.id, &next.id),
        |row| Ok((row.get(0)?, row.get(1)?)),
    )?;
    assert!(
        close <= start,
        "the next native turn began before the check exchange closed"
    );
    fixture.finish().await
}

/// Reopen an exchange after MockProvider echoes an accepted check result sent as steering.
#[tokio::test]
async fn echoed_check_steering_preserves_next_prompt_admission() -> Result<()> {
    use crate::provider::mock_response::MockResponseCommand;
    let fixture = DelegatingSession::start("echoed-check-steering").await?;
    let hold = fixture
        .control(MockResponseCommand::Hold {
            mode: None,
            any_session: false,
        })
        .await?;
    let barrier = hold["id"].as_str().context("mock hold")?.to_owned();
    fixture.submit("initial", "Review the check results")?;
    fixture
        .control(MockResponseCommand::Wait {
            id: barrier.clone(),
        })
        .await?;
    let controller = &fixture.controller;
    let history = crate::storage::HistoryReader::current(&controller.data_root)?;
    let exchange = history
        .latest_exchange(&fixture.session)?
        .context("active exchange")?;
    submit_check_result(controller, &exchange.id, "echoed")?;
    controller
        .exchange_owner
        .input_ready(fixture.sink.clone())
        .await?;
    let inbox = &controller.observer.pending;
    loop {
        if inbox.is_empty() {
            break;
        }
        tokio::task::yield_now().await;
    }
    fixture
        .control(MockResponseCommand::Release { id: barrier })
        .await?;
    let exchanges = fixture.settled_exchanges(1).await?;
    assert!(exchanges[0].input_node("check-result:echoed").is_none());

    fixture.submit("next", "Continue with the next step")?;
    let exchanges = fixture.settled_exchanges(2).await?;
    assert_eq!(exchanges[1].prompt, "Continue with the next step");
    fixture.finish().await
}

/// A result addressed to a closed exchange cannot reach another exchange's provider turn.
#[tokio::test]
async fn check_result_waits_for_its_own_exchange() -> Result<()> {
    use crate::provider::mock_response::MockResponseCommand;
    let fixture = DelegatingSession::start("other-check-owner").await?;
    fixture.submit("original", "Start checks")?;
    let origin = fixture.settled_exchanges(1).await?[0].id.clone();
    let hold = fixture
        .control(MockResponseCommand::Hold {
            mode: None,
            any_session: false,
        })
        .await?;
    let barrier = hold["id"].as_str().context("mock hold")?.to_owned();
    fixture.submit("question", "What command ran?")?;
    fixture
        .control(MockResponseCommand::Wait {
            id: barrier.clone(),
        })
        .await?;
    let controller = &fixture.controller;
    let control = controller
        .coordinator
        .control
        .clone()
        .acquire_owned()
        .await?;
    submit_check_result(controller, &origin, "deferred")?;
    let inbox = &controller.observer.pending;
    {
        drop(control);
        fixture
            .control(MockResponseCommand::Release { id: barrier })
            .await?;
        let exchanges = fixture.settled_exchanges(2).await?;
        assert_eq!(exchanges[0].id, origin);
        assert_eq!(exchanges[0].turn.len(), 1);
        assert_eq!(exchanges[1].turn.len(), 1);
        assert!(inbox.contains("check-result:deferred"));
        return fixture.finish().await;
    }
}

/// A prompt submitted while the parent continues after its children steers that continuation.
///
/// The child's result continues the parent under a successor invocation of the same exchange, and
/// the steer's acceptance must be applied to that exchange rather than refused as belonging to
/// another invocation, which failed the exchange and lost the prompt.
#[tokio::test]
async fn prompt_during_the_continuation_after_children_steers_it() -> Result<()> {
    use crate::provider::mock_response::MockResponseCommand;
    use forge_provider_api::testing::{
        TestInputAcceptance, TestMessageContent, TestPromptScript, TestPromptStep,
        TestPromptTerminal,
    };
    let fixture = DelegatingSession::start("continuation-steer").await?;
    let first_turn = forge_provider_api::testing::TestHoldId::new("before-delegation")?;
    fixture
        .script(TestPromptScript {
            acceptance: TestInputAcceptance::BeforeResponse,
            steps: vec![
                TestPromptStep::Barrier {
                    id: first_turn.clone(),
                },
                TestPromptStep::ToolCall {
                    name: "agent_spawn".into(),
                    arguments: json!({"profile":"worker","text":"Inspect the sources"}),
                },
                TestPromptStep::Message {
                    content: TestMessageContent::Response,
                    text: "Waiting for the child".into(),
                },
            ],
            terminal: TestPromptTerminal::Completed,
        })
        .await?;
    fixture.submit("delegate", "Delegate an inspection")?;
    fixture
        .control(MockResponseCommand::Wait {
            id: first_turn.as_str().to_owned(),
        })
        .await?;
    // The original prompt has passed the generic hold point. Arm the hold for the next root
    // prompt while the scripted barrier still prevents it from completing.
    let hold = fixture
        .control(MockResponseCommand::Hold {
            mode: None,
            any_session: false,
        })
        .await?;
    let hold_id = hold["id"].as_str().context("hold identity")?.to_owned();
    fixture
        .control(MockResponseCommand::Release {
            id: first_turn.as_str().to_owned(),
        })
        .await?;
    let continuation = fixture
        .control(MockResponseCommand::Wait {
            id: hold_id.clone(),
        })
        .await?;
    ensure!(
        continuation["prompt"]
            .as_str()
            .is_some_and(|prompt| prompt.contains("final_answer")),
        "the held turn did not carry a managed child report: {continuation}"
    );
    fixture.submit("steer", "Also name the exported types")?;
    // Release the continuation only once the provider holds the steer, so the turn cannot end
    // before the steer reaches it and send the prompt as a later follow-up instead.
    loop {
        let changed = fixture
            .controller
            .coordinator
            .submissions
            .changed
            .notified();
        if fixture
            .controller
            .coordinator
            .submissions
            .snapshot()?
            .messages
            .iter()
            .all(|message| {
                message.id != "steer" || message.delivery() == crate::input::InputDelivery::Accepted
            })
        {
            break;
        }
        changed.await;
    }
    fixture
        .control(MockResponseCommand::Release { id: hold_id })
        .await?;
    let exchanges = fixture.settled_exchanges(1).await?;
    ensure!(
        exchanges.len() == 1,
        "the steer started a separate exchange instead of steering the continuation"
    );
    let exchange = &exchanges[0];
    ensure!(
        exchange.state() == crate::exchange::ExchangeState::Complete && exchange.turn.len() == 2,
        "the steered continuation settled {:?} after {} turns: {:?}",
        exchange.state(),
        exchange.turn.len(),
        exchange.finalization_error
    );
    ensure!(
        serde_json::to_string(exchange)?.contains("Also name the exported types"),
        "the steered prompt is not in its exchange"
    );
    fixture.finish().await
}

/// Start a user turn in the same exchange while a child still owns pending work.
#[tokio::test]
async fn prompt_continues_the_parent_while_a_child_is_active() -> Result<()> {
    use crate::provider::mock_response::MockResponseCommand;
    use forge_provider_api::testing::{
        TestInputAcceptance, TestPromptScript, TestPromptStep, TestPromptTerminal,
    };
    let fixture = DelegatingSession::start("parent-prompt-with-child").await?;
    let barrier = forge_provider_api::testing::TestHoldId::new("before-child")?;
    fixture
        .script(TestPromptScript {
            acceptance: TestInputAcceptance::BeforeResponse,
            steps: vec![TestPromptStep::Barrier {
                id: barrier.clone(),
            }],
            terminal: TestPromptTerminal::Completed,
        })
        .await?;
    fixture.submit("delegate", "Delegate an inspection")?;
    fixture
        .control(MockResponseCommand::Wait {
            id: barrier.as_str().into(),
        })
        .await?;
    let history = crate::storage::HistoryReader::current(&fixture.controller.data_root)?;
    let mut parent = history
        .latest_exchange(&fixture.session)?
        .context("active parent")?;
    let launch_hold = hold_child_assignment(&fixture, &mut parent)?;
    fixture
        .control(MockResponseCommand::Release {
            id: barrier.as_str().into(),
        })
        .await?;
    loop {
        if history.load_exchange(&parent.id)?.is_some_and(|exchange| {
            exchange
                .turn
                .last()
                .is_some_and(|turn| matches!(turn.state(), crate::turn::TurnState::Finished { .. }))
        }) {
            break;
        }
        tokio::task::yield_now().await;
    }
    assert!(
        fixture
            .controller
            .agent_coordinator
            .has_active_task(&parent.id)
    );
    let next = fixture
        .control(MockResponseCommand::Hold {
            mode: None,
            any_session: false,
        })
        .await?;
    let next = next["id"].as_str().context("mock hold")?.to_owned();
    fixture.submit("continue", "Do the review you can do now")?;
    let sent = {
        let turn = fixture.control(MockResponseCommand::Wait { id: next.clone() });
        tokio::pin!(turn);
        loop {
            tokio::select! {
                result = &mut turn => break result?,
                result = fixture.controller.exchange_owner.input_ready(fixture.sink.clone()) => {
                    assert!(
                        !matches!(result?, crate::input::InputReadiness::WaitExecution),
                        "a finished parent turn must release execution while its child is active"
                    );
                }
            }
        }
    };
    assert!(
        sent["prompt"]
            .as_str()
            .is_some_and(|prompt| { prompt.contains("Do the review you can do now") })
    );
    assert_eq!(history.list_exchange(&fixture.session)?.len(), 1);
    assert!(
        fixture
            .controller
            .agent_coordinator
            .has_active_task(&parent.id)
    );
    fixture
        .control(MockResponseCommand::Release { id: next })
        .await?;
    drop(launch_hold);
    let exchanges = fixture.settled_exchanges(1).await?;
    assert_eq!(exchanges.len(), 1);
    assert_eq!(exchanges[0].id, parent.id);
    assert_eq!(exchanges[0].turn.len(), 3);
    fixture.finish().await
}

/// Commit a child assignment behind the coordinator's launch gate.
fn hold_child_assignment(
    fixture: &DelegatingSession,
    parent: &mut crate::exchange::Exchange,
) -> Result<impl Drop + use<>> {
    let coordinator = &fixture.controller.agent_coordinator;
    let spawn = crate::agent::SpawnAgentRequest {
        profile: Some("worker".into()),
        access: None,
        text: "Inspect the sources".into(),
    };
    let reservation = coordinator.reserve_spawn(
        &crate::agent::AgentRequest {
            selection: None,
            operation_id: "inspect-sources".into(),
            source: crate::agent::AgentSource::Model,
            operation: crate::agent::AgentOperation::Spawn(spawn.clone()),
        },
        &spawn,
        crate::agent::PreparedAgentSpawn::fresh(crate::agent::AgentSelection {
            builtin: None,
            forked: false,
            profile: "worker".into(),
            instructions: String::new(),
            provider: fixture
                .controller
                .provider_handle()
                .descriptor()
                .kind
                .clone(),
            model: "default".into(),
            reasoning_effort: "low".into(),
            context_window: None,
            service_tier: crate::provider::ServiceTier::Standard,
            access: Default::default(),
            approval_mode: crate::session::ApprovalMode::Ask,
        }),
        &parent.id,
        1,
    )?;
    parent.append_agent_task(&reservation.task)?;
    let admitted = crate::storage::SqliteStore::open(&fixture.controller.data_root)?
        .admit_agent_task(&reservation.agent, &reservation.task, parent)?;
    let launch_hold = coordinator.hold_launches()?;
    ensure!(
        matches!(reservation.commit(admitted)?, crate::agent::AgentCommit::Admitted(work) if !work.launch),
        "child must be queued"
    );
    Ok(launch_hold)
}

/// Let a check result continue its parked parent while a child still owns pending work.
#[tokio::test]
async fn check_result_continues_while_the_parent_waits_for_a_child() -> Result<()> {
    use crate::provider::mock_response::MockResponseCommand;
    use forge_provider_api::testing::{
        TestInputAcceptance, TestMessageContent, TestPromptScript, TestPromptStep,
        TestPromptTerminal,
    };
    let fixture = DelegatingSession::start("parked-steer").await?;
    let check_turn = forge_provider_api::testing::TestHoldId::new("parked-check-result")?;
    fixture
        .script(TestPromptScript {
            acceptance: TestInputAcceptance::BeforeResponse,
            steps: vec![
                TestPromptStep::Barrier {
                    id: forge_provider_api::testing::TestHoldId::new("before-spawn")?,
                },
                TestPromptStep::Message {
                    content: TestMessageContent::Response,
                    text: "Waiting for the child".into(),
                },
            ],
            terminal: TestPromptTerminal::Completed,
        })
        .await?;
    fixture
        .script(TestPromptScript {
            acceptance: TestInputAcceptance::BeforeResponse,
            steps: vec![
                TestPromptStep::Barrier {
                    id: check_turn.clone(),
                },
                TestPromptStep::Message {
                    content: TestMessageContent::Response,
                    text: "The check passed. I am waiting for the child.".into(),
                },
            ],
            terminal: TestPromptTerminal::Completed,
        })
        .await?;
    fixture.submit("delegate", "Delegate an inspection")?;
    fixture
        .control(MockResponseCommand::Wait {
            id: "before-spawn".into(),
        })
        .await?;
    // Reserve the child for this exchange, then hold its launch while the parent settles.
    // Releasing the coordinator's hold admits the real mock child and its result.
    let history = crate::storage::HistoryReader::current(&fixture.controller.data_root)?;
    let mut parent = loop {
        if let Some(exchange) = history.latest_exchange(&fixture.session)?
            && !exchange.turn.is_empty()
        {
            break exchange;
        }
        tokio::task::yield_now().await;
    };
    let coordinator = &fixture.controller.agent_coordinator;
    let check_scope = parent
        .turn
        .last()
        .context("original provider turn")?
        .provider()
        .scope
        .clone();
    let check = "parked-check";
    let finish_check = crate::checks::hold_tool_check(
        fixture.controller.checks.clone(),
        &parent,
        &check_scope,
        check,
    )?;
    let launch_hold = hold_child_assignment(&fixture, &mut parent)?;
    fixture
        .control(MockResponseCommand::Release {
            id: "before-spawn".into(),
        })
        .await?;
    loop {
        let parked = coordinator.has_active_task(&parent.id)
            && crate::storage::HistoryReader::current(&fixture.controller.data_root)?
                .list_exchange(&fixture.session)?
                .first()
                .and_then(|exchange| exchange.turn.last())
                .is_some_and(|turn| {
                    matches!(turn.state(), crate::turn::TurnState::Finished { .. })
                });
        if parked {
            break;
        }
        tokio::task::yield_now().await;
    }
    finish_check()?;
    fixture
        .controller
        .exchange_owner
        .input_ready(fixture.sink.clone())
        .await?;
    fixture
        .control(MockResponseCommand::Wait {
            id: check_turn.as_str().to_owned(),
        })
        .await?;
    let retained = loop {
        let exchange = history
            .load_exchange(&parent.id)?
            .context("resumed parent exchange")?;
        if exchange.turn.len() >= 2 {
            break exchange;
        }
        tokio::task::yield_now().await;
    };
    assert!(coordinator.has_active_task(&parent.id));
    assert_eq!(retained.turn.len(), 2);
    assert_eq!(
        retained.turn[1].provider().scope.exchange_id.as_str(),
        parent.id
    );
    fixture
        .control(MockResponseCommand::Release {
            id: check_turn.as_str().to_owned(),
        })
        .await?;
    drop(launch_hold);
    let exchanges = fixture.settled_exchanges(1).await?;
    ensure!(
        exchanges
            .iter()
            .all(|exchange| exchange.state() == crate::exchange::ExchangeState::Complete),
        "an exchange did not complete: {:?}",
        exchanges
            .iter()
            .map(|exchange| (exchange.state(), exchange.finalization_error.clone()))
            .collect::<Vec<_>>()
    );
    let transcript = serde_json::to_string(&exchanges)?;
    assert!(transcript.contains("The check passed. I am waiting for the child."));
    assert_eq!(exchanges[0].id, parent.id);
    assert_eq!(exchanges[0].turn.len(), 3);
    let report_scope = &exchanges[0].turn[2].provider().scope;
    let report = fixture
        .controller
        .provider_handle()
        .mock_response_control()
        .context("mock control")?
        .submitted_inputs(&fixture.session)
        .into_iter()
        .find(|input| input.turn_id.as_str() == report_scope.turn_id.as_str())
        .context("the parent's child report did not reach the provider")?;
    assert!(matches!(
        report.turn.kind(),
        forge_provider_api::forge::TurnKind::ChildResults
    ));
    assert_eq!(report.turn.child_results().len(), 1);
    fixture.finish().await
}

/// A prompt submitted after an exchange failed runs as the next exchange.
///
/// The failed prompt stays in the queue as a failed entry and pauses it. A new prompt resumes the
/// queue, as it does after an interrupt, so it must not wait behind the failed entry, which only an
/// explicit retry sends again.
#[tokio::test]
async fn prompt_after_a_failed_exchange_runs_and_leaves_the_failure_to_retry() -> Result<()> {
    use crate::provider::mock_response::MockResponseCommand;
    use forge_provider_api::testing::{TestInputAcceptance, TestPromptScript, TestPromptTerminal};
    let root = tempfile::tempdir()?;
    crate::checks::configure_fixture(root.path());
    let controller = receipt_test_controller(root.path()).await?;
    let session = controller.observer.session_id().to_owned();
    let control = controller
        .provider_handle()
        .mock_response_control()
        .context("mock control")?;
    control
        .dispatch(
            &session,
            MockResponseCommand::Script {
                script: TestPromptScript {
                    acceptance: TestInputAcceptance::BeforeResponse,
                    steps: vec![],
                    terminal: TestPromptTerminal::RejectedBeforeDispatch(
                        forge_provider_api::ProviderFailureKind::Runtime,
                    ),
                },
            },
        )
        .await?;
    let (sink, mut output) = forge_protocol::outbound::channel();
    let reader = tokio::spawn(async move {
        while output.recv().await?.is_some() {}
        Ok::<_, anyhow::Error>(())
    });
    controller.attach_input(&sink).await?;
    let submit = |request: u64, id: &str, text: &str, control_revision: u64| Request {
        id: request,
        method: "session.active.input.apply".into(),
        params: json!({"id":format!("submit-{id}"),"control_revision":control_revision,"action":{
            "kind":"submit","message":{"id":id,"text":text,"intent":"auto"}
        }}),
    };
    controller
        .input_request(
            submit(1, "failed-prompt", "Prompt whose exchange fails", 0),
            RuntimeMethod::SessionInputApply,
            &sink,
        )
        .await
        .context("first submission")?;
    let paused = tokio::time::timeout(std::time::Duration::from_secs(2), async {
        loop {
            let snapshot = controller.coordinator.submissions.snapshot()?;
            if snapshot.messages.iter().any(|message| {
                message.id == "failed-prompt"
                    && message.delivery() == crate::input::InputDelivery::Failed
            }) {
                break Ok::<_, anyhow::Error>(snapshot);
            }
            tokio::task::yield_now().await;
        }
    })
    .await
    .context("the scripted failure never settled as a failed entry")??;
    assert!(paused.suspended, "the failed prompt left the queue running");
    controller
        .input_request(
            submit(
                2,
                "next-prompt",
                "Prompt after the failure",
                paused.control_revision,
            ),
            RuntimeMethod::SessionInputApply,
            &sink,
        )
        .await
        .context("second submission")?;
    tokio::time::timeout(std::time::Duration::from_secs(2), async {
        loop {
            let finished = SqliteStore::read_only(&controller.data_root)?
                .list_exchange(&session)?
                .iter()
                .any(|exchange| {
                    exchange.input_message_id.as_deref() == Some("next-prompt")
                        && exchange.is_finished()
                });
            if finished {
                break Ok::<_, anyhow::Error>(());
            }
            tokio::task::yield_now().await;
        }
    })
    .await
    .context("the prompt after the failure waited behind the failed entry")??;
    let snapshot = controller.coordinator.submissions.snapshot()?;
    assert!(
        snapshot
            .messages
            .iter()
            .any(|message| message.id == "failed-prompt"
                && message.delivery() == crate::input::InputDelivery::Failed),
        "the failed prompt left the queue instead of waiting for its retry: {:?}",
        snapshot.messages
    );
    controller.finish_exchange_owner().await?;
    drop(sink);
    reader.abort();
    Ok(())
}
