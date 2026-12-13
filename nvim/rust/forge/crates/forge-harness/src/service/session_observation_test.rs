use super::*;
use crate::provider::ScopeOwner;
use crate::provider::test_support::ready_binding;
use crate::provider::{Compaction, CompactionResult, CompactionState, EventScope, ThreadOwner};
use forge_provider_api::provider::Provider as _;

/// Keep an accepted native prompt live until its observation boundary is lost.
#[derive(Default)]
struct ForegroundObservationLoss {
    calls: std::sync::atomic::AtomicUsize,
    active: AtomicBool,
    fail: Notify,
    submission_id: std::sync::Mutex<Option<String>>,
}

fn observation_descriptor() -> forge_provider_api::ProviderDescriptor {
    forge_provider_api::ProviderDescriptor {
        kind: forge_provider_fixtures::catalog()
            .nonselectable_id()
            .expect("mock fixture identity"),
        label: "session observation fixture".into(),
        capability: Default::default(),
    }
}

fn session_test_diagnostic(message: impl Into<String>) -> forge_provider_api::AdapterActivity {
    forge_provider_api::AdapterActivity::Warning(forge_provider_api::ProviderWarning {
        scope: forge_provider_api::WarningScope::Provider,
        kind: forge_provider_api::ProviderWarningKind::NativeNotice {
            category: forge_provider_api::ProviderFailureKind::Unknown,
        },
        message: forge_provider_api::SanitizedMessage::new(message)
            .expect("fixture diagnostic is nonempty"),
    })
}

fn observation_provider(
    foreground: Option<Arc<ForegroundObservationLoss>>,
) -> Arc<crate::provider::test_support::EventFixtureProvider> {
    crate::provider::test_support::EventFixtureProvider::new(
        observation_descriptor(),
        move |request, _sink, start, _cancelled| {
            let foreground = foreground.clone();
            async move {
                let Some(foreground) = foreground else {
                    // Acknowledge the native turn start so the owner can complete the turn.
                    start.observed(1).await?;
                    return Ok(crate::provider::test_support::native_result(
                        &request,
                        forge_provider_api::turn::TurnOutcome::Completed {
                            stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                        },
                    ));
                };
                foreground.calls.fetch_add(1, Ordering::AcqRel);
                foreground.active.store(true, Ordering::Release);
                *foreground.submission_id.lock().unwrap() =
                    Some(request.submission_id.as_str().to_owned());
                start.observed(1).await?;
                foreground.fail.notified().await;
                foreground.active.store(false, Ordering::Release);
                let failure =
                    forge_provider_api::lifecycle::ObservationFailure::LifecycleUnavailable;
                Err(forge_provider_api::ProviderError::Observation(failure))
            }
        },
    )
}

fn install_observation_provider(
    broker: &mut HarnessBroker,
    native: &Arc<crate::provider::test_support::EventFixtureProvider>,
) -> Arc<crate::provider::Provider> {
    let provider = crate::provider::test_support::host_fixture_provider(
        &broker.data_root,
        broker.permission_coordinator(),
        broker.trace.clone(),
        native.clone(),
    );
    broker.set_provider_for_test(provider.clone());
    provider
}

/// Open the root native binding through the owner's first prompt and wait for it to settle.
///
/// Interactive sessions open their native binding lazily at the first prompt, so a fixture
/// that injects binding-scoped observations must first run real input through owner intake.
/// The fixture's provider must complete that prompt without blocking.
async fn open_root_binding_through_first_prompt(
    controller: &Arc<SessionController>,
    provider: &crate::provider::test_support::EventFixtureProvider,
    owner: &ThreadOwner,
    message_sink: &forge_protocol::outbound::MessageSender,
) -> Result<()> {
    open_root_binding_through_prompt(controller, provider, owner, message_sink, "binding-open")
        .await
}

/// Submit one prompt through owner intake and wait until it completes with a live root binding.
async fn open_root_binding_through_prompt(
    controller: &Arc<SessionController>,
    provider: &crate::provider::test_support::EventFixtureProvider,
    owner: &ThreadOwner,
    message_sink: &forge_protocol::outbound::MessageSender,
    operation_id: &str,
) -> Result<()> {
    use crate::session::state_machine::SessionPhase;
    controller.start_provider(message_sink).await;
    async {
        while !controller.provider_ready().await {
            tokio::task::yield_now().await;
        }
    }
    .await;
    controller.attach_input(message_sink).await?;
    let store = SqliteStore::read_only(&controller.data_root)?;
    let session = controller.observer.session_id();
    let prior_exchange_count = store.list_exchange_metadata(session)?.len();
    prompt::apply(
        controller,
        Request {
            id: 1,
            method: "session.active.prompt.submit".into(),
            params: json!({"operation_id":operation_id,"text":"Open the native binding"}),
        },
        message_sink,
    )
    .await?;
    async {
        loop {
            let settled = {
                let broker = controller.broker.lock().await;
                let snapshot = broker.snapshot()?;
                let exchanges = store.list_exchange_metadata(session)?;
                matches!(snapshot.status, SessionPhase::Idle)
                    && exchanges.len() == prior_exchange_count + 1
                    && exchanges.last().is_some_and(|exchange| {
                        exchange.state() == crate::exchange::ExchangeState::Complete
                    })
            };
            if settled
                && controller
                    .coordinator
                    .submissions
                    .snapshot()?
                    .messages
                    .is_empty()
                && !controller.observer.session_events().has_pending()?
                && provider.event_sink(owner).await.is_ok()
            {
                break Ok::<(), anyhow::Error>(());
            }
            tokio::task::yield_now().await;
        }
    }
    .await
}

/// Bound each wait on the paused clock, which runs it out at once when the state never arrives.
const OBSERVATION_LOSS_BOUND: std::time::Duration = std::time::Duration::from_secs(600);
/// Poll on the paused clock, so a stuck owner exhausts the bound instead of starving it.
const OBSERVATION_LOSS_POLL: std::time::Duration = std::time::Duration::from_millis(100);

/// Settle accepted input and its open documents before releasing a failed foreground owner.
#[tokio::test(start_paused = true)]
async fn accepted_observation_loss_publishes_failed_timeline_and_collects_input_delivery()
-> Result<()> {
    use crate::input::{InputAction, InputIntent, InputMessage, InputOperation};
    use crate::provider::submission::SendAttemptState;
    use crate::session::state_machine::SessionPhase;
    use forge_buffer::identity::{DocumentId, ViewId};
    use forge_buffer::width::WidthProfile;

    let fixture = tempfile::tempdir()?;
    std::fs::write(fixture.path().join(".forge.json"), r#"{"checks":{}}"#)?;
    let mut broker = HarnessBroker::initialize(
        forge_provider_fixtures::catalog(),
        serde_json::from_value(json!({
            "workspace":fixture.path(), "data_root":fixture.path().join("data"),
            "client_id":"accepted-observation-loss", "provider":{"kind":"mock","command":[]},
        }))?,
    )?;
    let session_id = broker.snapshot()?.session.id.clone();
    let foreground = Arc::new(ForegroundObservationLoss::default());
    let owner = ThreadOwner::root(&session_id);
    let provider = observation_provider(Some(foreground.clone()));
    install_observation_provider(&mut broker, &provider);
    let presentation = broker.presentation();
    let document = DocumentId("transcript:observation-loss".into());
    let opened = presentation.lock().unwrap().open(
        document.clone(),
        ViewId("view:observation-loss".into()),
        WidthProfile::default(),
    )?;
    let controller = SessionController::new(broker).await?;
    let execution_registry = controller.broker.lock().await.execution_registry();
    let engine = execution_registry.owner(owner.clone()).await?;
    controller.trace.configure(forge_trace::LogLevel::Trace)?;
    let (sink, mut output) = forge_protocol::outbound::channel();
    let delivered = Arc::new(std::sync::Mutex::new(Vec::<Value>::new()));
    let observed = delivered.clone();
    let reader = tokio::spawn(async move {
        while let Some(frame) = output.recv().await? {
            observed
                .lock()
                .unwrap()
                .push(serde_json::from_slice(frame.bytes())?);
        }
        Ok::<(), anyhow::Error>(())
    });
    controller.attach_session_events(&sink).await?;
    controller.attach_input(&sink).await?;
    controller.coordinator.submissions.apply(InputOperation {
        id: "submit-observation-loss".into(),
        control_revision: 0,
        after_control: None,
        action: InputAction::Submit {
            message: Box::new(InputMessage::queued(crate::input::InputDraft {
                id: "accepted-input".into(),
                text: "Keep this accepted instruction exactly once".into(),
                purpose: crate::input::InputPurpose::User,
                intent: InputIntent::Auto,
                attachments: vec![],
                config: None,
            })),
        },
    })?;
    tokio::time::timeout(OBSERVATION_LOSS_BOUND, async {
        loop {
            // Working status can publish before deferred native open admits the invocation.
            if !foreground.active.load(Ordering::Acquire)
                || engine.active_invocation_snapshot()?.is_none()
            {
                tokio::time::sleep(OBSERVATION_LOSS_POLL).await;
                continue;
            }
            let broker = controller.broker.lock().await;
            if matches!(broker.snapshot()?.status, SessionPhase::Working { .. }) {
                let status = presentation
                    .lock()
                    .unwrap()
                    .snapshot(&opened.status.document)?;
                if status
                    .block
                    .iter()
                    .any(|block| block.text.rows().any(|row| row.contains("Working")))
                {
                    break Ok::<(), anyhow::Error>(());
                }
            }
            drop(broker);
            tokio::time::sleep(OBSERVATION_LOSS_POLL).await;
        }
    })
    .await
    .context("accepted turn never reached its published working state")??;
    assert!(engine.active_invocation_snapshot()?.is_some());
    assert_eq!(controller.coordinator.execution.available_permits(), 0);
    let submission_id = foreground
        .submission_id
        .lock()
        .unwrap()
        .clone()
        .context("input was not accepted")?;
    let submission = controller.submission_store.submission(&submission_id)?;
    assert!(matches!(
        submission.record()?.delivery,
        SendAttemptState::Accepted { .. }
    ));
    let before_loss = delivered.lock().unwrap().len();

    foreground.fail.notify_one();
    tokio::time::timeout(OBSERVATION_LOSS_BOUND, async {
        loop {
            // Observation loss closes the provider's event stream, so the owner fails the turn,
            // drains the input queue, and restarts the provider on its own initiative.
            // The restart reopens execution last, so an open permit marks it finished.
            if controller.coordinator.execution.available_permits() == 1
                && controller
                    .coordinator
                    .submissions
                    .snapshot()?
                    .messages
                    .is_empty()
                && delivered.lock().unwrap()[before_loss..]
                    .iter()
                    .any(|event| {
                        event
                            .to_string()
                            .contains("native lifecycle observation is unavailable")
                    })
            {
                break Ok::<(), anyhow::Error>(());
            }
            tokio::time::sleep(OBSERVATION_LOSS_POLL).await;
        }
    })
    .await
    .context("observation loss never completed recovery and publication")??;
    assert_eq!(
        controller.coordinator.execution.available_permits(),
        1,
        "the automatic restart did not reopen foreground execution"
    );
    let broker = controller.broker.lock().await;
    assert!(
        broker.input_submission.is_none(),
        "failed input retained its submission owner"
    );
    let snapshot = broker.snapshot()?;
    assert!(matches!(snapshot.status, SessionPhase::Idle));
    let exchanges = SqliteStore::read_only(&controller.data_root)?.list_exchange(&session_id)?;
    assert_eq!(
        exchanges.len(),
        1,
        "accepted input must retain exactly one exchange"
    );
    assert_eq!(exchanges[0].state(), crate::exchange::ExchangeState::Failed);
    drop(broker);
    assert!(engine.active_invocation_snapshot()?.is_none());
    assert_eq!(foreground.calls.load(Ordering::Acquire), 1);
    assert!(
        matches!(
            submission.record()?.delivery,
            SendAttemptState::Accepted { .. }
        ),
        "lifecycle loss must not make accepted input replayable"
    );
    {
        let owner = presentation.lock().unwrap();
        assert!(
            owner.snapshot(&opened.status.document)?.block.is_empty(),
            "failed exchange left the open status document working"
        );
        let transcript = owner.snapshot(&document)?;
        assert!(
            !transcript
                .block
                .iter()
                .any(|block| block.text.rows().any(|row| row.contains("Thinking"))),
            "failed exchange left an unsettled response placeholder"
        );
    }
    controller.trace.flush()?;
    let trace = std::fs::read_to_string(controller.trace.session_status(&session_id).path)?;
    let records = trace
        .lines()
        .map(serde_json::from_str::<Value>)
        .collect::<std::result::Result<Vec<_>, _>>()?;
    for event in [
        "exchange.turn.failure_settled",
        "exchange.input.completed",
        "exchange.restart.finished",
    ] {
        assert!(
            records.iter().any(|record| record["event"] == event),
            "missing delivery postlude: {event}"
        );
    }
    assert!(
        delivered.lock().unwrap()[before_loss..]
            .iter()
            .any(|event| event["event"] == "document_changed"),
        "failed timeline was not delivered to the open documents"
    );

    controller.input_stopping.store(true, Ordering::Release);
    controller.coordinator.submissions.changed.notify_one();
    if let Some(task) = controller.input_task.lock().await.take() {
        task.await?;
    }
    // The restart installed a live observation stream, which only owner shutdown retires, so
    // close the owner before collecting the session's listener, as session close does.
    controller.finish_exchange_owner().await?;
    let native_shutdown = crate::provider::operation::OperationControl::fresh(
        forge_provider_api::ProviderOperation::Shutdown,
    )?;
    provider.shutdown(native_shutdown.context()).await?;
    if let Err(error) = controller.finish_session_events().await {
        assert!(
            // The collector wraps the native loss in its observation-commit error.
            error.chain().any(|cause| matches!(
                cause.downcast_ref::<crate::provider::ProviderError>(),
                Some(crate::provider::ProviderError::Observation(
                    forge_provider_api::lifecycle::ObservationFailure::LifecycleUnavailable
                ))
            )),
            "unexpected observation collector failure: {error:#}"
        );
    }
    drop(controller);
    drop(sink);
    // The session owner keeps its own output handle until owner shutdown, so the reader
    // cannot observe end-of-stream here; every assertion has already run.
    reader.abort();
    Ok(())
}

/// Drain bounded provider intake while execution owns the broker, then publish in source order.
#[tokio::test]
async fn session_observation_intake_does_not_block_on_foreground_broker() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    let mut broker = HarnessBroker::initialize(
        forge_provider_fixtures::catalog(),
        serde_json::from_value(json!({
            "workspace":fixture.path(), "data_root":fixture.path().join("data"),
            "client_id":"observation-fixture", "provider":{"kind":"mock","command":[]},
        }))?,
    )?;
    let session_id = broker.snapshot()?.session.id.clone();
    let owner = ThreadOwner::root(&session_id);
    let scope = EventScope::SessionOperation {
        thread_id: forge_provider_api::ThreadId::from(owner.clone()),
        operation_id: forge_provider_api::OperationId::new("observation-fixture")
            .expect("fixture operation identity is nonempty"),
    };
    let provider = observation_provider(None);
    install_observation_provider(&mut broker, &provider);
    let controller = SessionController::new(broker).await?;
    let (message_sink, mut output) = forge_protocol::outbound::channel();
    controller.attach_session_events(&message_sink).await?;
    open_root_binding_through_first_prompt(&controller, &provider, &owner, &message_sink).await?;
    let broker_guard = controller.broker.lock().await;
    let exchange = SqliteStore::read_only(&controller.data_root)?
        .latest_exchange(&session_id)?
        .context("settled exchange missing")?;
    let turn = exchange
        .turn
        .last()
        .context("settled provider turn missing")?
        .provider()
        .clone();
    // Ordering and non-blocking intake need only a few distinct observations; saturation of
    // the intake bound is covered by the overflow test below.
    let diagnostic_count = 16;
    // Keep the native session stream open after the producer finishes. Dropping
    // its last sender would be an unexpected disconnect, not a drained session.
    let provider_sink = provider.event_sink(&owner).await?;
    let session_sink = provider_sink.clone();
    let producer = tokio::spawn(async move {
        let thread_id = scope.owner().thread_id();
        provider_sink
            .send_wait(forge_provider_api::AdapterActivity::Thread {
                // The sink rejects a compaction whose thread differs from its envelope.
                thread_id: thread_id.clone(),
                event: forge_provider_api::ThreadEvent::compaction_updated(Compaction {
                    id: "durable-observation".into(),
                    thread_id: thread_id.as_str().into(),
                    state: CompactionState::Completed,
                    manual: false,
                    started_at_ms: Some(10),
                    completed_at_ms: Some(20),
                    result: CompactionResult {
                        context_tokens_before: Some(100),
                        context_tokens_after: Some(25),
                        ..Default::default()
                    },
                }),
            })
            .await?;
        provider_sink
            .register_observed_turn(turn.clone())?
            .send_wait(forge_provider_api::AdapterActivity::Thread {
                thread_id: turn.thread_id,
                event: forge_provider_api::ThreadEvent::CompactionUpdated {
                    turn_id: Some(turn.turn_id),
                    compaction: Box::new(Compaction {
                        id: "late-turn-compaction".into(),
                        thread_id: thread_id.as_str().into(),
                        state: CompactionState::Completed,
                        manual: false,
                        started_at_ms: None,
                        completed_at_ms: Some(20),
                        result: CompactionResult::default(),
                    }),
                },
            })
            .await?;
        for sequence in 0..diagnostic_count {
            provider_sink
                .send_wait(session_test_diagnostic(format!("observation-{sequence}")))
                .await?;
        }
        Ok::<_, crate::provider::ProviderError>(())
    });
    producer.await??;
    assert!(controller.observer.session_events().has_pending()?);
    // Publication delivery can still flush the first prompt's retained frames, which do not
    // need the broker; only the fixture's own observations must wait for its release.
    while let Ok(frame) = output.try_recv() {
        let event: Value = serde_json::from_slice(frame.bytes())?;
        let fixture_diagnostic = event["payload"]["text"]
            .as_str()
            .is_some_and(|text| text.starts_with("observation-"));
        assert!(
            !fixture_diagnostic && !event.to_string().contains("\"durable-observation\""),
            "observations published before broker release: {event}"
        );
    }
    drop(broker_guard);

    async {
        let mut expected_sequence = 0;
        while expected_sequence < diagnostic_count {
            let frame = output
                .recv()
                .await?
                .context("session observation output closed")?;
            let event: Value = serde_json::from_slice(frame.bytes())?;
            if event["event"] != "provider_event" {
                continue;
            }
            assert_eq!(event["session_id"], session_id);
            // Provider initialization can publish runtime metadata before the
            // fixture diagnostics; only diagnostic updates carry data.
            if event["payload"]["kind"] != "error" {
                continue;
            }
            assert_eq!(
                event["payload"]["data"]["kind"], "unknown",
                "unexpected provider error: {event}"
            );
            assert_eq!(
                event["payload"]["text"],
                format!("observation-{expected_sequence}")
            );
            expected_sequence += 1;
        }
        Ok::<_, anyhow::Error>(())
    }
    .await?;
    let store = SqliteStore::read_only(&controller.data_root)?;
    let thread_id = owner.thread_id();
    let persisted = store
        .load_session_compaction(&session_id, thread_id.as_str(), "durable-observation")?
        .context("session observation was not persisted")?;
    let crate::timeline::SessionEventKind::Compaction { compaction } = persisted.detail else {
        anyhow::bail!("durable observation did not retain a compaction");
    };
    assert_eq!(compaction.state, CompactionState::Completed);
    assert_eq!(compaction.result.context_tokens_before, Some(100));
    assert_eq!(compaction.result.context_tokens_after, Some(25));
    assert!(
        store
            .load_session_compaction(&session_id, thread_id.as_str(), "late-turn-compaction")?
            .is_none()
    );
    let exchange = store
        .load_exchange(&exchange.id)?
        .context("compaction owner missing")?;
    assert!(exchange.node_list.iter().any(|node| matches!(
        node, crate::exchange::ExchangeNode::Compaction { compaction, .. }
        if compaction.id == "late-turn-compaction"
    )));
    let mut display = crate::buffer::identity::DisplayRegistry::default();
    for expanded in [false, true] {
        let intent =
            std::collections::HashMap::from([(format!("{}:exchange", exchange.id), expanded)]);
        let projection = crate::buffer::projection::project(
            crate::buffer::projection::ProjectionSource::Exchange(&exchange),
            &forge_buffer::width::WidthProfile::default(),
            20,
            false,
            &intent,
            &std::collections::HashMap::new(),
            &mut display,
        )?;
        let visible = crate::buffer::sections::preview_with_intent(projection.entry, &intent)?;
        assert_eq!(
            visible.block.iter().any(|block| block
                .text
                .rows()
                .any(|row| row.contains("Context compacted"))),
            expanded
        );
    }
    drop(session_sink);
    Ok(())
}

/// A Stop of an idle conversation leaves a background terminal and its provider alone.
///
/// A background terminal belongs to the provider that started it. A Stop interrupts a turn and
/// never terminates the provider to end a terminal, so with no turn running it has no work.
#[tokio::test]
async fn stop_from_idle_keeps_the_background_terminal_binding() -> Result<()> {
    use crate::exchange::command::{
        CancelExchangeRequest, CancellationOutcome, Command, CommandOutcome,
    };
    use forge_provider_api::terminal::{BackgroundTerminal, TerminalId, TerminalInventory};

    let fixture = tempfile::tempdir()?;
    crate::checks::configure_fixture(fixture.path());
    let mut broker = HarnessBroker::initialize(
        forge_provider_fixtures::catalog(),
        serde_json::from_value(json!({
            "workspace":fixture.path(), "data_root":fixture.path().join("data"),
            "client_id":"stop-terminal", "provider":{"kind":"mock","command":[]},
        }))?,
    )?;
    let session = broker.snapshot()?.session.id;
    let owner = ThreadOwner::root(&session);
    let native = observation_provider(None);
    let provider = install_observation_provider(&mut broker, &native);
    let controller = SessionController::new(broker).await?;
    let (sink, mut output) = forge_protocol::outbound::channel();
    let delivered = Arc::new(std::sync::Mutex::new(Vec::<Value>::new()));
    let observed = delivered.clone();
    let reader = tokio::spawn(async move {
        while let Some(frame) = output.recv().await? {
            let event: Value = serde_json::from_slice(frame.bytes())?;
            if event["event"] == "provider_event" {
                observed.lock().unwrap().push(event["payload"].clone());
            }
        }
        Ok::<_, anyhow::Error>(())
    });
    controller.attach_session_events(&sink).await?;
    open_root_binding_through_first_prompt(&controller, &native, &owner, &sink).await?;
    let old_binding = ready_binding(&provider, &owner).context("root binding was not opened")?;
    let native_events = native.event_sink(&owner).await?;
    native_events
        .send_wait(forge_provider_api::AdapterActivity::Thread {
            thread_id: owner.thread_id(),
            event: forge_provider_api::ThreadEvent::TerminalsUpdated(Ok(
                TerminalInventory::observed(vec![BackgroundTerminal {
                    id: TerminalId::new("held-terminal")?,
                    command: "fixture background shell".into(),
                }]),
            )),
        })
        .await?;
    let bound = std::time::Duration::from_secs(2);
    let retains_terminal = |payload: &Value| {
        payload["data"]["terminal"]
            .as_array()
            .is_some_and(|terminal| terminal.iter().any(|entry| entry["id"] == "held-terminal"))
    };
    let inventory = tokio::time::timeout(bound, async {
        loop {
            let observed = delivered.lock().unwrap().iter().position(|payload| {
                payload["kind"] == "terminals_changed" && retains_terminal(payload)
            });
            if let Some(position) = observed {
                break position;
            }
            tokio::task::yield_now().await;
        }
    })
    .await
    .context("terminal inventory never reached the client")?;

    let result = tokio::time::timeout(
        bound,
        controller
            .exchange_owner
            .execute_command(Command::CancelExchange(CancelExchangeRequest::default())),
    )
    .await
    .context("Stop did not answer")??;
    assert!(matches!(
        result.outcome,
        CommandOutcome::Cancelled(CancellationOutcome::NoWork)
    ));
    assert_eq!(
        ready_binding(&provider, &owner).as_ref(),
        Some(&old_binding)
    );
    let barrier = "Idle Stop kept the observation stream open";
    native_events
        .send_wait(session_test_diagnostic(barrier))
        .await?;
    tokio::time::timeout(bound, async {
        while !delivered
            .lock()
            .unwrap()
            .iter()
            .any(|payload| payload["text"] == barrier)
        {
            tokio::task::yield_now().await;
        }
    })
    .await
    .context("the observation stream did not publish after idle Stop")?;
    assert!(
        delivered.lock().unwrap()[inventory..]
            .iter()
            .filter(|payload| payload["kind"] == "terminals_changed")
            .all(retains_terminal),
        "the Stop cleared the terminal inventory"
    );
    controller.finish_exchange_owner().await?;
    reader.abort();
    Ok(())
}

/// Drain shutdown evidence through the real collector and store before releasing its lease.
#[tokio::test]
async fn shutdown_drains_background_terminal_evidence_before_releasing_lease() -> Result<()> {
    use forge_provider_api::message::{ItemCompletion, ItemEvent, ItemStart};
    use forge_provider_api::tool::{
        InspectableArguments, TextUpdate, ToolCompletion, ToolDescriptor, ToolItemEvent,
        ToolOutcome, ToolSemantics,
    };
    use forge_provider_api::{AdapterActivity, ItemId};
    let fixture = tempfile::tempdir()?;
    crate::checks::configure_fixture(fixture.path());
    let data_root = fixture.path().join("data");
    let mut broker = HarnessBroker::initialize(
        forge_provider_fixtures::catalog(),
        serde_json::from_value(json!({
            "workspace":fixture.path(), "data_root":data_root,
            "client_id":"shutdown-observation-fixture", "provider":{"kind":"mock","command":[]},
        }))?,
    )?;
    let session_id = broker.snapshot()?.session.id.clone();
    let recorded = Arc::new(std::sync::Mutex::new(None));
    let capture = recorded.clone();
    let provider = crate::provider::test_support::EventFixtureProvider::new(
        observation_descriptor(),
        move |request, writer, start, _| {
            let capture = capture.clone();
            async move {
                start.observed(1).await?;
                *capture.lock().unwrap() = Some(request.scope.clone());
                let item_id = ItemId::new("background-tool").unwrap();
                for event in [
                    ItemEvent::Started(ItemStart::CommandExecution(ToolDescriptor {
                        name: "exec".into(),
                        title: "Background command".into(),
                        semantics: ToolSemantics::Other,
                        arguments: InspectableArguments::new(Value::Null),
                    })),
                    ItemEvent::Tool {
                        event: ToolItemEvent::ExecutionStarted,
                    },
                    ItemEvent::Tool {
                        event: ToolItemEvent::Output(TextUpdate::Append("BEGIN\n".into())),
                    },
                    ItemEvent::Tool {
                        event: ToolItemEvent::Backgrounded,
                    },
                ] {
                    writer
                        .send_wait(AdapterActivity::Item {
                            thread_id: request.thread_id.clone(),
                            turn_id: request.turn_id.clone(),
                            item_id: item_id.clone(),
                            event,
                        })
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
    let weak_provider = Arc::downgrade(&provider);
    let shutdown_recorded = recorded.clone();
    provider.with_session_close(move |_| {
        let provider = weak_provider
            .upgrade()
            .expect("fixture remains alive during shutdown");
        let scope = shutdown_recorded
            .lock()
            .unwrap()
            .clone()
            .expect("foreground request registered its background item");
        async move {
            let writer = provider.invocation_sink(&scope).await?;
            for event in [
                ItemEvent::Tool {
                    event: ToolItemEvent::Output(TextUpdate::Append("STOPPED\n".into())),
                },
                ItemEvent::Completed(ItemCompletion::CommandExecution(ToolCompletion {
                    outcome: ToolOutcome::Interrupted,
                    descriptor: None,
                    output: None,
                    changes: Default::default(),
                })),
            ] {
                writer
                    .send_wait(AdapterActivity::Item {
                        thread_id: scope.owner().thread_id(),
                        turn_id: scope.turn_id().unwrap(),
                        item_id: ItemId::new("background-tool").unwrap(),
                        event,
                    })
                    .await?;
            }
            Ok(())
        }
    });
    install_observation_provider(&mut broker, &provider);
    let execution = broker.execution_registry();
    let controller = SessionController::new(broker).await?;
    let (message_sink, mut output) = forge_protocol::outbound::channel();
    let reader = tokio::spawn(async move {
        while output.recv().await?.is_some() {}
        Ok::<_, anyhow::Error>(())
    });
    controller.attach_session_events(&message_sink).await?;
    controller.attach_input(&message_sink).await?;
    controller
        .coordinator
        .submissions
        .apply(crate::input::InputOperation {
            id: "submit-background-command".into(),
            control_revision: 0,
            after_control: None,
            action: crate::input::InputAction::Submit {
                message: Box::new(crate::input::InputMessage::queued(
                    crate::input::InputDraft {
                        id: "background-input".into(),
                        text: "Run background command".into(),
                        purpose: crate::input::InputPurpose::User,
                        intent: crate::input::InputIntent::Auto,
                        attachments: Vec::new(),
                        config: None,
                    },
                )),
            },
        })?;
    let exchange_id = tokio::time::timeout(std::time::Duration::from_secs(2), async {
        loop {
            let scope = recorded.lock().unwrap().clone();
            // Native completion does not close the exchange while a certified terminal lives.
            if let Some(scope) = scope
                && let Some(exchange) =
                    SqliteStore::read_only(&data_root)?.load_exchange(scope.exchange_id.as_str())?
                && exchange
                    .turn
                    .iter()
                    .any(|turn| turn.completed_at_ms().is_some())
            {
                assert_eq!(exchange.state(), crate::exchange::ExchangeState::Running);
                break Ok::<_, anyhow::Error>(scope.exchange_id.as_str().to_owned());
            }
            tokio::task::yield_now().await;
        }
    })
    .await
    .context("background exchange's native turn did not settle")??;
    use crate::exchange::command::{CancellationOutcome, Command, CommandOutcome};
    let stopped = controller
        .exchange_owner
        .execute_command(Command::CancelExchange(Default::default()))
        .await?;
    assert!(
        matches!(stopped.outcome, CommandOutcome::Cancelled(CancellationOutcome::Cancelled { exchange })
        if exchange.as_str() == exchange_id)
    );
    let released = tokio::time::timeout(
        std::time::Duration::from_secs(2),
        controller.coordinator.execution.clone().acquire_owned(),
    )
    .await
    .context("native Stop did not release its exchange")??;
    drop(released);
    let broker_guard = controller.broker.lock().await;
    let shutdown_controller = controller.clone();
    let shutdown_owner = ThreadOwner::root(&session_id);
    let shutdown = tokio::spawn(async move {
        execution.retire_for_shutdown(&shutdown_owner).await?;
        shutdown_controller.finish_session_events().await?;
        shutdown_controller.broker.lock().await.release_lease()?;
        Ok::<_, anyhow::Error>(())
    });
    while !controller.observer.session_events().has_pending()? {
        if shutdown.is_finished() {
            drop(broker_guard);
            shutdown.await.context("shutdown worker failed")??;
            anyhow::bail!("shutdown finished without publishing terminal evidence");
        }
        tokio::task::yield_now().await;
    }
    if shutdown.is_finished() {
        drop(broker_guard);
        let outcome = shutdown.await.context("shutdown worker failed")?;
        anyhow::bail!("shutdown released its owner before queued evidence drained: {outcome:?}");
    }
    assert!(SqliteStore::read_only(&data_root)?.session_owner_live(&session_id)?);
    drop(broker_guard);
    shutdown.await??;

    let store = SqliteStore::read_only(&data_root)?;
    let saved = store.load_exchange(&exchange_id)?.unwrap();
    let tool = saved.tools().next().unwrap().1;
    assert_eq!(tool.state(), crate::turn::ToolState::Interrupted);
    assert!(tool.output.is_empty());
    assert_eq!(saved.state(), crate::exchange::ExchangeState::Cancelled);
    reader.abort();
    assert!(!store.session_owner_live(&session_id)?);
    Ok(())
}

struct BackgroundTerminalFixture {
    _workspace: tempfile::TempDir,
    controller: Arc<SessionController>,
    native: Arc<crate::provider::test_support::EventFixtureProvider>,
    finish_first_turn: Arc<Notify>,
    calls: tokio::sync::mpsc::UnboundedReceiver<crate::provider::InvocationScope>,
    sink: forge_protocol::outbound::MessageSender,
    reader: tokio::task::JoinHandle<Result<()>>,
    errors: Arc<std::sync::Mutex<Vec<Value>>>,
}

impl BackgroundTerminalFixture {
    async fn open() -> Result<Self> {
        use forge_provider_api::{
            AdapterActivity, InspectableArguments, ItemEvent, ItemId, ItemStart, TextUpdate,
            ToolDescriptor, ToolItemEvent, tool::ToolSemantics,
        };

        let workspace = tempfile::tempdir()?;
        crate::checks::configure_fixture(workspace.path());
        let mut broker = HarnessBroker::initialize(
            forge_provider_fixtures::catalog(),
            serde_json::from_value(json!({
                "workspace": workspace.path(), "data_root": workspace.path().join("data"),
                "client_id": "background-retention", "provider": {"kind":"mock","command":[]},
            }))?,
        )?;
        let first = Arc::new(AtomicBool::new(true));
        let finish_first_turn = Arc::new(Notify::new());
        let release = finish_first_turn.clone();
        let (sent, calls) = tokio::sync::mpsc::unbounded_channel();
        let native = crate::provider::test_support::EventFixtureProvider::new(
            observation_descriptor(),
            move |request, sink, start, _| {
                let is_first = first.swap(false, Ordering::AcqRel);
                let release = release.clone();
                let sent = sent.clone();
                async move {
                    start.observed(1).await?;
                    let _ = sent.send(request.scope.clone());
                    if is_first {
                        for id in ["terminal-a", "terminal-b"] {
                            for event in [
                                ItemEvent::Started(ItemStart::CommandExecution(ToolDescriptor {
                                    name: "exec".into(),
                                    title: id.into(),
                                    semantics: ToolSemantics::Other,
                                    arguments: InspectableArguments::new(Value::Null),
                                })),
                                ItemEvent::Tool {
                                    event: ToolItemEvent::ExecutionStarted,
                                },
                                ItemEvent::Tool {
                                    event: ToolItemEvent::Output(TextUpdate::Append(
                                        "BEGIN\n".into(),
                                    )),
                                },
                                ItemEvent::Tool {
                                    event: ToolItemEvent::Backgrounded,
                                },
                            ] {
                                sink.send_wait(AdapterActivity::Item {
                                    thread_id: request.thread_id.clone(),
                                    turn_id: request.turn_id.clone(),
                                    item_id: ItemId::new(id).expect("fixture item ID"),
                                    event,
                                })
                                .await?;
                            }
                        }
                        release.notified().await;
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
        install_observation_provider(&mut broker, &native);
        let controller = SessionController::new(broker).await?;
        let (sink, mut output) = forge_protocol::outbound::channel();
        let errors = Arc::new(std::sync::Mutex::new(Vec::new()));
        let reported_errors = errors.clone();
        let reader = tokio::spawn(async move {
            while let Some(frame) = output.recv().await? {
                let message: Value = serde_json::from_slice(frame.bytes())?;
                if message["error"].is_object() || message["payload"]["kind"] == "error" {
                    reported_errors
                        .lock()
                        .expect("fixture error list")
                        .push(message);
                }
            }
            Ok(())
        });
        controller.attach_session_events(&sink).await?;
        controller.attach_input(&sink).await?;
        Ok(Self {
            _workspace: workspace,
            controller,
            native,
            finish_first_turn,
            calls,
            sink,
            reader,
            errors,
        })
    }

    fn submit(&self, id: &str) -> Result<()> {
        let control_revision = self
            .controller
            .coordinator
            .submissions
            .snapshot()?
            .control_revision;
        self.controller
            .coordinator
            .submissions
            .apply(crate::input::InputOperation {
                id: id.into(),
                control_revision,
                after_control: None,
                action: crate::input::InputAction::Submit {
                    message: Box::new(crate::input::InputMessage::queued(
                        crate::input::InputDraft {
                            id: id.into(),
                            text: id.into(),
                            purpose: crate::input::InputPurpose::User,
                            intent: crate::input::InputIntent::Queue,
                            attachments: Vec::new(),
                            config: None,
                        },
                    )),
                },
            })?;
        Ok(())
    }

    async fn next_call(&mut self, expected: &str) -> Result<crate::provider::InvocationScope> {
        tokio::time::timeout(std::time::Duration::from_secs(2), self.calls.recv())
            .await
            .with_context(|| {
                let errors = self.errors.lock().expect("fixture error list");
                format!("native call for {expected} did not arrive, errors {errors:?}")
            })?
            .context("native call stream closed")
    }

    async fn exchange_when(
        &self,
        scope: &crate::provider::InvocationScope,
        expected: &str,
        ready: impl Fn(&crate::exchange::Exchange) -> bool,
    ) -> Result<crate::exchange::Exchange> {
        let store = SqliteStore::read_only(&self.controller.data_root)?;
        tokio::time::timeout(std::time::Duration::from_secs(2), async {
            loop {
                if let Some(exchange) = store.load_exchange(scope.exchange_id.as_str())?
                    && ready(&exchange)
                {
                    return Ok(exchange);
                }
                tokio::task::yield_now().await;
            }
        })
        .await
        .with_context(|| {
            let result = store.load_exchange(scope.exchange_id.as_str());
            let state = result
                .as_ref()
                .ok()
                .and_then(Option::as_ref)
                .map(|exchange| {
                    (
                        exchange.state(),
                        exchange
                            .turn
                            .iter()
                            .map(|turn| turn.state())
                            .collect::<Vec<_>>(),
                        exchange
                            .tools()
                            .map(|(_, tool)| (&tool.title, tool.state()))
                            .collect::<Vec<_>>(),
                    )
                });
            let errors = self.errors.lock().expect("fixture error list");
            format!(
                "background exchange did not reach {expected}, state {state:?}, errors {errors:?}"
            )
        })?
    }

    async fn tool_event(
        &self,
        scope: &crate::provider::InvocationScope,
        id: &str,
        event: forge_provider_api::ItemEvent,
    ) -> Result<()> {
        self.native
            .invocation_sink(scope)
            .await?
            .send_wait(forge_provider_api::AdapterActivity::Item {
                thread_id: scope.owner().thread_id(),
                turn_id: scope.turn_id().context("fixture has no native turn")?,
                item_id: forge_provider_api::ItemId::new(id)?,
                event,
            })
            .await?;
        Ok(())
    }

    async fn deny_exchange_hydration(&self) -> Result<()> {
        use rusqlite::hooks::{AuthAction, AuthContext, Authorization};

        fn install(connection: &rusqlite::Connection) -> Result<()> {
            connection.flush_prepared_statement_cache();
            let selecting = AtomicBool::new(false);
            connection.authorizer(Some(move |context: AuthContext<'_>| {
                match context.action {
                    AuthAction::Select => selecting.store(true, Ordering::Relaxed),
                    AuthAction::Insert { .. }
                    | AuthAction::Update { .. }
                    | AuthAction::Delete { .. } => {
                        selecting.store(false, Ordering::Relaxed);
                    }
                    AuthAction::Read {
                        table_name: "exchange_text",
                        ..
                    } if selecting.load(Ordering::Relaxed) => {
                        return Authorization::Deny;
                    }
                    _ => {}
                }
                Authorization::Allow
            }))?;
            Ok(())
        }

        {
            let broker = self.controller.broker.lock().await;
            install(crate::broker::test::owner_fixture_connection(&broker))?;
        }
        let writer = crate::storage::writer::HistoryWriter::for_root(&self.controller.data_root)?;
        let connection = writer.connection()?;
        install(&connection)?;
        drop(connection);
        let reader = crate::storage::HistoryReader::current(&self.controller.data_root)?;
        install(crate::storage::test::fixture_connection(&reader))?;
        Ok(())
    }

    async fn finish(self) -> Result<()> {
        self.controller.finish_exchange_owner().await?;
        self.reader.abort();
        Ok(())
    }
}

fn successful_terminal_exit() -> forge_provider_api::ItemEvent {
    forge_provider_api::ItemEvent::Completed(forge_provider_api::ItemCompletion::CommandExecution(
        forge_provider_api::ToolCompletion {
            outcome: forge_provider_api::ToolOutcome::Succeeded,
            descriptor: None,
            output: None,
            changes: Default::default(),
        },
    ))
}

#[tokio::test]
async fn background_terminals_keep_their_exchange_open() -> Result<()> {
    let mut fixture = BackgroundTerminalFixture::open().await?;
    fixture.submit("open-background-terminals")?;
    let first = fixture.next_call("opening the first exchange").await?;
    let exchange = fixture
        .exchange_when(&first, "two admitted terminals", |exchange| {
            exchange.tools().count() == 2
        })
        .await?;
    let finish_check = crate::checks::hold_tool_check(
        fixture.controller.checks.clone(),
        &exchange,
        &first,
        "background-owed-check",
    )?;
    fixture.submit("next-user-prompt")?;
    fixture.finish_first_turn.notify_one();
    let parked = fixture
        .exchange_when(&first, "the first native completion", |exchange| {
            exchange
                .turn
                .last()
                .is_some_and(|turn| turn.completed_at_ms().is_some())
        })
        .await?;
    assert_eq!(parked.state(), crate::exchange::ExchangeState::Running);

    let execution = tokio::time::timeout(
        std::time::Duration::from_secs(2),
        fixture
            .controller
            .coordinator
            .execution
            .clone()
            .acquire_owned(),
    )
    .await
    .context("the completed native turn did not release check continuation")??;
    assert_eq!(
        fixture.controller.broker.lock().await.waiting_exchange_id(),
        Some(first.exchange_id.as_str()),
    );
    finish_check()?;
    let writer = crate::storage::writer::HistoryWriter::for_root(&fixture.controller.data_root)?;
    let pending = writer
        .pending(first.owner().session_id().as_str())
        .context("check recipient")?;
    assert!(pending.contains("check-result:background-owed-check"));
    drop(execution);
    fixture
        .controller
        .exchange_owner
        .input_ready(fixture.sink.clone())
        .await?;
    let check_continuation = fixture.next_call("the owed check continuation").await?;
    assert_eq!(check_continuation.exchange_id, first.exchange_id);
    fixture
        .exchange_when(
            &first,
            "the check continuation's native completion",
            |exchange| {
                exchange.turn.len() == 2
                    && exchange
                        .turn
                        .iter()
                        .all(|turn| turn.completed_at_ms().is_some())
            },
        )
        .await?;

    fixture.deny_exchange_hydration().await?;
    fixture
        .tool_event(&first, "terminal-a", successful_terminal_exit())
        .await?;
    let waiting = fixture
        .exchange_when(&first, "the first terminal exit", |exchange| {
            exchange.tools().any(|(_, tool)| {
                tool.title == "terminal-a" && tool.state() == crate::turn::ToolState::Completed
            })
        })
        .await?;
    assert_eq!(waiting.state(), crate::exchange::ExchangeState::Running);
    assert!(fixture.calls.try_recv().is_err());

    fixture
        .tool_event(&first, "terminal-b", successful_terminal_exit())
        .await?;
    let next = fixture
        .next_call("the queued prompt after both exits")
        .await?;
    assert_ne!(next.exchange_id, first.exchange_id);
    let finished = fixture
        .exchange_when(&first, "the original exchange close", |exchange| {
            exchange.is_finished()
        })
        .await?;
    assert_eq!(
        finished.state(),
        crate::exchange::ExchangeState::Complete,
        "close diagnostic {:?}, host errors {:?}",
        finished.finalization_error,
        fixture.errors.lock().expect("fixture error list"),
    );
    assert_eq!(finished.turn.len(), 2);
    fixture.finish().await
}

#[tokio::test]
async fn stop_releases_background_terminal_wait() -> Result<()> {
    use crate::exchange::command::{
        CancelExchangeRequest, CancellationOutcome, Command, CommandOutcome,
    };
    use forge_provider_api::{ItemEvent, TextUpdate, ToolItemEvent};

    let mut fixture = BackgroundTerminalFixture::open().await?;
    let interrupt_started = Arc::new(Notify::new());
    let interrupt_release = Arc::new(Notify::new());
    let (started, release) = (interrupt_started.clone(), interrupt_release.clone());
    fixture.native.with_interrupt_settlement(move |_| {
        let (started, release) = (started.clone(), release.clone());
        async move {
            started.notify_one();
            release.notified().await;
            Ok(())
        }
    });
    fixture.submit("stop-background-terminals")?;
    let first = fixture.next_call("opening the exchange to Stop").await?;
    fixture.finish_first_turn.notify_one();
    fixture
        .exchange_when(&first, "native completion before Stop", |exchange| {
            exchange
                .turn
                .last()
                .is_some_and(|turn| turn.completed_at_ms().is_some())
        })
        .await?;
    fixture
        .tool_event(&first, "terminal-a", successful_terminal_exit())
        .await?;
    let waiting = fixture
        .exchange_when(&first, "the terminal exit before Stop", |exchange| {
            exchange.tools().any(|(_, tool)| {
                tool.title == "terminal-a" && tool.state() == crate::turn::ToolState::Completed
            })
        })
        .await?;
    assert!(waiting.has_running_background_terminals());

    let result = tokio::time::timeout(
        std::time::Duration::from_secs(2),
        fixture
            .controller
            .exchange_owner
            .execute_command(Command::CancelExchange(CancelExchangeRequest::default())),
    )
    .await
    .context("Stop waited for its outstanding native interrupt")??;
    assert!(
        matches!(result.outcome, CommandOutcome::Cancelled(CancellationOutcome::Cancelled { ref exchange })
        if exchange == &first.exchange_id)
    );
    tokio::time::timeout(
        std::time::Duration::from_secs(2),
        interrupt_started.notified(),
    )
    .await
    .context("Stop skipped the provider's native interrupt")?;
    assert_eq!(
        fixture
            .exchange_when(&first, "the committed Stop", |exchange| exchange
                .is_finished())
            .await?
            .state(),
        crate::exchange::ExchangeState::Cancelled
    );
    interrupt_release.notify_one();

    fixture.deny_exchange_hydration().await?;
    fixture
        .tool_event(
            &first,
            "terminal-b",
            ItemEvent::Tool {
                event: ToolItemEvent::Output(TextUpdate::Append("LATE\n".into())),
            },
        )
        .await?;
    fixture
        .tool_event(&first, "terminal-b", successful_terminal_exit())
        .await?;
    let stopped = fixture
        .exchange_when(&first, "the surviving terminal's late exit", |exchange| {
            exchange.tools().any(|(_, tool)| {
                tool.title == "terminal-b" && tool.state() == crate::turn::ToolState::Completed
            })
        })
        .await?;
    let survivor = stopped
        .tools()
        .find(|(_, tool)| tool.title == "terminal-b")
        .context("surviving terminal")?
        .1;
    assert!(survivor.output.is_empty());
    let live_output = tokio::time::timeout(std::time::Duration::from_secs(2), async {
        loop {
            {
                let presentation = fixture.controller.presentation.lock().unwrap();
                if let Some(exchange) = presentation.resident_exchange(first.exchange_id.as_str())
                    && let Some((_, tool)) = exchange.tools().find(|(_, tool)| {
                        tool.title == "terminal-b"
                            && tool.state() == crate::turn::ToolState::Completed
                    })
                {
                    break tool.output.clone();
                }
            }
            tokio::task::yield_now().await;
        }
    })
    .await
    .context("late terminal completion did not reach its resident owner")?;
    assert_eq!(live_output, "BEGIN\nLATE\n");
    fixture.finish().await
}
