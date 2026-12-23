use super::*;
use crate::session::provider::ScopeOwner;
use crate::session::provider::{
    Compaction, CompactionResult, CompactionState, EventScope, ThreadOwner,
};
use tokio::sync::Notify;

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
        severity: forge_provider_api::ProviderNoticeSeverity::Warning,
        scope: forge_provider_api::WarningScope::Provider,
        kind: forge_provider_api::ProviderWarningKind::NativeNotice {
            category: forge_provider_api::ProviderFailureKind::Unknown,
        },
        message: forge_provider_api::SanitizedMessage::new(message)
            .expect("fixture diagnostic is nonempty"),
    })
}

fn install_observation_provider(
    session_state: &mut SessionState,
    native: &Arc<crate::session::provider::test_support::EventFixtureProvider>,
) -> Arc<crate::session::provider::Provider> {
    let provider = crate::session::provider::test_support::host_fixture_provider(
        &session_state.data_root,
        session_state.permission_coordinator(),
        native.clone(),
    );
    session_state.set_provider_for_test(provider.clone());
    provider
}

/// Open the root native binding through the owner's first prompt and wait for it to settle.
///
/// Interactive sessions open their native binding lazily at the first prompt, so a fixture
/// that injects binding-scoped observations must first run real input through owner intake.
/// The fixture's provider must complete that prompt without blocking.
async fn open_root_binding_through_first_prompt(
    controller: &Arc<SessionControl>,
    provider: &crate::session::provider::test_support::EventFixtureProvider,
    owner: &ThreadOwner,
    message_sink: &forge_protocol::outbound::MessageSender,
) -> Result<()> {
    open_root_binding_through_prompt(controller, provider, owner, message_sink, "binding-open")
        .await
}

/// Submit one prompt through owner intake and wait until it completes with a live root binding.
async fn open_root_binding_through_prompt(
    controller: &Arc<SessionControl>,
    provider: &crate::session::provider::test_support::EventFixtureProvider,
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
    let prior_exchange_count = store.list_exchange(session)?.len();
    prompt::apply(
        controller,
        forge_protocol::RpcRequest::into_request(
            crate::protocol::input::SubmitPrompt::identified(
                operation_id,
                "Open the native binding",
            )?,
            1,
        )?,
        message_sink,
    )
    .await?;
    async {
        loop {
            let settled = {
                let session_state = controller.session_state.lock().await;
                let snapshot = session_state.snapshot()?;
                let exchanges = store.list_exchange(session)?;
                matches!(snapshot.status, SessionPhase::Idle)
                    && exchanges.len() == prior_exchange_count + 1
                    && exchanges.last().is_some_and(|exchange| {
                        exchange.state() == crate::session::ExchangeState::Complete
                    })
            };
            if settled
                && controller.input.snapshot()?.messages.is_empty()
                && !controller.observer.session_events().has_pending()?
                && provider.event_sink(owner).await.is_ok()
            {
                break Ok::<(), crate::error::HarnessError>(());
            }
            tokio::task::yield_now().await;
        }
    }
    .await
}

/// Drain bounded provider intake while execution owns the session state, then publish in source order.
#[tokio::test]
async fn session_observation_intake_does_not_block_on_foreground_state() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    let mut session_state = SessionState::initialize(
        forge_provider_fixtures::catalog(),
        mock_session(fixture.path(), "observation-fixture"),
    )?;
    let session_id = session_state.snapshot()?.session.id.clone();
    let owner = ThreadOwner::root(&session_id);
    let scope = EventScope::SessionOperation {
        thread_id: forge_provider_api::ThreadId::from(owner.clone()),
        operation_id: forge_provider_api::OperationId::new("observation-fixture")
            .expect("fixture operation identity is nonempty"),
    };
    let provider = crate::session::provider::test_support::EventFixtureProvider::new(
        observation_descriptor(),
        |request, _, start, _| async move {
            start.observed(1).await?;
            Ok(crate::session::provider::test_support::native_result(
                &request,
                forge_provider_api::turn::TurnOutcome::Completed {
                    stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                },
            ))
        },
    );
    install_observation_provider(&mut session_state, &provider);
    let controller = SessionControl::start(session_state)?;
    let (message_sink, mut output) = forge_protocol::outbound::channel();
    controller.attach_session_events(&message_sink).await?;
    open_root_binding_through_first_prompt(&controller, &provider, &owner, &message_sink).await?;
    let state_guard = controller.session_state.lock().await;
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
        Ok::<_, crate::session::provider::ProviderError>(())
    });
    producer.await??;
    assert!(controller.observer.session_events().has_pending()?);
    // Publication delivery can still flush the first prompt's retained frames, which do not
    // need the session state; only the fixture's own observations must wait for its release.
    while let Ok(frame) = output.try_recv() {
        let message: forge_protocol::message::Message = frame.decode()?;
        let fixture_diagnostic = matches!(&message, forge_protocol::message::Message::Event(event)
            if super::tests::output::diagnostic(event).is_some_and(|error| error.text.starts_with("observation-")));
        assert!(
            !fixture_diagnostic
                && !std::str::from_utf8(frame.bytes())?.contains("\"durable-observation\""),
            "observations published before the session lock was released: {message:?}"
        );
    }
    drop(state_guard);

    async {
        let mut expected_sequence = 0;
        while expected_sequence < diagnostic_count {
            let frame = output
                .recv()
                .await?
                .context("session observation output closed")?;
            let forge_protocol::message::Message::Event(event) = frame.decode()? else {
                continue;
            };
            if event.event != "provider_event" {
                continue;
            }
            assert_eq!(event.session_id, session_id);
            let Some(error) = super::tests::output::diagnostic(&event) else {
                continue;
            };
            assert_eq!(
                error.data.as_ref().map(|data| data.kind.as_str()),
                Some("unknown"),
                "unexpected provider error: {error:?}"
            );
            assert_eq!(error.text, format!("observation-{expected_sequence}"));
            expected_sequence += 1;
        }
        Ok::<_, crate::error::HarnessError>(())
    }
    .await?;
    let store = SqliteStore::read_only(&controller.data_root)?;
    let thread_id = owner.thread_id();
    let persisted = store
        .load_session_compaction(&session_id, thread_id.as_str(), "durable-observation")?
        .context("session observation was not persisted")?;
    let crate::session::updates::SessionEventKind::Compaction { compaction } = persisted.detail
    else {
        crate::error::bail!("durable observation did not retain a compaction");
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
        node, crate::session::ExchangeNode::Compaction { compaction, .. }
        if compaction.id == "late-turn-compaction"
    )));
    let mut display = crate::session::presentation::identity::DisplayRegistry::default();
    for expanded in [false, true] {
        let intent =
            std::collections::HashMap::from([(format!("{}:exchange", exchange.id), expanded)]);
        let projection = crate::session::presentation::projection::project(
            crate::session::presentation::projection::ProjectionSource::Exchange(&exchange),
            &forge_buffer::width::WidthProfile::default(),
            20,
            false,
            &intent,
            &std::collections::HashMap::new(),
            &mut display,
        )?;
        let visible =
            crate::session::presentation::sections::preview_with_intent(projection.entry, &intent)?;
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
    crate::session::checks::configure_fixture(fixture.path());
    let data_root = fixture.path().join("data");
    let mut session_state = SessionState::initialize(
        forge_provider_fixtures::catalog(),
        mock_session(fixture.path(), "shutdown-observation-fixture"),
    )?;
    let session_id = session_state.snapshot()?.session.id.clone();
    let recorded = Arc::new(std::sync::Mutex::new(None));
    let capture = recorded.clone();
    let provider = crate::session::provider::test_support::EventFixtureProvider::new(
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
                        arguments: InspectableArguments::absent(),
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
                Ok(crate::session::provider::test_support::native_result(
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
    install_observation_provider(&mut session_state, &provider);
    let execution = session_state.execution_registry();
    let controller = SessionControl::start(session_state)?;
    let (message_sink, mut output) = forge_protocol::outbound::channel();
    let reader = tokio::spawn(async move {
        while output.recv().await?.is_some() {}
        Ok::<_, crate::error::HarnessError>(())
    });
    controller.attach_session_events(&message_sink).await?;
    controller.attach_input(&message_sink).await?;
    controller
        .input
        .apply(crate::session::input::InputOperation {
            id: "submit-background-command".into(),
            control_revision: 0,
            after_control: None,
            action: crate::session::input::InputAction::Submit {
                message: Box::new(crate::session::input::InputMessage::queued(
                    crate::session::input::InputDraft {
                        id: "background-input".into(),
                        text: "Run background command".into(),
                        purpose: crate::session::input::InputPurpose::User,
                        intent: crate::session::input::InputIntent::Auto,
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
            if let Some(scope) = scope {
                let live = controller.presentation.lock().unwrap();
                if let Some(exchange) = live.live_exchange(scope.exchange_id.as_str())
                    && exchange
                        .turn
                        .iter()
                        .any(|turn| turn.completed_at_ms().is_some())
                {
                    assert_eq!(exchange.state(), crate::session::ExchangeState::Running);
                    break Ok::<_, crate::error::HarnessError>(
                        scope.exchange_id.as_str().to_owned(),
                    );
                }
            }
            tokio::task::yield_now().await;
        }
    })
    .await
    .context("background exchange's native turn did not settle")??;
    use crate::session::command::{CancellationOutcome, Command, CommandOutcome};
    let stopped = controller
        .executor
        .execute_command(Command::CancelExchange(Default::default()))
        .await?;
    assert!(
        matches!(stopped.outcome, CommandOutcome::Cancelled(CancellationOutcome::Cancelled { exchange })
        if exchange.as_str() == exchange_id)
    );
    let released = tokio::time::timeout(
        std::time::Duration::from_secs(2),
        controller.execution.clone().acquire_owned(),
    )
    .await
    .context("native Stop did not release its exchange")??;
    drop(released);
    let state_guard = controller.session_state.lock().await;
    let shutdown_controller = controller.clone();
    let shutdown_owner = ThreadOwner::root(&session_id);
    let shutdown = tokio::spawn(async move {
        execution.retire_for_shutdown(&shutdown_owner).await?;
        shutdown_controller.finish_session_events().await?;
        shutdown_controller
            .session_state
            .lock()
            .await
            .release_lease()?;
        Ok::<_, crate::error::HarnessError>(())
    });
    while !controller.observer.session_events().has_pending()? {
        if shutdown.is_finished() {
            drop(state_guard);
            shutdown.await.context("shutdown worker failed")??;
            crate::error::bail!("shutdown finished without publishing terminal evidence");
        }
        tokio::task::yield_now().await;
    }
    if shutdown.is_finished() {
        drop(state_guard);
        let outcome = shutdown.await.context("shutdown worker failed")?;
        crate::error::bail!(
            "shutdown released its owner before queued evidence drained: {outcome:?}"
        );
    }
    assert!(SqliteStore::read_only(&data_root)?.session_owner_live(&session_id)?);
    drop(state_guard);
    shutdown.await??;

    let store = SqliteStore::read_only(&data_root)?;
    let saved = store.load_exchange(&exchange_id)?.unwrap();
    let tool = saved.tools().next().unwrap().1;
    assert_eq!(tool.state(), forge_exchange::turn::ToolState::Interrupted);
    assert!(tool.output.is_empty());
    assert_eq!(saved.state(), crate::session::ExchangeState::Cancelled);
    reader.abort();
    assert!(!store.session_owner_live(&session_id)?);
    Ok(())
}

struct BackgroundTerminalFixture {
    _workspace: tempfile::TempDir,
    controller: Arc<SessionControl>,
    native: Arc<crate::session::provider::test_support::EventFixtureProvider>,
    finish_first_turn: Arc<Notify>,
    calls: tokio::sync::mpsc::UnboundedReceiver<crate::session::provider::InvocationScope>,
    sink: forge_protocol::outbound::MessageSender,
    reader: tokio::task::JoinHandle<Result<()>>,
    errors: Arc<std::sync::Mutex<Vec<String>>>,
}

impl BackgroundTerminalFixture {
    async fn open() -> Result<Self> {
        use forge_provider_api::{
            AdapterActivity, InspectableArguments, ItemEvent, ItemId, ItemStart, TextUpdate,
            ToolDescriptor, ToolItemEvent, tool::ToolSemantics,
        };

        let workspace = tempfile::tempdir()?;
        crate::session::checks::configure_fixture(workspace.path());
        let mut session_state = SessionState::initialize(
            forge_provider_fixtures::catalog(),
            mock_session(workspace.path(), "background-retention"),
        )?;
        let first = Arc::new(AtomicBool::new(true));
        let finish_first_turn = Arc::new(Notify::new());
        let release = finish_first_turn.clone();
        let (sent, calls) = tokio::sync::mpsc::unbounded_channel();
        let native = crate::session::provider::test_support::EventFixtureProvider::new(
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
                                    arguments: InspectableArguments::absent(),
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
                    Ok(crate::session::provider::test_support::native_result(
                        &request,
                        forge_provider_api::turn::TurnOutcome::Completed {
                            stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                        },
                    ))
                }
            },
        );
        install_observation_provider(&mut session_state, &native);
        let controller = SessionControl::start(session_state)?;
        let (sink, mut output) = forge_protocol::outbound::channel();
        let errors = Arc::new(std::sync::Mutex::new(Vec::new()));
        let reported_errors = errors.clone();
        let reader = tokio::spawn(async move {
            while let Some(frame) = output.recv().await? {
                use forge_protocol::message::Message;
                let error = match frame.decode()? {
                    Message::Response(response) => {
                        response.error().map(|error| format!("{error:?}"))
                    }
                    Message::Event(event) => {
                        super::tests::output::diagnostic(&event).map(|error| format!("{error:?}"))
                    }
                    Message::RequestEvent(_) | Message::DocumentEvent(_) => None,
                };
                if let Some(error) = error {
                    reported_errors
                        .lock()
                        .expect("fixture error list")
                        .push(error);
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
        let control_revision = self.controller.input.snapshot()?.control_revision;
        self.controller
            .input
            .apply(crate::session::input::InputOperation {
                id: id.into(),
                control_revision,
                after_control: None,
                action: crate::session::input::InputAction::Submit {
                    message: Box::new(crate::session::input::InputMessage::queued(
                        crate::session::input::InputDraft {
                            id: id.into(),
                            text: id.into(),
                            purpose: crate::session::input::InputPurpose::User,
                            intent: crate::session::input::InputIntent::Queue,
                            attachments: Vec::new(),
                            config: None,
                        },
                    )),
                },
            })?;
        Ok(())
    }

    async fn next_call(
        &mut self,
        expected: &str,
    ) -> Result<crate::session::provider::InvocationScope> {
        tokio::time::timeout(std::time::Duration::from_secs(2), self.calls.recv())
            .await
            .with_context(|| {
                let errors = self.errors.lock().expect("fixture error list");
                format!("native call for {expected} did not arrive, errors {errors:?}")
            })?
            .context("native call stream closed")
    }

    async fn live_exchange_when(
        &self,
        scope: &crate::session::provider::InvocationScope,
        expected: &str,
        ready: impl Fn(&crate::session::Exchange) -> bool,
    ) -> Result<crate::session::Exchange> {
        tokio::time::timeout(std::time::Duration::from_secs(2), async {
            loop {
                {
                    let presentation = self.controller.presentation.lock().unwrap();
                    if let Some(exchange) = presentation.live_exchange(scope.exchange_id.as_str())
                        && ready(exchange)
                    {
                        return Ok(exchange.clone());
                    }
                }
                tokio::task::yield_now().await;
            }
        })
        .await
        .with_context(|| {
            let errors = self.errors.lock().expect("fixture error list");
            format!("live background exchange did not reach {expected}, errors {errors:?}")
        })?
    }

    async fn exchange_when(
        &self,
        scope: &crate::session::provider::InvocationScope,
        expected: &str,
        ready: impl Fn(&crate::session::Exchange) -> bool,
    ) -> Result<crate::session::Exchange> {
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
        scope: &crate::session::provider::InvocationScope,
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
            let session_state = self.controller.session_state.lock().await;
            install(crate::session::state::test::owner_fixture_connection(
                &session_state,
            ))?;
        }
        let writer = crate::history::writer::HistoryWriter::for_root(&self.controller.data_root)?;
        let connection = writer.connection()?;
        install(&connection)?;
        drop(connection);
        let reader = crate::history::HistoryReader::current(&self.controller.data_root)?;
        install(crate::history::test::fixture_connection(&reader))?;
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
        .live_exchange_when(&first, "two admitted terminals", |exchange| {
            exchange.tools().count() == 2
        })
        .await?;
    let finish_check = crate::session::checks::hold_tool_check(
        fixture.controller.checks.clone(),
        &exchange,
        &first,
        "background-owed-check",
    )?;
    fixture.submit("next-user-prompt")?;
    fixture.finish_first_turn.notify_one();
    let parked = fixture
        .live_exchange_when(&first, "the first native completion", |exchange| {
            exchange
                .turn
                .last()
                .is_some_and(|turn| turn.completed_at_ms().is_some())
        })
        .await?;
    assert_eq!(parked.state(), crate::session::ExchangeState::Running);

    let execution = tokio::time::timeout(
        std::time::Duration::from_secs(2),
        fixture.controller.execution.clone().acquire_owned(),
    )
    .await
    .context("the completed native turn did not release check continuation")??;
    assert_eq!(
        fixture
            .controller
            .session_state
            .lock()
            .await
            .waiting_exchange_id(),
        Some(first.exchange_id.as_str()),
    );
    finish_check()?;
    let writer = crate::history::writer::HistoryWriter::for_root(&fixture.controller.data_root)?;
    let pending = writer
        .pending(first.owner().session_id().as_str())
        .context("check recipient")?;
    assert!(pending.contains("check-result:background-owed-check"));
    drop(execution);
    fixture
        .controller
        .executor
        .schedule_next_message(fixture.sink.clone())
        .await?;
    let check_continuation = fixture.next_call("the owed check continuation").await?;
    assert_eq!(check_continuation.exchange_id, first.exchange_id);
    fixture
        .live_exchange_when(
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
        .live_exchange_when(&first, "the first terminal exit", |exchange| {
            exchange.tools().any(|(_, tool)| {
                tool.title == "terminal-a"
                    && tool.state() == forge_exchange::turn::ToolState::Completed
            })
        })
        .await?;
    assert_eq!(waiting.state(), crate::session::ExchangeState::Running);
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
        crate::session::ExchangeState::Complete,
        "close diagnostic {:?}, host errors {:?}",
        finished.finalization_error,
        fixture.errors.lock().expect("fixture error list"),
    );
    assert_eq!(finished.turn.len(), 2);
    fixture.finish().await
}

#[tokio::test]
async fn stop_releases_background_terminal_wait() -> Result<()> {
    use crate::session::command::{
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
        .live_exchange_when(&first, "native completion before Stop", |exchange| {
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
        .live_exchange_when(&first, "the terminal exit before Stop", |exchange| {
            exchange.tools().any(|(_, tool)| {
                tool.title == "terminal-a"
                    && tool.state() == forge_exchange::turn::ToolState::Completed
            })
        })
        .await?;
    assert!(waiting.has_running_background_terminals());

    let result = tokio::time::timeout(
        std::time::Duration::from_secs(2),
        fixture
            .controller
            .executor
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
        crate::session::ExchangeState::Cancelled
    );
    interrupt_release.notify_one();

    // Post-settlement late terminal events are dropped without reopening SQLite rows.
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
        .exchange_when(&first, "settled Stop remains intact", |exchange| {
            exchange.state() == crate::session::ExchangeState::Cancelled
        })
        .await?;
    let survivor = stopped
        .tools()
        .find(|(_, tool)| tool.title == "terminal-b")
        .context("surviving terminal")?
        .1;
    assert!(survivor.output.is_empty());
    assert_ne!(survivor.state(), forge_exchange::turn::ToolState::Completed);
    fixture.finish().await
}
