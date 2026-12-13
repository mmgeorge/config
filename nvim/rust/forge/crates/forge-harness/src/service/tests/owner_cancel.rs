use super::super::{HarnessBroker, SessionController, prompt};
use super::bootstrap::initialize;
use crate::storage::SqliteStore;
use anyhow::{Context, Result, ensure};
use forge_protocol::message::Request;
use forge_protocol::outbound::MessageSender;
use serde_json::json;
use std::sync::Arc;
use std::sync::atomic::Ordering;
use std::time::Duration;

/// Input accounting emitted after the fixture's native user echo.
const ECHO_INPUT_TOKENS: u64 = 1;

/// Select the native boundary held by a cancellation scenario.
#[derive(Clone, Copy, Eq, PartialEq)]
enum CollectionBoundary {
    Active,
    /// Hold native execution after the provider reports context usage and then echoes the
    /// submitted user message, as Codex does.
    ActiveAfterUserEcho,
    /// Hold the first native open until it is interrupted, as a provider still starting does,
    /// then let the next open succeed and hold its turn as `ActiveAfterUserEcho` does.
    OpenInterruptedThenEcho,
    /// Hold native execution inside a started shell tool until its deadline stops the turn.
    ActiveInTool,
    /// Accept the input without starting its turn, hold it until it is interrupted, then lose the
    /// provider's lifecycle observation and fail the interrupt's collection, as a binding does
    /// when it is invalidated because its interrupt was never answered.
    ActiveLosesObservation,
    /// Hold the prompt before dispatch, as the host's baseline checkpoint does, then fail every
    /// interrupt that collects it, as an adapter does when it cannot prove its turn ended.
    HeldBeforeDispatch,
    /// Hold native execution after its start, then fail every interrupt of the first binding, as
    /// an adapter does when its abort is not answered.
    ActiveFailsInterrupt,
}

/// Hold one real owner at a selected boundary while native collection remains delayed.
struct SlowCollectionFixture {
    provider: Arc<crate::provider::Provider>,
    controller: Arc<SessionController>,
    engine: Arc<crate::provider::session_execution::SessionExecution>,
    sink: MessageSender,
    reader: tokio::task::JoinHandle<Result<()>>,
    dispatches: tokio::sync::mpsc::UnboundedReceiver<forge_provider_api::input::PromptInput>,
    events: Arc<std::sync::Mutex<Vec<(tokio::time::Instant, serde_json::Value)>>>,
    events_changed: Arc<tokio::sync::Notify>,
    collection_count: Arc<std::sync::atomic::AtomicUsize>,
    /// Completes the native open `OpenInterruptedThenEcho` holds.
    open_release: Arc<tokio::sync::Notify>,
    // Declared last: fields drop in order, and Windows cannot delete files still open.
    root: tempfile::TempDir,
}

/// Start a prompt held before acceptance or after native start, with delayed first collection.
async fn slow_collection_fixture(
    collection_delay: Duration,
    boundary: CollectionBoundary,
) -> Result<SlowCollectionFixture> {
    let root = tempfile::tempdir()?;
    crate::checks::configure_fixture(root.path());
    let (started, mut starts) = tokio::sync::mpsc::unbounded_channel();
    let held_started = started.clone();
    let executions = Arc::new(std::sync::atomic::AtomicUsize::new(0));
    let steered_submissions = Arc::new(std::sync::Mutex::new(Vec::new()));
    let observed_steering = steered_submissions.clone();
    let (steering_accepted, _steering_receipts) = tokio::sync::mpsc::unbounded_channel();
    let (dispatched, dispatches) = tokio::sync::mpsc::unbounded_channel();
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
        move |request, sink, start, mut cancelled| {
            let dispatched = dispatched.clone();
            let started = started.clone();
            let steered_submissions = steered_submissions.clone();
            let held_active = matches!(
                boundary,
                CollectionBoundary::Active
                    | CollectionBoundary::ActiveAfterUserEcho
                    | CollectionBoundary::OpenInterruptedThenEcho
                    | CollectionBoundary::ActiveInTool
                    | CollectionBoundary::ActiveLosesObservation
                    | CollectionBoundary::ActiveFailsInterrupt
            ) && executions.fetch_add(1, Ordering::AcqRel) == 0;
            let lose_observation =
                held_active && boundary == CollectionBoundary::ActiveLosesObservation;
            let echo_user_message = held_active
                && matches!(
                    boundary,
                    CollectionBoundary::ActiveAfterUserEcho
                        | CollectionBoundary::OpenInterruptedThenEcho
                );
            let run_tool = held_active && boundary == CollectionBoundary::ActiveInTool;
            async move {
                // A binding that is still starting accepts the input without starting its turn.
                if !lose_observation {
                    start.observed(1).await?;
                }
                if echo_user_message {
                    // Ordered delivery applies this report before the echo a scenario waits for.
                    sink.send_wait(forge_provider_api::AdapterActivity::Thread {
                        thread_id: request.thread_id.clone(),
                        event: forge_provider_api::ThreadEvent::ContextUsage(echoed_turn_usage()),
                    })
                    .await?;
                    let item_id = forge_provider_api::ItemId::new("echoed-user-message")
                        .expect("fixture item ID is valid");
                    let text = match request.input.user_input() {
                        Some(forge_provider_api::input::PromptInput::Text(text)) => text.clone(),
                        _ => String::new(),
                    };
                    for event in [
                        forge_provider_api::ItemEvent::Started(
                            forge_provider_api::ItemStart::UserMessage(
                                forge_provider_api::UserMessageStart {
                                    text: text.clone(),
                                    submission_id: Some(request.submission_id.clone()),
                                },
                            ),
                        ),
                        forge_provider_api::ItemEvent::Completed(
                            forge_provider_api::ItemCompletion::UserMessage(
                                forge_provider_api::MessageCompletion {
                                    text: text.into(),
                                    outcome: forge_provider_api::MessageOutcome::Completed,
                                },
                            ),
                        ),
                    ] {
                        sink.send_wait(forge_provider_api::AdapterActivity::Item {
                            thread_id: request.thread_id.clone(),
                            turn_id: request.turn_id.clone(),
                            item_id: item_id.clone(),
                            event,
                        })
                        .await?;
                    }
                    let accounting = forge_provider_api::TurnUsageReport::accounting(
                        forge_provider_api::identity::UsageReportId::new("echoed-input-accounting")
                            .expect("fixture usage identity is valid"),
                        1,
                        Some(forge_provider_api::usage::TokenUsage {
                            input: Some(ECHO_INPUT_TOKENS),
                            ..Default::default()
                        }),
                        None,
                    )
                    .expect("fixture usage reports its input count");
                    sink.send_wait(forge_provider_api::AdapterActivity::Turn {
                        thread_id: request.thread_id.clone(),
                        turn_id: request.turn_id.clone(),
                        event: forge_provider_api::TurnMetadataEvent::Usage(accounting),
                    })
                    .await?;
                }
                let tool_event = |event| forge_provider_api::AdapterActivity::Item {
                    thread_id: request.thread_id.clone(),
                    turn_id: request.turn_id.clone(),
                    item_id: forge_provider_api::ItemId::new("held-shell-command")
                        .expect("fixture item ID is valid"),
                    event,
                };
                if run_tool {
                    for event in [
                        forge_provider_api::ItemEvent::Started(
                            forge_provider_api::ItemStart::ToolCall(
                                forge_provider_api::ToolDescriptor {
                                    semantics: Default::default(),
                                    name: "shell".into(),
                                    title: "Held fixture command".into(),
                                    arguments: forge_provider_api::InspectableArguments::new(
                                        json!({"command":"ping -n 30 127.0.0.1"}),
                                    ),
                                },
                            ),
                        ),
                        forge_provider_api::ItemEvent::Tool {
                            event: forge_provider_api::ToolItemEvent::ExecutionStarted,
                        },
                    ] {
                        sink.send_wait(tool_event(event)).await?;
                    }
                }
                let result = if held_active {
                    let _ = started.send(());
                    while !*cancelled.borrow() {
                        cancelled
                            .changed()
                            .await
                            .map_err(|_| crate::provider::ProviderError::Cancelled)?;
                    }
                    if lose_observation {
                        return Err(crate::provider::ProviderError::Observation(
                            forge_provider_api::ObservationFailure::LifecycleUnavailable,
                        ));
                    }
                    if run_tool {
                        let completion = forge_provider_api::ToolCompletion {
                            outcome: crate::provider::ToolOutcome::Failed {
                                diagnostic: forge_provider_api::ToolDiagnostic {
                                    kind: forge_provider_api::ProviderFailureKind::Timeout,
                                    message: forge_provider_api::diagnostic::SanitizedMessage::new(
                                        "fixture tool interrupted",
                                    )
                                    .expect("static diagnostic is valid"),
                                },
                            },
                            descriptor: None,
                            output: None,
                            changes: Default::default(),
                        };
                        sink.send_wait(tool_event(forge_provider_api::ItemEvent::Completed(
                            forge_provider_api::ItemCompletion::ToolCall(completion),
                        )))
                        .await?;
                    }
                    forge_provider_api::turn::TurnOutcome::Interrupted
                } else {
                    let _ =
                        dispatched.send(request.input.user_input().cloned().unwrap_or(
                            forge_provider_api::input::PromptInput::Text(String::new()),
                        ));
                    forge_provider_api::turn::TurnOutcome::Completed {
                        stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                    }
                };
                let mut covered = vec![forge_provider_api::CoveredInput::new(
                    request.submission_id.clone(),
                    request.attempt_id.clone(),
                )];
                covered.extend(std::mem::take(
                    &mut *steered_submissions
                        .lock()
                        .expect("fixture steering receipts poisoned"),
                ));
                // A native history boundary lets an output-free interruption authorize retraction.
                let boundary = echo_user_message.then(|| {
                    forge_provider_api::CheckpointId::new(format!(
                        "echo-boundary:{}",
                        request.submission_id.as_str()
                    ))
                    .expect("fixture checkpoint ID is valid")
                });
                forge_provider_api::TurnResult::new(result, 2, None, covered, Vec::new(), boundary)
                    .map_err(|_| {
                        crate::provider::ProviderError::Observation(
                            forge_provider_api::ObservationFailure::Protocol,
                        )
                    })
            }
        },
    );
    native.with_steering(move |request| {
        let observed_steering = observed_steering.clone();
        let steering_accepted = steering_accepted.clone();
        async move {
            if let Some(receipt) = request.delivery.receipt() {
                observed_steering
                    .lock()
                    .expect("fixture steering receipts poisoned")
                    .push(forge_provider_api::CoveredInput::new(
                        receipt.id().clone(),
                        receipt.attempt_id()?,
                    ));
                let _ = steering_accepted.send(receipt.id().clone());
            }
            Ok(())
        }
    });
    let open_release = Arc::new(tokio::sync::Notify::new());
    if boundary == CollectionBoundary::OpenInterruptedThenEcho {
        let opens = Arc::new(std::sync::atomic::AtomicUsize::new(0));
        let held = held_started.clone();
        let release = open_release.clone();
        native.with_session_open(move |_| {
            let first = opens.fetch_add(1, Ordering::AcqRel) == 0;
            let held = held.clone();
            let release = release.clone();
            async move {
                if first {
                    let _ = held.send(());
                    // A stop detaches from a starting open rather than ending it, so the open
                    // completes only when the scenario releases it.
                    release.notified().await;
                }
                Ok(())
            }
        });
    }
    if boundary == CollectionBoundary::HeldBeforeDispatch {
        let held_prompts = Arc::new(std::sync::atomic::AtomicUsize::new(0));
        let held = held_started.clone();
        native.with_pre_dispatch(move |_| {
            let first = held_prompts.fetch_add(1, Ordering::AcqRel) == 0;
            let held = held.clone();
            async move {
                if first {
                    let _ = held.send(());
                    // Only the interrupt ends this hold; the prompt is never dispatched.
                    std::future::pending::<()>().await;
                }
                Ok(())
            }
        });
        // The held turn settles as a rejection its adapter cannot certify, so every interrupt of
        // the first binding fails alike. The restarted provider's binding interrupts normally.
        let held_binding: Arc<std::sync::Mutex<Option<forge_provider_api::BindingId>>> =
            Arc::default();
        native.with_interrupt_settlement(move |binding| {
            let uncertified = held_binding
                .lock()
                .expect("fixture binding lock poisoned")
                .get_or_insert_with(|| binding.clone())
                == &binding;
            async move {
                if uncertified {
                    return Err(forge_provider_api::ProviderFailure::new(
                        forge_provider_api::ProviderOperation::TurnInterrupt,
                        forge_provider_api::ProviderFailureKind::Protocol,
                    )
                    .into());
                }
                Ok(())
            }
        });
    }
    if boundary == CollectionBoundary::ActiveFailsInterrupt {
        // The restarted provider's binding interrupts normally.
        let failing_binding: Arc<std::sync::Mutex<Option<forge_provider_api::BindingId>>> =
            Arc::default();
        native.with_interrupt_settlement(move |binding| {
            let failing = failing_binding
                .lock()
                .expect("fixture binding lock poisoned")
                .get_or_insert_with(|| binding.clone())
                == &binding;
            async move {
                if failing {
                    return Err(forge_provider_api::ProviderFailure::new(
                        forge_provider_api::ProviderOperation::TurnInterrupt,
                        forge_provider_api::ProviderFailureKind::Transport,
                    )
                    .into());
                }
                Ok(())
            }
        });
    }
    native.with_models(vec![serde_json::from_value(json!({
        "id":"fixture-model", "reasoning":["low","medium","high"],
        "context_window":[], "vision":false, "is_default":true,
    }))?]);
    let collections = Arc::new(std::sync::atomic::AtomicUsize::new(0));
    let collection_count = collections.clone();
    native.with_cleanup_request(move |_| {
        let first = collections.fetch_add(1, Ordering::AcqRel) == 0;
        async move {
            if first {
                tokio::time::sleep(collection_delay).await;
            }
            Ok(())
        }
    });
    if boundary == CollectionBoundary::ActiveLosesObservation {
        // The interrupt itself fails too: its collection cannot prove the native turn ended.
        let failed_collections = Arc::new(std::sync::atomic::AtomicUsize::new(0));
        native.with_cleanup(move |_| {
            let first = failed_collections.fetch_add(1, Ordering::AcqRel) == 0;
            async move {
                if first {
                    return Err(forge_provider_api::ProviderFailure::new(
                        forge_provider_api::ProviderOperation::TurnInterrupt,
                        forge_provider_api::ProviderFailureKind::Transport,
                    )
                    .at_phase(
                        forge_provider_api::ProviderPhase::Observation,
                        forge_provider_api::FailureDisposition::Invalidated,
                    )
                    .into());
                }
                Ok(())
            }
        });
    }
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
    controller
        .trace
        .configure_default(forge_trace::LogLevel::Trace)?;
    *owner.lock().unwrap() = Arc::downgrade(&controller);
    let (sink, mut output) = forge_protocol::outbound::channel();
    let events = Arc::new(std::sync::Mutex::new(Vec::new()));
    let received_events = events.clone();
    let events_changed = Arc::new(tokio::sync::Notify::new());
    let received_changed = events_changed.clone();
    let reader = tokio::spawn(async move {
        while let Some(message) = output.recv().await? {
            received_events
                .lock()
                .expect("fixture events poisoned")
                .push((
                    tokio::time::Instant::now(),
                    serde_json::from_slice(message.bytes())?,
                ));
            received_changed.notify_one();
        }
        Ok::<(), anyhow::Error>(())
    });
    controller.start_provider(&sink).await;
    controller.attach_input(&sink).await?;
    prompt::apply(
        &controller,
        Request {
            id: 800,
            method: "session.active.prompt.submit".into(),
            params: json!({"operation_id":"slow-first","text":"First prompt"}),
        },
        &sink,
    )
    .await?;
    starts
        .recv()
        .await
        .context("first input never reached its held boundary")?;
    let engine = controller
        .broker
        .lock()
        .await
        .execution_registry()
        .existing_owner(&crate::provider::ThreadOwner::root(
            controller.observer.session_id(),
        ))?
        .context("fixture broker has no retained root execution owner")?;
    Ok(SlowCollectionFixture {
        root,
        provider,
        controller,
        engine,
        sink,
        reader,
        dispatches,
        events,
        events_changed,
        collection_count,
        open_release,
    })
}

/// Get the context usage the fixture provider reports before it echoes the user message.
fn echoed_turn_usage() -> forge_provider_api::context::ContextUsage {
    forge_provider_api::context::ContextUsage::reported(40_000, 200_000)
        .expect("fixture window has capacity")
}

impl SlowCollectionFixture {
    /// Stop after the provider echoes the prompt and preserve that exact exchange.
    async fn stop_echoed_prompt(&self) -> Result<String> {
        // Turn accounting follows the completed user echo through the same invocation.
        let exchange_id = loop {
            let echoed = self
                .controller
                .presentation
                .lock()
                .unwrap()
                .unfinished_exchange()
                .filter(|exchange| {
                    exchange.turn.iter().any(|turn| {
                        turn.usage()
                            .is_some_and(|usage| usage.input == Some(ECHO_INPUT_TOKENS))
                    })
                })
                .map(|exchange| exchange.id.clone());
            if let Some(exchange_id) = echoed {
                break exchange_id;
            }
            tokio::task::yield_now().await;
        };
        use crate::exchange::command::{
            CancelExchangeRequest, CancellationOutcome, CancelledInputPolicy, Command,
            CommandOutcome,
        };
        let result = self
            .controller
            .exchange_owner
            .execute_command(Command::CancelExchange(CancelExchangeRequest {
                input: CancelledInputPolicy::RestoreIfUnconsumed,
                foreground: Default::default(),
                steering: Vec::new(),
            }))
            .await?;
        ensure!(
            matches!(result.outcome, CommandOutcome::Cancelled(CancellationOutcome::Cancelled { ref exchange })
                if exchange.as_str() == exchange_id),
            "Stop lost the accepted exchange: {:?}",
            result.outcome
        );
        Ok(exchange_id)
    }

    /// Count the inputs the owner has published as retracted.
    fn retracted_input_count(&self) -> usize {
        self.events
            .lock()
            .expect("fixture events poisoned")
            .iter()
            .filter(|(_, event)| {
                event["event"] == "input_changed" && event["payload"]["retracted"].is_string()
            })
            .count()
    }

    /// List the names of the events the session trace holds, in order.
    fn trace_events(&self) -> Result<Vec<String>> {
        let session = self.controller.observer.session_id();
        let _ = self.controller.trace.flush();
        let path = self.controller.trace.session_status(session).path;
        std::fs::read_to_string(path)?
            .lines()
            .map(|line| {
                let record: serde_json::Value = serde_json::from_str(line)?;
                Ok(record["event"].as_str().unwrap_or_default().to_owned())
            })
            .collect()
    }

    /// Cancel the running prompt as the editor's `Ctrl+C` does and wait for its retraction.
    async fn cancel_restoring_prompt(&self) -> Result<()> {
        use crate::exchange::command::{CancelExchangeRequest, CancelledInputPolicy, Command};
        let retracted_before = self.retracted_input_count();
        self.controller
            .exchange_owner
            .execute_command(Command::CancelExchange(CancelExchangeRequest {
                input: CancelledInputPolicy::RestoreIfUnconsumed,
                foreground: Default::default(),
                steering: Vec::new(),
            }))
            .await
            .context("restoring cancellation failed")?;
        // Input settlement publishes after the cancellation command commits its outcome.
        loop {
            let changed = self.events_changed.notified();
            if self.retracted_input_count() > retracted_before {
                return Ok(());
            }
            changed.await;
        }
    }

    /// Submit one prompt and wait until the fixture provider runs it to completion.
    async fn run_prompt(&mut self, request_id: u64, text: &str) -> Result<()> {
        prompt::apply(
            &self.controller,
            Request {
                id: request_id,
                method: "session.active.prompt.submit".into(),
                params: json!({"operation_id":format!("prompt-{request_id}"),"text":text}),
            },
            &self.sink,
        )
        .await?;
        loop {
            match self.dispatches.recv().await {
                Some(forge_provider_api::input::PromptInput::Text(dispatched))
                    if dispatched == text =>
                {
                    break;
                }
                Some(_) => {}
                None => anyhow::bail!("fixture dispatch channel closed"),
            }
        }
        let session = self.controller.observer.session_id().to_owned();
        loop {
            let changed = self.events_changed.notified();
            let finished = SqliteStore::read_only(&self.controller.data_root)?
                .list_exchange(&session)?
                .iter()
                .all(crate::exchange::Exchange::is_finished);
            if finished && self.controller.coordinator.execution.available_permits() == 1 {
                return Ok(());
            }
            changed.await;
        }
    }

    /// Require the session to name its native conversation and to admit a `/compact`.
    async fn ensure_conversation_retained(&self) -> Result<()> {
        let broker = self.controller.broker.lock().await;
        ensure!(
            broker.snapshot()?.session.provider_session_id.is_some(),
            "the session ran a turn but never recorded its provider conversation"
        );
        ensure!(
            broker.owner_compaction_available().is_ok(),
            "the session refused compaction: {:?}",
            broker.owner_compaction_available()
        );
        drop(broker);
        let saved = crate::session::SessionStore::load_session(
            &SqliteStore::read_only(&self.controller.data_root)?,
            self.controller.observer.session_id(),
        )?
        .context("fixture session is missing")?;
        ensure!(
            saved.provider_session_id.is_some(),
            "the saved session lost its provider conversation, so a restart starts a new one"
        );
        Ok(())
    }

    /// Stop owner work and provider collection after a scenario, preserving the scenario result.
    async fn finish(self, scenario: Result<()>) -> Result<()> {
        let teardown = async {
            self.controller
                .input_stopping
                .store(true, Ordering::Release);
            self.controller.coordinator.submissions.changed.notify_one();
            self.controller.finish_exchange_owner().await?;
            self.provider.shutdown().await?;
            self.controller.finish_session_events().await
        };
        // A failed scenario can leave an owner that never stops. Bounding its teardown reports
        // the scenario's failure instead of a hang; a paused clock runs the bound out at once.
        let teardown = if scenario.is_err() {
            tokio::time::timeout(Duration::from_secs(120), teardown)
                .await
                .unwrap_or_else(|_| {
                    Err(anyhow::anyhow!("the failed scenario's owner never stopped"))
                })
        } else {
            teardown.await
        };
        let trace_tail = scenario.is_err().then(|| {
            let session = self.controller.observer.session_id();
            let _ = self.controller.trace.flush();
            let path = self.controller.trace.session_status(session).path;
            let trace = std::fs::read_to_string(path).unwrap_or_default();
            let mut tail: Vec<&str> = trace.lines().rev().take(600).collect();
            tail.reverse();
            tail.join("\n")
        });
        self.reader.abort();
        drop(self.root);
        if let Err(error) = scenario {
            let frames: Vec<_> = self
                .events
                .lock()
                .expect("fixture events poisoned")
                .iter()
                .map(|(_, frame)| frame)
                .filter(|frame| frame["error"].is_object() || frame["payload"]["kind"] == "error")
                .cloned()
                .collect();
            return Err(error.context(format!(
                "owner error frames {frames:?}\nowner trace tail:\n{}",
                trace_tail.unwrap_or_default()
            )));
        }
        teardown
    }
}

/// Stop preserves an accepted prompt and its context observation.
#[tokio::test]
async fn owner_stop_keeps_an_accepted_prompt_in_history() -> Result<()> {
    let mut fixture =
        slow_collection_fixture(Duration::ZERO, CollectionBoundary::ActiveAfterUserEcho).await?;
    let scenario = async {
        loop {
            let changed = fixture.events_changed.notified();
            if fixture
                .controller
                .observer
                .snapshot()?
                .session
                .context_usage
                == crate::session::ContextUsage::from_report(&echoed_turn_usage())
            {
                break;
            }
            changed.await;
        }
        let exchange_id = fixture.stop_echoed_prompt().await?;
        assert!(
            fixture
                .controller
                .coordinator
                .submissions
                .snapshot()?
                .suspended
        );
        assert!(
            super::super::cancellation::capture_steering_interrupt(&fixture.controller)?.is_none()
        );
        let store = SqliteStore::read_only(&fixture.controller.data_root)?;
        let exchange = store
            .load_exchange(&exchange_id)?
            .context("accepted exchange disappeared")?;
        ensure!(exchange.state() == crate::exchange::ExchangeState::Cancelled);
        let saved = crate::session::SessionStore::load_session(
            &store,
            fixture.controller.observer.session_id(),
        )?
        .context("fixture session is missing")?;
        ensure!(
            !saved.name.is_empty(),
            "Stop dropped the name of the accepted conversation"
        );
        assert!(saved.context_usage.is_none());
        assert_eq!(
            fixture.controller.observer.context_usage()?,
            crate::session::ContextUsage::from_report(&echoed_turn_usage()),
        );
        fixture.run_prompt(802, "Prompt after Stop").await
    }
    .await;
    fixture.finish(scenario).await
}

#[tokio::test]
async fn stop_keeps_an_opening_exchange_that_only_produced_reasoning() -> Result<()> {
    stop_during_opening(OpeningActivity::Reasoning).await
}

#[tokio::test]
async fn stop_keeps_an_opening_exchange_that_produced_commentary() -> Result<()> {
    stop_during_opening(OpeningActivity::Commentary).await
}

#[tokio::test]
async fn stop_keeps_the_opening_and_its_dispatched_steer() -> Result<()> {
    stop_during_opening(OpeningActivity::HeldWithSteer).await
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum OpeningActivity {
    Reasoning,
    Commentary,
    HeldWithSteer,
}

async fn stop_during_opening(activity: OpeningActivity) -> Result<()> {
    use crate::provider::mock_response::MockResponseCommand;
    use forge_provider_api::testing::{
        TestHoldId, TestInputAcceptance, TestMessageContent, TestPromptScript, TestPromptStep,
        TestPromptTerminal,
    };

    let fixture = MockOwnerFixture::start("stop-opening").await?;
    let reasoning_only = activity != OpeningActivity::Commentary;
    fixture.submit("Keep this exchange")?;
    tokio::time::timeout(
        Duration::from_secs(3),
        super::owner_transition::settle_exchanges(&fixture.controller, &fixture.session, 1),
    )
    .await
    .context("the first exchange did not settle")??;
    let control = fixture.control()?;
    let boundary = if activity == OpeningActivity::HeldWithSteer {
        let held = control
            .dispatch(
                &fixture.session,
                MockResponseCommand::Hold {
                    mode: None,
                    any_session: false,
                },
            )
            .await?;
        held["id"].as_str().context("opening hold")?.to_owned()
    } else {
        let boundary = TestHoldId::new("after-reasoning")?;
        control
            .dispatch(
                &fixture.session,
                MockResponseCommand::Script {
                    script: TestPromptScript {
                        acceptance: TestInputAcceptance::BeforeResponse,
                        steps: vec![
                            TestPromptStep::Message {
                                content: if reasoning_only {
                                    TestMessageContent::Reasoning(
                                        forge_provider_api::ReasoningKind::Summary,
                                    )
                                } else {
                                    TestMessageContent::Commentary
                                },
                                text: "Thinking through the request".into(),
                            },
                            TestPromptStep::Barrier {
                                id: boundary.clone(),
                            },
                        ],
                        terminal: TestPromptTerminal::Completed,
                    },
                },
            )
            .await?;
        boundary.as_str().to_owned()
    };
    let revision = fixture
        .controller
        .coordinator
        .submissions
        .snapshot()?
        .control_revision;
    fixture
        .controller
        .input_request(
            Request {
                id: 801,
                method: "session.active.input.apply".into(),
                params: json!({
                    "id": "stopped-opening",
                    "control_revision": revision,
                    "action": {"kind": "submit", "message": {
                        "id": "stopped-opening", "text": "Keep the stopped opening", "intent": "auto"
                    }}
                }),
            },
            crate::protocol::RuntimeMethod::SessionInputApply,
            &fixture.sink,
        )
        .await?;
    tokio::time::timeout(
        Duration::from_secs(3),
        control.dispatch(&fixture.session, MockResponseCommand::Wait { id: boundary }),
    )
    .await
    .context("the provider did not reach the opening barrier")??;
    if activity == OpeningActivity::HeldWithSteer {
        tokio::time::timeout(Duration::from_secs(2), async {
            while !fixture.controller.parent_input.is_active() {
                tokio::task::yield_now().await;
            }
        })
        .await
        .context("the held prompt did not activate its steering receiver")?;
        let file = fixture.root.path().join("opening-steer.txt");
        std::fs::write(&file, "Remember this file")?;
        let text = "Open [File #0]";
        let attachment = file.clone();

        let revision = fixture
            .controller
            .coordinator
            .submissions
            .snapshot()?
            .control_revision;
        fixture.controller.input_request(
            Request { id: 803, method: "session.active.input.apply".into(), params: json!({
                "id": "opening-steer",
                "control_revision": revision,
                "action": {"kind": "submit", "message": {
                    "id": "opening-steer", "text": text, "intent": "auto", "attachments": [attachment]
                }}
            }) },
            crate::protocol::RuntimeMethod::SessionInputApply,
            &fixture.sink,
        ).await?;
        tokio::time::timeout(Duration::from_secs(3), async {
            while !fixture
                .controller
                .presentation
                .lock()
                .map_err(|_| anyhow::anyhow!("session presentation lock poisoned"))?
                .unfinished_exchange()
                .is_some_and(|exchange| {
                    exchange
                        .awaiting_inputs()
                        .any(|input| input.id == "opening-steer")
                })
            {
                tokio::task::yield_now().await;
            }
            Ok::<_, anyhow::Error>(())
        })
        .await
        .context("the active hold never acknowledged its steer")??;
    }
    let target =
        tokio::time::timeout(Duration::from_secs(3), async {
            loop {
                {
                    let presentation = fixture.controller.presentation.lock().unwrap();
                    if let Some(exchange) = presentation.unfinished_exchange()
                        && exchange.input_message_id.as_deref() == Some("stopped-opening")
                        && (activity == OpeningActivity::HeldWithSteer
                            || exchange.turn.iter().flat_map(|turn| turn.messages()).any(
                                |message| {
                                    message.kind()
                                        == if reasoning_only {
                                            crate::turn::MessageKind::ReasoningSummary
                                        } else {
                                            crate::turn::MessageKind::Assistant
                                        }
                                },
                            ))
                    {
                        return Ok::<_, anyhow::Error>(exchange.id.clone());
                    }
                }
                tokio::task::yield_now().await;
            }
        })
        .await
        .context("the barrier did not retain its opening activity")??;
    let (sink, mut frames) = forge_protocol::outbound::channel();
    let request = Request {
        id: 802,
        method: "session.active.turn.cancel".into(),
        params: json!({"operation_id":"opening-stop", "restore_prompt_if_no_output":true}),
    };
    let response = tokio::time::timeout(Duration::from_secs(3), async {
        super::super::cancellation::apply(&fixture.controller, &request, &sink).await?;
        loop {
            let frame = frames.recv().await?.context("Stop response missing")?;
            let value: serde_json::Value = serde_json::from_slice(frame.bytes())?;
            if value["id"] == 802 {
                break Ok::<_, anyhow::Error>(value);
            }
        }
    })
    .await
    .context("the owner did not acknowledge the stopped opening")??;
    assert!(response["error"].is_null(), "{response}");
    let exchange = fixture
        .exchanges()?
        .into_iter()
        .find(|exchange| exchange.id == target)
        .context("Stop lost the stopped exchange record")?;
    assert_eq!(exchange.state(), crate::exchange::ExchangeState::Cancelled);
    assert_eq!(
        exchange.disposition(),
        crate::exchange::HistoryDisposition::Current
    );
    if activity == OpeningActivity::HeldWithSteer {
        assert!(exchange.input_node("opening-steer").is_some());
    }
    assert!(response["result"]["restored_drafts"].is_null());
    // Stop acknowledges before native collection. Let collection release execution before
    // asking the fixture to retire the provider generation.
    let permit = tokio::time::timeout(
        Duration::from_secs(3),
        fixture.controller.coordinator.execution.acquire(),
    )
    .await
    .context("the interrupted provider did not release execution")??;
    drop(permit);
    fixture.finish().await
}

/// Stopping the first native open still lets the next prompt open a conversation.
/// A later Stop preserves the identity of that conversation and the accepted prompt.
#[tokio::test]
async fn first_prompt_stopped_while_the_provider_starts_keeps_the_later_conversation() -> Result<()>
{
    let mut fixture =
        slow_collection_fixture(Duration::ZERO, CollectionBoundary::OpenInterruptedThenEcho)
            .await?;
    let scenario = async {
        fixture.cancel_restoring_prompt().await?;
        fixture.open_release.notify_one();
        prompt::apply(
            &fixture.controller,
            Request {
                id: 801,
                method: "session.active.prompt.submit".into(),
                params: json!({"operation_id":"opens-conversation","text":"Second prompt"}),
            },
            &fixture.sink,
        )
        .await?;
        fixture.stop_echoed_prompt().await?;
        fixture.run_prompt(802, "Answered prompt").await?;
        fixture.ensure_conversation_retained().await
    }
    .await;
    fixture.finish(scenario).await
}

/// Stopping an accepted prompt preserves its conversation and the latest saved settings.
#[tokio::test]
async fn stopping_the_first_accepted_prompt_preserves_conversation_and_settings() -> Result<()> {
    let mut fixture =
        slow_collection_fixture(Duration::ZERO, CollectionBoundary::ActiveAfterUserEcho).await?;
    let scenario = async {

        let request = Request { id: 124, method: "session.active.configure".into(),
            params: json!({"tool_timeout":{"amount":43,"unit":"s"},"approval_timeout":{"amount":45,"unit":"s"}}) };
        let before = fixture.controller.broker.lock().await.snapshot()?.session;
        let command = super::super::native_settings::decode_command(&request)?;
        fixture.controller.exchange_owner.execute_identified(command,fixture.sink.clone()).await?;
        let configured = fixture.controller.broker.lock().await.snapshot()?.session;
        assert_ne!(before.tool_timeout,configured.tool_timeout, "tool timeout was unchanged before Stop");
        assert_ne!(before.approval_timeout,configured.approval_timeout, "approval timeout was unchanged before Stop");
        fixture.stop_echoed_prompt().await?;
        let after = fixture.controller.broker.lock().await.snapshot()?.session;
        assert_eq!(after.approval_timeout,configured.approval_timeout,"Stop lost approval timeout");
        assert_eq!(after.tool_timeout,configured.tool_timeout,"Stop lost the configured tool timeout");
        use crate::session::SessionStore;
        let stored = SqliteStore::read_only(&fixture.controller.data_root)?.load_session(&after.id)?.context("missing session")?;
        assert_eq!(stored.tool_timeout,configured.tool_timeout,"Stop persisted the old tool timeout");
        fixture.run_prompt(802, "Answered prompt").await?;
        fixture.ensure_conversation_retained().await
    }
    .await;
    fixture.finish(scenario).await
}

/// Reconfiguration must publish retained cleanup uncertainty without charging it as model work.
#[tokio::test(start_paused = true)]
async fn owner_overdue_reconfiguration_preserves_stopped_clock_and_uncertain_status() -> Result<()>
{
    let mut fixture =
        slow_collection_fixture(Duration::from_secs(40), CollectionBoundary::Active).await?;
    let scenario = async {
        let command = super::super::native_permission::decode_command(&Request {
            id: 810,
            method: "session.active.command.apply".into(),
            params: json!({"operation_id":"overdue-settings","action":"permission","change":{"kind":"toggle_write_enabled"}}),
        })?;
        let before = fixture.controller.observer.snapshot()?.session.access;
        let result = fixture.controller.exchange_owner
            .execute_identified(command, fixture.sink.clone()).await;
        ensure!(result.is_err(), "unfinished cleanup reported successful configuration");
        ensure!(fixture.controller.observer.snapshot()?.session.access == before,
            "timed-out configuration changed settings");
        let exchange = SqliteStore::open(&fixture.controller.data_root)?
            .list_exchange(fixture.controller.observer.session_id())?
            .pop().context("cleanup lost its exchange")?;
        ensure!(exchange.execution_started_at_ms().is_none(),
            "cleanup timeout left the model execution clock running");
        assert!(exchange.collection.is_none());
        let presentation = fixture.controller.broker.lock().await.presentation();
        let presented = presentation.lock().expect("presentation lock")
            .resident_exchange(&exchange.id).cloned().context("cleanup lost its live exchange")?;
        assert_eq!(presented.collection, Some(crate::exchange::ExchangeCollection::TimedOut));
        let status = crate::session::state_machine::SessionPhase::resolve_status(None, None, Some(&presented));
        ensure!(matches!(status, crate::session::state_machine::SessionPhase::Stopping {
            collection: crate::exchange::ExchangeCollection::TimedOut,
            ..
        }) && !status.animated(), "overdue cleanup still advertises active generation");
        ensure!(exchange.elapsed(exchange.created_at_ms + 2_000_000) == exchange.duration_ms(),
            "overdue cleanup kept accumulating display duration");
        ensure!(fixture.controller.coordinator.execution.available_permits() == 0,
            "timeout released the execution owner before native settlement");
        tokio::time::sleep(Duration::from_secs(20)).await;
        ensure!(fixture.collection_count.load(Ordering::Acquire) == 1,
            "late cleanup was collected more than once");
        let collected = presentation.lock().expect("presentation lock")
            .resident_exchange(&exchange.id).cloned().context("late cleanup lost its exchange")?;
        ensure!(collected.collection.is_none(), "late collection retained cleanup uncertainty");
        fixture.controller.exchange_owner.execute_command(
            crate::exchange::command::Command::CancelExchange(Default::default())
        ).await?;
        let settled = SqliteStore::open(&fixture.controller.data_root)?
            .load_exchange(&exchange.id)?.context("settlement lost its exchange")?;
        ensure!(settled.collection.is_none(), "settled exchange retained cleanup uncertainty");
        prompt::apply(&fixture.controller, Request {
            id: 811,
            method: "session.active.prompt.submit".into(),
            params: json!({"operation_id":"after-settings-timeout","text":"Fresh work after cleanup"}),
        }, &fixture.sink).await?;
        ensure!(matches!(fixture.dispatches.recv().await,
            Some(forge_provider_api::input::PromptInput::Text(text)) if text == "Fresh work after cleanup"));
        Ok::<(), anyhow::Error>(())
    }.await;
    fixture.finish(scenario).await
}

/// A configuration change whose stop fails releases the exchange its collection parked.
///
/// The change stops the running turn to apply the setting and parks the exchange, labelled
/// `Stopping`, for the turn that runs again. When the interrupt cannot prove the turn ended, the
/// command fails and the owner restarts the provider; nothing then runs the parked exchange or
/// settles it, so its status rested on `Stopping` until the user pressed `Ctrl+C`.
#[tokio::test(start_paused = true)]
async fn failed_reconfiguration_stop_releases_the_parked_exchange() -> Result<()> {
    let mut fixture =
        slow_collection_fixture(Duration::ZERO, CollectionBoundary::ActiveFailsInterrupt).await?;
    let scenario = async {
        // The paused clock runs each bound below out at once when nothing else can progress.
        tokio::time::timeout(Duration::from_secs(120), async {
            while fixture.engine.active_invocation_scope()?.is_none() {
                tokio::time::sleep(Duration::from_millis(1)).await;
            }
            Ok::<(), anyhow::Error>(())
        })
        .await
        .context("the held turn never started")??;
        let command = super::super::native_settings::decode_command(&Request {
            id: 812,
            method: "session.active.configure".into(),
            params: json!({"effort":"high"}),
        })?;
        let configured = tokio::time::timeout(
            Duration::from_secs(120),
            fixture
                .controller
                .exchange_owner
                .execute_identified(command, fixture.sink.clone()),
        )
        .await
        .context("the configuration change was never answered")?;
        ensure!(
            configured.is_err(),
            "a configuration change whose stop failed reported success"
        );
        let session = fixture.controller.observer.session_id().to_owned();
        let settled = tokio::time::timeout(Duration::from_secs(120), async {
            loop {
                let changed = fixture.events_changed.notified();
                let exchange = SqliteStore::read_only(&fixture.controller.data_root)?
                    .list_exchange(&session)?
                    .into_iter()
                    .next()
                    .context("the stopped exchange disappeared")?;
                if exchange.collection.is_none() && !exchange.is_waiting() {
                    break Ok::<_, anyhow::Error>(exchange);
                }
                changed.await;
            }
        })
        .await;
        let exchange = match settled {
            Ok(settled) => settled?,
            Err(_) => {
                let exchange = SqliteStore::read_only(&fixture.controller.data_root)?
                    .list_exchange(&session)?
                    .into_iter()
                    .next()
                    .context("the stopped exchange disappeared")?;
                anyhow::bail!(
                    "the failed configuration left its parked exchange {:?} with collection {:?}",
                    exchange.state(),
                    exchange.collection
                );
            }
        };
        ensure!(
            exchange.state() == crate::exchange::ExchangeState::Failed,
            "the parked exchange of a failed configuration settled {:?}",
            exchange.state()
        );
        ensure!(
            exchange.finalization_error.is_some(),
            "the parked exchange settled failed without stating why"
        );
        prompt::apply(
            &fixture.controller,
            Request {
                id: 813,
                method: "session.active.prompt.submit".into(),
                params: json!({"operation_id":"after-failed-configuration","text":"Prompt after the restart"}),
            },
            &fixture.sink,
        )
        .await?;
        let input = tokio::time::timeout(Duration::from_secs(120), fixture.dispatches.recv())
            .await
            .context("the session ran no prompt after the failed configuration")?;
        ensure!(matches!(input, Some(forge_provider_api::input::PromptInput::Text(text))
            if text == "Prompt after the restart"));
        Ok::<(), anyhow::Error>(())
    }
    .await;
    fixture.finish(scenario).await
}

/// A repeat Stop observes that the captured exchange is already retired.
#[tokio::test(start_paused = true)]
async fn repeated_stop_keeps_the_committed_exchange_cancelled() -> Result<()> {
    use crate::exchange::command::{
        CancelExchangeRequest, CancellationOutcome, Command, CommandId, CommandOutcome,
        CommandRequest, InputControl,
    };
    let mut fixture = slow_collection_fixture(
        Duration::from_secs(10),
        CollectionBoundary::ActiveLosesObservation,
    )
    .await?;
    let scenario = async {
        // The paused clock runs this bound out at once if the turn never starts, so a missed
        // start fails with this message instead of spinning until the runner kills the test.
        tokio::time::timeout(Duration::from_secs(120), async {
            while fixture.engine.active_invocation_scope()?.is_none() {
                tokio::time::sleep(Duration::from_millis(1)).await;
            }
            Ok::<(), anyhow::Error>(())
        })
        .await
        .context("the held turn never started")??;
        let cancel = |operation_id: &str| -> Result<_> {
            let command_id = CommandId::new(operation_id)?;
            let controller = Arc::clone(&fixture.controller);
            let sink = fixture.sink.clone();
            Ok(tokio::spawn(async move {
                controller
                    .exchange_owner
                    .execute_identified(
                        CommandRequest {
                            id: command_id,
                            command: Command::CancelExchange(CancelExchangeRequest::default()),
                            input_control: InputControl::AtExecution,
                        },
                        sink,
                    )
                    .await
            }))
        };
        let first = cancel("first-cancel")?.await??;
        ensure!(matches!(
            first.outcome,
            CommandOutcome::Cancelled(CancellationOutcome::Cancelled { .. })
        ));
        let second = cancel("second-cancel")?;
        let third = cancel("third-cancel")?;
        for response in [second, third] {
            let result = tokio::time::timeout(Duration::from_secs(120), response)
                .await
                .context("a repeated Stop did not acknowledge")???;
            ensure!(matches!(
                result.outcome,
                CommandOutcome::Cancelled(CancellationOutcome::NoWork)
            ));
        }
        prompt::apply(
            &fixture.controller,
            Request {
                id: 803,
                method: "session.active.prompt.submit".into(),
                params: json!({"operation_id":"after-failed-stop","text":"Prompt after the restart"}),
            },
            &fixture.sink,
        )
        .await?;
        let input = tokio::time::timeout(Duration::from_secs(120), fixture.dispatches.recv())
            .await
            .context("the session ran no prompt after the failed stop")?;
        ensure!(matches!(input, Some(forge_provider_api::input::PromptInput::Text(text))
            if text == "Prompt after the restart"));
        Ok::<(), anyhow::Error>(())
    }
    .await;
    fixture.finish(scenario).await
}

/// A Stop whose interrupt the adapter fails restores the unsent prompt, reports the cause, and
/// leaves the session usable.
///
/// The Stop sends the provider's own interrupt. The adapter answers it with a failure, which
/// leaves the provider's state unknown, so the user reads the cause and the provider restarts
/// as after any such failure.
#[tokio::test(start_paused = true)]
async fn a_stop_whose_interrupt_fails_reports_it_and_allows_new_input() -> Result<()> {
    let mut fixture =
        slow_collection_fixture(Duration::ZERO, CollectionBoundary::HeldBeforeDispatch).await?;
    let scenario = async {
        fixture.cancel_restoring_prompt().await?;
        let snapshot = fixture.controller.coordinator.submissions.snapshot()?;
        ensure!(
            snapshot.suspended,
            "Stop acknowledged with the queue still running"
        );
        let stop = snapshot
            .control_operation_id
            .as_deref()
            .context("Stop control receipt missing")?;
        ensure!(
            snapshot.restored_stop_drafts(stop).any(|message| {
                message.text == "First prompt"
                    && message.delivery() == crate::input::InputDelivery::Failed
            }),
            "Stop did not return the unsent opening draft"
        );
        let reported = loop {
            let changed = fixture.events_changed.notified();
            let reported = fixture
                .events
                .lock()
                .expect("fixture events poisoned")
                .iter()
                .find(|(_, event)| event["payload"]["code"] == "stop_interrupt_failed")
                .map(|(_, event)| {
                    event["payload"]["text"]
                        .as_str()
                        .unwrap_or_default()
                        .to_owned()
                });
            if let Some(reported) = reported {
                break reported;
            }
            changed.await;
        };
        ensure!(
            reported.contains("failed the Stop's interrupt at step `cancel`")
                && reported.contains("restarts the provider"),
            "the failed interrupt was reported without its step or recovery: {reported}"
        );
        fixture.run_prompt(804, "New prompt after Stop").await?;
        let trace = fixture.trace_events()?;
        for event in [
            "exchange.stop.interrupt.started",
            "provider.cancel.route",
            "provider.cancel.finished",
            "exchange.stop.interrupt.finished",
        ] {
            ensure!(
                trace.iter().any(|traced| traced == event),
                "the trace does not record {event}: {trace:?}"
            );
        }
        Ok(())
    }
    .await;
    fixture.finish(scenario).await
}

/// Keep the queue running when `Ctrl-C` arrives with nothing to stop.
///
/// The status row can still read `Working` for a moment after a turn ends, so an idle session
/// receives interrupts. An idle Stop drops the reserved follow-up and leaves admission open.
#[tokio::test]
async fn idle_cancel_discards_a_held_follow_up() -> Result<()> {
    use crate::input::{InputAction, InputIntent, InputMessage, InputOperation};
    let root = tempfile::tempdir()?;
    crate::checks::configure_fixture(root.path());
    let controller = SessionController::new(HarnessBroker::initialize(
        forge_provider_fixtures::catalog(),
        serde_json::from_value(json!({
            "workspace":root.path(),"data_root":root.path().join("data"),"client_id":"idle-cancel",
            "provider":{"kind":"mock","command":[]},
        }))?,
    )?)
    .await?;
    // Queue and reserve the follow-up before input dispatch starts, as an editor holding it
    // open in the composer does.
    let input = &controller.coordinator.submissions;
    input.apply(InputOperation {
        id: "submit-held".into(),
        control_revision: 0,
        after_control: None,
        action: InputAction::Submit {
            message: Box::new(InputMessage::queued(crate::input::InputDraft {
                id: "held".into(),
                text: "Original follow-up".into(),
                purpose: crate::input::InputPurpose::User,
                attachments: Vec::new(),
                config: None,
                intent: InputIntent::Queue,
            })),
        },
    })?;
    input.apply(InputOperation {
        id: "reserve-held".into(),
        control_revision: 0,
        after_control: None,
        action: InputAction::Reserve {
            id: "held".into(),
            revision: 1,
            reservation: "editor".into(),
        },
    })?;
    let (sink, mut output) = forge_protocol::outbound::channel();
    super::super::cancellation::apply(
        &controller,
        &Request {
            id: 1,
            method: "session.active.turn.cancel".into(),
            params: json!({"operation_id":"idle-cancel","restore_prompt_if_no_output":true}),
        },
        &sink,
    )
    .await?;
    let snapshot = input.snapshot()?;
    assert!(!snapshot.suspended);
    assert!(snapshot.messages.is_empty());
    let response = loop {
        let frame = output.recv().await?.context("missing Stop response")?;
        let response: serde_json::Value = serde_json::from_slice(frame.bytes())?;
        if response["id"] == 1 {
            break response;
        }
    };
    assert!(response["result"]["restored_draft_ids"].is_null());
    assert!(response["result"]["restored_drafts"].is_null());
    controller.finish_exchange_owner().await?;
    Ok(())
}

////// Own one mock-provider session whose scenario holds work at a chosen boundary.
struct MockOwnerFixture {
    controller: Arc<SessionController>,
    session: String,
    sink: MessageSender,
    reader: tokio::task::JoinHandle<Result<()>>,
    /// Holds a writing child in repository admission until the scenario releases it.
    reservation: Option<crate::workspace_lock::RepositoryReservation>,
    // Declared last: fields drop in order, and Windows cannot delete files still open.
    root: tempfile::TempDir,
}

impl MockOwnerFixture {
    /// Start an owner on the mock provider with the agent tools enabled.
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
        Self::attach(root, controller).await
    }

    /// Connect a mock owner to the same input and publication channels as an editor.
    async fn attach(root: tempfile::TempDir, controller: Arc<SessionController>) -> Result<Self> {
        let session = controller.observer.session_id().to_owned();
        controller.agent_coordinator.set_enabled(true);
        let (sink, mut output) = forge_protocol::outbound::channel();
        let reader = tokio::spawn(async move {
            while output.recv().await?.is_some() {}
            Ok::<_, anyhow::Error>(())
        });
        controller.attach_agents(&sink).await?;
        controller.attach_input(&sink).await?;
        Ok(Self {
            controller,
            session,
            sink,
            reader,
            reservation: None,
            root,
        })
    }

    fn control(&self) -> Result<crate::provider::mock_response::MockResponseControl> {
        self.controller
            .provider_handle()
            .mock_response_control()
            .context("mock control")
    }

    /// Queue one user prompt, as the editor's composer does.
    fn submit(&self, text: &str) -> Result<()> {
        self.submit_with_attachments(text, Vec::new())
    }

    fn submit_with_attachments(
        &self,
        text: &str,
        attachments: Vec<crate::attachment::AttachmentSelection>,
    ) -> Result<()> {
        use crate::input::{InputAction, InputIntent, InputMessage, InputOperation};
        self.controller
            .coordinator
            .submissions
            .apply(InputOperation {
                id: "submit-prompt".into(),
                control_revision: 0,
                after_control: None,
                action: InputAction::Submit {
                    message: Box::new(InputMessage::queued(crate::input::InputDraft {
                        id: "prompt".into(),
                        text: text.into(),
                        purpose: crate::input::InputPurpose::User,
                        attachments: attachments
                            .into_iter()
                            .map(|attachment| json!(attachment))
                            .collect(),
                        config: None,
                        intent: InputIntent::Auto,
                    })),
                },
            })?;
        Ok(())
    }

    /// Delegate one child, then wait until the parent's turn has settled and released execution.
    async fn wait_until_parent_releases_turn(&mut self) -> Result<()> {
        use crate::provider::mock_response::MockResponseCommand;
        use forge_provider_api::testing::{
            TestInputAcceptance, TestMessageContent, TestPromptScript, TestPromptStep,
            TestPromptTerminal,
        };
        // Retain an exclusive repository operation while the child awaits launch.
        self.reservation = Some(crate::workspace_lock::RepositoryReservation::acquire(
            &self.controller.data_root,
            self.root.path(),
            crate::workspace_lock::RepositoryAccess::Write,
        )?);
        self.control()?
            .dispatch(
                &self.session,
                MockResponseCommand::Script {
                    script: TestPromptScript {
                        acceptance: TestInputAcceptance::BeforeResponse,
                        steps: vec![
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
                    },
                },
            )
            .await?;
        self.submit("Delegate an inspection")?;
        loop {
            let exchanges = self.exchanges()?;
            if let Some(exchange) = exchanges.first() {
                ensure!(
                    !exchange.is_finished(),
                    "parent settled before waiting for its child: {}",
                    exchange_summary(exchange)
                );
            }
            if let Some(exchange) = exchanges.first()
                && self.controller.agent_coordinator.active_count() == 1
                && self.controller.broker.lock().await.waiting_exchange_id()
                    == Some(exchange.id.as_str())
            {
                return Ok(());
            }
            tokio::task::yield_now().await;
        }
    }

    /// Submit a prompt and wait until the provider holds its running turn.
    async fn hold_running_turn(&self) -> Result<()> {
        use crate::provider::mock_response::MockResponseCommand;
        let control = self.control()?;
        let hold = control
            .dispatch(
                &self.session,
                MockResponseCommand::Hold {
                    mode: None,
                    any_session: false,
                },
            )
            .await?;
        self.submit("Inspect the sources")?;
        control
            .dispatch(
                &self.session,
                MockResponseCommand::Wait {
                    id: hold["id"].as_str().context("hold identity")?.into(),
                },
            )
            .await?;
        Ok(())
    }

    /// Read the session's exchanges from durable history.
    fn exchanges(&self) -> Result<Vec<crate::exchange::Exchange>> {
        SqliteStore::read_only(&self.controller.data_root)?.list_exchange(&self.session)
    }

    /// Read flushed command stages to distinguish host commit from native reconciliation.
    fn trace(&self) -> Result<String> {
        self.controller.trace.flush()?;
        let path = self.controller.trace.session_status(&self.session).path;
        Ok(std::fs::read_to_string(path)?)
    }

    /// Stop the owner as the editor's exit does, then reopen the session's history.
    async fn exit_and_reopen(self) -> Result<Vec<crate::exchange::Exchange>> {
        self.controller.finish_exchange_owner().await?;
        self.reopen_history()
    }

    fn reopen_history(mut self) -> Result<Vec<crate::exchange::Exchange>> {
        self.reservation.take();
        let data_root = self.controller.data_root.clone();
        let session = self.session.clone();
        drop(self.sink);
        self.reader.abort();
        drop(self.controller);
        let mut store = SqliteStore::open(&data_root)?;
        store.lock_session(&session, "replacement")?;
        store.interrupt_detached_execution(&session)?;
        let exchanges = store.list_exchange(&session)?;
        drop(store);
        drop(self.root);
        Ok(exchanges)
    }

    /// Release the held child and stop the owner.
    async fn finish(mut self) -> Result<()> {
        self.reservation.take();
        self.controller.finish_exchange_owner().await?;
        drop(self.sink);
        self.reader.abort();
        Ok(())
    }
}

/// Describe an exchange's state, finalization error, and turn states for a failed assertion.
fn exchange_summary(exchange: &crate::exchange::Exchange) -> String {
    format!(
        "{:?}: {:?} {:?}",
        exchange.state(),
        exchange.finalization_error,
        exchange
            .turn
            .iter()
            .map(|turn| format!("{:?}", turn.state()))
            .collect::<Vec<_>>()
    )
}

/// Stop can end task creation before it obtains compatibility control.
#[tokio::test]
async fn stop_revokes_task_creation_while_control_is_held() -> Result<()> {
    use crate::exchange::{
        command::{
            Command, CommandFailure, CommandId, CommandRequest, InputControl, NewGoal, TaskCommand,
            TaskCommandFailure,
        },
        journal::CommandState,
    };

    let fixture = MockOwnerFixture::start("stop-task-preparation").await?;
    let gate = fixture
        .controller
        .coordinator
        .control
        .clone()
        .acquire_owned()
        .await?;
    let operation = CommandId::new("waiting-goal")?;
    let request = CommandRequest {
        id: operation.clone(),
        command: Command::Task(TaskCommand::StartGoal(NewGoal::new("The new goal".into())?)),
        input_control: InputControl::AtExecution,
    };
    let controller = fixture.controller.clone();
    let sink = fixture.sink.clone();
    let creation = tokio::spawn(async move {
        controller
            .exchange_owner
            .execute_identified(request, sink)
            .await
    });
    loop {
        let record = fixture
            .controller
            .exchange_owner
            .command_status(operation.clone())
            .await?;
        if record.is_some_and(|record| matches!(record.state, CommandState::Active { .. })) {
            break;
        }
        tokio::task::yield_now().await;
    }
    super::super::cancellation::apply(
        &fixture.controller,
        &Request {
            id: 2,
            method: "session.active.turn.cancel".into(),
            params: json!({"operation_id":"stop-waiting-goal","foreground_id":null}),
        },
        &fixture.sink,
    )
    .await?;
    assert!(creation.await?.is_err());
    let receipt = fixture
        .controller
        .exchange_owner
        .command_status(operation)
        .await?
        .context("missing goal command receipt")?;
    assert!(matches!(
        receipt.completion(),
        Some(Err(CommandFailure::Task(
            TaskCommandFailure::PreparationStopped
        )))
    ));
    assert!(fixture.controller.task_controller.current()?.is_none());
    assert!(fixture.exchanges()?.is_empty());
    drop(gate);
    fixture.finish().await
}

/// An idle write toggle commits without running native configuration.
#[tokio::test]
async fn idle_write_scope_skips_native_configuration() -> Result<()> {
    let fixture = MockOwnerFixture::start("idle-write-scope").await?;
    fixture
        .controller
        .trace
        .configure_default(forge_trace::LogLevel::Trace)?;
    fixture.controller.start_provider(&fixture.sink).await;
    let command = write_scope_command("idle-write-toggle")?;
    fixture
        .controller
        .exchange_owner
        .execute_identified(command, fixture.sink.clone())
        .await?;
    assert_eq!(
        fixture
            .controller
            .observer
            .snapshot()?
            .session
            .access
            .write_access,
        crate::session::WriteScope::Off,
    );
    for change in ["enable-workspace", "toggle-off-again", "enable-again"] {
        fixture
            .controller
            .exchange_owner
            .execute_identified(write_scope_command(change)?, fixture.sink.clone())
            .await?;
    }
    let mut session = fixture.controller.observer.snapshot()?.session;
    assert_eq!(
        session.access.write_access,
        crate::session::WriteScope::Workspace
    );
    let identity = session.provider_session_id.clone();
    for write_access in [
        crate::session::WriteScope::Full,
        crate::session::WriteScope::Workspace,
    ] {
        session.access.write_access = write_access;
        let mut settings = crate::settings::SettingsStore::open(&fixture.controller.data_root)?;
        let snapshot = settings.get(&session.workspace, &session.id, &session.provider)?;
        let revision = settings.update(
            snapshot.revision,
            crate::settings::SettingScope::Session,
            &session.workspace,
            &session.id,
            &crate::settings::PortableSettings {
                access: Some(session.access.clone()),
                ..snapshot.desired
            },
        )?;
        let command = super::super::native_settings::decode_command(&Request {
            id: 2,
            method: "session.active.configure".into(),
            params: json!({"settings_revision":revision,"setting_fields":["access"]}),
        })?;
        fixture
            .controller
            .exchange_owner
            .execute_identified(command, fixture.sink.clone())
            .await?;
        let committed = fixture.controller.observer.snapshot()?.session;
        assert_eq!(committed.access.write_access, write_access);
        assert_eq!(committed.provider_session_id, identity);
    }
    let trace = fixture.trace()?;
    assert!(!trace.contains("settings_reconcile_completed"), "{trace}");
    assert!(!trace.contains("model.requested"), "{trace}");
    assert!(fixture.exchanges()?.is_empty());
    session.access.read_access = crate::session::DirectoryScope::Workspace;
    session.access.write_access = crate::session::WriteScope::Off;
    let mixed = super::super::native_settings::decode_command(&Request {
        id: 3,
        method: "session.active.configure".into(),
        params: json!({"access":session.access}),
    })?;
    fixture
        .controller
        .exchange_owner
        .execute_identified(mixed, fixture.sink.clone())
        .await?;
    assert!(fixture.trace()?.contains("settings_reconcile_completed"));
    fixture.finish().await
}

fn write_scope_command(operation_id: &str) -> Result<crate::exchange::command::CommandRequest> {
    super::super::native_permission::decode_command(&Request {
        id: 1,
        method: "session.active.permission.set".into(),
        params: json!({"operation_id":operation_id,"change":{"kind":"toggle_write_enabled"}}),
    })
}

/// Complete the write-scope change and replacement while an independent check is still running.
#[tokio::test]
async fn write_scope_restart_does_not_wait_for_check_collection() -> Result<()> {
    let root = tempfile::tempdir()?;
    crate::checks::configure_fixture(root.path());
    let broker = HarnessBroker::initialize(
        forge_provider_fixtures::catalog(),
        serde_json::from_value(json!({
            "workspace":root.path(),"data_root":root.path().join("data"),"client_id":"write-scope-check",
            "provider":{"kind":"mock","command":[]},
        }))?,
    )?;
    let (checks, finish_check) = crate::checks::owner::test_support::held_worker(broker.checks());
    let controller = SessionController::with_check_runs(broker, checks).await?;
    let fixture = MockOwnerFixture::attach(root, controller).await?;
    fixture
        .controller
        .trace
        .configure_default(forge_trace::LogLevel::Trace)?;
    fixture.hold_running_turn().await?;

    let change = tokio::time::timeout(
        Duration::from_secs(2),
        fixture.controller.exchange_owner.execute_identified(
            write_scope_command("write-scope-while-check-runs")?,
            fixture.sink.clone(),
        ),
    )
    .await;
    let write_access = fixture
        .controller
        .observer
        .snapshot()?
        .session
        .access
        .write_access;
    let replay_accepted = fixture.trace()?.contains("write_scope_replay_accepted");
    assert!(
        finish_check.send(()).is_ok(),
        "the check stopped before collection"
    );
    fixture.finish().await?;

    use crate::exchange::command::{CommandOutcome, ConfigurationOutcome, InvocationDisposition};
    assert!(matches!(
        change
            .context("the write-scope restart waited for the independent check")??
            .outcome,
        CommandOutcome::Configured(ConfigurationOutcome::ExecutionPolicy {
            disposition: InvocationDisposition::COMMITTED,
        })
    ));
    assert_eq!(write_access, crate::session::WriteScope::Off);
    assert!(
        replay_accepted,
        "the provider did not accept the replacement"
    );
    Ok(())
}

/// Preserve a completed write and its input when the active exchange restarts on the same binding.
#[tokio::test]
async fn active_write_scope_preserves_tools_and_replays_on_the_same_binding() -> Result<()> {
    use crate::provider::mock_response::MockResponseCommand;
    use forge_buffer::{
        identity::{DocumentId, ViewId},
        width::WidthProfile,
    };
    use forge_provider_api::testing::{
        TestHoldId, TestMessageContent, TestPromptScript, TestPromptStep, TestPromptTerminal,
        TestToolEvent,
    };

    let fixture = MockOwnerFixture::start("active-write-scope").await?;
    fixture
        .controller
        .trace
        .configure_default(forge_trace::LogLevel::Trace)?;
    let control = fixture.control()?;
    let document = DocumentId("write-scope-restart".into());
    fixture.controller.presentation.lock().unwrap().open(
        document.clone(),
        ViewId("transcript".into()),
        WidthProfile::default(),
    )?;
    let old_reply_is_response = || -> Result<bool> {
        let snapshot = fixture
            .controller
            .presentation
            .lock()
            .unwrap()
            .snapshot(&document)?;
        Ok(snapshot.block.iter().any(|block| {
            block
                .metadata
                .layout
                .as_ref()
                .and_then(|layout| layout.marker.as_ref())
                .is_some_and(|marker| marker.capture == "ForgeHarnessResponse")
                && block
                    .text
                    .rows()
                    .any(|row| row.contains("Reply from the replaced turn"))
        }))
    };
    let written = fixture.root.path().join("written.txt");
    let path = written.to_string_lossy().into_owned();
    let tool = forge_provider_api::ItemId::new("in-flight")?;
    control
        .dispatch(
            &fixture.session,
            MockResponseCommand::Script {
                script: TestPromptScript {
                    acceptance: Default::default(),
                    steps: vec![
                        TestPromptStep::FileWrite {
                            path: path.clone(),
                            text: "first".into(),
                        },
                        TestPromptStep::ToolEvent {
                            id: tool.clone(),
                            event: TestToolEvent::Announced {
                                descriptor: forge_provider_api::ToolDescriptor {
                                    name: "fixture_tool".into(),
                                    title: "Approved operation".into(),
                                    semantics: Default::default(),
                                    arguments: forge_provider_api::InspectableArguments::new(
                                        json!({}),
                                    ),
                                },
                            },
                        },
                        TestPromptStep::ToolEvent {
                            id: tool.clone(),
                            event: TestToolEvent::ExecutionStarted,
                        },
                        TestPromptStep::Message {
                            content: TestMessageContent::Response,
                            text: "Reply from the replaced turn".into(),
                        },
                        TestPromptStep::Barrier {
                            id: TestHoldId::new("while-tool-runs")?,
                        },
                        TestPromptStep::ToolEvent {
                            id: tool.clone(),
                            event: TestToolEvent::Completed {
                                outcome: forge_provider_api::ToolOutcome::Succeeded,
                            },
                        },
                        TestPromptStep::Barrier {
                            id: TestHoldId::new("after-tool")?,
                        },
                    ],
                    terminal: TestPromptTerminal::Completed,
                },
            },
        )
        .await?;
    let attachment = fixture.root.path().join("input.txt");
    std::fs::write(&attachment, "attached evidence")?;
    let attachment = attachment.clone();
    let retained = crate::attachment::resolve_selections(
        &fixture.controller.data_root,
        vec![attachment.clone()],
    )?;
    let [retained] = retained.as_slice() else {
        anyhow::bail!("the original prompt must resolve one retained attachment");
    };
    let expected_attachment = crate::attachment::prepare(
        retained,
        forge_provider_api::input::ImageAttachmentDelivery::SourcePath,
    )?;
    let original = "Keep my original request".to_owned();
    fixture.submit_with_attachments(&original, vec![attachment])?;
    control
        .dispatch(
            &fixture.session,
            MockResponseCommand::Wait {
                id: "while-tool-runs".into(),
            },
        )
        .await?;
    // The adapter barrier follows enqueueing. Wait for the owning turn to apply the start.
    let address = loop {
        if let Some(exchange) = fixture.exchanges()?.first()
            && let Some(turn) = exchange.turn.first()
            && exchange.tools_for_turn(turn.id()).any(|call| {
                call.id == tool.as_str()
                    && call.started_at_ms.is_some()
                    && call.state() == crate::turn::ToolState::Running
            })
        {
            break turn.provider().clone();
        }
        tokio::task::yield_now().await;
    };
    let watchdog = fixture
        .controller
        .observer
        .session_events()
        .tool_watchdog(&address.scope)?
        .context("running turn has no tool watchdog")?;
    while !old_reply_is_response()? {
        tokio::task::yield_now().await;
    }
    control
        .dispatch(
            &fixture.session,
            MockResponseCommand::Script {
                script: TestPromptScript {
                    acceptance: Default::default(),
                    steps: vec![TestPromptStep::Barrier {
                        id: TestHoldId::new("replacement-admitted")?,
                    }],
                    terminal: TestPromptTerminal::Completed,
                },
            },
        )
        .await?;
    let mut change = Box::pin(fixture.controller.exchange_owner.execute_identified(
        write_scope_command("active-write-toggle")?,
        fixture.sink.clone(),
    ));
    loop {
        if let std::task::Poll::Ready(result) = futures_util::poll!(change.as_mut()) {
            anyhow::bail!("policy finished before the admitted tool settled: {result:?}");
        }
        if watchdog
            .permission_call(
                &address.scope,
                &forge_provider_api::permissions::PermissionSubject::Unattached,
            )?
            .is_none()
        {
            break;
        }
        tokio::task::yield_now().await;
    }
    assert_eq!(
        fixture
            .controller
            .observer
            .snapshot()?
            .session
            .access
            .write_access,
        crate::session::WriteScope::Workspace
    );
    control
        .dispatch(
            &fixture.session,
            MockResponseCommand::Release {
                id: "while-tool-runs".into(),
            },
        )
        .await?;
    let pending = control
        .dispatch(
            &fixture.session,
            MockResponseCommand::Wait {
                id: "replacement-admitted".into(),
            },
        )
        .await
        .context("the write-scope replacement did not reach the provider")?;
    let prompt = pending["prompt"].as_str().context("replacement prompt")?;
    assert!(
        prompt.contains(&original) && prompt.contains(&expected_attachment.context),
        "{prompt}"
    );
    assert_eq!(
        std::fs::read_to_string(expected_attachment.path)?,
        "attached evidence"
    );
    change.await?;
    assert!(!old_reply_is_response()?);
    control
        .dispatch(
            &fixture.session,
            MockResponseCommand::Release {
                id: "replacement-admitted".into(),
            },
        )
        .await?;
    super::owner_transition::settle_exchanges(&fixture.controller, &fixture.session, 1).await?;
    let exchanges = fixture.exchanges()?;
    assert_eq!(exchanges.len(), 1);
    let exchange = &exchanges[0];
    assert_eq!(exchange.prompt, original);
    assert!(exchange.response().is_none());
    let response_stream: Option<String> =
        crate::storage::test::raw_connection(&fixture.controller.data_root)?.query_row(
            "SELECT response_stream_id FROM exchange_summary WHERE exchange_id = ?1",
            [&exchange.id],
            |row| row.get(0),
        )?;
    assert!(response_stream.is_none());
    assert!(
        exchange.turn[0]
            .messages()
            .iter()
            .any(|message| message.text() == "Reply from the replaced turn")
    );
    assert_eq!(
        exchange
            .turn
            .iter()
            .map(crate::turn::Turn::access_label)
            .collect::<Vec<_>>(),
        [Some("rxw"), Some("rx")]
    );
    assert!(
        exchange
            .tools()
            .any(|(_, tool)| tool.state() == crate::turn::ToolState::Completed)
    );
    assert_eq!(std::fs::read_to_string(written)?, "first");
    let input = fixture
        .controller
        .submission_store
        .latest_input(&fixture.session, "prompt")?
        .context("original accepted input did not retain its attachment")?;
    assert_eq!(input.attachments().len(), 1);
    let trace = fixture.trace()?;
    let mut bindings = Vec::new();
    for line in trace.lines() {
        let event: serde_json::Value = serde_json::from_str(line)?;
        if event["event"] == "exchange.dispatch.confirmed" {
            bindings.push(
                event["payload"]["binding_id"]
                    .as_str()
                    .context("dispatch confirmation has no native binding")?
                    .to_owned(),
            );
        }
    }
    let [original_binding, replacement_binding] = bindings.as_slice() else {
        anyhow::bail!("expected two confirmed native dispatches, got {bindings:?}");
    };
    assert_eq!(replacement_binding, original_binding);
    assert!(trace.contains("write_scope_replay_accepted"), "{trace}");
    assert!(!trace.contains("settings_reconcile_completed"), "{trace}");
    assert!(!trace.contains("\"operation\":\"thread_close\""), "{trace}");
    fixture.finish().await
}

/// Keep the committed policy and report the rejected replacement separately.
#[tokio::test]
async fn write_scope_reports_a_replay_rejected_before_dispatch() -> Result<()> {
    use crate::provider::mock_response::MockResponseCommand;
    use forge_provider_api::testing::{TestPromptScript, TestPromptTerminal};

    let fixture = MockOwnerFixture::start("write-scope-replay-rejected").await?;
    fixture
        .controller
        .trace
        .configure_default(forge_trace::LogLevel::Trace)?;
    fixture.hold_running_turn().await?;
    fixture
        .control()?
        .dispatch(
            &fixture.session,
            MockResponseCommand::Script {
                script: TestPromptScript {
                    acceptance: Default::default(),
                    steps: Vec::new(),
                    terminal: TestPromptTerminal::RejectedBeforeDispatch(
                        forge_provider_api::ProviderFailureKind::Rejected,
                    ),
                },
            },
        )
        .await?;
    let result = tokio::time::timeout(
        Duration::from_secs(2),
        fixture
            .controller
            .exchange_owner
            .execute_identified(write_scope_command("reject-replay")?, fixture.sink.clone()),
    )
    .await
    .with_context(|| fixture.trace().unwrap_or_default())?;
    assert!(result?.outcome.configuration_resume_failed());
    assert_eq!(
        fixture
            .controller
            .observer
            .snapshot()?
            .session
            .access
            .write_access,
        crate::session::WriteScope::Off
    );
    tokio::time::timeout(
        Duration::from_secs(2),
        super::owner_transition::settle_exchanges(&fixture.controller, &fixture.session, 1),
    )
    .await
    .with_context(|| fixture.trace().unwrap_or_default())??;
    assert_eq!(fixture.exchanges()?[0].turn.len(), 1);
    fixture.finish().await
}

/// Capture permissions when a queued input leaves the pause, using the scope committed meanwhile.
#[tokio::test]
async fn queued_input_records_write_scope_at_dispatch() -> Result<()> {
    let fixture = MockOwnerFixture::start("queued-write-scope").await?;
    let queue = &fixture.controller.coordinator.submissions;
    queue.suspend(true, None)?;
    fixture.submit("Queued before the write change")?;
    assert!(queue.snapshot()?.suspended);
    fixture
        .controller
        .exchange_owner
        .execute_identified(
            write_scope_command("before-dispatch")?,
            fixture.sink.clone(),
        )
        .await?;
    assert!(fixture.exchanges()?.is_empty());
    queue.suspend(false, None)?;
    super::owner_transition::settle_exchanges(&fixture.controller, &fixture.session, 1).await?;
    let exchanges = fixture.exchanges()?;
    assert_eq!(exchanges[0].turn[0].access_label(), Some("rx"));
    fixture.finish().await
}

/// A rolled-back storage commit cannot publish a new access limit or dispatch a replacement.
#[tokio::test]
async fn write_scope_leaves_old_policy_on_commit_failure() -> Result<()> {
    let fixture = MockOwnerFixture::start("write-scope-commit-failure").await?;
    fixture
        .controller
        .trace
        .configure_default(forge_trace::LogLevel::Trace)?;
    {
        let broker = fixture.controller.broker.lock().await;
        crate::broker::test::execute_owner_fixture_sql(
            &broker,
            "CREATE TEMP TRIGGER reject_write_scope
             BEFORE UPDATE OF configuration_operation_json ON session
             WHEN OLD.configuration_operation_json IS NULL AND NEW.configuration_operation_json IS NOT NULL
             BEGIN SELECT RAISE(ABORT,'mock configuration commit failure'); END;",
        )?;
    }
    fixture.hold_running_turn().await?;
    tokio::time::timeout(Duration::from_secs(3), async {
        loop {
            if fixture
                .exchanges()?
                .first()
                .is_some_and(|exchange| exchange.turn.len() == 1)
            {
                return Ok::<_, anyhow::Error>(());
            }
            tokio::task::yield_now().await;
        }
    })
    .await
    .context("mock did not commit the held native start")??;
    let result = tokio::time::timeout(
        Duration::from_secs(3),
        fixture.controller.exchange_owner.execute_identified(
            write_scope_command("reject-write-scope")?,
            fixture.sink.clone(),
        ),
    )
    .await
    .with_context(|| {
        format!(
            "write-scope acknowledgement was lost
{}",
            fixture.trace().unwrap_or_default()
        )
    })?;
    assert!(result.is_err(), "{result:?}");
    assert_eq!(
        fixture
            .controller
            .observer
            .snapshot()?
            .session
            .access
            .write_access,
        crate::session::WriteScope::Workspace
    );
    assert_eq!(fixture.exchanges()?[0].turn.len(), 1);
    // A rolled-back owner command fences normal intake. Use the replacement owner's cleanup
    // path, which releases that failed generation without another domain commit.
    tokio::time::timeout(Duration::from_secs(2), async {
        fixture.control()?.cancel_session(&fixture.session).await?;
        fixture.controller.stop_failed_owner().await?;
        fixture.finish().await
    })
    .await
    .context("could not retire the failed write-scope owner")?
}

/// Changing models interrupts native compaction and removes it from the transcript.
#[tokio::test]
async fn interrupted_native_compaction_leaves_no_transcript_row() -> Result<()> {
    use crate::provider::mock_response::MockResponseCommand;
    use forge_provider_api::testing::{
        TestHoldId, TestPromptScript, TestPromptStep, TestPromptTerminal,
    };

    let fixture = MockOwnerFixture::start("model-during-compaction").await?;
    let control = fixture.control()?;
    let barrier = TestHoldId::new("during-native-compaction")?;
    control
        .dispatch(
            &fixture.session,
            MockResponseCommand::Script {
                script: TestPromptScript {
                    acceptance: Default::default(),
                    steps: vec![
                        TestPromptStep::CompactionStarted {
                            id: "native-compaction".into(),
                        },
                        TestPromptStep::Barrier {
                            id: barrier.clone(),
                        },
                    ],
                    terminal: TestPromptTerminal::Completed,
                },
            },
        )
        .await?;
    fixture.submit("Keep working after changing models")?;
    control
        .dispatch(
            &fixture.session,
            MockResponseCommand::Wait {
                id: barrier.as_str().into(),
            },
        )
        .await?;
    while !matches!(
        fixture.controller.observer.snapshot()?.status,
        crate::session::state_machine::SessionPhase::Compacting { .. }
    ) {
        tokio::task::yield_now().await;
    }

    let settings = super::super::native_settings::decode_command(&Request {
        id: 1,
        method: "session.active.configure".into(),
        params: json!({"operation_id":"switch-during-compaction","model":"mock-alternate"}),
    })?;
    fixture
        .controller
        .exchange_owner
        .execute_identified(settings, fixture.sink.clone())
        .await
        .map_err(|error| anyhow::anyhow!("{error}"))?;
    super::owner_transition::settle_exchanges(&fixture.controller, &fixture.session, 1).await?;
    let exchanges = fixture.exchanges()?;
    let exchange = exchanges.first().context("the restart lost its exchange")?;
    assert_eq!(exchange.turn.len(), 2);
    let text = super::compaction::expanded_text(exchange)?;
    assert!(!text.contains("Context compaction"), "{text}");
    let cancelled = exchange
        .compactions()
        .next()
        .context("compaction history was lost")?;
    assert_eq!(cancelled.id, "native-compaction");
    assert_eq!(
        cancelled.state,
        crate::provider::CompactionState::Unconfirmed
    );
    assert_eq!(
        cancelled
            .result
            .error
            .map(forge_provider_api::ProviderFailure::kind),
        Some(forge_provider_api::ProviderFailureKind::Cancelled)
    );
    fixture.finish().await
}

/// A settings change waiting for a native interrupt cannot occupy the lane ahead of Stop.
///
/// The provider never answers the interrupt, and the paused clock runs the Stop's interrupt
/// deadline out at once.
#[tokio::test(start_paused = true)]
async fn stop_supersedes_a_settings_change_collecting_the_foreground() -> Result<()> {
    let settings = super::super::native_settings::decode_command(&Request {
        id: 1,
        method: "session.active.configure".into(),
        params: json!({"operation_id":"collect-to-configure","effort":"high"}),
    })?;
    stop_during_settings_collection(settings).await
}

/// An explicit Stop supersedes a write-only restart before it changes the committed scope.
#[tokio::test(start_paused = true)]
async fn stop_supersedes_write_scope_collection_before_replay() -> Result<()> {
    stop_during_settings_collection(write_scope_command("collect-to-toggle-writes")?).await
}

async fn stop_during_settings_collection(
    settings: crate::exchange::command::CommandRequest,
) -> Result<()> {
    use crate::provider::mock_response::MockResponseCommand;

    let fixture = MockOwnerFixture::start("stop-settings-collection").await?;
    fixture.hold_running_turn().await?;
    let exchange_id = fixture
        .exchanges()?
        .last()
        .context("active exchange")?
        .id
        .clone();
    let presentation = fixture.controller.broker.lock().await.presentation();
    fixture
        .control()?
        .dispatch(&fixture.session, MockResponseCommand::HoldInterrupt)
        .await?;
    let controller = fixture.controller.clone();
    let sink = fixture.sink.clone();
    let change = tokio::spawn(async move {
        controller
            .exchange_owner
            .execute_identified(settings, sink)
            .await
    });
    loop {
        if presentation
            .lock()
            .expect("presentation lock")
            .resident_exchange(&exchange_id)
            .is_some_and(|exchange| exchange.collection.is_some())
        {
            break;
        }
        tokio::task::yield_now().await;
    }
    super::super::cancellation::apply(
        &fixture.controller,
        &Request {
            id: 2,
            method: "session.active.turn.cancel".into(),
            params: json!({"operation_id":"stop-held-settings"}),
        },
        &fixture.sink,
    )
    .await?;
    assert!(change.await?.is_err());
    let exchanges = fixture.exchanges()?;
    assert_eq!(
        exchanges[0].state(),
        crate::exchange::ExchangeState::Cancelled
    );
    assert_eq!(exchanges[0].turn.len(), 1);
    assert_eq!(
        fixture
            .controller
            .observer
            .snapshot()?
            .session
            .access
            .write_access,
        crate::session::WriteScope::Workspace,
    );
    fixture.finish().await
}

/// A cancel that arrives while the parent waits for its children settles the exchange cancelled.
///
/// The parent's own turn had already completed, so the cancel woke its parked result while the
/// children still ran: finalization then failed on the unsettled delegation tree, or, once the
/// children had settled, recorded the completed result and the exchange read as complete.
#[tokio::test]
async fn cancel_while_the_parent_waits_for_children_settles_cancelled() -> Result<()> {
    use crate::exchange::command::{
        CancelExchangeRequest, CancellationOutcome, Command, CommandId, CommandOutcome,
        CommandRequest, InputControl,
    };

    let mut fixture = MockOwnerFixture::start("wait-cancel").await?;
    fixture.wait_until_parent_releases_turn().await?;
    let parent_id = fixture
        .exchanges()?
        .first()
        .context("parked parent")?
        .id
        .clone();
    let cancelled = tokio::time::timeout(
        Duration::from_secs(3),
        fixture.controller.exchange_owner.execute_identified(
            CommandRequest {
                id: CommandId::new("wait-cancel")?,
                command: Command::CancelExchange(CancelExchangeRequest::default()),
                input_control: InputControl::default(),
            },
            fixture.sink.clone(),
        ),
    )
    .await
    .context("Stop did not acknowledge while the parent was parked")??;
    assert!(
        matches!(
            cancelled.outcome,
            CommandOutcome::Cancelled(CancellationOutcome::Cancelled { ref exchange })
                if exchange.as_str() == parent_id
        ),
        "{:?}",
        cancelled.outcome
    );
    let presentation = fixture.controller.broker.lock().await.presentation();
    let state = presentation
        .lock()
        .expect("presentation lock")
        .resident_exchange(&parent_id)
        .map(|exchange| (exchange.state(), exchange.collection));
    let state = match state {
        Some(state) => state,
        None => fixture
            .exchanges()?
            .into_iter()
            .find(|exchange| exchange.id == parent_id && exchange.is_finished())
            .map(|exchange| (exchange.state(), exchange.collection))
            .context("acknowledged parent Stop lost its presentation before closing")?,
    };
    assert_eq!(state, (crate::exchange::ExchangeState::Cancelled, None));
    assert_eq!(
        fixture.controller.observer.client_snapshot()?.status,
        crate::session::state_machine::SessionPhase::Idle,
    );
    tokio::time::timeout(
        Duration::from_secs(3),
        super::owner_transition::settle_exchanges(&fixture.controller, &fixture.session, 1),
    )
    .await
    .with_context(|| format!(
        "Stop committed but did not release the conversation. Children: {}, input: {:?}, execution permits: {}",
        fixture.controller.agent_coordinator.active_count(),
        fixture.controller.coordinator.submissions.snapshot(),
        fixture.controller.coordinator.execution.available_permits()
    ))??;
    let exchanges = fixture.exchanges()?;
    ensure!(
        exchanges[0].id == parent_id
            && exchanges[0].state() == crate::exchange::ExchangeState::Cancelled,
        "the interrupted parent settled {}",
        exchange_summary(&exchanges[0])
    );
    tokio::time::timeout(Duration::from_secs(3), fixture.finish())
        .await
        .context("Host did not close after stopping the parked parent")?
}

/// Turning the agent tools off while a child runs applies the setting at once and stops nothing.
///
/// The toggle changes the root's tool set, which the provider receives when a turn starts. A
/// restart of the parked parent finalized it over its running child and failed the exchange on
/// the descendant guard, so the change waits for the next turn start and the child's result
/// still continues the parent.
#[tokio::test]
async fn agent_tools_off_while_a_child_runs_keeps_the_exchange_running() -> Result<()> {
    let mut fixture = MockOwnerFixture::start("tools-off").await?;
    fixture.wait_until_parent_releases_turn().await?;
    let command = super::super::native_settings::decode_command(&Request {
        id: 1,
        method: "session.active.configure".into(),
        params: json!({"subagent_tools":false}),
    })?;
    fixture
        .controller
        .exchange_owner
        .execute_identified(command, fixture.sink.clone())
        .await
        .context("the agent tools toggle failed")?;
    ensure!(
        !fixture.controller.agent_coordinator.enabled(),
        "the agent tools stayed enabled after the toggle completed"
    );
    ensure!(
        fixture.controller.agent_coordinator.active_count() == 1,
        "the toggle stopped the running child"
    );
    fixture.reservation.take();
    super::owner_transition::settle_exchanges(&fixture.controller, &fixture.session, 1).await?;
    let exchanges = fixture.exchanges()?;
    ensure!(
        exchanges[0].state() == crate::exchange::ExchangeState::Complete
            && exchanges[0].turn.len() == 2,
        "the parent did not continue with its child's result: {}",
        exchange_summary(&exchanges[0])
    );
    fixture.finish().await
}

/// A reasoning change while the parent waits for its children leaves the children running.
///
/// The parent's own turn had already completed and parked for its children. Restarting it then
/// would finalize the parent over an unsettled delegation tree, and an earlier fix cancelled the
/// children to avoid that. A settings change never stops a running child, so the change waits
/// until the parent's turn ends and commits the setting without cancelling the child.
#[tokio::test]
async fn reasoning_change_while_the_parent_waits_for_children_keeps_them_running() -> Result<()> {
    let mut fixture = MockOwnerFixture::start("wait-configure").await?;
    fixture.wait_until_parent_releases_turn().await?;
    let command = super::super::native_settings::decode_command(&Request {
        id: 1,
        method: "session.active.configure".into(),
        params: json!({"effort":"high"}),
    })?;
    let configuring = {
        let controller = fixture.controller.clone();
        let sink = fixture.sink.clone();
        tokio::spawn(async move {
            controller
                .exchange_owner
                .execute_identified(command, sink)
                .await
        })
    };
    for _ in 0..64 {
        tokio::task::yield_now().await;
    }
    ensure!(
        fixture.controller.agent_coordinator.active_count() == 1,
        "the reasoning change stopped the running child"
    );
    fixture.reservation.take();
    tokio::time::timeout(Duration::from_secs(30), configuring)
        .await
        .context("the reasoning change never applied after the child finished")??
        .context("the reasoning change failed")?;
    super::owner_transition::settle_exchanges(&fixture.controller, &fixture.session, 1).await?;
    let effort = fixture
        .controller
        .broker
        .lock()
        .await
        .snapshot()?
        .session
        .effort;
    ensure!(
        effort == "high",
        "the reasoning change was lost: {effort:?}"
    );
    let exchanges = fixture.exchanges()?;
    ensure!(
        exchanges[0].state() == crate::exchange::ExchangeState::Complete,
        "the parent did not complete: {}",
        exchange_summary(&exchanges[0])
    );
    let children =
        SqliteStore::read_only(&fixture.controller.data_root)?.list_agent_task(&fixture.session)?;
    ensure!(
        children.len() == 1 && children[0].parent_reported && children[0].cancelled_by.is_none(),
        "the child was cancelled or its report never reached the parent"
    );
    ensure!(
        exchanges[0].collection.is_none(),
        "the restarted parent kept the stop label {:?}",
        exchanges[0].collection
    );
    fixture.finish().await
}

/// Keep a queued prompt when shutdown wins before preparation can publish a foreground.
#[tokio::test]
async fn exit_during_input_preparation_keeps_the_unsent_prompt_queued() -> Result<()> {
    let fixture = MockOwnerFixture::start("exit-preparation").await?;
    let generation = fixture.controller.provider_lane.write().await;
    fixture.submit("Keep this unsent prompt")?;
    let queue = &fixture.controller.coordinator.submissions;
    while !queue
        .snapshot()?
        .messages
        .iter()
        .any(|message| message.delivery() == crate::input::InputDelivery::Delivering)
    {
        tokio::task::yield_now().await;
    }
    fixture.controller.exchange_owner.close().await;
    while fixture
        .controller
        .exchange_owner
        .input_ready(fixture.sink.clone())
        .await
        .is_ok()
    {}
    drop(generation);
    tokio::time::timeout(
        Duration::from_secs(1),
        fixture.controller.finish_exchange_owner(),
    )
    .await
    .context("the closed owner waited on a new foreground handoff")??;

    let snapshot = queue.snapshot()?;
    assert_eq!(snapshot.messages.len(), 1);
    assert_eq!(
        snapshot.messages[0].delivery(),
        crate::input::InputDelivery::Queued
    );
    assert!(fixture.exchanges()?.is_empty());
    fixture.finish().await
}

/// Exiting the editor during a running turn leaves the reopened exchange cancelled.
#[tokio::test]
async fn editor_exit_during_a_running_turn_reopens_cancelled() -> Result<()> {
    let fixture = MockOwnerFixture::start("exit-running").await?;
    fixture.hold_running_turn().await?;
    let exchanges = fixture.exit_and_reopen().await?;
    ensure!(
        exchanges[0].state() == crate::exchange::ExchangeState::Cancelled,
        "the exchange the exit interrupted reopened {}",
        exchange_summary(&exchanges[0])
    );
    Ok(())
}

/// Exiting the editor while the parent waits for its children leaves the reopened exchange
/// cancelled, as an explicit cancel does.
#[tokio::test]
async fn editor_exit_while_the_parent_waits_for_children_reopens_cancelled() -> Result<()> {
    let mut fixture = MockOwnerFixture::start("exit-waiting").await?;
    fixture.wait_until_parent_releases_turn().await?;
    let exchanges = fixture.exit_and_reopen().await?;
    ensure!(
        exchanges[0].state() == crate::exchange::ExchangeState::Cancelled,
        "the exchange the exit interrupted reopened {}",
        exchange_summary(&exchanges[0])
    );
    Ok(())
}

/// An exit whose shutdown stop outlives the host still reopens the exchange cancelled.
///
/// The shutdown stop is a cancellation, but recovery saw only a running exchange with a pending
/// collection, which a reconfiguration's restart leaves as well, and interrupted it.
#[tokio::test]
async fn editor_exit_that_outlives_the_host_reopens_cancelled() -> Result<()> {
    use crate::provider::mock_response::MockResponseCommand;
    let fixture = MockOwnerFixture::start("exit-unfinished").await?;
    fixture.hold_running_turn().await?;
    fixture
        .control()?
        .dispatch(&fixture.session, MockResponseCommand::HoldInterrupt)
        .await?;
    fixture.controller.exchange_owner.close().await;
    let pending = loop {
        let exchange = fixture.exchanges()?.into_iter().next();
        if let Some(exchange) = exchange.filter(|exchange| exchange.cancellation_requested) {
            break exchange;
        }
        tokio::task::yield_now().await;
    };
    let owner = fixture
        .controller
        .exchange_task
        .lock()
        .await
        .take()
        .context("missing owner task")?;
    owner.abort();
    assert!(owner.await.is_err_and(|error| error.is_cancelled()));

    let exchanges = fixture.reopen_history()?;
    let recovered = exchanges
        .first()
        .context("the exchange was lost on reopen")?;
    assert_eq!(recovered.id, pending.id);
    ensure!(
        recovered.state() == crate::exchange::ExchangeState::Cancelled
            || recovered.finalization_outcome()
                == Some(crate::exchange::ExchangeOutcome::Cancelled),
        "the exchange the exit was stopping reopened with {:?}. {}",
        recovered.finalization_outcome(),
        exchange_summary(recovered)
    );
    Ok(())
}

/// A request that reaches the owner during a burst of ready turn events is taken between those
/// events rather than after the burst.
///
/// The owner applies a bounded run of ready events in one update step and received nothing from
/// its inbox until that run ended. On Copilot each child event took about 40 ms to apply, so the
/// agents picker's interrupt waited 742 ms and reached a child that had already completed.
#[tokio::test]
async fn owner_takes_a_request_between_the_events_of_a_burst() -> Result<()> {
    use crate::provider::mock_response::MockResponseCommand;
    use forge_provider_api::testing::{
        TestHoldId, TestInputAcceptance, TestMessageContent, TestPromptScript, TestPromptStep,
        TestPromptTerminal,
    };
    const BURST: usize = 24;
    let fixture = MockOwnerFixture::start("request-burst").await?;
    let mut steps = vec![TestPromptStep::Barrier {
        id: TestHoldId::new("before-burst")?,
    }];
    steps.extend((0..BURST).map(|index| TestPromptStep::Message {
        content: TestMessageContent::Commentary,
        text: format!("Progress note {index}"),
    }));
    fixture
        .control()?
        .dispatch(
            &fixture.session,
            MockResponseCommand::Script {
                script: TestPromptScript {
                    acceptance: TestInputAcceptance::BeforeResponse,
                    steps,
                    terminal: TestPromptTerminal::Completed,
                },
            },
        )
        .await?;
    fixture.submit("Report progress")?;
    let control = fixture.control()?;
    control
        .dispatch(
            &fixture.session,
            MockResponseCommand::Wait {
                id: "before-burst".into(),
            },
        )
        .await?;
    control
        .dispatch(
            &fixture.session,
            MockResponseCommand::Release {
                id: "before-burst".into(),
            },
        )
        .await?;
    let applied = || -> Result<usize> {
        Ok(fixture
            .exchanges()?
            .first()
            .and_then(|exchange| exchange.turn.last())
            .map_or(0, |turn| turn.messages().len()))
    };
    // Send the request once the owner has started applying the burst.
    let before = loop {
        let applied = applied()?;
        if applied > 0 {
            break applied;
        }
        tokio::task::yield_now().await;
    };
    fixture
        .controller
        .exchange_owner
        .command_status(crate::exchange::command::CommandId::new("burst-status")?)
        .await?;
    // The request may wait for the one event being applied when it arrived, never for more.
    let after = applied()?;
    ensure!(
        after <= before + 1,
        "the owner answered after the burst went on: {before} of {BURST} messages applied when \
         the request arrived, {after} when it was answered"
    );
    fixture.finish().await
}

/// Stop removes a streamed reply whose adapter had not classified it yet.
///
/// Claude Code and ACP learn a message's role late: a tool call marks the prose before it as
/// commentary, and the end of the turn marks the last pending prose as the response. A stop
/// commits the exchange as cancelled and kills the provider before the adapter can settle
/// anything, so the reply stayed in the transcript under `Cancelled`, cut off mid-word, while
/// the replies of Codex and Copilot, which name the response when it starts, disappeared.
#[tokio::test]
async fn stop_removes_an_unclassified_streamed_reply_from_the_transcript() -> Result<()> {
    use crate::exchange::command::{
        CancelExchangeRequest, CancellationOutcome, CancelledInputPolicy, Command, CommandOutcome,
    };
    use forge_buffer::identity::{DocumentId, ViewId};
    use forge_provider_api::{
        AdapterActivity, AgentMessageRole, AgentMessageStart, ItemCompletion, ItemEvent, ItemId,
        ItemStart, MessageClassification, MessageCompletion, MessageItemEvent, MessageOutcome,
    };

    let fixture = tempfile::tempdir()?;
    crate::checks::configure_fixture(fixture.path());
    let service = super::bootstrap::service();
    service
        .open_session(1, initialize(&fixture, "mock"))
        .await?;
    let registry = service.registry().await?;
    let session_id = registry.initial_session_id().to_owned();
    let controller = registry.resolve(&session_id).await?;
    let native = crate::provider::test_support::EventFixtureProvider::new(
        forge_provider_fixtures::catalog()
            .descriptor(
                &forge_provider_fixtures::catalog()
                    .nonselectable_id()
                    .unwrap(),
            )
            .unwrap(),
        move |request, sink, start, mut cancelled| async move {
            start.observed(1).await?;
            let address = crate::provider::test_support::address(&request.scope);
            let item = |id: &str, event| AdapterActivity::Item {
                thread_id: address.thread_id.clone(),
                turn_id: address.turn_id.clone(),
                item_id: ItemId::new(id).expect("fixture item ID is valid"),
                event,
            };
            let prose = |text: &str, classification| {
                ItemEvent::Started(ItemStart::AgentMessage(AgentMessageStart {
                    text: text.to_owned().into(),
                    classification,
                }))
            };
            for activity in [
                item(
                    "streamed-commentary",
                    prose(
                        "Commentary before the reply",
                        MessageClassification::Known(AgentMessageRole::Commentary),
                    ),
                ),
                item(
                    "streamed-commentary",
                    ItemEvent::Completed(ItemCompletion::AgentMessage(MessageCompletion {
                        text: "Commentary before the reply".to_owned().into(),
                        outcome: MessageOutcome::Completed,
                    })),
                ),
                item(
                    "streamed-reply",
                    prose("The reply starts", MessageClassification::Unclassified),
                ),
                item(
                    "streamed-reply",
                    ItemEvent::Message {
                        event: MessageItemEvent::Delta(" and stops mid-wo".into()),
                    },
                ),
            ] {
                sink.send_wait(activity).await?;
            }
            // A killed provider reports nothing further: neither a role nor a completion.
            while !*cancelled.borrow() {
                cancelled
                    .changed()
                    .await
                    .map_err(|_| crate::provider::ProviderError::Cancelled)?;
            }
            Ok(crate::provider::test_support::native_result(
                &request,
                forge_provider_api::turn::TurnOutcome::Interrupted,
            ))
        },
    );
    let provider = crate::provider::test_support::host_fixture_provider(
        &controller.data_root,
        controller.permission.clone(),
        controller.trace.clone(),
        native,
    );
    *controller.provider.write().unwrap() = provider.clone();
    let presentation = {
        let mut broker = controller.broker.lock().await;
        broker.set_provider_for_test(provider);
        broker.presentation()
    };
    let document = DocumentId("transcript:stopped-reply".into());
    presentation.lock().unwrap().open(
        document.clone(),
        ViewId("view:stopped-reply".into()),
        Default::default(),
    )?;
    let (sink, mut output) = forge_protocol::outbound::channel();
    let reader = tokio::spawn(async move {
        while output.recv().await?.is_some() {}
        Ok::<(), anyhow::Error>(())
    });
    controller.attach_input(&sink).await?;
    let scenario = async {
        prompt::apply(
            &controller,
            Request {
                id: 2,
                method: "session.active.prompt.submit".into(),
                params: json!({"operation_id":"stopped-reply-input","text":"Answer at length"}),
            },
            &sink,
        )
        .await?;
        let text = || -> Result<String> {
            Ok(presentation
                .lock()
                .unwrap()
                .snapshot(&document)?
                .block
                .iter()
                .flat_map(|block| block.text.rows())
                .collect::<Vec<_>>()
                .join("\n"))
        };
        while !text()?.contains("The reply starts and stops mid-wo") {
            tokio::task::yield_now().await;
        }
        let result = controller
            .exchange_owner
            .execute_command(Command::CancelExchange(CancelExchangeRequest {
                input: CancelledInputPolicy::RestoreIfUnconsumed,
                foreground: Default::default(),
                steering: Vec::new(),
            }))
            .await?;
        let CommandOutcome::Cancelled(CancellationOutcome::Cancelled { exchange }) = result.outcome
        else {
            anyhow::bail!(
                "Stop did not keep the answered exchange: {:?}",
                result.outcome
            );
        };
        let saved = SqliteStore::read_only(&controller.data_root)?
            .load_exchange(exchange.as_str())?
            .context("stopped exchange disappeared")?;
        ensure!(saved.state() == crate::exchange::ExchangeState::Cancelled);
        let shown = |text: &str| -> Result<bool> {
            let message = saved
                .turn
                .iter()
                .flat_map(|turn| turn.messages())
                .find(|message| message.text() == text)
                .with_context(|| format!("history lost the message {text:?}"))?;
            let node = saved
                .node_list
                .iter()
                .find(|node| {
                    matches!(
                        node,
                        crate::exchange::ExchangeNode::TurnContent {
                            item: crate::turn::TurnItem::Message { id },
                            ..
                        } if id == message.id()
                    )
                })
                .with_context(|| format!("the exchange lost the node of {text:?}"))?;
            Ok(saved.displays_node(node))
        };
        ensure!(
            saved
                .turn
                .iter()
                .flat_map(|turn| turn.messages())
                .all(|message| !message.text().contains("stops mid-wo")),
            "the stopped exchange saved its interrupted reply"
        );
        ensure!(
            shown("Commentary before the reply")?,
            "the stop hid completed commentary"
        );
        let live = text()?;
        ensure!(
            !live.contains("stops mid-wo"),
            "the live transcript kept the interrupted reply:\n{live}"
        );
        {
            let mut owner = presentation.lock().unwrap();
            owner.close(&document)?;
            owner.open(
                document.clone(),
                ViewId("view:reopened-stopped-reply".into()),
                Default::default(),
            )?;
        }
        let reopened = text()?;
        ensure!(
            !reopened.contains("stops mid-wo"),
            "the reopened transcript kept the interrupted reply:\n{reopened}"
        );
        Ok::<(), anyhow::Error>(())
    }
    .await;
    service.shutdown(Duration::from_secs(5)).await?;
    reader.abort();
    scenario
}
