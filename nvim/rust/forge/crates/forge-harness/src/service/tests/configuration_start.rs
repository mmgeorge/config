//! Order a configuration change against a turn whose provider holds the input but has not yet
//! reported the turn's native start.

use super::super::{HarnessBroker, SessionController, prompt};
use super::bootstrap::initialize;
use anyhow::{Context, Result, ensure};
use forge_protocol::message::Request;
use serde_json::json;
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};
use std::time::Duration;

/// Keep live rejection details separate from the command record and fence only invalidated work.
#[tokio::test]
async fn provider_error_message_configuration_start() -> Result<()> {
    use crate::exchange::command::{CommandFailure, ExecuteCommandError};
    use forge_provider_api::{
        FailureDisposition, ProviderError, ProviderFailure, ProviderFailureKind, ProviderOperation,
        ProviderPhase,
    };

    let root = tempfile::tempdir()?;
    crate::checks::configure_fixture(root.path());
    let provider_id = forge_provider_fixtures::catalog()
        .nonselectable_id()
        .context("no fixture provider")?;
    let descriptor = forge_provider_fixtures::catalog().descriptor(&provider_id)?;
    let fail_catalog = Arc::new(AtomicBool::new(true));
    let native =
        crate::provider::test_support::EventFixtureProvider::new(descriptor, |_, _, _, _| async {
            panic!("model configuration must not dispatch a native prompt")
        });
    native.with_models(vec![serde_json::from_value(json!({
        "id":"fixture-model", "reasoning":["low","high"],
        "context_window":[], "vision":false, "is_default":true,
    }))?]);
    native.with_model_list_answer({
        let fail_catalog = fail_catalog.clone();
        move || {
            let fail = fail_catalog.load(Ordering::Acquire);
            async move {
                if fail {
                    Err(ProviderError::from_failure(
                        ProviderFailure::new(
                            ProviderOperation::ModelList,
                            ProviderFailureKind::Timeout,
                        ),
                        Some("Catalog Ω\nrequest expired".into()),
                    ))
                } else {
                    Ok(())
                }
            }
        }
    });
    let provider = crate::provider::test_support::ProviderTestSession::from_native(native.clone())?;
    let mut broker = HarnessBroker::initialize(
        forge_provider_fixtures::catalog(),
        initialize(&root, "mock"),
    )?;
    broker.set_provider_for_test(provider.provider_handle());
    let controller = SessionController::new(broker).await?;
    let (sink, mut output) = forge_protocol::outbound::channel();
    let (responses, mut replies) = forge_protocol::outbound::channel();
    let reader = tokio::spawn(async move {
        while output.recv().await?.is_some() {}
        Ok::<(), anyhow::Error>(())
    });
    controller.start_provider(&sink).await;
    controller.attach_input(&sink).await?;

    let request = Request {
        id: 1,
        method: "session.active.configure".into(),
        params: json!({"model":"fixture-model","effort":"high","session_policy":true}),
    };
    let result = controller
        .execute_command(
            super::super::native_settings::decode_command(&request)?,
            &sink,
        )
        .await;
    let Err(ExecuteCommandError::Failed(failure)) = result else {
        anyhow::bail!("catalog refusal must reject configuration");
    };
    assert_eq!(failure.code(), "configuration_provider_rejected");
    assert_eq!(
        failure
            .to_string()
            .matches("Catalog Ω\nrequest expired")
            .count(),
        1
    );
    assert!(
        failure
            .to_string()
            .contains("Existing settings remain active")
    );
    let record = serde_json::to_value(&failure)?;
    assert_eq!(
        record,
        json!({
            "failure":"configuration_rejected","reason":{"provider":"timeout"}
        })
    );
    let replay: CommandFailure = serde_json::from_value(record)?;
    assert!(replay.to_string().contains("Timeout"));
    assert!(!replay.to_string().contains("Catalog Ω"));
    fail_catalog.store(false, Ordering::Release);
    controller
        .execute_command(
            super::super::native_settings::decode_command(&request)?,
            &sink,
        )
        .await?;
    ensure!(controller.broker.lock().await.snapshot()?.session.effort == "high");
    controller.wait_for_provider(&sink).await?;

    for (disposition, message, code, reminder) in [
        (
            FailureDisposition::Unchanged,
            "another client holds the model lock",
            "configuration_provider_rejected",
            "Existing settings remain active",
        ),
        (
            FailureDisposition::Invalidated,
            "binding revoked by the server",
            "configuration_reconciliation_failed",
            "Execution remains blocked for recovery",
        ),
    ] {
        native.with_session_configure(move |_, _| async move {
            Err(ProviderError::from_failure(
                ProviderFailure::new(
                    ProviderOperation::ThreadConfigure,
                    ProviderFailureKind::ResourceConflict,
                )
                .at_phase(ProviderPhase::Observation, disposition),
                Some(message.into()),
            ))
        });
        let config = json!({"model":"fixture-model","effort":"low","session_policy":true});
        let request = if disposition == FailureDisposition::Unchanged {
            Request {
                id: 2,
                method: "session.active.configure".into(),
                params: config,
            }
        } else {
            Request {
                id: 3,
                method: "session.active.command.apply".into(),
                params: json!({"action":"configure","config":config}),
            }
        };
        super::super::native_settings::apply(&controller, &request, &responses).await?;
        let reply = super::response_for(&mut replies, request.id).await?;
        let text = if disposition == FailureDisposition::Unchanged {
            assert_eq!(reply["error"]["code"], code, "{reply}");
            &reply["error"]["message"]
        } else {
            assert_eq!(reply["result"]["state"], "failed", "{reply}");
            assert_eq!(reply["result"]["error_code"], code);
            &reply["result"]["error"]
        };
        let text = text.as_str().context("missing settings failure")?;
        assert_eq!(text.matches(message).count(), 1, "{text}");
        assert!(text.contains(reminder), "{text}");
        assert!(!text.contains("background terminal"));
        assert_eq!(
            controller.broker.lock().await.snapshot()?.session.effort,
            "high"
        );
    }
    controller.input_stopping.store(true, Ordering::Release);
    controller.coordinator.submissions.changed.notify_one();
    controller.finish_exchange_owner().await?;
    provider.provider_handle().shutdown().await?;
    controller.finish_session_events().await?;
    reader.abort();
    Ok(())
}

/// Keep the recovery warning on replay without storing native text in the typed record.
#[test]
fn provider_error_message_configuration_reconciliation_record() -> Result<()> {
    use crate::exchange::command::CommandFailure;
    let failure = CommandFailure::ConfigurationReconcileFailed {
        kind: forge_provider_api::ProviderFailureKind::ResourceConflict,
        message: Some("binding revoked".into()),
    };
    let record = serde_json::to_value(&failure)?;
    assert_eq!(
        record,
        json!({
            "failure":"configuration_reconcile_failed","reason":{"kind":"resource_conflict"}
        })
    );
    let replay: CommandFailure = serde_json::from_value(record)?;
    assert_eq!(replay.code(), failure.code());
    assert!(replay.to_string().contains("ResourceConflict"));
    assert!(
        replay
            .to_string()
            .contains("execution remains blocked for recovery")
    );
    Ok(())
}

/// A configuration change sent after the provider took a turn's input, but before the provider
/// reported that turn's native start, waits for the start and then restarts the turn.
///
/// Copilot confirms dispatch when it hands the input to its runtime, and the runtime takes a
/// moment more to begin the turn. A thinking-level change in that moment interrupted the runtime
/// before the turn it was about to start, so the adapter settled the input as stopped while the
/// runtime went on to run it. The observer rejected that turn as unexpected, the stop failed, the
/// exchange failed or stayed `Stopping`, and the change was lost.
#[tokio::test(start_paused = true)]
async fn configuration_before_the_native_start_waits_for_the_start_then_restarts_the_turn()
-> Result<()> {
    configuration_before_native_start(false).await
}

/// Interrupt accepted work while a configuration change is waiting for native start.
#[tokio::test(start_paused = true)]
async fn stop_overtakes_configuration_waiting_for_native_start() -> Result<()> {
    configuration_before_native_start(true).await
}

/// A second configuration change waits for the native start of the turn the first change replayed.
///
/// The replayed turn belongs to an exchange that already streamed output, so the exchange-wide
/// output evidence read as a started send: a second thinking change interrupted the replay the
/// provider had accepted but not started, Claude rewound it as unsent, and the exchange failed.
#[tokio::test(start_paused = true)]
async fn second_configuration_waits_for_the_replayed_turn_to_start() -> Result<()> {
    use forge_provider_api::{
        AdapterActivity, AgentMessageStart, ItemEvent, ItemId, ItemStart, MessageClassification,
    };
    let root = tempfile::tempdir()?;
    crate::checks::configure_fixture(root.path());
    let execution_count = Arc::new(AtomicUsize::new(0));
    let replay_interrupted_before_start = Arc::new(AtomicBool::new(false));
    let replay_start = Arc::new(tokio::sync::Notify::new());
    let (milestone, mut milestones) = tokio::sync::mpsc::unbounded_channel::<&'static str>();
    let descriptor = forge_provider_fixtures::catalog()
        .descriptor(
            &forge_provider_fixtures::catalog()
                .nonselectable_id()
                .context("no fixture provider")?,
        )
        .context("no fixture provider descriptor")?;
    let native = {
        let execution_count = execution_count.clone();
        let replay_interrupted_before_start = replay_interrupted_before_start.clone();
        let replay_start = replay_start.clone();
        crate::provider::test_support::EventFixtureProvider::new(
            descriptor,
            move |request, writer, start, mut cancelled| {
                let execution = execution_count.fetch_add(1, Ordering::AcqRel);
                let milestone = milestone.clone();
                let replay_interrupted_before_start = replay_interrupted_before_start.clone();
                let replay_start = replay_start.clone();
                async move {
                    let outcome = match execution {
                        // The opening turn starts and streams output, then runs until stopped.
                        0 => {
                            start.observed(1).await?;
                            let address = crate::provider::test_support::address(&request.scope);
                            writer
                                .send_wait(AdapterActivity::Item {
                                    thread_id: address.thread_id.clone(),
                                    turn_id: address.turn_id.clone(),
                                    item_id: ItemId::new("opening-reply")
                                        .expect("fixture item ID is valid"),
                                    event: ItemEvent::Started(ItemStart::AgentMessage(
                                        AgentMessageStart {
                                            text: "Working".to_owned().into(),
                                            classification: MessageClassification::Unclassified,
                                        },
                                    )),
                                })
                                .await?;
                            let _ = milestone.send("opening output");
                            while !*cancelled.borrow() {
                                cancelled
                                    .changed()
                                    .await
                                    .map_err(|_| crate::provider::ProviderError::Cancelled)?;
                            }
                            forge_provider_api::turn::TurnOutcome::Interrupted
                        }
                        // The replay holds the accepted input until the scenario starts it.
                        1 => {
                            let _ = milestone.send("replay accepted");
                            tokio::select! {
                                () = replay_start.notified() => {}
                                changed = cancelled.changed() => {
                                    let _ = changed;
                                    replay_interrupted_before_start.store(true, Ordering::Release);
                                }
                            }
                            start.observed(1).await?;
                            while !*cancelled.borrow() {
                                cancelled
                                    .changed()
                                    .await
                                    .map_err(|_| crate::provider::ProviderError::Cancelled)?;
                            }
                            forge_provider_api::turn::TurnOutcome::Interrupted
                        }
                        _ => {
                            start.observed(1).await?;
                            forge_provider_api::turn::TurnOutcome::Completed {
                                stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                            }
                        }
                    };
                    Ok(crate::provider::test_support::native_result(
                        &request, outcome,
                    ))
                }
            },
        )
    };
    native.with_models(vec![serde_json::from_value(json!({
        "id":"fixture-model", "reasoning":["low","medium","high"],
        "context_window":[], "vision":false, "is_default":true,
    }))?]);
    let mut broker = HarnessBroker::initialize(
        forge_provider_fixtures::catalog(),
        initialize(&root, "mock"),
    )?;
    let provider = crate::provider::test_support::host_fixture_provider(
        &broker.data_root,
        broker.permission_coordinator(),
        Arc::new(crate::trace::open(&broker.data_root)?),
        native,
    );
    broker.set_provider_for_test(provider.clone());
    let controller = SessionController::new(broker).await?;
    let session = controller.observer.session_id().to_owned();
    let (sink, mut output) = forge_protocol::outbound::channel();
    let reader = tokio::spawn(async move {
        while output.recv().await?.is_some() {}
        Ok::<(), anyhow::Error>(())
    });
    controller.start_provider(&sink).await;
    controller.attach_input(&sink).await?;
    let configure = |id: u64, effort: &'static str| {
        let controller = controller.clone();
        let sink = sink.clone();
        async move {
            let command = super::super::native_settings::decode_command(&Request {
                id,
                method: "session.active.configure".into(),
                params: json!({"effort":effort}),
            })?;
            Ok::<_, anyhow::Error>(tokio::spawn(async move {
                controller
                    .exchange_owner
                    .execute_identified(command, sink)
                    .await
            }))
        }
    };
    let scenario = async {
        prompt::apply(
            &controller,
            Request {
                id: 1,
                method: "session.active.prompt.submit".into(),
                params: json!({"operation_id":"replayed-start","text":"First prompt"}),
            },
            &sink,
        )
        .await?;
        ensure!(milestones.recv().await == Some("opening output"));
        let first = configure(2, "high").await?;
        ensure!(milestones.recv().await == Some("replay accepted"));
        tokio::time::timeout(Duration::from_secs(120), first)
            .await
            .context("the first configuration change was never answered")??
            .context("the first configuration change failed")?;
        let second = configure(3, "low").await?;
        // The paused clock advances only once the owner has nothing left to do, so the second
        // change has had every chance to stop the replay before the provider starts it.
        tokio::time::sleep(Duration::from_secs(1)).await;
        ensure!(
            !replay_interrupted_before_start.load(Ordering::Acquire),
            "the second configuration change interrupted the replay before the provider started it"
        );
        replay_start.notify_one();
        tokio::time::timeout(Duration::from_secs(120), second)
            .await
            .context("the second configuration change was never answered")??
            .context("the second configuration change failed")?;
        super::owner_transition::settle_exchanges(&controller, &session, 1).await?;
        let effort = controller.broker.lock().await.snapshot()?.session.effort;
        ensure!(
            effort == "low",
            "the second thinking level was lost: {effort:?}"
        );
        let exchanges = crate::storage::HistoryReader::current(&controller.data_root)?
            .list_exchange(&session)?;
        ensure!(
            exchanges[0].state() == crate::exchange::ExchangeState::Complete,
            "the exchange did not complete: {:?}",
            exchanges[0].state()
        );
        ensure!(
            execution_count.load(Ordering::Acquire) == 3,
            "the provider ran {} turns instead of the opening turn and two replays",
            execution_count.load(Ordering::Acquire)
        );
        Ok::<(), anyhow::Error>(())
    }
    .await;
    let teardown = async {
        controller.input_stopping.store(true, Ordering::Release);
        controller.coordinator.submissions.changed.notify_one();
        controller.finish_exchange_owner().await?;
        provider.shutdown().await?;
        controller.finish_session_events().await
    };
    let teardown = tokio::time::timeout(Duration::from_secs(120), teardown)
        .await
        .unwrap_or_else(|_| Err(anyhow::anyhow!("the owner never stopped")));
    reader.abort();
    drop(root);
    scenario.and(teardown)
}

/// Drive the same deferred configuration with and without an explicit stop.
async fn configuration_before_native_start(stop: bool) -> Result<()> {
    let root = tempfile::tempdir()?;
    crate::checks::configure_fixture(root.path());
    let execution_count = Arc::new(AtomicUsize::new(0));
    let interrupted_before_start = Arc::new(AtomicBool::new(false));
    let start_release = Arc::new(tokio::sync::Notify::new());
    let (accepted, mut acceptances) = tokio::sync::mpsc::unbounded_channel();
    let descriptor = forge_provider_fixtures::catalog()
        .descriptor(
            &forge_provider_fixtures::catalog()
                .nonselectable_id()
                .context("no fixture provider")?,
        )
        .context("no fixture provider descriptor")?;
    let native = {
        let execution_count = execution_count.clone();
        let interrupted_before_start = interrupted_before_start.clone();
        let start_release = start_release.clone();
        crate::provider::test_support::EventFixtureProvider::new(
            descriptor,
            move |request, _writer, start, mut cancelled| {
                let first = execution_count.fetch_add(1, Ordering::AcqRel) == 0;
                let accepted = accepted.clone();
                let interrupted_before_start = interrupted_before_start.clone();
                let start_release = start_release.clone();
                async move {
                    let outcome = if first {
                        // The fixture has confirmed dispatch and accepted the input; the native
                        // turn starts only when the scenario releases it.
                        let _ = accepted.send(());
                        tokio::select! {
                            () = start_release.notified() => {}
                            changed = cancelled.changed() => {
                                let _ = changed;
                                interrupted_before_start.store(true, Ordering::Release);
                            }
                        }
                        start.observed(1).await?;
                        while !*cancelled.borrow() {
                            cancelled
                                .changed()
                                .await
                                .map_err(|_| crate::provider::ProviderError::Cancelled)?;
                        }
                        forge_provider_api::turn::TurnOutcome::Interrupted
                    } else {
                        start.observed(1).await?;
                        forge_provider_api::turn::TurnOutcome::Completed {
                            stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                        }
                    };
                    forge_provider_api::TurnResult::new(
                        outcome,
                        2,
                        None,
                        vec![forge_provider_api::CoveredInput::new(
                            request.submission_id.clone(),
                            request.attempt_id.clone(),
                        )],
                        Vec::new(),
                        None,
                    )
                    .map_err(|_| {
                        crate::provider::ProviderError::Observation(
                            forge_provider_api::ObservationFailure::Protocol,
                        )
                    })
                }
            },
        )
    };
    native.with_models(vec![serde_json::from_value(json!({
        "id":"fixture-model", "reasoning":["low","medium","high"],
        "context_window":[], "vision":false, "is_default":true,
    }))?]);
    let mut broker = HarnessBroker::initialize(
        forge_provider_fixtures::catalog(),
        initialize(&root, "mock"),
    )?;
    let provider = crate::provider::test_support::host_fixture_provider(
        &broker.data_root,
        broker.permission_coordinator(),
        Arc::new(crate::trace::open(&broker.data_root)?),
        native,
    );
    broker.set_provider_for_test(provider.clone());
    let controller = SessionController::new(broker).await?;
    let session = controller.observer.session_id().to_owned();
    let (sink, mut output) = forge_protocol::outbound::channel();
    let reader = tokio::spawn(async move {
        while output.recv().await?.is_some() {}
        Ok::<(), anyhow::Error>(())
    });
    controller.start_provider(&sink).await;
    controller.attach_input(&sink).await?;
    let scenario = async {
        prompt::apply(
            &controller,
            Request {
                id: 1,
                method: "session.active.prompt.submit".into(),
                params: json!({"operation_id":"held-start","text":"First prompt"}),
            },
            &sink,
        )
        .await?;
        acceptances
            .recv()
            .await
            .context("the provider never accepted the first input")?;
        let command = super::super::native_settings::decode_command(&Request {
            id: 2,
            method: "session.active.configure".into(),
            params: json!({"effort":"high"}),
        })?;
        let configuring = {
            let controller = controller.clone();
            let sink = sink.clone();
            tokio::spawn(async move {
                controller
                    .exchange_owner
                    .execute_identified(command, sink)
                    .await
            })
        };
        // The paused clock advances only once the owner has nothing left to do, so the change
        // has had every chance to stop the turn before the provider starts it.
        tokio::time::sleep(Duration::from_secs(1)).await;
        ensure!(
            !interrupted_before_start.load(Ordering::Acquire),
            "the configuration change interrupted the turn before the provider started it"
        );
        if stop {
            let request = Request {
                id: 3,
                method: "session.active.turn.cancel".into(),
                params: json!({"operation_id":"held-start-stop","restore_prompt_if_no_output":true}),
            };
            tokio::time::timeout(
                Duration::from_secs(10),
                super::super::cancellation::apply(&controller, &request, &sink),
            )
            .await
            .context("stop remained blocked by deferred configuration")??;
            ensure!(interrupted_before_start.load(Ordering::Acquire), "provider never received stop");
            configuring.await??;
            ensure!(controller.broker.lock().await.snapshot()?.session.effort == "high");
            ensure!(execution_count.load(Ordering::Acquire) == 1);
            return Ok(());
        }
        start_release.notify_one();
        tokio::time::timeout(Duration::from_secs(120), configuring)
            .await
            .context("the configuration change was never answered")??
            .context("the configuration change failed")?;
        super::owner_transition::settle_exchanges(&controller, &session, 1).await?;
        let effort = controller.broker.lock().await.snapshot()?.session.effort;
        ensure!(
            effort == "high",
            "the thinking-level change was lost: {effort:?}"
        );
        let exchanges = crate::storage::HistoryReader::current(&controller.data_root)?
            .list_exchange(&session)?;
        ensure!(
            exchanges[0].state() == crate::exchange::ExchangeState::Complete
                && exchanges[0].turn.len() == 2
                && exchanges[0].collection.is_none(),
            "the turn did not run again on the new setting: {:?} {:?} with {} turns",
            exchanges[0].state(),
            exchanges[0].collection,
            exchanges[0].turn.len()
        );
        ensure!(
            execution_count.load(Ordering::Acquire) == 2,
            "the provider ran {} turns instead of the stopped turn and its rerun",
            execution_count.load(Ordering::Acquire)
        );
        Ok::<(), anyhow::Error>(())
    }
    .await;
    let teardown = async {
        controller.input_stopping.store(true, Ordering::Release);
        controller.coordinator.submissions.changed.notify_one();
        controller.finish_exchange_owner().await?;
        provider.shutdown().await?;
        controller.finish_session_events().await
    };
    let teardown = tokio::time::timeout(Duration::from_secs(120), teardown)
        .await
        .unwrap_or_else(|_| Err(anyhow::anyhow!("the owner never stopped")));
    reader.abort();
    drop(root);
    scenario.and(teardown)
}
