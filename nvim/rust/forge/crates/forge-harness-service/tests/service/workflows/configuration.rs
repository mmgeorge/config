use super::*;
use crate::descriptor;
use std::sync::{
    Arc,
    atomic::{AtomicBool, AtomicUsize, Ordering},
};

#[tokio::test(start_paused = true)]
async fn configuration_waits_for_native_start_even_when_a_previous_turn_streamed() -> Result<()> {
    deferred_change(false, false).await?;
    deferred_change(true, false).await
}

#[tokio::test(start_paused = true)]
async fn stop_overtakes_configuration_while_the_provider_is_starting() -> Result<()> {
    deferred_change(false, true).await
}

async fn deferred_change(replay: bool, stop: bool) -> Result<()> {
    let providers = crate::MockProvider::default();
    use forge_provider_api::{
        AdapterActivity, AgentMessageStart, ItemEvent, ItemId, ItemStart, MessageClassification,
    };
    let execution_count = Arc::new(AtomicUsize::new(0));
    let replay_interrupted_before_start = Arc::new(AtomicBool::new(false));
    let replay_start = Arc::new(tokio::sync::Notify::new());
    let (milestone, mut milestones) = tokio::sync::mpsc::unbounded_channel::<&'static str>();
    let native = {
        let execution_count = execution_count.clone();
        let replay_interrupted_before_start = replay_interrupted_before_start.clone();
        let replay_start = replay_start.clone();
        forge_test::provider::EventFixtureProvider::new(
            descriptor(),
            move |request, writer, start, mut cancelled| {
                let execution = execution_count.fetch_add(1, Ordering::AcqRel);
                let milestone = milestone.clone();
                let replay_interrupted_before_start = replay_interrupted_before_start.clone();
                let replay_start = replay_start.clone();
                async move {
                    let outcome = match execution {
                        // The opening turn starts and streams output, then runs until stopped.
                        0 if replay => {
                            start.observed(1).await?;
                            let address = forge_test::provider::address(&request.scope);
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
                                    .map_err(|_| forge_provider_api::ProviderError::Cancelled)?;
                            }
                            forge_provider_api::turn::TurnOutcome::Interrupted
                        }
                        // The replay holds the accepted input until the scenario starts it.
                        index if index == usize::from(replay) => {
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
                                    .map_err(|_| forge_provider_api::ProviderError::Cancelled)?;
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
                    Ok(forge_test::provider::native_result(&request, outcome))
                }
            },
        )
    };
    providers.session(crate::with_models(native)?);
    let mut test = Test::new().provider(providers).await?;
    let owner = Some(test.session.as_str());
    test.client
        .submit(&test.session, "opening", "First prompt")
        .await?;
    if replay {
        assert_eq!(milestones.recv().await, Some("opening output"));
        test.client
            .call(owner, "session.active.configure", json!({"effort":"high"}))
            .await?;
    }
    assert_eq!(milestones.recv().await, Some("replay accepted"));
    let effort = if replay { "low" } else { "high" };
    {
        let mut settings = test.client.observer();
        let change = settings.call(owner, "session.active.configure", json!({"effort":effort}));
        tokio::pin!(change);
        tokio::select! {
            result = &mut change => anyhow::bail!("configuration completed before native start: {result:?}"),
            () = tokio::time::sleep(Duration::from_secs(1)) => {}
        }
        assert!(!replay_interrupted_before_start.load(Ordering::Acquire));
        if stop {
            test.client.cancel_turn(&test.session).await?;
        } else {
            replay_start.notify_one();
        }
        change.await?;
    }
    assert_eq!(
        test.client.state(&test.session).await?["session"]["effort"],
        effort
    );
    let history = settled(&test.store, &test.session, 1).await?;
    if stop {
        assert!(replay_interrupted_before_start.load(Ordering::Acquire));
        assert_eq!(execution_count.load(Ordering::Acquire), 1);
    } else {
        assert_eq!(history[0].state(), ExchangeState::Complete);
        assert_eq!(history[0].turn.len(), 2 + usize::from(replay));
    }
    test.shutdown().await
}

#[tokio::test(start_paused = true)]
async fn stopping_an_unsent_goal_resume_does_not_consume_future_attempts() -> Result<()> {
    let providers = crate::MockProvider::default();
    let (running, mut starts) = tokio::sync::mpsc::unbounded_channel();
    let (held, mut holds) = tokio::sync::mpsc::unbounded_channel();
    let native = forge_test::provider::EventFixtureProvider::new(
        descriptor(),
        move |request, _, start, mut cancelled| {
            let running = running.clone();
            async move {
                start.observed(1).await?;
                let _ = running.send(());
                cancelled
                    .wait_for(|stopped| *stopped)
                    .await
                    .map_err(|_| forge_provider_api::ProviderError::Cancelled)?;
                Ok(forge_test::provider::native_result(
                    &request,
                    forge_provider_api::turn::TurnOutcome::Interrupted,
                ))
            }
        },
    );
    let prompts = AtomicUsize::new(0);
    native.with_pre_dispatch(move |_| {
        let first_resume = prompts.fetch_add(1, Ordering::AcqRel) == 1;
        let held = held.clone();
        async move {
            if first_resume {
                let _ = held.send(());
                std::future::pending::<()>().await;
            }
            Ok(())
        }
    });
    providers.session(crate::with_models(native)?);
    let mut test = Test::new().provider(providers).await?;
    let owner = Some(test.session.as_str());
    test.client
        .call(
            owner,
            "session.active.goal.set",
            json!({"operation_id":"start","objective":"Resume after stop"}),
        )
        .await?;
    starts.recv().await.context("goal did not start")?;
    test.client.cancel_turn(&test.session).await?;
    let mut attempt = test.client.observer();
    let resume = "session.active.goal.resume";
    let (reply, stop) = tokio::join!(
        attempt.request(owner, resume, json!({"operation_id":"unsent"})),
        async {
            holds.recv().await.context("first resume not held")?;
            test.client.cancel_turn(&test.session).await
        }
    );
    stop?;
    let reply = reply?;
    assert!(
        reply.get("error").is_some() || reply["result"]["state"] == "failed",
        "{reply}"
    );
    for id in ["second", "third"] {
        test.client
            .call(owner, resume, json!({"operation_id":id}))
            .await?;
        starts.recv().await.context("goal did not resume")?;
        assert_eq!(
            test.client.state(&test.session).await?["input"]["suspended"],
            true
        );
        test.client.cancel_turn(&test.session).await?;
    }
    test.shutdown().await
}

async fn connected_provider() -> Result<(
    Test,
    Arc<forge_test::provider::EventFixtureProvider>,
    Arc<AtomicUsize>,
)> {
    let providers = crate::MockProvider::default();
    let native = forge_test::provider::EventFixtureProvider::new(
        descriptor(),
        |request, _, start, _| async move {
            start.observed(1).await?;
            Ok(forge_test::provider::native_result(
                &request,
                forge_provider_api::turn::TurnOutcome::Completed {
                    stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                },
            ))
        },
    );
    crate::with_models(native.clone())?;
    let opens = Arc::new(AtomicUsize::new(0));
    native.with_session_open({
        let opens = opens.clone();
        move |_| {
            opens.fetch_add(1, Ordering::AcqRel);
            async { Ok(()) }
        }
    });
    providers.session(native.clone());
    let test = Test::new().provider(providers).await?;
    Ok((test, native, opens))
}

#[tokio::test]
async fn startup_and_first_prompt_share_one_native_binding() -> Result<()> {
    let (mut test, _, opens) = connected_provider().await?;
    while opens.load(Ordering::Acquire) == 0 {
        tokio::task::yield_now().await;
    }
    assert!(test.store.list_exchange(&test.session)?.is_empty());
    assert_eq!(
        test.chat("Open the conversation").await?.state(),
        ExchangeState::Complete
    );
    assert_eq!(opens.load(Ordering::Acquire), 1);
    test.shutdown().await
}

#[tokio::test]
async fn idle_stop_keeps_terminal_updates_and_native_warnings_attached() -> Result<()> {
    let (mut test, native, _) = connected_provider().await?;
    test.chat("Open the conversation").await?;
    use forge_provider_api::terminal::{BackgroundTerminal, TerminalId, TerminalInventory};
    let owner = forge_thread_identity::ThreadOwner::root(&test.session);
    test.wait_idle().await?;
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
    test.client
        .wait_for_frame(|event| {
            event["payload"]["kind"] == "terminals_changed"
                && event.to_string().contains("held-terminal")
        })
        .await?;
    test.client.cancel_turn(&test.session).await?;
    let tag = "Still attached after Stop";
    native_events
        .send_wait(forge_provider_api::AdapterActivity::Warning(
            forge_provider_api::ProviderWarning {
                scope: forge_provider_api::WarningScope::Provider,
                kind: forge_provider_api::ProviderWarningKind::NativeNotice {
                    category: forge_provider_api::ProviderFailureKind::Unknown,
                },
                message: forge_provider_api::SanitizedMessage::new(tag).unwrap(),
            },
        ))
        .await?;
    loop {
        let event = test.client.frame().await?;
        if event["payload"]["kind"] == "terminals_changed" {
            assert!(event.to_string().contains("held-terminal"));
        }
        if event["payload"]["text"] == tag {
            break;
        }
    }
    test.shutdown().await
}

#[tokio::test]
async fn losing_observation_after_acceptance_fails_the_turn_without_resending() -> Result<()> {
    let providers = crate::MockProvider::default();
    let calls = Arc::new(AtomicUsize::new(0));
    let count = calls.clone();
    let release = Arc::new(tokio::sync::Notify::new());
    let loss = release.clone();
    let native =
        forge_test::provider::EventFixtureProvider::new(descriptor(), move |_, _, start, _| {
            let loss = loss.clone();
            count.fetch_add(1, Ordering::AcqRel);
            async move {
                start.observed(1).await?;
                loss.notified().await;
                Err(forge_provider_api::ProviderError::Observation(
                    forge_provider_api::lifecycle::ObservationFailure::LifecycleUnavailable,
                ))
            }
        });
    providers.session(crate::with_models(native)?);
    let mut test = Test::new().provider(providers).await?;
    let submission = test.submit("Keep this submitted request").await?;
    // Complete submission before failing the provider's observation stream.
    release.notify_one();
    test.client
        .wait_for_frame(|event| {
            event
                .to_string()
                .contains("native lifecycle observation is unavailable")
        })
        .await?;
    assert_eq!(
        test.settled(&submission).await?.state(),
        ExchangeState::Failed
    );
    // The exchange close commits before the owner retracts the delivery.
    loop {
        let state = test.client.state(&test.session).await?;
        if state["input"]["messages"] == json!([]) {
            break;
        }
        tokio::task::yield_now().await;
    }
    let text = test.client.transcript(&test.session).await?;
    assert!(!text.contains("Thinking"), "{text}");
    assert!(text.contains("Failed"), "{text}");
    // Shutdown can collect a pending observation failure or find it already consumed.
    if let Err(error) = test.shutdown().await {
        assert!(
            format!("{error:#}").contains("native lifecycle observation is unavailable"),
            "{error:#}"
        );
    }
    assert_eq!(calls.load(Ordering::Acquire), 1);
    Ok(())
}

use forge_provider_api::{
    FailureDisposition, ProviderError, ProviderFailure, ProviderFailureKind, ProviderOperation,
    ProviderPhase,
};

fn configuration_provider() -> Result<Arc<forge_test::provider::EventFixtureProvider>> {
    crate::with_models(forge_test::provider::EventFixtureProvider::new(
        descriptor(),
        |_, _, _, _| async { panic!("model configuration must not dispatch a native prompt") },
    ))
}

#[tokio::test]
async fn failed_catalog_preserves_settings_and_allows_a_retry() -> Result<()> {
    let providers = crate::MockProvider::default();
    let fail_catalog = Arc::new(AtomicBool::new(true));
    let native = configuration_provider()?;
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
    providers.session(native);
    let mut test = Test::new().provider(providers).await?;
    let owner = Some(test.session.as_str());
    let change = json!({"model":"fixture-model","effort":"high","session_policy":true});
    let rejected = test
        .client
        .request(owner, "session.active.configure", change.clone())
        .await?;
    assert_eq!(
        rejected["error"]["code"], "configuration_provider_rejected",
        "{rejected}"
    );
    let text = rejected["error"]["message"]
        .as_str()
        .context("missing catalog error")?;
    assert_eq!(
        text.matches("Catalog Ω\nrequest expired").count(),
        1,
        "{text}"
    );
    assert!(text.contains("Existing settings remain active"), "{text}");
    fail_catalog.store(false, Ordering::Release);
    test.client
        .call(owner, "session.active.configure", change)
        .await?;
    assert_eq!(
        test.client.state(&test.session).await?["session"]["effort"],
        "high"
    );
    test.shutdown().await
}

#[tokio::test]
async fn rejected_configuration_preserves_settings_and_labels_an_invalidated_binding() -> Result<()>
{
    let providers = crate::MockProvider::default();
    let native = configuration_provider()?;
    providers.session(native.clone());
    let mut test = Test::new().provider(providers).await?;
    let owner = Some(test.session.as_str());
    let change = json!({"model":"fixture-model","effort":"high","session_policy":true});
    test.client
        .call(owner, "session.active.configure", change)
        .await?;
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
        let reply = test
            .client
            .request(owner, "session.active.configure", config)
            .await?;
        assert_eq!(reply["error"]["code"], code, "{reply}");
        let text = reply["error"]["message"]
            .as_str()
            .context("missing error")?;
        assert_eq!(text.matches(message).count(), 1, "{text}");
        assert!(text.contains(reminder), "{text}");
        assert_eq!(
            test.client.state(&test.session).await?["session"]["effort"],
            "high"
        );
    }
    test.shutdown().await
}

#[tokio::test(start_paused = true)]
async fn session_open_does_not_wait_for_a_slow_model_list() -> Result<()> {
    let providers = crate::MockProvider::default();
    let root = tempfile::tempdir()?;

    let (answer, answered) = tokio::sync::watch::channel(false);
    let native = forge_test::provider::EventFixtureProvider::new(
        descriptor(),
        |_request, _sink, _start, _cancelled| async move {
            Err(forge_provider_api::ProviderError::Cancelled)
        },
    )
    .with_models(vec![serde_json::from_value(json!({
        "id":"fixture-model", "reasoning":["low","medium","high"], "default_reasoning":"medium",
        "context_window":[], "vision":false, "is_default":true,
    }))?])
    .with_model_list_answer(move || {
        let mut answered = answered.clone();
        async move {
            answered
                .wait_for(|answered| *answered)
                .await
                .map_err(|_| forge_provider_api::ProviderError::Cancelled)?;
            Ok(())
        }
    });
    let host = crate::service_with(&providers);
    host.initialize_services(1, initialize(&root)?).await?;
    let mut client = Client::new(&host);
    client
        .call(
            None,
            "settings.update",
            json!({
                "provider":"mock","expected_revision":0,"provider_settings":{"effort":"xhigh"}
            }),
        )
        .await?;
    providers.session(native);
    let (session, _) = client.open_session(&root).await?;
    assert_eq!(client.state(&session).await?["session"]["effort"], "xhigh");
    answer.send_replace(true);
    while client.state(&session).await?["session"]["effort"] != "medium" {
        tokio::task::yield_now().await;
    }
    host.sessions.shutdown(Duration::from_secs(5)).await
}
