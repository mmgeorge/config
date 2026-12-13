use super::*;
use crate::{descriptor, install};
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
    use forge_provider_api::{
        AdapterActivity, AgentMessageStart, ItemEvent, ItemId, ItemStart, MessageClassification,
    };
    let root = tempfile::tempdir()?;
    let execution_count = Arc::new(AtomicUsize::new(0));
    let replay_interrupted_before_start = Arc::new(AtomicBool::new(false));
    let replay_start = Arc::new(tokio::sync::Notify::new());
    let (milestone, mut milestones) = tokio::sync::mpsc::unbounded_channel::<&'static str>();
    let native = {
        let execution_count = execution_count.clone();
        let replay_interrupted_before_start = replay_interrupted_before_start.clone();
        let replay_start = replay_start.clone();
        forge_provider_fixtures::EventFixtureProvider::new(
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
                            let address = forge_provider_fixtures::address(&request.scope);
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
                    Ok(forge_provider_fixtures::native_result(&request, outcome))
                }
            },
        )
    };
    let _registration = install(&root, native)?;
    let host = service();
    let mut client = Client::new(&host);
    let (session, store) = client.open_session(&root).await?;
    let owner = Some(session.as_str());
    client.submit(&session, "opening", "First prompt").await?;
    if replay {
        assert_eq!(milestones.recv().await, Some("opening output"));
        client
            .call(owner, "session.active.configure", json!({"effort":"high"}))
            .await?;
    }
    assert_eq!(milestones.recv().await, Some("replay accepted"));
    let effort = if replay { "low" } else { "high" };
    let mut settings = Client::new(&host);
    let change = settings.call(owner, "session.active.configure", json!({"effort":effort}));
    tokio::pin!(change);
    tokio::select! {
        result = &mut change => anyhow::bail!("configuration completed before native start: {result:?}"),
        () = tokio::time::sleep(Duration::from_secs(1)) => {}
    }
    assert!(!replay_interrupted_before_start.load(Ordering::Acquire));
    if stop {
        client.cancel_turn(&session).await?;
    } else {
        replay_start.notify_one();
    }
    change.await?;
    assert_eq!(client.state(&session).await?["session"]["effort"], effort);
    let history = settled(&store, &session, 1).await?;
    if stop {
        assert!(replay_interrupted_before_start.load(Ordering::Acquire));
        assert_eq!(execution_count.load(Ordering::Acquire), 1);
    } else {
        assert_eq!(history[0].state(), ExchangeState::Complete);
        assert_eq!(history[0].turn.len(), 2 + usize::from(replay));
    }
    host.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test(start_paused = true)]
async fn stopping_an_unsent_goal_resume_does_not_consume_future_attempts() -> Result<()> {
    let root = tempfile::tempdir()?;
    let (running, mut starts) = tokio::sync::mpsc::unbounded_channel();
    let (held, mut holds) = tokio::sync::mpsc::unbounded_channel();
    let native = forge_provider_fixtures::EventFixtureProvider::new(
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
                Ok(forge_provider_fixtures::native_result(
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
    let _registration = install(&root, native)?;
    let host = service();
    let mut client = Client::new(&host);
    let (session, _) = client.open_session(&root).await?;
    let owner = Some(session.as_str());
    client
        .call(
            owner,
            "session.active.goal.set",
            json!({"operation_id":"start","objective":"Resume after stop"}),
        )
        .await?;
    starts.recv().await.context("goal did not start")?;
    client.cancel_turn(&session).await?;
    let mut attempt = Client::new(&host);
    let resume = "session.active.goal.resume";
    let (reply, stop) = tokio::join!(
        attempt.request(owner, resume, json!({"operation_id":"unsent"})),
        async {
            holds.recv().await.context("first resume not held")?;
            client.cancel_turn(&session).await
        }
    );
    stop?;
    let reply = reply?;
    assert!(
        reply.get("error").is_some() || reply["result"]["state"] == "failed",
        "{reply}"
    );
    for id in ["second", "third"] {
        client
            .call(owner, resume, json!({"operation_id":id}))
            .await?;
        starts.recv().await.context("goal did not resume")?;
        assert_eq!(client.state(&session).await?["input"]["suspended"], true);
        client.cancel_turn(&session).await?;
    }
    host.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn startup_and_first_prompt_share_one_native_binding() -> Result<()> {
    let root = tempfile::tempdir()?;
    let native = forge_provider_fixtures::EventFixtureProvider::new(
        descriptor(),
        |request, _, start, _| async move {
            start.observed(1).await?;
            Ok(forge_provider_fixtures::native_result(
                &request,
                forge_provider_api::turn::TurnOutcome::Completed {
                    stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                },
            ))
        },
    );
    native.with_models(vec![serde_json::from_value(json!({
        "id":"mock-model", "reasoning":["low","medium","high"],
        "context_window":[], "vision":false, "is_default":true,
    }))?]);
    let opens = Arc::new(AtomicUsize::new(0));
    native.with_session_open({
        let opens = opens.clone();
        move |_| {
            opens.fetch_add(1, Ordering::AcqRel);
            async { Ok(()) }
        }
    });
    let _registration = forge_provider_fixtures::install(root.path(), native.clone());
    let host = service();
    let mut client = Client::new(&host);
    let (session, store) = client.open_session(&root).await?;

    while opens.load(Ordering::Acquire) == 0 {
        tokio::task::yield_now().await;
    }
    assert!(store.list_exchange(&session)?.is_empty());
    client
        .submit(&session, "first", "Open the conversation")
        .await?;
    assert_eq!(
        settled(&store, &session, 1).await?[0].state(),
        ExchangeState::Complete
    );
    assert_eq!(opens.load(Ordering::Acquire), 1);
    use forge_provider_api::terminal::{BackgroundTerminal, TerminalId, TerminalInventory};
    let owner = forge_thread_identity::ThreadOwner::root(&session);
    while client.state(&session).await?["status"]["kind"] != "idle" {
        tokio::task::yield_now().await;
    }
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
    loop {
        let event = client.frame().await?;
        if event["payload"]["kind"] == "terminals_changed"
            && event.to_string().contains("held-terminal")
        {
            break;
        }
    }
    client.cancel_turn(&session).await?;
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
        let event = client.frame().await?;
        if event["payload"]["kind"] == "terminals_changed" {
            assert!(event.to_string().contains("held-terminal"));
        }
        if event["payload"]["text"] == tag {
            break;
        }
    }
    host.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn losing_observation_after_acceptance_fails_the_turn_without_resending() -> Result<()> {
    let root = tempfile::tempdir()?;
    let calls = Arc::new(AtomicUsize::new(0));
    let count = calls.clone();
    let release = Arc::new(tokio::sync::Notify::new());
    let loss = release.clone();
    let native =
        forge_provider_fixtures::EventFixtureProvider::new(descriptor(), move |_, _, start, _| {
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
    let _registration = install(&root, native)?;
    let host = service();
    let mut client = Client::new(&host);
    let (session, store) = client.open_session(&root).await?;
    client
        .submit(&session, "observe", "Keep this submitted request")
        .await?;
    // Complete submission before failing the provider's observation stream.
    release.notify_one();
    loop {
        let event = client.frame().await?;
        if event
            .to_string()
            .contains("native lifecycle observation is unavailable")
        {
            break;
        }
    }
    assert_eq!(
        settled(&store, &session, 1).await?[0].state(),
        ExchangeState::Failed
    );
    // The exchange close commits before the owner retracts the delivery.
    loop {
        let state = client.state(&session).await?;
        if state["input"]["messages"] == json!([]) {
            break;
        }
        tokio::task::yield_now().await;
    }
    let text = client.transcript(&session).await?;
    assert!(!text.contains("Thinking"), "{text}");
    assert!(text.contains("Failed"), "{text}");
    // Shutdown can collect a pending observation failure or find it already consumed.
    if let Err(error) = host.sessions.shutdown(Duration::from_secs(5)).await {
        assert!(
            format!("{error:#}").contains("native lifecycle observation is unavailable"),
            "{error:#}"
        );
    }
    assert_eq!(calls.load(Ordering::Acquire), 1);
    Ok(())
}

#[tokio::test]
async fn rejected_configuration_preserves_settings_and_labels_an_invalidated_binding() -> Result<()>
{
    use forge_provider_api::{
        FailureDisposition, ProviderError, ProviderFailure, ProviderFailureKind, ProviderOperation,
        ProviderPhase,
    };

    let provider_id = forge_provider_fixtures::catalog()
        .nonselectable_id()
        .context("no fixture provider")?;
    let descriptor = forge_provider_fixtures::catalog().descriptor(&provider_id)?;
    let fail_catalog = Arc::new(AtomicBool::new(true));
    let native =
        forge_provider_fixtures::EventFixtureProvider::new(descriptor, |_, _, _, _| async {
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
    let root = tempfile::tempdir()?;
    let _registration = forge_provider_fixtures::install(root.path(), native.clone());
    let host = service();
    let mut client = Client::new(&host);
    let (session, _) = client.open_session(&root).await?;
    let owner = Some(session.as_str());
    let change = json!({"model":"fixture-model","effort":"high","session_policy":true});
    let rejected = client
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
    client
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
        let reply = client
            .request(owner, "session.active.configure", config)
            .await?;
        assert_eq!(reply["error"]["code"], code, "{reply}");
        let text = reply["error"]["message"]
            .as_str()
            .context("missing error")?;
        assert_eq!(text.matches(message).count(), 1, "{text}");
        assert!(text.contains(reminder), "{text}");
        assert_eq!(client.state(&session).await?["session"]["effort"], "high");
    }
    host.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test(start_paused = true)]
async fn session_open_does_not_wait_for_a_slow_model_list() -> Result<()> {
    let root = tempfile::tempdir()?;

    let (answer, answered) = tokio::sync::watch::channel(false);
    let native = forge_provider_fixtures::EventFixtureProvider::new(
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
    let host = service();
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
    let _registration = forge_provider_fixtures::install(root.path(), native);
    let (session, _) = client.open_session(&root).await?;
    assert_eq!(client.state(&session).await?["session"]["effort"], "xhigh");
    answer.send_replace(true);
    while client.state(&session).await?["session"]["effort"] != "medium" {
        tokio::task::yield_now().await;
    }
    host.sessions.shutdown(Duration::from_secs(5)).await
}
