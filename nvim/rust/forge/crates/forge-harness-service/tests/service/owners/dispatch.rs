//! Native dispatch stalls before confirmation while the service continues accepting commands.
use super::{
    Client, Context, Duration, EventFixtureProvider, Result, descriptor, json, service, settled,
};
use forge_harness::exchange::ExchangeState;
use forge_provider_api::ProviderError;
use std::sync::Arc;
use tokio::sync::{mpsc, oneshot};

struct Dispatch {
    native: Arc<EventFixtureProvider>,
    held: mpsc::UnboundedReceiver<()>,
    release: oneshot::Sender<Result<(), ProviderError>>,
    prompts: mpsc::UnboundedReceiver<String>,
}

fn dispatch(before_send: bool) -> Result<Dispatch> {
    let (entered, held) = mpsc::unbounded_channel();
    let (dispatched, prompts) = mpsc::unbounded_channel();
    let (release, receiver) = oneshot::channel();
    let first = std::sync::Mutex::new(Some(receiver));
    let native = forge_test::provider::EventFixtureProvider::new(
        descriptor(),
        move |request, sink, start, cancelled| {
            let dispatched = dispatched.clone();
            async move {
                let address = forge_provider_api::TurnAddress {
                    scope: request.scope.clone(),
                    thread_id: request.thread_id.clone(),
                    turn_id: request.turn_id.clone(),
                };
                start.observed(1).await?;
                // A provider that was interrupted before its response stops without output.
                if *cancelled.borrow() {
                    return Ok(forge_test::provider::native_result(
                        &request,
                        forge_provider_api::turn::TurnOutcome::Interrupted,
                    ));
                }
                if let Some(forge_provider_api::input::PromptInput::Text(text)) =
                    request.input.user_input()
                {
                    let _ = dispatched.send(text.clone());
                }
                // Each turn replies under its own message identity, as a provider does.
                let reply_id = format!("reply-{}", address.turn_id.as_str());
                for event in forge_test::provider::message(
                    &address,
                    reply_id,
                    Some(forge_provider_api::TestMessageContent::Response),
                    "Reply",
                ) {
                    sink.send_wait(forge_test::provider::activity(event)?)
                        .await?;
                }
                Ok(forge_test::provider::native_result(
                    &request,
                    forge_provider_api::turn::TurnOutcome::Completed {
                        stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                    },
                ))
            }
        },
    );
    native.with_models(vec![
        serde_json::from_value(json!({
            "id":"fixture-model", "reasoning":["low","medium","high"],
            "context_window":[], "vision":false, "is_default":true,
        }))?,
        serde_json::from_value(json!({
            "id":"fixture-model-next", "reasoning":["low","medium","high"],
            "context_window":[], "vision":false, "is_default":false,
        }))?,
    ]);

    let wait = move || {
        let held = first.lock().unwrap().take();
        let entered = entered.clone();
        async move {
            if let Some(held) = held {
                let _ = entered.send(());
                return held
                    .await
                    .unwrap_or(Err(ProviderError::MutationUnconfirmed));
            }
            Ok(())
        }
    };
    if before_send {
        native.with_pre_dispatch(move |_| wait());
    } else {
        native.with_sending(move |_, _| wait());
    }
    Ok(Dispatch {
        native,
        held,
        release,
        prompts,
    })
}

#[tokio::test]
async fn direct_input_is_admitted_during_dispatch_and_delivered_once() -> Result<()> {
    let providers = crate::MockProvider::default();
    let mut dispatch = dispatch(false)?;
    providers.session(dispatch.native);
    let mut test = forge_test::Test::new().provider(providers).await?;
    let session = &test.session;
    let client = &mut test.client;
    client.submit(session, "first", "First prompt").await?;
    dispatch.held.recv().await.context("no held send")?;
    client.submit(session, "second", "Second prompt").await?;
    assert!(dispatch.prompts.try_recv().is_err());
    dispatch.release.send(Ok(())).unwrap();
    for expected in ["First prompt", "Second prompt"] {
        let prompt = dispatch.prompts.recv().await.context("missing delivery")?;
        assert!(prompt.ends_with(expected), "{prompt}");
    }
    test.shutdown().await?;
    assert!(dispatch.prompts.try_recv().is_err());
    Ok(())
}

#[tokio::test]
async fn stop_acknowledges_during_an_uncertain_send_without_replaying_it() -> Result<()> {
    let providers = crate::MockProvider::default();
    let mut dispatch = dispatch(false)?;
    providers.session(dispatch.native);
    let mut test = forge_test::Test::new().provider(providers).await?;
    let session = &test.session;
    let client = &mut test.client;
    client.submit(session, "first", "First prompt").await?;
    dispatch.held.recv().await.context("no held send")?;
    let stopped = client.stop(session, "during-send").await?;
    assert_eq!(stopped["input"]["messages"], json!([]), "{stopped}");
    assert_eq!(
        test.store.list_exchange(session)?[0].state(),
        ExchangeState::Cancelled
    );
    let _ = dispatch
        .release
        .send(Err(ProviderError::MutationUnconfirmed));
    client.submit(session, "second", "Second prompt").await?;
    assert_eq!(
        dispatch.prompts.recv().await.as_deref(),
        Some("Second prompt")
    );
    let exchanges = settled(&test.store, session, 2).await?;
    assert_eq!(exchanges[1].state(), ExchangeState::Complete);
    assert!(dispatch.prompts.try_recv().is_err());
    test.shutdown().await
}

#[tokio::test(start_paused = true)]
async fn model_change_waits_for_dispatch_without_sending_the_prompt_twice() -> Result<()> {
    for before_send in [true, false] {
        let providers = crate::MockProvider::default();
        let mut dispatch = dispatch(before_send)?;
        providers.session(dispatch.native);
        let mut test = forge_test::Test::new().provider(providers).await?;
        let session = &test.session;
        let client = &mut test.client;
        client.submit(session, "first", "First prompt").await?;
        dispatch.held.recv().await.context("no held send")?;
        let mut change = Box::pin(client.call(
            Some(session),
            "session.active.configure",
            json!({"model":"fixture-model-next"}),
        ));
        tokio::select! {
            result = &mut change => anyhow::bail!("configuration overtook dispatch: {result:?}"),
            _ = tokio::time::sleep(Duration::from_secs(1)) => {}
        }
        dispatch.release.send(Ok(())).unwrap();
        let result = change.await?;
        assert_eq!(result["state"], "completed", "{result}");
        let first = dispatch.prompts.recv().await.context("opening was lost")?;
        assert!(first.ends_with("First prompt"), "{first}");
        test.shutdown().await?;
        assert!(dispatch.prompts.try_recv().is_err());
    }
    Ok(())
}

#[tokio::test(start_paused = true)]
async fn shutdown_collects_an_in_flight_send() -> Result<()> {
    let providers = crate::MockProvider::default();
    let mut dispatch = dispatch(false)?;
    providers.session(dispatch.native);
    let mut test = forge_test::Test::new().provider(providers).await?;
    let session = &test.session;
    let client = &mut test.client;
    client.submit(session, "first", "First prompt").await?;
    dispatch.held.recv().await.context("no held send")?;
    let shutdown = client.service.sessions.shutdown(Duration::from_secs(5));
    tokio::pin!(shutdown);
    loop {
        tokio::select! {
            result = &mut shutdown => anyhow::bail!("shutdown returned with a pending send: {result:?}"),
            _ = tokio::task::yield_now() => {
                if test.store.list_exchange(session)?[0].cancellation_requested {
                    break;
                }
            }
        }
    }
    dispatch
        .release
        .send(Ok(()))
        .expect("send was dropped before collection");
    shutdown.await?;
    assert_eq!(
        test.store.list_exchange(session)?[0].state(),
        ExchangeState::Cancelled
    );
    Ok(())
}

#[tokio::test(start_paused = true)]
async fn deferred_followup_can_start_checks() -> Result<()> {
    let providers = crate::MockProvider::default();
    let missing_check = || json!({"check":"missing","operation":"run","select":{"type":"all"}});
    let (started, mut starts) = tokio::sync::mpsc::unbounded_channel();
    let (checked, mut checks) = tokio::sync::mpsc::unbounded_channel();
    let (steered, mut steering) = tokio::sync::mpsc::unbounded_channel();
    let gate = Arc::new(tokio::sync::Semaphore::new(0));
    let provider_gate = gate.clone();
    let native = forge_test::provider::EventFixtureProvider::new(
        descriptor(),
        move |request, _sink, start, _cancelled| {
            let started = started.clone();
            let checked = checked.clone();
            let gate = provider_gate.clone();
            async move {
                start.observed(1).await?;
                if request.input.user_input().is_some_and(|input| {
                    matches!(input, forge_provider_api::PromptInput::Text(text) if text == "Initial input")
                }) {
                    let _ = started.send(request.clone());
                    forge_test::provider::wait_gate(&gate).await?;
                } else {
                    // The owner rejects this ID after admission, without launching a process.
                    let result =
                        forge_test::provider::call_tool(&request, "check_run", missing_check())
                            .await;
                    let _ = checked.send((request.scope.clone(), result));
                }
                Ok(forge_test::provider::native_result(
                    &request,
                    forge_provider_api::turn::TurnOutcome::Completed {
                        stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                    },
                ))
            }
        },
    );
    native.with_steering(move |_| {
        let steered = steered.clone();
        async move {
            let _ = steered.send(());
            Err(forge_provider_api::ProviderError::NotConsumed)
        }
    });

    providers.session(crate::with_models(native)?);
    let mut test = forge_test::Test::new().provider(providers).await?;
    let session = &test.session;
    let client = &mut test.client;
    client.submit(session, "initial", "Initial input").await?;
    let initial = starts.recv().await.context("initial invocation missing")?;
    tokio::time::sleep(Duration::from_secs(1)).await;
    client
        .submit(session, "followup", "Continue with checks")
        .await?;
    steering
        .recv()
        .await
        .context("follow-up was not offered as steering")?;
    gate.add_permits(1);
    let (scope, result) = checks
        .recv()
        .await
        .context("successor check result missing")?;
    assert_ne!(scope.exchange_id, initial.scope.exchange_id);
    assert_ne!(scope.turn_id, initial.scope.turn_id);
    let result = result?;
    assert!(
        result.to_string().contains("unknown check: missing"),
        "{result}"
    );
    assert!(initial.tools.iter().any(|tool| tool.name == "check_run"));
    let stale = forge_test::provider::call_tool(&initial, "check_run", missing_check()).await;
    assert!(stale.is_err(), "predecessor callback must remain revoked");

    test.shutdown().await
}

#[tokio::test(start_paused = true)]
async fn failed_interrupt_before_dispatch_returns_the_prompt_and_accepts_new_work() -> Result<()> {
    let providers = crate::MockProvider::default();
    let mut dispatch = dispatch(true)?;
    dispatch.native.with_interrupt_settlement(|_| async {
        Err(forge_provider_api::ProviderFailure::new(
            forge_provider_api::ProviderOperation::TurnInterrupt,
            forge_provider_api::ProviderFailureKind::Protocol,
        )
        .into())
    });
    providers.session(dispatch.native);
    let mut test = forge_test::Test::new().provider(providers).await?;
    let session = &test.session;
    let client = &mut test.client;
    client.submit(session, "before", "First prompt").await?;
    dispatch.held.recv().await.context("no held preparation")?;
    let stopped = client.stop(session, "cancel-before").await?;
    assert_eq!(stopped["input_suspended"], true, "{stopped}");
    assert_eq!(
        stopped["restored_drafts"][0]["text"], "First prompt",
        "{stopped}"
    );
    loop {
        let frame = client.frame().await?;
        if frame["payload"]["code"] == "stop_interrupt_failed" {
            let text = frame["payload"]["text"]
                .as_str()
                .context("missing failure")?;
            assert!(text.contains("restarts the provider"), "{text}");
            break;
        }
    }
    client
        .submit(session, "next", "New prompt after Stop")
        .await?;
    tokio::time::sleep(Duration::from_secs(30)).await;
    let history = test.store.list_exchange(session)?;
    assert!(history.iter().any(
        |exchange| exchange.input_message_id.as_deref() == Some("next")
            && exchange.state() == ExchangeState::Complete
    ));
    while let Ok(prompt) = dispatch.prompts.try_recv() {
        assert!(
            prompt.ends_with("New prompt after Stop"),
            "unexpected replay: {prompt}"
        );
    }
    test.shutdown().await
}

#[tokio::test]
async fn corrupt_pending_receipt_rejects_prompts_with_the_recovery_cause() -> Result<()> {
    use forge_harness::storage::state;
    let root = tempfile::tempdir()?;
    let first = service();
    let (session, store) = Client::new(&first).open_session(&root).await?;
    drop(store);
    first.sessions.shutdown(Duration::from_secs(5)).await?;
    {
        #[expect(
            clippy::disallowed_methods,
            reason = "seed malformed recovery data while the session is closed"
        )]
        let database = rusqlite::Connection::open(state::database(&root.path().join("data")))?;
        database.execute(
            "INSERT INTO command_receipt(session_id, command_id, request_json, state)
             VALUES(?1, 'broken', 'invalid-json', 'pending')",
            [&session],
        )?;
    }
    let replacement = service();
    let mut options = super::super::initialize(&root)?;
    options.session_id = Some(session.clone());
    replacement
        .open_session(1, options)
        .await?
        .result()
        .context("session did not reopen")?;
    let mut client = Client::new(&replacement);
    let response = client
        .request(
            Some(&session),
            "session.active.prompt.submit",
            json!({"operation_id":"unavailable-input","text":"keep my draft"}),
        )
        .await?;
    assert_eq!(
        response["error"]["code"], "session_unavailable",
        "{response}"
    );
    let message = response["error"]["message"]
        .as_str()
        .context("missing recovery cause")?;
    assert!(
        message.contains("Recover owner state") && message.contains("malformed JSON"),
        "{message}"
    );
    replacement.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test(start_paused = true)]
async fn failed_restart_rejects_queued_and_later_configuration_without_retry() -> Result<()> {
    let providers = crate::MockProvider::default();
    use forge_provider_api::{ProviderFailureKind, ProviderOperation};
    let mut dispatch = dispatch(false)?;
    providers.session(dispatch.native.clone());
    let mut test = forge_test::Test::new().provider(providers).await?;
    let session = &test.session;
    let client = &mut test.client;
    client.submit(session, "first", "First prompt").await?;
    dispatch.held.recv().await.context("no held send")?;
    // Restart can reuse the adapter. Fail the next native open on that adapter.
    let (retry, mut retries) = mpsc::unbounded_channel();
    dispatch.native.with_session_open(move |_| {
        let _ = retry.send(());
        async {
            Err(ProviderError::failure(
                ProviderOperation::ThreadOpen,
                ProviderFailureKind::Initialization,
            ))
        }
    });
    let method = "session.active.configure";
    let model = json!({"model":"fixture-model-next"});
    let (queued, ()) = tokio::join!(
        client.request(Some(session), method, model.clone()),
        async {
            tokio::time::sleep(Duration::from_millis(100)).await;
            dispatch
                .release
                .send(Err(ProviderError::MutationUnconfirmed))
                .unwrap();
        }
    );
    let later = client.request(Some(session), method, model).await;
    for result in [queued, later] {
        let failure = match result {
            Ok(response) => response.to_string(),
            Err(error) => format!("{error:#}"),
        };
        assert!(failure.contains("could not be restarted"), "{failure}");
    }
    retries.try_recv().context("no restart attempt")?;
    assert!(retries.try_recv().is_err());
    assert!(dispatch.prompts.try_recv().is_err());
    test.shutdown().await
}

#[tokio::test(start_paused = true)]
async fn stop_during_native_open_preserves_the_later_conversation() -> Result<()> {
    let providers = crate::MockProvider::default();
    let mut dispatch = dispatch(false)?;
    dispatch.release.send(Ok(())).unwrap();
    let (entered, mut opens) = mpsc::unbounded_channel();
    let release = Arc::new(tokio::sync::Notify::new());
    let held = release.clone();
    let first = std::sync::atomic::AtomicBool::new(true);
    dispatch.native.with_session_open(move |_| {
        let first = first.swap(false, std::sync::atomic::Ordering::AcqRel);
        let entered = entered.clone();
        let held = held.clone();
        async move {
            if first {
                let _ = entered.send(());
                held.notified().await;
            }
            Ok(())
        }
    });
    providers.session(dispatch.native);
    let mut test = forge_test::Test::new().provider(providers).await?;
    let session = &test.session;
    let client = &mut test.client;
    client.submit(session, "first", "First prompt").await?;
    opens.recv().await.context("native session never opened")?;
    client.stop(session, "stop-open").await?;
    release.notify_one();
    for (id, text) in [("second", "Second prompt"), ("third", "Follow-up")] {
        client.submit(session, id, text).await?;
        tokio::time::sleep(Duration::from_secs(1)).await;
        let delivered = dispatch
            .prompts
            .try_recv()
            .context("native delivery missing")?;
        assert!(delivered.ends_with(text), "{delivered}");
        let history = test.store.list_exchange(session)?;
        assert!(
            history
                .iter()
                .any(|exchange| exchange.input_message_id.as_deref() == Some(id)
                    && exchange.state() == ExchangeState::Complete)
        );
    }
    assert!(dispatch.prompts.try_recv().is_err());
    test.shutdown().await
}

/// A replacement owner must invalidate the old document and leave unsent drafts in recall.
#[tokio::test(start_paused = true)]
async fn resuming_a_failed_owner_reopens_history_without_sending_old_drafts() -> Result<()> {
    let providers = crate::MockProvider::default();
    use super::PresentationRequest;
    use forge_buffer::identity::{DocumentId, ViewId};
    let mut failure = forge_test::provider::failed_restart();
    providers.session(failure.provider.clone());
    let mut test = forge_test::Test::new().provider(providers).await?;
    let session = &test.session;
    let client = &mut test.client;
    let resume = json!({"session_id":session});
    let before = client
        .call(Some(session), "session.resume", resume.clone())
        .await?;
    let document = DocumentId("failed-owner".into());
    client
        .service
        .document(
            Some(session.clone()),
            PresentationRequest::Open {
                document: document.clone(),
                view: ViewId("editor".into()),
                width: Default::default(),
            },
            &client.sink,
        )
        .await?;
    client.submit(session, "failed", "This turn fails").await?;
    failure.started.await?;
    client.queue(session, "later", "Queued follow-up").await?;
    client
        .submit(session, "auto", "Unconfirmed steering")
        .await?;
    failure.finish.send(()).unwrap();
    tokio::time::sleep(Duration::from_secs(60)).await;
    let queue = client
        .call(Some(session), "session.active.input.get", json!({}))
        .await?;
    let messages = queue["messages"].as_array().context("missing queue")?;
    assert_eq!(
        messages.iter().map(|item| &item["id"]).collect::<Vec<_>>(),
        ["auto", "later"],
        "{queue}"
    );
    let resumed = client.call(Some(session), "session.resume", resume).await?;
    let epoch = resumed["runtime_epoch"]
        .as_str()
        .context("missing replacement epoch")?;
    assert_ne!(
        before["runtime_epoch"]
            .as_str()
            .context("missing original epoch")?,
        epoch
    );
    let error = client
        .service
        .document(
            Some(session.clone()),
            PresentationRequest::Snapshot { document },
            &client.sink,
        )
        .await
        .expect_err("replacement served the closed document");
    assert!(
        format!("{error:#}").contains("session presentation is not open"),
        "{error:#}"
    );
    client
        .service
        .sessions
        .start_provider_session(session, &client.sink)
        .await?;
    let restored = client.transcript(session).await?;
    assert!(restored.contains("This turn fails"), "{restored}");
    let queue = client
        .call(Some(session), "session.active.input.get", json!({}))
        .await?;
    assert_eq!(queue["messages"], json!([]), "{queue}");
    client
        .submit(session, "after", "Answer after the reopen")
        .await?;
    tokio::time::sleep(Duration::from_secs(5)).await;
    let history = test.store.list_exchange(session)?;
    assert_eq!(history.len(), 2);
    let after = history
        .iter()
        .find(|item| item.input_message_id.as_deref() == Some("after"))
        .context("new input missing after recovery")?;
    let transcript = client.transcript(session).await?;
    assert_eq!(after.state(), ExchangeState::Complete, "{transcript}");
    let delivered = failure
        .resumed
        .try_recv()
        .context("replacement received no prompt")?;
    assert!(
        delivered.ends_with("Answer after the reopen"),
        "{delivered}"
    );
    assert!(failure.resumed.try_recv().is_err());
    assert!(
        transcript.contains("Answer after the reopen"),
        "{transcript}"
    );
    test.shutdown().await
}
