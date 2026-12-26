//! Prompt sends and recovery during provider startup.
use crate::fixtures::normal_turn_outcome;
use crate::{descriptor, settled};
use forge_harness::error::{Context, Result};
use forge_harness::protocol::configuration::ConfigurationState;
use forge_harness::session::ExchangeState;
use forge_provider_api::{
    FailureDisposition, ProviderError, ProviderErrorKind, ProviderOperation,
    ProviderOperationError, ProviderPhase,
    turn::{RetryDecision, TurnOutcome},
};
use forge_test::protocol::settings::ConfigureSession;
use forge_test::provider::EventFixtureProvider;
use forge_test::{
    SessionFixture,
    provider::{call_tool, step},
};
use std::sync::{
    Arc,
    atomic::{AtomicUsize, Ordering},
};
use std::time::Duration;
use tokio::sync::{mpsc, oneshot};

pub(crate) struct HeldPromptSend {
    native: Arc<EventFixtureProvider>,
    held: oneshot::Receiver<()>,
    pub(crate) release: oneshot::Sender<Result<(), ProviderError>>,
    prompts: mpsc::UnboundedReceiver<String>,
}

#[derive(Clone, Copy)]
enum TurnFailure {
    Rejected,
    RecordedRejection,
    Terminal,
    AccountLimit,
    Uncertain,
}

impl HeldPromptSend {
    pub(crate) async fn start(mut self) -> Result<(SessionFixture, Self)> {
        let providers = crate::MockProvider::default();
        providers.session(self.native.clone());
        let mut test = SessionFixture::builder().provider(providers).open().await?;
        test.submit("First prompt").await?;
        (&mut self.held).await.context("no held send")?;
        Ok((test, self))
    }
}

pub(crate) fn hold_prompt_send(before_send: bool) -> HeldPromptSend {
    let (entered, held) = oneshot::channel();
    let (sent, prompts) = mpsc::unbounded_channel();
    let (release, receiver) = oneshot::channel();
    let first = std::sync::Mutex::new(Some((entered, receiver)));
    let native = forge_test::provider::EventFixtureProvider::new(
        descriptor(),
        move |request, sink, start, cancelled| {
            let sent = sent.clone();
            async move {
                let address = forge_provider_api::TurnAddress {
                    scope: request.scope.clone(),
                    thread_id: request.thread_id.clone(),
                    turn_id: request.turn_id.clone(),
                };
                start.publish_started(1).await?;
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
                    let _ = sent.send(text.clone());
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
                    normal_turn_outcome(),
                ))
            }
        },
    );
    let mut alternate = forge_test::model("fixture-model-next");
    alternate.is_default = false;
    native.with_models(vec![forge_test::model("fixture-model"), alternate]);

    let wait = move || {
        let held = first.lock().unwrap().take();
        async move {
            if let Some((entered, held)) = held {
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
    HeldPromptSend {
        native,
        held,
        release,
        prompts,
    }
}

#[tokio::test]
async fn opening_exchange_is_visible_before_provider_acceptance() -> Result<()> {
    let sending = hold_prompt_send(true);
    let providers = crate::MockProvider::default();
    providers.session(sending.native);
    let mut test = SessionFixture::builder().provider(providers).open().await?;
    let prompt = "Visible before the provider accepts the prompt";
    let input = test.submit(prompt).await?;
    sending.held.await?;
    let opening = test.store.list_exchange(&test.session)?;
    assert_eq!(opening.len(), 1);
    assert_eq!(opening[0].prompt, prompt);
    assert_eq!(opening[0].state(), ExchangeState::Running);
    sending.release.send(Ok(())).unwrap();
    let completed = test.settled(&input).await?;
    assert_eq!(completed.id, opening[0].id);
    assert_eq!(completed.state(), ExchangeState::Complete);
    test.shutdown().await
}

#[tokio::test]
async fn input_queued_during_a_prompt_send_reaches_the_provider_once() -> Result<()> {
    let (mut test, mut sending) = hold_prompt_send(false).start().await?;
    let session = &test.session;
    let client = &mut test.client;
    client.submit(session, "second", "Second prompt").await?;
    assert!(sending.prompts.try_recv().is_err());
    sending.release.send(Ok(())).unwrap();
    for expected in ["First prompt", "Second prompt"] {
        let prompt = sending
            .prompts
            .recv()
            .await
            .context("provider did not receive the prompt")?;
        assert!(prompt.ends_with(expected), "{prompt}");
    }
    test.shutdown().await?;
    assert!(sending.prompts.try_recv().is_err());
    Ok(())
}

#[tokio::test]
async fn stop_acknowledges_during_an_uncertain_send_without_replaying_it() -> Result<()> {
    let (mut test, mut sending) = hold_prompt_send(false).start().await?;
    let session = &test.session;
    let client = &mut test.client;
    let stopped = client.stop(session, "during-send").await?;
    assert!(stopped.input.messages.is_empty(), "{stopped:?}");
    assert_eq!(
        test.store.list_exchange(session)?[0].state(),
        ExchangeState::Cancelled
    );
    let _ = sending
        .release
        .send(Err(ProviderError::MutationUnconfirmed));
    client.submit(session, "second", "Second prompt").await?;
    assert_eq!(
        sending.prompts.recv().await.as_deref(),
        Some("Second prompt")
    );
    let exchanges = settled(&test.store, session, 2).await?;
    assert_eq!(exchanges[1].state(), ExchangeState::Complete);
    assert!(sending.prompts.try_recv().is_err());
    test.shutdown().await
}

#[tokio::test(start_paused = true)]
async fn model_change_waits_for_prompt_send_without_duplication() -> Result<()> {
    for before_send in [true, false] {
        let (mut test, mut sending) = hold_prompt_send(before_send).start().await?;
        let session = &test.session;
        let client = &mut test.client;
        let mut change = Box::pin(client.rpc(
            Some(session),
            ConfigureSession::default().model("fixture-model-next"),
        ));
        tokio::select! {
            result = &mut change => forge_harness::bail!("configuration overtook the prompt send: {result:?}"),
            _ = tokio::time::sleep(Duration::from_secs(1)) => {}
        }
        sending.release.send(Ok(())).unwrap();
        let result = change.await?;
        assert_eq!(result.state, ConfigurationState::Completed, "{result:?}");
        let first = sending.prompts.recv().await.context("opening was lost")?;
        assert!(first.ends_with("First prompt"), "{first}");
        test.shutdown().await?;
        assert!(sending.prompts.try_recv().is_err());
    }
    Ok(())
}

#[tokio::test(start_paused = true)]
async fn shutdown_collects_an_in_flight_send() -> Result<()> {
    let (test, sending) = hold_prompt_send(false).start().await?;
    let session = &test.session;
    let shutdown = test
        .client
        .service
        .sessions
        .shutdown(Duration::from_secs(5));
    tokio::pin!(shutdown);
    tokio::select! {
        result = &mut shutdown => forge_harness::bail!("shutdown returned with a pending send: {result:?}"),
        id = crate::fixtures::pending_cancellation(&test) => { id?; }
    }
    sending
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
    let (mut test, mut turns, mut steering) = crate::fixtures::refused_steer().await?;
    test.submit("Initial input").await?;
    let first = turns.recv().await.context("initial turn missing")?;
    test.submit("Continue with checks").await?;
    steering.recv().await.context("steering not offered")?;
    let initial = first.request.clone();
    first.finish(normal_turn_outcome())?;

    let successor = turns.recv().await.context("follow-up missing")?;
    assert_ne!(
        successor.request.scope.exchange_id,
        initial.scope.exchange_id
    );
    assert_ne!(successor.request.scope.turn_id, initial.scope.turn_id);
    // An unknown check exercises admission without launching a check process.
    let missing = step::check_request("missing");
    let result = call_tool(&successor.request, "check_run", missing.clone()).await?;
    assert!(
        result.is_failure() && result.text.contains("unknown check: missing"),
        "{}",
        result.text
    );
    assert!(initial.tools.iter().any(|tool| tool.name == "check_run"));
    let stale = call_tool(&initial, "check_run", missing).await;
    assert!(stale.is_err(), "predecessor callback must remain revoked");
    successor.finish(normal_turn_outcome())?;
    test.shutdown().await
}

#[tokio::test(start_paused = true)]
async fn failed_interrupt_before_send_returns_the_prompt_and_accepts_new_work() -> Result<()> {
    let sending = hold_prompt_send(true);
    sending.native.with_interrupt_settlement(|_| async {
        Err(forge_provider_api::ProviderOperationError::new(
            forge_provider_api::ProviderOperation::TurnInterrupt,
            forge_provider_api::ProviderErrorKind::Protocol,
        )
        .into())
    });
    let (mut test, mut sending) = sending.start().await?;
    let session = &test.session;
    let client = &mut test.client;
    let stopped = client.stop(session, "cancel-before").await?;
    assert!(stopped.input_suspended);
    assert_eq!(
        stopped.restored_drafts[0].text, "First prompt",
        "{stopped:?}"
    );
    let notice = client
        .wait_for_event::<crate::fixtures::ProviderNotice>(|_, notice| {
            notice.code.as_deref() == Some("stop_interrupt_failed")
        })
        .await?;
    let text = notice.text.context("missing failure")?;
    assert!(text.contains("reopen the session"), "{text}");
    let after = test.chat("New prompt after Stop").await?;
    assert_eq!(after.state(), ExchangeState::Complete);
    while let Ok(prompt) = sending.prompts.try_recv() {
        assert!(
            prompt.ends_with("New prompt after Stop"),
            "unexpected replay: {prompt}"
        );
    }
    test.shutdown().await
}

#[tokio::test]
async fn confirmed_rejection_keeps_the_provider_binding() -> Result<()> {
    assert_binding_opens_after_failure(TurnFailure::Rejected, 1).await
}

#[tokio::test]
async fn retry_after_recorded_rejection_keeps_the_provider_binding() -> Result<()> {
    assert_binding_opens_after_failure(TurnFailure::RecordedRejection, 1).await
}

#[tokio::test]
async fn confirmed_turn_failure_keeps_the_provider_binding() -> Result<()> {
    assert_binding_opens_after_failure(TurnFailure::Terminal, 1).await
}

#[tokio::test]
async fn accounted_quota_failure_keeps_the_binding_without_replaying_input() -> Result<()> {
    assert_binding_opens_after_failure(TurnFailure::AccountLimit, 1).await
}

#[tokio::test]
async fn uncertain_turn_failure_replaces_the_provider_binding() -> Result<()> {
    assert_binding_opens_after_failure(TurnFailure::Uncertain, 2).await
}

async fn assert_binding_opens_after_failure(failure: TurnFailure, expected: usize) -> Result<()> {
    let opens = Arc::new(AtomicUsize::new(0));
    let attempts = Arc::new(AtomicUsize::new(0));
    let native = failing_provider(failure, opens.clone(), attempts.clone());
    crate::with_models(native.clone());
    let providers = crate::MockProvider::default();
    providers.session(native);
    let mut test = SessionFixture::builder().provider(providers).open().await?;

    assert_eq!(
        test.chat("Catalog the field notes").await?.state(),
        ExchangeState::Failed
    );
    if matches!(
        failure,
        TurnFailure::Rejected | TurnFailure::RecordedRejection
    ) {
        // The input queue pauses after history records the rejection. The next prompt resumes it.
        while !test.client.state(&test.session).await?.input.suspended {
            tokio::task::yield_now().await;
        }
    }
    assert_eq!(
        test.chat("Summarize the weather log").await?.state(),
        ExchangeState::Complete
    );
    assert_eq!(attempts.load(Ordering::Relaxed), 2);
    assert_eq!(opens.load(Ordering::Relaxed), expected);
    test.shutdown().await
}

fn failing_provider(
    failure: TurnFailure,
    opens: Arc<AtomicUsize>,
    attempts: Arc<AtomicUsize>,
) -> Arc<EventFixtureProvider> {
    let send_count = attempts.clone();
    EventFixtureProvider::new(descriptor(), move |request, _, start, _| {
        let first = send_count.load(Ordering::Relaxed) == 1;
        async move {
            start.publish_started(1).await?;
            let outcome = match (first, failure) {
                (true, TurnFailure::Uncertain) => TurnOutcome::uncertain_failure(),
                (true, TurnFailure::AccountLimit) => {
                    let failure = ProviderOperationError::new(
                        ProviderOperation::TurnStart,
                        ProviderErrorKind::Quota,
                    )
                    .at_phase(ProviderPhase::ReadingResult, FailureDisposition::Uncertain);
                    return Ok(forge_provider_api::TurnResult::new(
                        TurnOutcome::Failed {
                            error: failure,
                            retry: RetryDecision::NotAllowed,
                        },
                        2,
                        None,
                        request.input_coverage(),
                        Vec::new(),
                        Some(forge_provider_api::CheckpointId::new("weather-log").unwrap()),
                    )
                    .unwrap());
                }
                (true, TurnFailure::Terminal) => TurnOutcome::Failed {
                    error: ProviderOperationError::new(
                        ProviderOperation::TurnStart,
                        ProviderErrorKind::Quota,
                    )
                    .at_phase(ProviderPhase::ReadingResult, FailureDisposition::Unchanged),
                    retry: RetryDecision::NotAllowed,
                },
                _ => normal_turn_outcome(),
            };
            Ok(forge_test::provider::native_result(&request, outcome))
        }
    })
    .with_pre_dispatch(move |request| {
        let first = attempts.fetch_add(1, Ordering::Relaxed) == 0;
        async move {
            if first
                && matches!(
                    failure,
                    TurnFailure::Rejected | TurnFailure::RecordedRejection
                )
            {
                let error = ProviderError::failure(
                    ProviderOperation::TurnStart,
                    ProviderErrorKind::Rejected,
                );
                if matches!(failure, TurnFailure::RecordedRejection) {
                    request
                        .receipt
                        .clone()
                        .record_rejected(error.clone())
                        .await?;
                }
                return Err(error);
            }
            Ok(())
        }
    })
    .with_session_open(move |_| {
        opens.fetch_add(1, Ordering::Relaxed);
        async { Ok(()) }
    })
}

#[tokio::test]
async fn reopening_ignores_an_abandoned_pending_receipt() -> Result<()> {
    let original = SessionFixture::builder().open().await?;
    let session = original.session.clone();
    let state = original.state.clone();
    original.shutdown().await?;
    forge_test::storage::seed_malformed_pending_receipt(&state.path().join("data"), &session)?;
    let mut replacement = SessionFixture::builder()
        .state(state)
        .resume(session)
        .open()
        .await?;
    assert_eq!(
        replacement.chat("Start a new exchange").await?.state(),
        forge_harness::session::ExchangeState::Complete
    );
    replacement.shutdown().await
}

#[tokio::test(start_paused = true)]
async fn failed_restart_rejects_queued_and_later_configuration_without_retry() -> Result<()> {
    let (mut test, mut sending) = hold_prompt_send(false).start().await?;
    let session = &test.session;
    let client = &mut test.client;
    // Restart can reuse the adapter. Fail the next native open on that adapter.
    let (retry, mut retries) = mpsc::unbounded_channel();
    sending.native.with_session_open(move |_| {
        let _ = retry.send(());
        async {
            Err(ProviderError::failure(
                ProviderOperation::ThreadOpen,
                ProviderErrorKind::Initialization,
            ))
        }
    });
    let model = ConfigureSession::default().model("fixture-model-next");
    let (queued, ()) = tokio::join!(client.rpc_response(Some(session), model.clone()), async {
        tokio::time::sleep(Duration::from_millis(100)).await;
        sending
            .release
            .send(Err(ProviderError::MutationUnconfirmed))
            .unwrap();
    });
    let later = client.rpc_response(Some(session), model).await;
    for result in [queued, later] {
        let failure = match result {
            Ok(response) => match response.error() {
                Some(error) => error.message.clone(),
                None => {
                    use forge_harness::protocol::configuration::ConfigurationReceipt;
                    response
                        .decode_result::<ConfigurationReceipt>()?
                        .context("missing configuration receipt")?
                        .error
                        .context("configuration unexpectedly succeeded")?
                }
            },
            Err(error) => format!("{error:#}"),
        };
        assert!(failure.contains("could not be restarted"), "{failure}");
    }
    retries.try_recv().context("no restart attempt")?;
    assert!(retries.try_recv().is_err());
    assert!(sending.prompts.try_recv().is_err());
    test.shutdown().await
}

#[tokio::test(start_paused = true)]
async fn stop_during_native_open_preserves_the_later_session() -> Result<()> {
    let providers = crate::MockProvider::default();
    let mut sending = hold_prompt_send(false);
    sending.release.send(Ok(())).unwrap();
    let (entered, mut opens) = mpsc::unbounded_channel();
    let release = Arc::new(tokio::sync::Notify::new());
    let held = release.clone();
    let first = std::sync::atomic::AtomicBool::new(true);
    sending.native.with_session_open(move |_| {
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
    providers.session(sending.native);
    let mut test = forge_test::SessionFixture::builder()
        .provider(providers)
        .open()
        .await?;
    let session = &test.session;
    let client = &mut test.client;
    client.submit(session, "first", "First prompt").await?;
    opens.recv().await.context("native session never opened")?;
    client.stop(session, "stop-open").await?;
    release.notify_one();
    for text in ["Second prompt", "Follow-up"] {
        assert_eq!(test.chat(text).await?.state(), ExchangeState::Complete);
        let sent = sending
            .prompts
            .try_recv()
            .context("provider did not receive the prompt")?;
        assert!(sent.ends_with(text), "{sent}");
    }
    assert!(sending.prompts.try_recv().is_err());
    test.shutdown().await
}

async fn failed_session() -> Result<(SessionFixture, forge_test::provider::FailedRestart)> {
    let providers = crate::MockProvider::default();
    let failure = forge_test::provider::failed_restart();
    providers.session(failure.provider.clone());
    Ok((
        SessionFixture::builder().provider(providers).open().await?,
        failure,
    ))
}

async fn resume_epoch(test: &mut SessionFixture) -> Result<String> {
    let request = forge_harness::protocol::session::ResumeSession {
        session_id: test.session.clone(),
    };
    Ok(test
        .client
        .rpc(Some(&test.session), request)
        .await?
        .runtime_epoch)
}

#[tokio::test(start_paused = true)]
async fn resuming_a_failed_session_invalidates_the_old_document() -> Result<()> {
    use forge_buffer::identity::{DocumentId, ViewId};
    use forge_harness::session::timeline::ViewRequest;
    let (mut test, failure) = failed_session().await?;
    let before = resume_epoch(&mut test).await?;
    let document = DocumentId("failed-owner".into());
    test.client
        .service
        .document(
            Some(test.session.clone()),
            ViewRequest::Open {
                document: document.clone(),
                view: ViewId("editor".into()),
                width: Default::default(),
            },
        )
        .await?;
    test.submit("This turn fails").await?;
    failure.started.await?;
    failure.finish.send(()).unwrap();
    tokio::time::sleep(Duration::from_secs(60)).await;

    assert_ne!(before, resume_epoch(&mut test).await?);
    let error = test
        .client
        .service
        .document(
            Some(test.session.clone()),
            ViewRequest::Snapshot { document },
        )
        .await
        .err()
        .expect("replacement served the closed document");
    assert!(
        format!("{error:#}").contains("session presentation is not open"),
        "{error:#}"
    );
    test.shutdown().await
}

#[tokio::test(start_paused = true)]
async fn resuming_a_failed_session_reopens_history_without_sending_old_drafts() -> Result<()> {
    use forge_buffer::identity::{DocumentId, ViewId};
    use forge_harness::protocol::session::{Attachment, ResumeSession, SessionSnapshot};

    #[derive(serde::Serialize)]
    struct ResumeWithView {
        session_id: String,
        attachment: Attachment,
    }
    impl forge_protocol::RpcRequest for ResumeWithView {
        const METHOD: &'static str = <ResumeSession as forge_protocol::RpcRequest>::METHOD;
        type Response = SessionSnapshot;
    }

    let (mut test, mut failure) = failed_session().await?;
    test.submit("This turn fails").await?;
    failure.started.await?;
    test.client
        .queue(&test.session, "later", "Queued follow-up")
        .await?;
    test.client
        .submit(&test.session, "auto", "Unconfirmed steering")
        .await?;
    failure.finish.send(()).unwrap();
    tokio::time::sleep(Duration::from_secs(60)).await;
    let queue = test
        .client
        .rpc(
            Some(&test.session),
            forge_test::protocol::input::GetInput {},
        )
        .await?;
    let messages = queue.messages;
    assert_eq!(
        messages
            .iter()
            .map(|item| item.id.as_str())
            .collect::<Vec<_>>(),
        ["auto", "later"]
    );

    // An attached view starts the provider without waiting for a prompt. `Client::transcript`
    // reads through the same document, since a session has one.
    let reopen = ResumeWithView {
        session_id: test.session.clone(),
        attachment: Attachment {
            editor_instance_id: "editor".into(),
            request_id: "reopen".into(),
            document_id: DocumentId("owner-transcript".into()),
            view_id: ViewId("owner-view".into()),
            width: Default::default(),
            viewport_rows: None,
        },
    };
    let client = &mut test.client;
    client.rpc(Some(&test.session), reopen).await?;
    let restored = client.transcript(&test.session).await?;
    assert!(restored.contains("This turn fails"), "{restored}");
    let queue = client
        .rpc(
            Some(&test.session),
            forge_test::protocol::input::GetInput {},
        )
        .await?;
    assert!(queue.messages.is_empty(), "{queue:?}");

    let prompt = "Answer after the reopen";
    assert_eq!(test.chat(prompt).await?.state(), ExchangeState::Complete);
    assert_eq!(test.store.list_exchange(&test.session)?.len(), 2);
    let sent = failure
        .resumed
        .try_recv()
        .context("replacement received no prompt")?;
    assert!(sent.ends_with(prompt), "{sent}");
    assert!(failure.resumed.try_recv().is_err());
    let transcript = test.client.transcript(&test.session).await?;
    assert!(transcript.contains(prompt), "{transcript}");
    test.shutdown().await
}

#[tokio::test]
async fn retrying_an_uncertain_send_delivers_the_prompt_once_more() -> Result<()> {
    let (mut test, mut sending) = hold_prompt_send(false).start().await?;
    let session = &test.session;
    let client = &mut test.client;
    let _ = sending
        .release
        .send(Err(ProviderError::MutationUnconfirmed));
    let snapshot =
        loop {
            let input = client.state(session).await?.input;
            if input.messages.iter().any(|message| {
                message.status() == forge_harness::protocol::input::InputStatus::Failed
            }) {
                break input;
            }
            tokio::task::yield_now().await;
        };
    let message = &snapshot.messages[0];
    let mut retry = forge_harness::protocol::input::ApplyInput::new(
        "retry",
        forge_harness::protocol::input::InputAction::Retry {
            id: message.id.clone(),
            revision: message.revision,
        },
    );
    retry.operation.pause_revision = snapshot.pause_revision;
    assert!(sending.prompts.try_recv().is_err());
    client.rpc(Some(session), retry).await?;
    let prompt = sending.prompts.recv().await.context("the retry was lost")?;
    assert!(prompt.ends_with("First prompt"), "{prompt}");
    test.shutdown().await?;
    assert!(sending.prompts.try_recv().is_err());
    Ok(())
}
