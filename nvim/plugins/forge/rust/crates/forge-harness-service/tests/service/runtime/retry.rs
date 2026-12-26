use super::super::descriptor;
use forge_harness::error::Result;
use forge_harness::session::ExchangeState;
use forge_provider_api::{
    ProviderErrorKind, ProviderOperation, ProviderOperationError, TestMessageContent,
    forge::{TaskStep, TurnInput, TurnKind},
    turn::{RetryDecision, TurnEndReason, TurnOutcome},
};
use forge_test::provider::{EventFixtureProvider, activity, address, message, native_result};
use std::sync::{
    Arc,
    atomic::{AtomicUsize, Ordering},
};

/// A retry must continue the original exchange without resending the user's prompt.
#[tokio::test(start_paused = true)]
async fn transient_failure_retries_a_continuation_and_stops_at_the_terminal_outcome() -> Result<()>
{
    retry_until(ExchangeState::Complete).await
}

#[tokio::test(start_paused = true)]
async fn native_interruption_stops_the_retry_sequence() -> Result<()> {
    retry_until(ExchangeState::Interrupted).await
}

/// Stop during the provider's retry delay and let the next input start immediately.
#[tokio::test(start_paused = true)]
async fn stop_during_retry_delay_releases_the_exchange() -> Result<()> {
    use forge_harness::session::phase::SessionPhase;
    use std::time::Duration;

    #[derive(serde::Deserialize)]
    struct StatusUpdate {
        status: SessionPhase,
    }

    let providers = crate::MockProvider::default();
    let (sent, mut started) = tokio::sync::mpsc::unbounded_channel();
    let attempts = Arc::new(AtomicUsize::default());
    let native = EventFixtureProvider::new(descriptor(), move |request, _, start, _| {
        let first = attempts.fetch_add(1, Ordering::SeqCst) == 0;
        let _ = sent.send(request.scope.exchange_id.clone());
        async move {
            start.publish_started(1).await?;
            let outcome = if first {
                TurnOutcome::Failed {
                    error: ProviderOperationError::new(
                        ProviderOperation::TurnStart,
                        ProviderErrorKind::Runtime,
                    ),
                    retry: RetryDecision::Allowed {
                        retry_after: Some(Duration::from_secs(300)),
                    },
                }
            } else {
                TurnOutcome::Completed {
                    stop_reason: TurnEndReason::Normal,
                }
            };
            Ok(native_result(&request, outcome)
                .with_failure_message(Some("try again later".to_owned())))
        }
    });
    providers.session(crate::with_models(native));
    let mut test = forge_test::SessionFixture::builder()
        .provider(providers)
        .open()
        .await?;
    let client = &mut test.client;
    let session = &test.session;
    client
        .submit(session, "inventory", "Count the pear trees")
        .await?;
    let first = started
        .recv()
        .await
        .expect("first prompt reached the provider");
    client
        .wait_for_event::<StatusUpdate>(|name, update| {
            name == "document_changed"
                && matches!(update.status, SessionPhase::RetryingProvider { .. })
        })
        .await?;

    tokio::time::timeout(Duration::from_secs(30), async {
        assert!(
            client
                .stop(session, "stop-inventory")
                .await?
                .input_suspended
        );
        client
            .submit(session, "map", "Draw the orchard paths")
            .await?;
        let next = started
            .recv()
            .await
            .expect("next prompt reached the provider");
        assert_ne!(next, first);
        Ok::<_, forge_harness::error::HarnessError>(())
    })
    .await
    .expect("next prompt must start before the retry delay ends")?;
    let exchanges = crate::settled(&test.store, session, 2).await?;
    assert_eq!(exchanges[0].state(), ExchangeState::Cancelled);
    assert_eq!(exchanges[1].state(), ExchangeState::Complete);
    tokio::time::resume();
    test.shutdown().await
}

/// Settle an unknown result and accept the next prompt on the same open binding.
#[tokio::test]
async fn unknown_outcome_settles_without_retry_or_reopening() -> Result<()> {
    let providers = crate::MockProvider::default();
    let attempts = Arc::new(AtomicUsize::default());
    let invoked = attempts.clone();
    let opens = Arc::new(AtomicUsize::default());
    let opened = opens.clone();
    let native = EventFixtureProvider::new(descriptor(), move |request, sink, start, _| {
        let first = invoked.fetch_add(1, Ordering::SeqCst) == 0;
        async move {
            start.publish_started(1).await?;
            if first {
                return Ok(native_result(&request, TurnOutcome::Unknown));
            }
            for event in message(
                &address(&request.scope),
                "survey",
                Some(TestMessageContent::Response),
                "Survey received",
            ) {
                sink.send_wait(activity(event)?).await?;
            }
            Ok(native_result(
                &request,
                TurnOutcome::Completed {
                    stop_reason: TurnEndReason::Normal,
                },
            ))
        }
    });
    native.with_session_open(move |_| {
        opened.fetch_add(1, Ordering::SeqCst);
        async { Ok(()) }
    });
    providers.session(crate::with_models(native));
    let mut test = forge_test::SessionFixture::builder()
        .provider(providers)
        .open()
        .await?;
    test.client
        .submit(&test.session, "meadow", "Survey the meadow")
        .await?;
    let first = crate::settled(&test.store, &test.session, 1)
        .await?
        .remove(0);
    assert_eq!(first.state(), ExchangeState::Unknown);
    assert!(first.provider_retry.is_none());
    assert_eq!(attempts.load(Ordering::SeqCst), 1);

    test.client
        .submit(&test.session, "orchard", "Survey the orchard")
        .await?;
    let exchanges = crate::settled(&test.store, &test.session, 2).await?;
    assert!(
        exchanges
            .iter()
            .any(|entry| entry.state() == ExchangeState::Complete)
    );
    assert_eq!(attempts.load(Ordering::SeqCst), 2);
    assert_eq!(opens.load(Ordering::SeqCst), 1);
    test.shutdown().await
}

/// Keep the goal available to the user when its turn has no confirmed result.
#[tokio::test]
async fn unknown_outcome_does_not_advance_a_goal() -> Result<()> {
    let providers = crate::MockProvider::default();
    let attempts = Arc::new(AtomicUsize::default());
    let invoked = attempts.clone();
    let native = EventFixtureProvider::new(descriptor(), move |request, _, start, _| {
        invoked.fetch_add(1, Ordering::SeqCst);
        async move {
            start.publish_started(1).await?;
            Ok(native_result(&request, TurnOutcome::Unknown))
        }
    });
    providers.session(crate::with_models(native));
    let mut test = forge_test::SessionFixture::builder()
        .provider(providers)
        .open()
        .await?;
    test.client
        .rpc(
            Some(&test.session),
            forge_test::protocol::task::TaskCommand::goal("survey", "Survey the orchard"),
        )
        .await?;
    let exchange = crate::settled(&test.store, &test.session, 1)
        .await?
        .remove(0);
    assert_eq!(exchange.state(), ExchangeState::Unknown);
    let task = test.client.state(&test.session).await?.session.active_task;
    assert!(task.is_some_and(|task| !task.status().terminal()));
    assert_eq!(attempts.load(Ordering::SeqCst), 1);
    test.shutdown().await
}

async fn retry_until(terminal: ExchangeState) -> Result<()> {
    let providers = crate::MockProvider::default();
    let attempts = Arc::new(AtomicUsize::default());
    let invoked = attempts.clone();
    let (sent, mut started) = tokio::sync::mpsc::unbounded_channel();
    let native = EventFixtureProvider::new(descriptor(), move |request, sink, start, _| {
        let attempt = invoked.fetch_add(1, Ordering::SeqCst) + 1;
        let _ = sent.send(attempt);
        async move {
            start.publish_started(1).await?;
            if attempt > 1 {
                assert_eq!(
                    request.input,
                    TurnInput::new(TurnKind::TaskStep {
                        step: TaskStep::RetryContinue
                    })
                );
            }
            let outcome = if attempt == 1 {
                TurnOutcome::Failed {
                    error: ProviderOperationError::new(
                        ProviderOperation::TurnStart,
                        ProviderErrorKind::Runtime,
                    ),
                    retry: RetryDecision::Allowed { retry_after: None },
                }
            } else if terminal == ExchangeState::Interrupted {
                TurnOutcome::Interrupted
            } else {
                for event in message(
                    &address(&request.scope),
                    "recovered",
                    Some(TestMessageContent::Response),
                    "Recovered",
                ) {
                    sink.send_wait(activity(event)?).await?;
                }
                TurnOutcome::Completed {
                    stop_reason: TurnEndReason::Normal,
                }
            };
            Ok(native_result(&request, outcome)
                .with_failure_message(Some(format!("failure on attempt {attempt}"))))
        }
    });
    providers.session(crate::with_models(native));
    let mut test = forge_test::SessionFixture::builder()
        .provider(providers)
        .open()
        .await?;
    test.client
        .submit(&test.session, "original", "Read the report")
        .await?;
    assert_eq!(started.recv().await, Some(1));
    assert_eq!(started.recv().await, Some(2));
    let completed = crate::settled(&test.store, &test.session, 1)
        .await?
        .remove(0);
    assert_eq!(completed.state(), terminal);
    assert!(completed.provider_retry.is_none());
    assert_eq!(attempts.load(Ordering::SeqCst), 2);
    tokio::time::resume();
    test.shutdown().await
}
