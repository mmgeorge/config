use super::super::{Client, descriptor, install, service, settled};
use anyhow::Result;
use forge_harness::exchange::ExchangeState;
use forge_provider_api::{
    ProviderFailure, ProviderFailureKind, ProviderOperation, TestMessageContent,
    forge::{TaskStep, TurnInput, TurnKind},
    turn::{RetryDecision, TurnCompletionReason, TurnOutcome},
};
use forge_provider_fixtures::{EventFixtureProvider, activity, address, message, native_result};
use std::{
    sync::{
        Arc,
        atomic::{AtomicUsize, Ordering},
    },
    time::Duration,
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

async fn retry_until(terminal: ExchangeState) -> Result<()> {
    let root = tempfile::tempdir()?;
    let attempts = Arc::new(AtomicUsize::default());
    let invoked = attempts.clone();
    let (sent, mut started) = tokio::sync::mpsc::unbounded_channel();
    let native = EventFixtureProvider::new(descriptor(), move |request, sink, start, _| {
        let attempt = invoked.fetch_add(1, Ordering::SeqCst) + 1;
        let _ = sent.send(attempt);
        async move {
            start.observed(1).await?;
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
                    error: ProviderFailure::new(
                        ProviderOperation::TurnStart,
                        ProviderFailureKind::Runtime,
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
                    stop_reason: TurnCompletionReason::Normal,
                }
            };
            Ok(native_result(&request, outcome)
                .with_failure_message(Some(format!("failure on attempt {attempt}"))))
        }
    });
    let _provider = install(&root, native)?;
    let host = service();
    let mut client = Client::new(&host);
    let (session, store) = client.open_session(&root).await?;
    client
        .submit(&session, "original", "Read the report")
        .await?;
    assert_eq!(started.recv().await, Some(1));
    assert_eq!(started.recv().await, Some(2));
    let completed = settled(&store, &session, 1).await?.remove(0);
    assert_eq!(completed.state(), terminal);
    assert!(completed.provider_retry.is_none());
    assert_eq!(attempts.load(Ordering::SeqCst), 2);
    tokio::time::resume();
    host.sessions.shutdown(Duration::from_secs(5)).await
}
