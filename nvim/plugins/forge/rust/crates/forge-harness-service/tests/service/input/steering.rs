use crate::{descriptor, settled};
use forge_harness::{
    error::{Context, Result},
    session::ExchangeState,
};
use forge_provider_api::ProviderEvent;
use forge_test::{
    SessionFixture,
    provider::{EventFixtureProvider, activity, address, message, wait_gate},
};
use std::sync::Arc;

/// When the fixture reports the steered input's consumption relative to its acknowledgement.
#[derive(Clone, Copy, PartialEq)]
enum ConsumptionReport {
    /// The provider echoes the input once its response begins, after acknowledgement.
    AfterAcknowledgement,
    /// The provider finishes the original answer before reading the steer.
    AfterAnswer,
    /// The provider echoes the input before it acknowledges receipt.
    BeforeAcknowledgement,
    /// The provider covers the input in its terminal result without ever echoing it.
    Never,
}

#[tokio::test]
async fn steering_reports_keep_one_consumed_input_in_the_original_exchange() -> Result<()> {
    verify_consumption(ConsumptionReport::BeforeAcknowledgement).await
}

#[tokio::test]
async fn steering_echo_after_acknowledgement_preserves_the_original_exchange() -> Result<()> {
    verify_consumption(ConsumptionReport::AfterAcknowledgement).await
}

#[tokio::test]
async fn steering_echo_after_answer_preserves_the_original_exchange() -> Result<()> {
    verify_consumption(ConsumptionReport::AfterAnswer).await
}

#[tokio::test]
async fn steering_without_an_echo_preserves_the_original_exchange() -> Result<()> {
    verify_consumption(ConsumptionReport::Never).await
}

async fn verify_consumption(report: ConsumptionReport) -> Result<()> {
    let providers = crate::MockProvider::default();
    let started = Arc::new(tokio::sync::Semaphore::new(0));
    let native = steering_provider(report, started.clone(), None);
    providers.session(crate::with_models(native));
    let mut test = SessionFixture::builder().provider(providers).open().await?;
    test.client
        .submit(&test.session, "original", "Explain")
        .await?;
    started.acquire().await?.forget();
    test.client
        .submit(&test.session, "steer-message", "prefer the short form")
        .await?;
    let exchange = settled(&test.store, &test.session, 1).await?.remove(0);
    assert_eq!(exchange.state(), ExchangeState::Complete);
    assert_eq!(exchange.turn.len(), 1);
    assert_eq!(
        exchange.response().context("missing answer")?.1.text(),
        "Short form"
    );
    let input = exchange
        .input_node("steer-message")
        .context("steer missing from history")?;
    assert!(input.consumption.is_consumed());
    assert_eq!(
        exchange
            .input_nodes()
            .filter(|node| node.id == "steer-message")
            .count(),
        1
    );
    test.shutdown().await
}

#[tokio::test(start_paused = true)]
async fn fast_steering_echo_skips_status() -> Result<()> {
    use crate::transcript::{Transcript, text};

    let providers = crate::MockProvider::default();
    let started = Arc::new(tokio::sync::Semaphore::new(0));
    let advance = Arc::new(tokio::sync::Semaphore::new(0));
    let native = steering_provider(
        ConsumptionReport::AfterAcknowledgement,
        started.clone(),
        Some(advance.clone()),
    );
    providers.session(crate::with_models(native));
    let mut test = SessionFixture::builder().provider(providers).open().await?;
    let transcript = Transcript::open(&test, Default::default()).await?;
    let opening = test.submit("Explain").await?;
    started.acquire().await?.forget();
    let prompt = "prefer the short form";
    test.client.submit(&test.session, "steer", prompt).await?;
    let revision = transcript.snapshot().await?.revision;
    assert!(!transcript.status_text(revision).await?.contains(prompt));
    advance.add_permits(1);
    while !text(&transcript.snapshot().await?).contains(prompt) {
        tokio::task::yield_now().await;
    }
    tokio::time::advance(std::time::Duration::from_millis(64)).await;
    assert!(!transcript.status_text(revision).await?.contains(prompt));
    assert_eq!(
        text(&transcript.snapshot().await?).matches(prompt).count(),
        1
    );
    tokio::time::resume();
    advance.add_permits(1);
    test.settled(&opening).await?;
    test.shutdown().await
}

/// Acknowledge the steer while it remains in status, then place it at the native echo.
#[tokio::test(start_paused = true)]
async fn acknowledged_steering_moves_to_the_timeline_on_echo() -> Result<()> {
    use crate::transcript::{Transcript, text};
    use forge_buffer::node::NodeKind;

    let providers = crate::MockProvider::default();
    let started = Arc::new(tokio::sync::Semaphore::new(0));
    let advance = Arc::new(tokio::sync::Semaphore::new(0));
    let native = steering_provider(
        ConsumptionReport::AfterAnswer,
        started.clone(),
        Some(advance.clone()),
    );
    providers.session(crate::with_models(native));
    let mut test = SessionFixture::builder().provider(providers).open().await?;
    let transcript = Transcript::open(&test, Default::default()).await?;
    let opening = test.submit("Explain").await?;
    started.acquire().await?.forget();
    let prompt = "prefer the short form";
    test.client.submit(&test.session, "steer", prompt).await?;
    let exchange_id = test.store.list_exchange(&test.session)?.remove(0).id;
    // The saved steer records acceptance. The gate still holds its native echo.
    while !test
        .store
        .load_exchange(&exchange_id)?
        .is_some_and(|exchange| exchange.has_input_node("steer"))
    {
        tokio::task::yield_now().await;
    }
    let revision = transcript.snapshot().await?.revision;
    assert!(!transcript.status_text(revision).await?.contains(prompt));
    tokio::time::advance(std::time::Duration::from_millis(64)).await;
    assert!(transcript.status_text(revision).await?.contains(prompt));
    tokio::time::resume();
    assert!(!text(&transcript.snapshot().await?).contains(prompt));
    advance.add_permits(1);
    while transcript.status_text(revision).await?.contains(prompt) {
        tokio::task::yield_now().await;
    }
    let frame = transcript.snapshot().await?;
    assert!(text(&frame).contains("Original answer"));
    transcript
        .expand(&frame, 1, |node| node.kind == NodeKind::Exchange)
        .await?;
    assert_eq!(
        text(&transcript.snapshot().await?).matches(prompt).count(),
        1
    );
    advance.add_permits(1);
    assert_eq!(
        test.settled(&opening).await?.state(),
        ExchangeState::Complete
    );
    test.shutdown().await
}

fn steering_provider(
    report: ConsumptionReport,
    started: Arc<tokio::sync::Semaphore>,
    advance: Option<Arc<tokio::sync::Semaphore>>,
) -> Arc<EventFixtureProvider> {
    let descriptor = descriptor();
    let release = Arc::new(tokio::sync::Semaphore::new(0));
    let echo_now = Arc::new(tokio::sync::Semaphore::new(0));
    let echo_sent = Arc::new(tokio::sync::Semaphore::new(0));
    let steered = Arc::new(std::sync::Mutex::new(
        None::<forge_provider_api::CoveredInput>,
    ));
    let echo = |address: &forge_provider_api::TurnAddress,
                item: &str,
                covered: &forge_provider_api::CoveredInput| {
        let start = forge_provider_api::UserMessageStart {
            text: "prefer the short form".into(),
            submission_id: Some(covered.submission_id().clone()),
        };
        [
            forge_provider_api::ItemEvent::Started(forge_provider_api::ItemStart::UserMessage(
                start,
            )),
            forge_provider_api::ItemEvent::Completed(
                forge_provider_api::FinishedItem::UserMessage(
                    forge_provider_api::MessageSnapshot {
                        text: "prefer the short form".to_owned().into(),
                        outcome: forge_provider_api::MessageOutcome::Completed,
                    },
                ),
            ),
        ]
        .map(|event| ProviderEvent::Item {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            item_id: forge_provider_api::ItemId::new(item).expect("fixture item is nonempty"),
            event,
        })
    };
    let provider = EventFixtureProvider::new(descriptor, {
        let (started, release, echo_now, echo_sent, steered) = (
            started.clone(),
            release.clone(),
            echo_now.clone(),
            echo_sent.clone(),
            steered.clone(),
        );
        move |request, sink, start, _cancellation| {
            let advance = advance.clone();
            let (started, release, echo_now, echo_sent, steered) = (
                started.clone(),
                release.clone(),
                echo_now.clone(),
                echo_sent.clone(),
                steered.clone(),
            );
            async move {
                start.publish_started(0).await?;
                let address = address(&request.scope);
                started.add_permits(1);
                if report == ConsumptionReport::BeforeAcknowledgement {
                    wait_gate(&echo_now).await?;
                    let covered = steered.lock().unwrap().clone().expect("steered input");
                    for event in echo(&address, "early-echo", &covered) {
                        sink.send_wait(activity(event)?).await?;
                    }
                    echo_sent.add_permits(1);
                }
                wait_gate(&release).await?;
                if let Some(gate) = &advance {
                    wait_gate(gate).await?;
                }
                let covered = steered.lock().unwrap().clone().expect("steered input");
                if report == ConsumptionReport::AfterAnswer {
                    for event in message(
                        &address,
                        "first-response",
                        Some(forge_provider_api::TestMessageContent::Response),
                        "Original answer",
                    ) {
                        sink.send_wait(activity(event)?).await?;
                    }
                }
                if matches!(
                    report,
                    ConsumptionReport::AfterAcknowledgement | ConsumptionReport::AfterAnswer
                ) {
                    for event in echo(&address, "echo", &covered) {
                        sink.send_wait(activity(event)?).await?;
                    }
                }
                if let Some(gate) = &advance {
                    wait_gate(gate).await?;
                }
                for event in message(
                    &address,
                    "response",
                    Some(forge_provider_api::TestMessageContent::Response),
                    "Short form",
                ) {
                    sink.send_wait(activity(event)?).await?;
                }
                if matches!(
                    report,
                    ConsumptionReport::AfterAcknowledgement | ConsumptionReport::AfterAnswer
                ) {
                    for event in echo(&address, "echo-again", &covered) {
                        sink.send_wait(activity(event)?).await?;
                    }
                }
                let mut coverage = request.input_coverage();
                coverage.push(covered);
                Ok(forge_provider_api::TurnResult::new(
                    forge_provider_api::turn::TurnOutcome::Completed {
                        stop_reason: forge_provider_api::turn::TurnEndReason::Normal,
                    },
                    1,
                    None,
                    coverage,
                    Vec::new(),
                    None,
                )
                .expect("fixture native coverage is valid"))
            }
        }
    });
    provider.with_steering({
        let (steered, echo_now, echo_sent) = (steered.clone(), echo_now.clone(), echo_sent.clone());
        let release = release.clone();
        move |request| {
            let (steered, echo_now, echo_sent) =
                (steered.clone(), echo_now.clone(), echo_sent.clone());
            let release = release.clone();
            async move {
                let receipt = request.source.receipt().expect("journaled steering");
                *steered.lock().unwrap() = Some(forge_provider_api::CoveredInput::new(
                    receipt.id().clone(),
                    receipt.attempt_id()?,
                ));
                if report == ConsumptionReport::BeforeAcknowledgement {
                    echo_now.add_permits(1);
                    wait_gate(&echo_sent).await?;
                }
                release.add_permits(1);
                Ok(())
            }
        }
    })
}
