use super::*;
use crate::{descriptor, install};
use forge_provider_api::ProviderEvent;
use forge_provider_fixtures::{EventFixtureProvider, activity, address, message, wait_gate};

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
    for report in [
        ConsumptionReport::BeforeAcknowledgement,
        ConsumptionReport::AfterAcknowledgement,
        ConsumptionReport::AfterAnswer,
        ConsumptionReport::Never,
    ] {
        let root = tempfile::tempdir()?;
        let host = service();
        let mut client = Client::new(&host);
        let started = Arc::new(tokio::sync::Semaphore::new(0));
        let native = steering_provider(report, started.clone());
        let _registration = install(&root, native)?;
        let (id, store) = client.open_session(&root).await?;
        client.submit(&id, "original", "Explain").await?;
        started.acquire().await?.forget();
        client
            .submit(&id, "steer-message", "prefer the short form")
            .await?;
        let exchange = settled(&store, &id, 1).await?.remove(0);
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
        host.sessions.shutdown(Duration::from_secs(5)).await?;
    }
    Ok(())
}

fn steering_provider(
    report: ConsumptionReport,
    started: Arc<tokio::sync::Semaphore>,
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
                forge_provider_api::ItemCompletion::UserMessage(
                    forge_provider_api::MessageCompletion {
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
            let (started, release, echo_now, echo_sent, steered) = (
                started.clone(),
                release.clone(),
                echo_now.clone(),
                echo_sent.clone(),
                steered.clone(),
            );
            async move {
                start.observed(0).await?;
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
                        stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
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
                let receipt = request.delivery.receipt().expect("journaled steering");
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
