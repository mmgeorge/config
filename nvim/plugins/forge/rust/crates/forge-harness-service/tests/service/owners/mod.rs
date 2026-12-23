//! Owner transitions observed through the service, native adapter and saved history.
use super::{Client, descriptor, settled};
use forge_harness::error::{Context, Result};
use forge_harness::session::presentation::session::PresentationRequest;
use forge_test::{
    SessionFixture,
    provider::{EventFixtureProvider, HeldTurn, held_provider},
};
use std::time::Duration;
use tokio::sync::mpsc::{self, UnboundedReceiver};

mod approval;
mod dispatch;
mod permission;
mod steering;
mod stop;

#[derive(Debug, serde::Deserialize)]
struct ProviderNotice {
    kind: String,
    code: Option<String>,
    text: Option<String>,
    data: Option<NoticeDetails>,
}

#[derive(Debug, serde::Deserialize)]
struct NoticeDetails {
    severity: Option<String>,
}

fn normal_completion() -> forge_provider_api::turn::TurnOutcome {
    use forge_provider_api::turn::{TurnCompletionReason, TurnOutcome};
    TurnOutcome::Completed {
        stop_reason: TurnCompletionReason::Normal,
    }
}

async fn refused_steer() -> Result<(
    SessionFixture,
    UnboundedReceiver<HeldTurn>,
    UnboundedReceiver<()>,
)> {
    let providers = crate::MockProvider::default();
    let (native, turns) = held_provider(descriptor());
    let (refused, refusals) = mpsc::unbounded_channel();
    native.with_steering(move |_| {
        let _ = refused.send(());
        async { Err(forge_provider_api::ProviderError::InputNotConsumed(None)) }
    });
    providers.session(crate::with_models(native));
    Ok((
        SessionFixture::builder().provider(providers).open().await?,
        turns,
        refusals,
    ))
}

struct EchoOnInterrupt {
    test: SessionFixture,
    opening: forge_provider_api::PromptRequest,
    starts: UnboundedReceiver<forge_provider_api::PromptRequest>,
    echoes: UnboundedReceiver<()>,
}

/// Report a previously accepted steer during collection, after the interrupt was requested.
async fn echo_on_interrupt(
    descriptor: forge_provider_api::ProviderDescriptor,
) -> Result<EchoOnInterrupt> {
    use forge_provider_api::{
        CoveredInput, ItemEvent, ItemId, ItemStart, ProviderEvent, UserMessageStart,
        turn::TurnOutcome,
    };
    use std::sync::{Arc, Mutex};
    let (started, mut starts) = mpsc::unbounded_channel();
    let (steered, mut steers) = mpsc::unbounded_channel();
    let (echoed, echoes) = mpsc::unbounded_channel();
    let receipt = Arc::new(Mutex::new(None::<CoveredInput>));
    let pending = receipt.clone();
    let first = std::sync::atomic::AtomicBool::new(true);
    let native =
        EventFixtureProvider::new(descriptor, move |request, sink, start, mut cancelled| {
            let started = started.clone();
            let pending = pending.clone();
            let echoed = echoed.clone();
            let opening = first.swap(false, std::sync::atomic::Ordering::AcqRel);
            async move {
                start.observed(1).await?;
                let _ = started.send(request.clone());
                if !opening {
                    return Ok(forge_test::provider::native_result(
                        &request,
                        normal_completion(),
                    ));
                }
                let _ = cancelled.wait_for(|flag| *flag).await;
                let accepted = pending
                    .lock()
                    .unwrap()
                    .take()
                    .expect("steer reached native turn");
                sink.send_wait(forge_test::provider::activity(ProviderEvent::Item {
                    thread_id: request.thread_id.clone(),
                    turn_id: request.turn_id.clone(),
                    item_id: ItemId::new("echo")?,
                    event: ItemEvent::Started(ItemStart::UserMessage(UserMessageStart {
                        text: "Use the verified approach".into(),
                        submission_id: Some(accepted.submission_id().clone()),
                    })),
                })?)
                .await?;
                let _ = echoed.send(());
                let mut inputs = request.input_coverage();
                inputs.push(accepted);
                Ok(forge_provider_api::TurnResult::new(
                    TurnOutcome::Interrupted,
                    2,
                    None,
                    inputs,
                    Vec::new(),
                    None,
                )
                .expect("opening and steer coverage"))
            }
        });
    native.with_steering(move |request| {
        let receipt = receipt.clone();
        let steered = steered.clone();
        async move {
            let delivery = request.delivery.receipt().expect("steer receipt");
            *receipt.lock().unwrap() = Some(CoveredInput::new(
                delivery.id().clone(),
                delivery.attempt_id()?,
            ));
            let _ = steered.send(());
            Ok(())
        }
    });
    let providers = crate::MockProvider::default();
    providers.session(crate::with_models(native));
    let mut test = SessionFixture::builder().provider(providers).open().await?;
    test.submit("Opening request").await?;
    let opening = starts.recv().await.context("opening did not start")?;
    test.client
        .submit(&test.session, "echoed-steer", "Use the verified approach")
        .await?;
    steers.recv().await.context("steer never arrived")?;
    tokio::time::sleep(Duration::from_millis(100)).await;
    Ok(EchoOnInterrupt {
        test,
        starts,
        echoes,
        opening,
    })
}

async fn pending_cancellation(test: &SessionFixture) -> Result<String> {
    loop {
        if let Some(exchange) = test.store.list_exchange(&test.session)?.pop()
            && exchange.cancellation_requested
        {
            return Ok(exchange.id);
        }
        tokio::task::yield_now().await;
    }
}
