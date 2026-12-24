//! Shared service scenarios for prompt sends, steering, and cancellation.
use crate::descriptor;
use forge_harness::error::{Context, Result};
use forge_test::{
    SessionFixture,
    provider::{EventFixtureProvider, HeldTurn, held_provider},
};
use std::time::Duration;
use tokio::sync::mpsc::{self, UnboundedReceiver};

#[derive(Debug, serde::Deserialize)]
pub(crate) struct ProviderNotice {
    pub(crate) kind: String,
    pub(crate) code: Option<String>,
    pub(crate) text: Option<String>,
    pub(crate) data: Option<NoticeDetails>,
}

#[derive(Debug, serde::Deserialize)]
pub(crate) struct NoticeDetails {
    pub(crate) severity: Option<String>,
}

pub(crate) fn normal_turn_outcome() -> forge_provider_api::turn::TurnOutcome {
    use forge_provider_api::turn::{TurnEndReason, TurnOutcome};
    TurnOutcome::Completed {
        stop_reason: TurnEndReason::Normal,
    }
}

pub(crate) async fn refused_steer() -> Result<(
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

pub(crate) struct EchoOnInterrupt {
    pub(crate) test: SessionFixture,
    pub(crate) opening: forge_provider_api::PromptRequest,
    pub(crate) starts: UnboundedReceiver<forge_provider_api::PromptRequest>,
    pub(crate) echoes: UnboundedReceiver<()>,
}

/// Report a previously accepted steer during collection, after the interrupt was requested.
pub(crate) async fn echo_on_interrupt(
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
    let accepted_input = Arc::new(Mutex::new(None::<CoveredInput>));
    let pending = accepted_input.clone();
    let first = std::sync::atomic::AtomicBool::new(true);
    let native =
        EventFixtureProvider::new(descriptor, move |request, sink, start, mut cancelled| {
            let started = started.clone();
            let pending = pending.clone();
            let echoed = echoed.clone();
            let opening = first.swap(false, std::sync::atomic::Ordering::AcqRel);
            async move {
                start.publish_started(1).await?;
                let _ = started.send(request.clone());
                if !opening {
                    return Ok(forge_test::provider::native_result(
                        &request,
                        normal_turn_outcome(),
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
        let accepted_input = accepted_input.clone();
        let steered = steered.clone();
        async move {
            let receipt = request.source.receipt().expect("steer receipt");
            *accepted_input.lock().unwrap() = Some(CoveredInput::new(
                receipt.id().clone(),
                receipt.attempt_id()?,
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

pub(crate) async fn pending_cancellation(test: &SessionFixture) -> Result<String> {
    loop {
        if let Some(exchange) = test.store.list_exchange(&test.session)?.pop()
            && exchange.cancellation_requested
        {
            return Ok(exchange.id);
        }
        tokio::task::yield_now().await;
    }
}
