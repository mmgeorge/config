//! Drive native callbacks between a confirmed start and a chosen terminal outcome.

use super::{EventFixtureProvider, native_result};
use forge_provider_api::{
    AdapterActivityWriter, PromptRequest, ProviderDescriptor, ProviderError,
    registry::ProviderResolutionError, turn::TurnOutcome,
};
use std::sync::Arc;
use tokio::sync::{mpsc, oneshot};

/// One started invocation. Dropping it without a result cancels the fixture callback.
pub struct HeldTurn {
    /// Request and host callbacks scoped to this invocation.
    pub request: PromptRequest,
    /// Native activity stream for this turn, including later background tool observations.
    pub sink: AdapterActivityWriter,
    finish: oneshot::Sender<TurnOutcome>,
}

impl HeldTurn {
    /// Emit an item in the thread and turn that received this request.
    pub async fn item(
        &self,
        item_id: &forge_provider_api::ItemId,
        event: forge_provider_api::ItemEvent,
    ) -> Result<(), ProviderError> {
        self.sink
            .send_wait(forge_provider_api::AdapterActivity::Item {
                thread_id: self.request.thread_id.clone(),
                turn_id: self.request.turn_id.clone(),
                item_id: item_id.clone(),
                event,
            })
            .await?;
        Ok(())
    }

    /// Supply the native result, failing if the invocation has already exited.
    pub fn finish(self, outcome: TurnOutcome) -> Result<(), ProviderError> {
        self.finish
            .send(outcome)
            .map_err(|_| ProviderError::Cancelled)
    }
}

/// Hold each accepted turn until the test supplies a result or the host interrupts it.
pub fn held_provider(
    descriptor: ProviderDescriptor,
) -> (Arc<EventFixtureProvider>, mpsc::UnboundedReceiver<HeldTurn>) {
    let (started, turns) = mpsc::unbounded_channel();
    let provider =
        EventFixtureProvider::new(descriptor, move |request, sink, start, mut cancelled| {
            let started = started.clone();
            async move {
                start.publish_started(1).await?;
                let (finish, result) = oneshot::channel();
                started
                    .send(HeldTurn {
                        request: request.clone(),
                        sink,
                        finish,
                    })
                    .map_err(|_| ProviderError::Cancelled)?;
                let outcome = tokio::select! {
                    result = result => result.map_err(|_| ProviderError::Cancelled)?,
                    _ = cancelled.wait_for(|flag| *flag) => TurnOutcome::Interrupted,
                };
                Ok(native_result(&request, outcome))
            }
        });
    (provider, turns)
}

/// Record accepted requests in dispatch order and finish each turn normally.
pub fn recording_provider(
    descriptor: ProviderDescriptor,
) -> (
    Arc<EventFixtureProvider>,
    mpsc::UnboundedReceiver<PromptRequest>,
) {
    let (send, received) = mpsc::unbounded_channel();
    let peer = EventFixtureProvider::new(descriptor, move |request, _, start, _| {
        let send = send.clone();
        async move {
            start.publish_started(1).await?;
            let result = native_result(
                &request,
                TurnOutcome::Completed {
                    stop_reason: forge_provider_api::turn::TurnEndReason::Normal,
                },
            );
            let _ = send.send(request);
            Ok(result)
        }
    });
    (peer, received)
}

impl super::MockProvider {
    /// Complete each turn normally and report the actual request the named peer received.
    pub fn record_turns(
        &self,
        provider: &str,
        model: &str,
    ) -> Result<mpsc::UnboundedReceiver<PromptRequest>, ProviderResolutionError> {
        let catalog = super::catalog();
        let id = catalog.select(provider)?;
        let (peer, received) = recording_provider(catalog.descriptor(&id)?);
        peer.with_models(vec![crate::model(model)]);
        self.named(id, peer);
        Ok(received)
    }
}
