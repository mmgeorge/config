//! Drive native callbacks between a confirmed start and a chosen terminal outcome.

use super::{EventFixtureProvider, native_result};
use forge_provider_api::{
    AdapterActivityWriter, PromptRequest, ProviderDescriptor, ProviderError, turn::TurnOutcome,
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
                start.observed(1).await?;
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
