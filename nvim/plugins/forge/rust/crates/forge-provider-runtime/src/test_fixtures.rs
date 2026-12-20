//! Shared native lifecycle fixtures for reducers that consume retained completions.
use forge_provider_api::{InvocationScope, ObservationFailure, ProviderError, TurnAddress};
use std::sync::Arc;

/// Collect a real retained turn for synchronous reducer fixtures without terminal publication access.
pub fn completed_turn(
    scope: InvocationScope,
    result: forge_provider_api::TurnResult,
) -> Result<forge_provider_api::CompletedTurn, ProviderError> {
    std::thread::spawn(move || {
        let runtime = tokio::runtime::Builder::new_current_thread()
            .enable_all()
            .build()
            .map_err(|_| ProviderError::Observation(ObservationFailure::LifecycleUnavailable))?;
        runtime.block_on(async move {
            let binding = forge_provider_api::BindingId::new(scope.turn_id.as_str().to_owned())
                .expect("generated fixture binding is nonempty");
            let (sink, mut stream) = forge_provider_api::events::channel(binding, scope.clone());
            let address = TurnAddress {
                thread_id: scope.thread_id.clone(),
                turn_id: scope.turn_id().map_err(|_| {
                    ProviderError::Observation(
                        forge_provider_api::ObservationFailure::OwnershipConflict,
                    )
                })?,
                scope,
            };
            let runner = crate::turn_runner::RetainedTurn::spawn(
                Arc::new(CompletedFixtureDriver { result }),
                sink,
                address,
            )?;
            let join = runner.join();
            tokio::pin!(join);
            loop {
                tokio::select! {
                    completed = &mut join => return completed,
                    event = stream.recv() => { event?; }
                }
            }
        })
    })
    .join()
    .map_err(|_| {
        ProviderError::Observation(forge_provider_api::ObservationFailure::LifecycleUnavailable)
    })?
}

struct CompletedFixtureDriver {
    result: forge_provider_api::TurnResult,
}
#[async_trait::async_trait]
impl crate::turn_runner::NativeTurnDriver for CompletedFixtureDriver {
    /// Establish a real native start and return the fixture's one terminal result.
    async fn run(
        &self,
        start: forge_provider_api::NativeTurnStart,
    ) -> Result<forge_provider_api::TurnResult, ProviderError> {
        start.observed(self.result.completed_at_ms()).await?;
        Ok(self.result.clone())
    }
    /// Preserve the fixture's already established native outcome on interruption.
    async fn interrupt(&self) -> Result<(), ProviderError> {
        Ok(())
    }
    /// Certify this fixture owns no remaining native resources.
    async fn collect(&self) -> Result<(), ProviderError> {
        Ok(())
    }
}
