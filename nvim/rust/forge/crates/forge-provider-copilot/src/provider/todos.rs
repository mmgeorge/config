//! Read the active session’s native task list.

use forge_provider_api::{OperationContext, ProviderError, ProviderFailureKind, ProviderOperation};
use forge_provider_api::session::BindingId;
use forge_provider_runtime::error::failure;
use super::{InterruptedResource, CopilotProvider};

impl CopilotProvider {
    pub(super) async fn read_todos(
        &self,
        context: OperationContext,
        binding: &BindingId,
    ) -> Result<Vec<forge_provider_api::Todo>, ProviderError> {
        let operation = ProviderOperation::GetTodos;
        let cancellation = context.cancellation().clone();
        let provider = self.clone();
        let binding = binding.clone();
        self.observe(
            &self.operations.todos,
            context,
            operation,
            binding.clone(),
            InterruptedResource::Observe,
            async move {
                crate::operation::check()?;
                let state = provider.binding(&binding, operation).await?;
                let session = provider
                    .sessions
                    .active(&state.owner)
                    .await
                    .ok_or_else(|| failure(operation, ProviderFailureKind::SessionMissing))?;
                crate::operation::check()?;
                tokio::select! {
                    biased;
                    _ = cancellation.cancelled() => Err(ProviderError::Cancelled),
                    result = session.get_todos() => result,
                }
            },
        )
        .await
    }
}
