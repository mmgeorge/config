//! Read the active session’s native task list.

use super::{CopilotProvider, InterruptedResource};
use forge_provider_api::session::BindingId;
use forge_provider_api::{OperationContext, ProviderError, ProviderErrorKind, ProviderOperation};
use forge_provider_runtime::error::failure;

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
            &self.copilot_operations.todos,
            context,
            operation,
            binding.clone(),
            InterruptedResource::Observe,
            async move {
                crate::operation::check()?;
                let state = provider.binding(&binding, operation).await?;
                let session = provider
                    .threads
                    .active(&state.owner)
                    .await
                    .ok_or_else(|| failure(operation, ProviderErrorKind::SessionMissing))?;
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
