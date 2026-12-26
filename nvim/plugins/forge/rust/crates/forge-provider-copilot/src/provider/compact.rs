//! Compact the history of an idle session.

use super::CopilotProvider;
use forge_provider_api::session::BindingId;
use forge_provider_api::{
    CompactionRequest, CompactionResult, EventScope, ProviderError, ProviderErrorKind,
    ProviderOperation,
};
use forge_provider_runtime::error::failure;
use forge_provider_runtime::running_operation;

const OPERATION: ProviderOperation = ProviderOperation::ThreadCompact;

impl CopilotProvider {
    pub(super) async fn compact_history(
        &self,
        id: &BindingId,
        request: CompactionRequest,
    ) -> Result<CompactionResult, ProviderError> {
        let operation = running_operation::current()
            .ok_or_else(|| failure(OPERATION, ProviderErrorKind::OperationConflict))?;
        request.validate_context(&operation.context)?;
        let binding = self.binding(id, OPERATION)?;
        if !matches!(&request.scope, EventScope::SessionOperation { thread_id, .. } if thread_id == &binding.owner)
        {
            return Err(failure(OPERATION, ProviderErrorKind::WrongInvocation));
        }
        binding.fence_on_interrupt();
        let _admission = binding.admission.lock().await;
        binding.require_open(OPERATION)?;
        binding.require_idle(OPERATION)?;
        binding
            .compact(operation.context.id().as_str().to_owned())
            .await
    }
}
