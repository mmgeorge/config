use super::AcpProvider;
use forge_provider_api::session::BindingId;
use forge_provider_api::{
    OperationContext, ProviderError, ProviderFailureKind, ProviderOperation, ProviderPhase,
};
use forge_provider_runtime::error::failure;

impl AcpProvider {
    /// Require positive native compaction completion within the requested operation.
    async fn compact_session(
        &self,
        context: OperationContext,
        _binding: &BindingId,
        request: forge_provider_api::CompactionRequest,
    ) -> Result<forge_provider_api::CompactionResult, ProviderError> {
        context.check_admission(ProviderOperation::ThreadCompact)?;
        request.validate_context(&context)?;
        Err(failure(
            ProviderOperation::ThreadCompact,
            ProviderFailureKind::Rejected,
        ))
    }
}

pub(super) async fn thread_compact(
    adapter: &AcpProvider,
    context: OperationContext,
    binding: &BindingId,
    request: forge_provider_api::CompactionRequest,
) -> Result<forge_provider_api::CompactionResult, ProviderError> {
    let provider = adapter.clone();
    let cleanup_provider = adapter.clone();
    let binding = binding.clone();
    let cleanup_binding = binding.clone();
    let payload = (binding.clone(), request.clone());
    let worker_context = context.clone();
    adapter
        .operations
        .compact
        .observe(
            context,
            ProviderOperation::ThreadCompact,
            payload,
            async move {
                provider
                    .compact_session(worker_context, &binding, request)
                    .await
            },
            move |interruption| {
                cleanup_provider.interrupt_binding(
                    cleanup_binding,
                    ProviderOperation::ThreadCompact,
                    interruption,
                    ProviderPhase::Observation,
                )
            },
        )
        .await
}
