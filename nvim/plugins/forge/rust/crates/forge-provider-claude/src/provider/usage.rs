//! Read the bound thread's context and usage.

use super::ClaudeProvider;
use forge_provider_api::session::BindingId;
use forge_provider_api::{
    FailureDisposition, OperationContext, ProviderError, ProviderOperation, ProviderPhase,
};
use forge_provider_runtime::operations::without_cleanup;

pub(super) async fn inspect_context(
    adapter: &ClaudeProvider,
    context: OperationContext,
    binding: &forge_provider_api::BindingId,
) -> Result<Option<forge_provider_api::context::ContextBreakdown>, ProviderError> {
    const OPERATION: ProviderOperation = ProviderOperation::Inspect;
    context.check_admission(OPERATION)?;
    let bound = adapter.bindings.get(binding, OPERATION)?;
    bound.gate().ensure_admission(OPERATION)?;
    bound
        .native
        .thread
        .inspect_context(&context)
        .await
        .map(Some)
}

pub(super) async fn read_usage(
    adapter: &ClaudeProvider,
    context: OperationContext,
    binding: &BindingId,
) -> Result<Option<forge_provider_api::usage::ProviderUsage>, ProviderError> {
    let provider = adapter.clone();
    let binding = binding.clone();
    adapter.bindings
        .operations
        .run(
            context,
            ProviderOperation::UsageRead,
            async move {
                // A thread that was never opened here has no usage to report.
                match provider
                    .bindings
                    .get(&binding, ProviderOperation::UsageRead)
                {
                    Ok(bound) => Ok(bound.native.thread.usage_snapshot().await),
                    Err(_) => Ok(None),
                }
            },
            without_cleanup(
                ProviderOperation::UsageRead,
                ProviderPhase::ReadingResult,
                FailureDisposition::Unchanged,
            ),
        )
        .await
}
