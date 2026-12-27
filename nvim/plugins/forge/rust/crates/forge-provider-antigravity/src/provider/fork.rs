use super::AntigravityProvider;
use forge_provider_api::capability::{ProviderFeature, UnsupportedCapabilityError};
use forge_provider_api::{
    FailureDisposition, ForkSource, OperationContext, ProviderError, ProviderErrorKind,
    ProviderOperation, ProviderPhase, ProviderSessionId, SessionForkRequest,
};
use forge_provider_runtime::error::failure;
use forge_provider_runtime::operations::without_cleanup;

pub(super) async fn fork_thread(
    adapter: &AntigravityProvider,
    context: OperationContext,
    request: SessionForkRequest,
) -> Result<ProviderSessionId, ProviderError> {
    let provider = adapter.clone();
    let worker_context = context.clone();
    adapter.bindings
        .operations
        .fork(
            context,
            async move { fork_session(&provider, worker_context, request).await },
            without_cleanup(
                ProviderOperation::ThreadFork,
                ProviderPhase::ReadingResult,
                FailureDisposition::Unchanged,
            ),
        )
        .await
}

/// Copy the current native history while leaving its source invocation active.
async fn fork_session(
    adapter: &AntigravityProvider,
    context: OperationContext,
    request: SessionForkRequest,
) -> Result<ProviderSessionId, ProviderError> {
    let operation = ProviderOperation::ThreadFork;
    context.check_admission(operation)?;
    let ForkSource::Binding(binding) = request.source else {
        return Err(UnsupportedCapabilityError(ProviderFeature::NativeFork).into());
    };
    let thread = adapter.bindings.get(&binding, operation)?;
    thread.gate().ensure_admission(operation)?;
    thread.sink.check()?;
    if request.target.thread_id == thread.binding.thread_id {
        return Err(failure(operation, ProviderErrorKind::WrongInvocation));
    }
    thread.native.fork(&request.target.workspace).await
}
