use super::AntigravityProvider;
use forge_provider_api::capability::{ProviderFeature, UnsupportedCapabilityError};
use forge_provider_api::{
    FailureDisposition, ForkSource, OperationContext, ProviderError, ProviderErrorKind,
    ProviderOperation, ProviderPhase, ProviderSessionId, SessionForkRequest,
};
use forge_provider_runtime::error::failure;
use forge_provider_runtime::operations::without_cleanup;

impl AntigravityProvider {
    pub(super) async fn fork_thread(
        &self,
        context: OperationContext,
        request: SessionForkRequest,
    ) -> Result<ProviderSessionId, ProviderError> {
        let provider = self.clone();
        let worker_context = context.clone();
        self.bindings
            .operations
            .fork(
                context,
                async move { provider.fork_session(worker_context, request).await },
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
        &self,
        context: OperationContext,
        request: SessionForkRequest,
    ) -> Result<ProviderSessionId, ProviderError> {
        let operation = ProviderOperation::ThreadFork;
        context.check_admission(operation)?;
        let ForkSource::Binding(binding) = request.source else {
            return Err(UnsupportedCapabilityError(ProviderFeature::NativeFork).into());
        };
        let thread = self.bindings.get(&binding, operation)?;
        thread.gate().ensure_admission(operation)?;
        thread.sink.check()?;
        if request.target.thread_id == thread.binding.thread_id {
            return Err(failure(operation, ProviderErrorKind::WrongInvocation));
        }
        thread.native.fork(&request.target.workspace).await
    }
}
