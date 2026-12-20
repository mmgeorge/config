use super::AcpProvider;
use forge_provider_api::capability::{ProviderFeature, UnsupportedCapability};
use forge_provider_api::retained_operation::without_cleanup;
use forge_provider_api::{
    FailureDisposition, ForkSource, OperationContext, ProviderError, ProviderFailureKind,
    ProviderForkResult, ProviderOperation, ProviderPhase, SessionForkRequest,
};
use forge_provider_runtime::error::failure;

impl AcpProvider {
    /// Copy the current native history while leaving its source invocation active.
    async fn fork_session(
        &self,
        context: OperationContext,
        request: SessionForkRequest,
    ) -> Result<ProviderForkResult, ProviderError> {
        let operation = ProviderOperation::ThreadFork;
        context.check_admission(operation)?;
        let ForkSource::Binding(binding) = request.source else {
            return Err(UnsupportedCapability(ProviderFeature::NativeFork).into());
        };
        let session = self.binding(&binding, operation)?;
        session.state.ensure_admission(operation)?;
        session.sink.check()?;
        if request.target.thread_id == session.owner {
            return Err(failure(operation, ProviderFailureKind::WrongInvocation));
        }
        session.conversation.fork(&request.target.workspace).await
    }
}

pub(super) async fn thread_fork(
    adapter: &AcpProvider,
    context: OperationContext,
    request: SessionForkRequest,
) -> Result<ProviderForkResult, ProviderError> {
    let provider = adapter.clone();
    let payload = request.clone();
    let worker_context = context.clone();
    adapter
        .operations
        .fork
        .observe(
            context,
            ProviderOperation::ThreadFork,
            payload,
            async move { provider.fork_session(worker_context, request).await },
            without_cleanup(
                ProviderOperation::ThreadFork,
                ProviderPhase::Observation,
                FailureDisposition::Unchanged,
            ),
        )
        .await
}
