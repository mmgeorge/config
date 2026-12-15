use super::AcpProvider;
use forge_provider_api::retained_operation::Interruption;
use forge_provider_api::{
    FailureDisposition, OperationContext, ProviderError, ProviderOperation, ProviderPhase,
};

impl AcpProvider {
    /// Revoke only a fork's live source before publishing uncertain native target disposition.
    fn interrupt_fork(
        self,
        source: forge_provider_api::ForkSource,
        interruption: forge_provider_api::OperationInterruption,
    ) -> Interruption<impl std::future::Future<Output = Result<(), ProviderError>> + Send + 'static>
    {
        let provider = self.clone();
        let binding = match source {
            forge_provider_api::ForkSource::Binding(binding) => Some(binding),
            forge_provider_api::ForkSource::Checkpoint { .. }
            | forge_provider_api::ForkSource::BindingCheckpoint { .. } => None,
        };
        let disposition = if binding.is_some() {
            FailureDisposition::Invalidated
        } else {
            FailureDisposition::Unchanged
        };
        let observation = interruption.failure(
            ProviderOperation::ThreadFork,
            ProviderPhase::Observation,
            disposition,
        );
        let cause = observation.clone();
        if let Some(binding) = &binding
            && let Ok(session) = self.binding(binding, ProviderOperation::ThreadFork)
        {
            session.close_prompt_admission();
        }
        Interruption::new(observation, async move {
            if let Some(binding) = binding {
                let session = provider.binding(&binding, ProviderOperation::ThreadFork)?;
                session.invalidate(cause).await;
                provider.close_session(&binding).await
            } else {
                Ok(())
            }
        })
    }

    /// Create separate durable history only from an exact settled native source.
    async fn fork_session(
        &self,
        context: OperationContext,
        _request: forge_provider_api::session::SessionForkRequest,
    ) -> Result<forge_provider_api::ProviderForkResult, ProviderError> {
        context.check_admission(ProviderOperation::ThreadFork)?;
        Err(forge_provider_api::capability::UnsupportedCapability(
            forge_provider_api::capability::ProviderFeature::NativeFork,
        )
        .into())
    }
}

pub(super) async fn thread_fork(
    adapter: &AcpProvider,
    context: OperationContext,
    request: forge_provider_api::SessionForkRequest,
) -> Result<forge_provider_api::ProviderForkResult, ProviderError> {
    let provider = adapter.clone();
    let cleanup_provider = adapter.clone();
    let source = request.source.clone();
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
            move |interruption| cleanup_provider.interrupt_fork(source, interruption),
        )
        .await
}
