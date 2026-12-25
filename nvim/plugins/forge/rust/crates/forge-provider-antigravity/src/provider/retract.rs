use super::AcpProvider;
use forge_provider_api::retained_operation::without_cleanup;
use forge_provider_api::session::BindingId;
use forge_provider_api::{
    FailureDisposition, OperationContext, ProviderError, ProviderErrorKind, ProviderOperation,
    ProviderPhase,
};
use forge_provider_runtime::error::failure;

impl AcpProvider {
    async fn retract_input(
        &self,
        binding: &BindingId,
        request: forge_provider_api::InputRetractRequest,
    ) -> Result<forge_provider_api::InputRetractOutcome, ProviderError> {
        let thread = self.binding(binding, ProviderOperation::InputRetract)?;
        thread
            .native
            .callbacks()
            .ensure_admission(ProviderOperation::InputRetract)?;
        if thread.has_active_prompt() {
            return Err(failure(
                ProviderOperation::InputRetract,
                ProviderErrorKind::ExecutionActive,
            ));
        }
        if request.scope.thread_id != thread.binding.thread_id {
            return Err(failure(
                ProviderOperation::InputRetract,
                ProviderErrorKind::WrongInvocation,
            ));
        }
        thread.settlements.retract(&request)
    }
}

pub(super) async fn input_retract(
    adapter: &AcpProvider,
    context: OperationContext,
    binding: &BindingId,
    request: forge_provider_api::InputRetractRequest,
) -> Result<forge_provider_api::InputRetractOutcome, ProviderError> {
    let provider = adapter.clone();
    let binding = binding.clone();
    let payload = (binding.clone(), request.clone());
    adapter
        .operations
        .retract
        .observe(
            context,
            ProviderOperation::InputRetract,
            payload,
            async move { provider.retract_input(&binding, request).await },
            without_cleanup(
                ProviderOperation::InputRetract,
                ProviderPhase::ReadingResult,
                FailureDisposition::Unchanged,
            ),
        )
        .await
}
