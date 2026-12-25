//! Retract queued input while preserving the original submission identity.

use super::ClaudeProvider;
use forge_provider_api::retained_operation::without_cleanup;
use forge_provider_api::session::BindingId;
use forge_provider_api::{
    FailureDisposition, OperationContext, ProviderError, ProviderErrorKind, ProviderOperation,
    ProviderPhase,
};
use forge_provider_runtime::error::failure;

impl ClaudeProvider {
    pub(super) async fn retract_turn_input(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: forge_provider_api::InputRetractRequest,
    ) -> Result<forge_provider_api::InputRetractOutcome, ProviderError> {
        let provider = self.clone();
        let binding = binding.clone();
        let payload = (binding.clone(), request.clone());
        self.operations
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

    async fn retract_input(
        &self,
        binding: &BindingId,
        request: forge_provider_api::InputRetractRequest,
    ) -> Result<forge_provider_api::InputRetractOutcome, ProviderError> {
        let bound = self.binding(binding, ProviderOperation::InputRetract)?;
        bound
            .events
            .ensure_admission(ProviderOperation::InputRetract)?;
        if bound.has_active_prompt() {
            return Err(failure(
                ProviderOperation::InputRetract,
                ProviderErrorKind::ExecutionActive,
            ));
        }
        if request.scope.thread_id != bound.binding.thread_id {
            return Err(failure(
                ProviderOperation::InputRetract,
                ProviderErrorKind::WrongInvocation,
            ));
        }
        bound.settlements.retract(&request)
    }
}
