//! Read context and usage from the session serving the binding.

use super::ClaudeProvider;
use forge_provider_api::retained_operation::without_cleanup;
use forge_provider_api::session::BindingId;
use forge_provider_api::{
    FailureDisposition, OperationContext, ProviderError, ProviderOperation, ProviderPhase,
};
use forge_provider_runtime::error::LockUnpoisoned;

impl ClaudeProvider {
    pub(super) async fn inspect_context(
        &self,
        context: OperationContext,
        binding: &forge_provider_api::BindingId,
    ) -> Result<Option<forge_provider_api::context::ContextBreakdown>, ProviderError> {
        const OPERATION: ProviderOperation = ProviderOperation::Inspect;
        context.check_admission(OPERATION)?;
        let session = self.binding(binding, OPERATION)?;
        session.state.ensure_admission(OPERATION)?;
        session
            .conversation
            .inspect_context(&context)
            .await
            .map(Some)
    }

    pub(super) async fn read_usage(
        &self,
        context: OperationContext,
        binding: &BindingId,
    ) -> Result<Option<forge_provider_api::usage::ProviderUsage>, ProviderError> {
        let provider = self.clone();
        let binding = binding.clone();
        self.operations
            .usage
            .observe(
                context,
                ProviderOperation::UsageRead,
                binding.clone(),
                async move {
                    let session = provider.bindings.lock_unpoisoned().get(&binding).cloned();
                    match session {
                        Some(session) => Ok(session.conversation.usage_snapshot().await),
                        None => Ok(None),
                    }
                },
                without_cleanup(
                    ProviderOperation::UsageRead,
                    ProviderPhase::Observation,
                    FailureDisposition::Unchanged,
                ),
            )
            .await
    }
}
