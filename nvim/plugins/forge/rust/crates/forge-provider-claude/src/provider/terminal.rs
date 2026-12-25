//! Report unsupported background terminal operations through retained requests.

use super::ClaudeProvider;
use forge_provider_api::retained_operation::without_cleanup;
use forge_provider_api::session::BindingId;
use forge_provider_api::{
    FailureDisposition, OperationContext, ProviderError, ProviderOperation, ProviderPhase,
};

impl ClaudeProvider {
    pub(super) async fn list_terminals(
        &self,
        context: OperationContext,
        binding: &BindingId,
    ) -> Result<forge_provider_api::terminal::TerminalInventory, ProviderError> {
        self.operations
            .terminals
            .observe(
                context,
                ProviderOperation::TerminalList,
                binding.clone(),
                async {
                    Err(forge_provider_api::capability::UnsupportedCapabilityError(
                        forge_provider_api::capability::ProviderFeature::BackgroundTerminals,
                    )
                    .into())
                },
                without_cleanup(
                    ProviderOperation::TerminalList,
                    ProviderPhase::ReadingResult,
                    FailureDisposition::Unchanged,
                ),
            )
            .await
    }

    pub(super) async fn terminate_terminal(
        &self,
        context: OperationContext,
        binding: &BindingId,
        terminal: &forge_provider_api::terminal::TerminalId,
    ) -> Result<(), ProviderError> {
        self.operations
            .terminate
            .observe(
                context,
                ProviderOperation::TerminalTerminate,
                (binding.clone(), terminal.clone()),
                async {
                    Err(forge_provider_api::capability::UnsupportedCapabilityError(
                        forge_provider_api::capability::ProviderFeature::BackgroundTermination,
                    )
                    .into())
                },
                without_cleanup(
                    ProviderOperation::TerminalTerminate,
                    ProviderPhase::ReadingResult,
                    FailureDisposition::Unchanged,
                ),
            )
            .await
    }
}
