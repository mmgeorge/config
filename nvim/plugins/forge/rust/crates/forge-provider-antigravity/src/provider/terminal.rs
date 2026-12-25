use super::AcpProvider;
use forge_provider_api::retained_operation::without_cleanup;
use forge_provider_api::session::BindingId;
use forge_provider_api::{
    FailureDisposition, OperationContext, ProviderError, ProviderOperation, ProviderPhase,
};

pub(super) async fn terminal_list(
    adapter: &AcpProvider,
    context: OperationContext,
    binding: &BindingId,
) -> Result<forge_provider_api::terminal::TerminalInventory, ProviderError> {
    adapter
        .operations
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

pub(super) async fn terminal_terminate(
    adapter: &AcpProvider,
    context: OperationContext,
    binding: &BindingId,
    terminal: &forge_provider_api::terminal::TerminalId,
) -> Result<(), ProviderError> {
    adapter
        .operations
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
