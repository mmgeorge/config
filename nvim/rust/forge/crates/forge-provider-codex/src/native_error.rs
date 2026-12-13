use super::CodexConnectionError;
use forge_provider_api::error::{ProviderFailureKind, ProviderOperation};
use forge_provider_api::{ProviderError, ProviderFailure};
use forge_provider_runtime::error::Diagnostic;

/// Normalize a Codex transport failure at its requested operation boundary.
///
/// A connection this side released is the expected end of every binding's reader, so it is
/// recorded at debug level rather than as a provider failure; its waiters still fail.
pub(crate) fn codex(error: CodexConnectionError, operation: ProviderOperation) -> ProviderError {
    if matches!(error, CodexConnectionError::Released) {
        tracing::debug!(target: "forge::provider", event_name = "provider.connection_released",
            provider = "codex", operation = ?operation);
    } else {
        tracing::error!(target: "forge::provider", event_name = "provider.failure",
            provider = "codex", operation = ?operation, error = %Diagnostic(&error));
    }
    let kind = match error {
        CodexConnectionError::Overflow => {
            return ProviderError::Observation(
                forge_provider_api::lifecycle::ObservationFailure::Overflow,
            );
        }
        CodexConnectionError::Encoding(_) => ProviderFailureKind::Protocol,
        CodexConnectionError::Transport { .. }
        | CodexConnectionError::Closed(_)
        | CodexConnectionError::Released => ProviderFailureKind::Transport,
    };
    ProviderError::from(ProviderFailure::new(operation, kind).at_phase(
        forge_provider_api::ProviderPhase::Observation,
        forge_provider_api::FailureDisposition::Uncertain,
    ))
}
