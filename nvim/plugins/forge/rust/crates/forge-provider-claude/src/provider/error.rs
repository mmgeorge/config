//! Classify a native interrupt that did not settle.

use forge_provider_api::{
    FailureDisposition, ProviderError, ProviderOperationError, ProviderErrorKind, ProviderOperation,
    ProviderPhase,
};

/// Describe a CLI that stayed silent through the interrupt grace period.
///
/// The binding cannot prove what the CLI consumed, so the failure invalidates it.
pub(super) fn unanswered_interrupt() -> ProviderError {
    ProviderOperationError::new(
        ProviderOperation::TurnInterrupt,
        ProviderErrorKind::Transport,
    )
    .at_phase(ProviderPhase::ReadingResult, FailureDisposition::Invalidated)
    .into()
}
