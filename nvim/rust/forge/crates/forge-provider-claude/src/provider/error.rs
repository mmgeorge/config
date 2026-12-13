//! Classify a native interrupt that did not settle.

use forge_provider_api::{
    FailureDisposition, ProviderError, ProviderFailure, ProviderFailureKind, ProviderOperation,
    ProviderPhase,
};

/// Describe a CLI that stayed silent through the interrupt grace period.
///
/// The binding cannot prove what the CLI consumed, so the failure invalidates it.
pub(super) fn unanswered_interrupt() -> ProviderError {
    ProviderFailure::new(
        ProviderOperation::TurnInterrupt,
        ProviderFailureKind::Transport,
    )
    .at_phase(ProviderPhase::Observation, FailureDisposition::Invalidated)
    .into()
}
