//! Preserve the concrete error from each cleanup worker owned by Harness.
use forge_provider_bindings::cleanup;
pub(crate) use forge_provider_bindings::cleanup::{CleanupJoinFailure, CleanupWorkKind};

/// Retain cleanup tasks through collection with their Harness error type.
pub(super) type CleanupLedger = cleanup::CleanupLedger<CleanupWorkFailure>;
/// Report the phase and concrete cause of cleanup failure.
pub(crate) type CleanupError = cleanup::CleanupError<CleanupWorkFailure>;
/// Share retained cleanup failures with the registry and its callers.
pub(crate) type RetainedCleanupFailure = cleanup::RetainedCleanupFailure<CleanupWorkFailure>;

/// Preserve the concrete result produced by an owned cleanup operation.
#[derive(Debug)]
pub enum CleanupWorkFailure {
    Provider(crate::session::provider::ProviderError),
    Checkpoint(crate::session::checkpoints::CheckpointFailure),
}

impl From<crate::session::provider::ProviderError> for CleanupWorkFailure {
    /// Preserve provider recovery classification while transferring retained work.
    fn from(error: crate::session::provider::ProviderError) -> Self {
        Self::Provider(error)
    }
}

impl std::fmt::Display for CleanupWorkFailure {
    /// Describe a retained worker's original cause.
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Provider(error) => std::fmt::Display::fmt(error, f),
            Self::Checkpoint(error) => std::fmt::Display::fmt(error, f),
        }
    }
}
impl std::error::Error for CleanupWorkFailure {
    /// Retain the original provider or checkpoint failure.
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match self {
            Self::Provider(error) => Some(error),
            Self::Checkpoint(error) => Some(error),
        }
    }
}
