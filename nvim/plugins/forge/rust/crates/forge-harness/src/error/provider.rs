//! Errors from provider startup, settlement, compaction, and tool admission.

use forge_provider_api::ProviderError;

/// Describe a provider startup or restart failure.
#[derive(Clone, Debug, thiserror::Error)]
pub enum ProviderLifecycleError {
    /// The session closed during startup.
    #[error("the session closed during provider initialization")]
    SessionClosed,
    /// The session switched providers during startup.
    #[error("the provider changed during initialization")]
    ProviderChanged,
    /// The prior listener has not finished its original event stream.
    #[error("the prior provider observation stream is still live")]
    PreviousListenerLive,
    /// Observation work failed or was lost before a safe handoff.
    #[error("provider observation could not be retained")]
    ListenerUnavailable,
    /// Persistent settings or initialized session metadata could not be read or committed.
    #[error("provider initialization state is unavailable")]
    StateUnavailable,
    /// The provider failed to open its thread.
    #[error(transparent)]
    Provider(#[from] ProviderError),
    /// A provider restart outlived its deadline, in the named stage.
    #[error("the provider restart did not finish in time while {0}")]
    RestartOverdue(&'static str),
    /// The session cannot recover from this failure.
    #[error("session unavailable: {0}")]
    SessionUnavailable(String),
}

/// Explain why a host settlement token could not be acknowledged.
#[derive(Debug, thiserror::Error)]
pub enum SettlementError {
    /// A continuation, pending control, or new tool update invalidated this token.
    #[error("host settlement revision is stale")]
    Stale,
    /// The provider thread closed before settlement.
    #[error("provider thread closed before settlement")]
    Unavailable,
    /// The provider thread rejected the acknowledgment.
    #[error("{0}")]
    Provider(#[source] ProviderError),
}

/// Distinguish unconfirmed or invalid evidence from a provider-reported compaction failure.
#[derive(Clone, Debug, thiserror::Error)]
pub enum CompactionEvidenceError {
    /// The task or provider binding changed before the result returned.
    #[error("compaction task or binding authority changed")]
    SessionChanged,
    /// Evidence for another conversation cannot mutate this compaction or its session.
    #[error("compaction evidence belongs to a different conversation")]
    ThreadChanged,
    /// Returning from the native request does not establish completed context replacement.
    #[error("context compaction was not confirmed")]
    Unconfirmed,
    /// The provider declined the request in its own sanitized words.
    #[error("context was not compacted: {explanation}")]
    Declined {
        explanation: forge_provider_api::SanitizedMessage,
    },
    /// Preserve the normalized failure category without copying native error text.
    #[error("context compaction failed ({kind:?})")]
    Failed {
        kind: forge_provider_api::ProviderErrorKind,
    },
}

/// Explain a denial inherited from the user's local tui-test toggle.
#[derive(Debug, thiserror::Error)]
#[error(
    "tui-test is off for this Harness session. The user can enable it with /tui or under Permissions in /config."
)]
pub struct TuiTestDisabledError;
