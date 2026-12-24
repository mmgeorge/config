use serde::Serialize;

/// Refuse work addressed to a missing or closing local session.
#[derive(Debug, thiserror::Error)]
pub enum SessionUnavailableError {
    /// The local registry has no entry for the session.
    #[error("Harness session is not owned by this host. Resume it before using it.")]
    Absent,
    /// The session is finishing its existing work.
    #[error("Harness session is closing")]
    Closing,
}

/// Represents an active session lease held by another editor client.
#[derive(Clone, Debug, Serialize, thiserror::Error)]
#[error("session is controlled by another editor instance")]
pub struct SessionLeaseConflictError {
    /// Identity of the session held by the other owner.
    pub session_id: String,
}

/// Reject a request before it can change the session.
#[derive(Debug, thiserror::Error)]
#[error("{0}")]
pub struct RequestAdmissionError(pub &'static str);

/// Refuse a prompt before provider work begins. The queue keeps the reason for the caller.
#[derive(Debug, thiserror::Error)]
#[error("{0}")]
pub struct PromptRejectedError(pub(crate) String);

/// A cancelled turn with no output was removed from the transcript.
#[derive(Debug, Serialize, thiserror::Error)]
#[error("Output-free turn retracted")]
pub struct TurnWithdrawnError {
    pub(super) prompt: String,
}

/// Classify a request failure into the stable wire code clients use to choose retry behavior.
pub fn request_failure_code(error: &crate::error::HarnessError) -> &'static str {
    use crate::HarnessError;
    use crate::session::provider_lifecycle::ProviderLifecycleError;

    match error.kind() {
        HarnessError::TranscriptError(error)
            if matches!(error.kind(), forge_transcript::TranscriptError::RequiresReopen(_)) =>
        {
            "invalid_state"
        }
        HarnessError::RequestAdmissionError(_) => "not_admitted",
        HarnessError::TurnCancelledError(_) => "turn_cancelled",
        HarnessError::PromptRejectedError(_) => "prompt_refused",
        HarnessError::SessionNotFoundError(_) => "session_not_found",
        HarnessError::SessionUnavailableError(_) => "session_not_active",
        HarnessError::ProviderLifecycleError(failure)
            if matches!(
                failure.as_ref(),
                ProviderLifecycleError::SessionUnavailable(_)
            ) =>
        {
            "session_unavailable"
        }
        _ => "request_failed",
    }
}
