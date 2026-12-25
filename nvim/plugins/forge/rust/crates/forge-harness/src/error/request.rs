use serde::Serialize;

/// A saved session that no longer exists.
#[derive(Debug, thiserror::Error)]
#[error("session not found: {session_id}")]
pub struct SessionNotFoundError {
    pub session_id: String,
}

impl SessionNotFoundError {
    /// Distinguish a missing session from a failed read.
    pub(crate) fn require<T>(session: Option<T>, session_id: &str) -> Result<T, Self> {
        session.ok_or_else(|| Self { session_id: session_id.to_owned() })
    }
}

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
    pub(crate) prompt: String,
}

/// Report a session lease held by another editor client.
#[derive(Clone, Debug, Serialize, thiserror::Error)]
#[error("session is controlled by another editor instance")]
pub struct SessionLeaseConflictError {
    /// Identity of the session held by the other owner.
    pub session_id: String,
}

/// The selected task changed before its control operation completed.
#[derive(Debug, thiserror::Error)]
#[error("task changed before the control operation completed")]
pub struct StaleTaskError;

/// The working plan changed after it was captured for an update.
#[derive(Debug, thiserror::Error)]
#[error("plan document changed before write")]
pub struct WorkingDocumentChangedError;
