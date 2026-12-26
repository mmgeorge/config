//! Describe caller-requested context compaction without exposing native orchestration.

use serde::{Deserialize, Serialize};

/// Request compaction of the session's provider thread.
#[derive(Clone, Debug, Default, Deserialize, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct ContextCompactionRequest {}

/// Report confirmed compaction separately from the handoff of any replacement invocation.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub(crate) struct ContextCompactionOutcome {
    /// Host-created durable timeline identity of the completed compaction attempt.
    pub(crate) compaction: super::ContextCompactionId,
    /// Historical handoff evidence; this never authorizes a future invocation.
    pub(crate) disposition: super::InvocationDisposition,
}

/// Distinguish a declined request from a failed provider operation even when both carry text.
#[derive(Clone, Debug, Deserialize, Serialize, thiserror::Error)]
#[serde(tag = "compaction_failure", rename_all = "snake_case")]
pub(crate) enum ContextCompactionError {
    /// The normalized capability does not support an explicit compaction operation.
    #[error("context compaction is unavailable for this session")]
    Unsupported,
    /// The provider thread has yet to open.
    #[serde(rename = "no_conversation")]
    #[error("the session has no provider thread to compact yet")]
    NoThread,
    /// The provider has not confirmed context replacement.
    #[error("context compaction was not confirmed")]
    Unconfirmed,
    /// The result belongs to a different task revision or provider thread.
    #[serde(rename = "authority_changed")]
    #[error("the task or provider thread changed before compaction returned")]
    SessionChanged,
    /// The provider answered the request without compacting and said why, such as
    /// "Nothing to compact."; its words are the user's explanation.
    #[error("context was not compacted: {explanation}")]
    Declined {
        explanation: forge_provider_api::SanitizedMessage,
    },
    /// The attempt remains retained while cleanup establishes quiescence.
    #[error("context compaction exceeded its deadline; its work remains owned for collection")]
    TimedOut,
    /// The adapter supplied a normalized failure category.
    #[error("context compaction failed{}", .message.as_ref().map_or_else(
        || format!(" ({kind:?})"), |message| format!(": {message}")
    ))]
    Provider {
        kind: forge_provider_api::ProviderErrorKind,
        #[serde(skip)]
        message: Option<String>,
    },
}

impl ContextCompactionError {
    /// Preserve a returned provider error separately from the provider's compaction evidence.
    pub(crate) fn from_error(error: &crate::error::HarnessError) -> Self {
        use crate::session::CompactionEvidenceError;

        match error.kind() {
            crate::error::HarnessError::CompactionEvidenceError(
                CompactionEvidenceError::SessionChanged | CompactionEvidenceError::ThreadChanged,
            ) => Self::SessionChanged,
            crate::error::HarnessError::CompactionEvidenceError(
                CompactionEvidenceError::Unconfirmed,
            ) => Self::Unconfirmed,
            crate::error::HarnessError::CompactionEvidenceError(
                CompactionEvidenceError::Declined { explanation },
            ) => Self::Declined {
                explanation: explanation.clone(),
            },
            crate::error::HarnessError::CompactionEvidenceError(
                CompactionEvidenceError::Failed { kind },
            ) => Self::Provider {
                kind: *kind,
                message: None,
            },
            error => Self::Provider {
                kind: crate::session::provider::lifecycle_error::diagnostic(
                    forge_provider_api::ProviderOperation::ThreadCompact,
                    error,
                )
                .kind(),
                message: match error.kind() {
                    crate::error::HarnessError::ProviderError(error) => {
                        error.message().map(str::to_owned)
                    }
                    _ => None,
                },
            },
        }
    }

    /// Get the stable host failure code without parsing provider messages.
    pub(crate) fn code(&self) -> &'static str {
        match self {
            Self::Unsupported => "compaction_unsupported",
            Self::NoThread => "compaction_no_conversation",
            Self::Unconfirmed => "compaction_unconfirmed",
            Self::SessionChanged => "compaction_authority_changed",
            Self::Declined { .. } => "compaction_declined",
            Self::TimedOut => "compaction_timeout",
            Self::Provider { .. } => "compaction_provider_failed",
        }
    }
}
