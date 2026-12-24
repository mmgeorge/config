use crate::{ExchangeId, ThreadId, TurnId};
use serde::{Deserialize, Serialize};

#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
/// The immutable outcome of one provider execution.
pub enum TurnOutcome {
    /// Execution ended without a reliable result.
    Unknown,
    /// The provider finished its execution normally.
    Completed {
        /// Preserve the native terminal stop condition.
        stop_reason: TurnEndReason,
    },
    /// The provider reported an unrecoverable execution error.
    Failed {
        /// Retain the normalized cause established by native terminal evidence.
        error: crate::ProviderOperationError,
        /// Preserve the shared policy's explicit permission to retry.
        retry: RetryDecision,
    },
    /// Execution stopped without a normal provider completion.
    Interrupted,
}

/// Preserve native response-cycle stop conditions independently of Harness task success.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum TurnEndReason {
    /// The provider ended without reporting a limiting condition.
    Normal,
    /// The response reached its token allowance.
    TokenLimit,
    /// The response reached its model or tool request allowance.
    RequestLimit,
    /// The provider refused the requested work.
    Refusal,
}

/// Authorize replay only after shared policy validates delivery and completed effects.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum RetryDecision {
    /// Do not automatically repeat the operation.
    NotAllowed,
    /// Permit retry while preserving any provider minimum delay.
    Allowed {
        /// Delay required before another attempt may start.
        retry_after: Option<std::time::Duration>,
    },
}

impl TurnOutcome {
    /// Report a failed turn whose native effects cannot be established, so it is never retried.
    ///
    /// Adapters use it when delivery or observation ended without proof of what the provider did.
    pub fn uncertain_failure() -> Self {
        Self::Failed {
            error: crate::ProviderOperationError::new(
                crate::ProviderOperation::TurnStart,
                crate::ProviderErrorKind::Unknown,
            )
            .at_phase(
                crate::ProviderPhase::Observation,
                crate::FailureDisposition::Uncertain,
            ),
            retry: RetryDecision::NotAllowed,
        }
    }

    /// Permit automatic continuation only after a normal native completion.
    pub fn permits_automatic_continuation(self) -> bool {
        match self {
            Self::Completed {
                stop_reason: TurnEndReason::Normal,
            } => true,
            Self::Completed {
                stop_reason:
                    TurnEndReason::TokenLimit
                    | TurnEndReason::RequestLimit
                    | TurnEndReason::Refusal,
            }
            | Self::Failed { .. }
            | Self::Unknown
            | Self::Interrupted => false,
        }
    }
}

/// Record positive native start independently of input acceptance and model resolution.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct TurnStarted {
    /// Timestamp at which native work was positively observed.
    pub started_at_ms: i64,
    /// Native turn identity when the adapter can resolve it in the thread.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub native_turn_id: Option<crate::TurnId>,
}

impl TurnStarted {
    /// Record a positive start without a known native turn identity.
    pub fn new(started_at_ms: i64) -> Self {
        Self {
            started_at_ms,
            native_turn_id: None,
        }
    }
}

/// Identify a host-admitted turn in a specific thread and exchange.
#[derive(Clone, Debug, Deserialize, Eq, Hash, PartialEq, Serialize)]
pub struct InvocationScope {
    /// Host thread for this invocation.
    pub thread_id: ThreadId,
    /// Exchange for this invocation.
    pub exchange_id: ExchangeId,
    /// Host-admitted turn identity.
    pub turn_id: TurnId,
}

impl InvocationScope {
    /// Match a thread and turn against this invocation's admitted identities.
    pub fn matches_turn(&self, thread_id: &ThreadId, turn_id: &TurnId) -> bool {
        &self.thread_id == thread_id && &self.turn_id == turn_id
    }

    /// Issue a new turn identity for this thread and exchange.
    pub fn new(thread_id: impl Into<ThreadId>, exchange_id: impl Into<ExchangeId>) -> Self {
        Self {
            thread_id: thread_id.into(),
            exchange_id: exchange_id.into(),
            turn_id: TurnId::new(uuid::Uuid::new_v4().to_string())
                .expect("generated UUID is nonempty"),
        }
    }
}

/// Carry an event's turn identity alongside the invocation it claims to belong to.
#[derive(Clone, Debug, Deserialize, Eq, Hash, PartialEq, Serialize)]
pub struct TurnAddress {
    /// Invocation the event identifies.
    pub scope: InvocationScope,
    /// Thread reported by the event source.
    pub thread_id: ThreadId,
    /// Turn reported by the event source.
    pub turn_id: TurnId,
}
