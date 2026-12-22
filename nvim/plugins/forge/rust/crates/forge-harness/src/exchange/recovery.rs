//! Decide which failures invalidate execution, independently of how an adapter stops work.
use crate::error::HarnessError;
use forge_provider_api::{FailureDisposition, ProviderError, ProviderFailure, ProviderFailureKind};

/// Select the smallest scope that can settle the failed operation.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Recovery {
    /// The provider finished the attempt or positively refused it.
    Keep,
    /// Collect only the selected exchange and commit its settlement ticket.
    Interrupt,
    /// Fence this generation until its replacement is ready.
    Replace(RestartCause),
    /// A required storage write could not be certified.
    Block,
    /// Host effects or authority could not be settled independently of provider health.
    BlockHost,
}

/// Preserve the first reason a generation became unusable across concurrent reports.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum RestartCause {
    StreamClosed,
    Execution(forge_provider_api::ExecutionFaultKind),
    DeliveryFailed,
    MissingSettlement,
    DeliveryUncertain,
    MutationUnconfirmed,
    BindingInvalidated,
    CollectionFailed,
    ForegroundLost,
    StopFailed,
    StopLost,
    InputStopFailed,
    InputStopLost,
    InterruptFailed,
    InterruptTimeout,
}

impl Recovery {
    /// Classify a returned native result before choosing whether to close its reader.
    pub(crate) fn native(
        error: &ProviderError,
        ticket: Option<&crate::provider::session_execution::SettlementTicket>,
    ) -> Self {
        use ProviderFailureKind as Kind;
        // Terminal evidence permits reuse only. Delivery and retry policy stay unchanged.
        if let ProviderError::Failure { failure, .. } = error.outcome()
            && ticket.and_then(|ticket| ticket.terminal_failure) == Some(*failure)
            && failure.operation() == forge_provider_api::ProviderOperation::TurnStart
            && failure.phase() == forge_provider_api::ProviderPhase::Observation
            && failure.disposition() == FailureDisposition::Uncertain
            && matches!(
                failure.kind(),
                Kind::Quota | Kind::ContextLimit | Kind::RateLimited | Kind::Authentication | Kind::Rejected
            )
        {
            return Self::Keep;
        }
        let recovery = Self::provider(error);
        if recovery != Self::Keep || ticket.is_some() {
            return recovery;
        }
        // The bridge collects a refused attempt before returning either no-start result.
        match error.outcome() {
            ProviderError::NotConsumed | ProviderError::PreparationFailed(_) => Self::Keep,
            _ => Self::Replace(RestartCause::MissingSettlement),
        }
    }

    /// Recognize refusals before a foreground invocation was admitted.
    pub(crate) fn admission(error: &HarnessError) -> Self {
        match error {
            HarnessError::Context { source, .. } => Self::admission(source),
            HarnessError::PromptRefused(_)
            | HarnessError::RequestNotAdmitted(_)
            | HarnessError::InputRejection(_) => Self::Keep,
            HarnessError::ProviderError(error) => Self::native(error, None),
            _ => Self::unsettled(error),
        }
    }

    /// Classify host failures without inferring a terminal result from an error message.
    pub(crate) fn foreground(error: &HarnessError) -> Self {
        match error {
            HarnessError::Context { source, .. } => Self::foreground(source),
            HarnessError::Classified { classification, .. } => Self::foreground(classification),
            HarnessError::Combined { source, secondary } => {
                secondary.iter().fold(Self::foreground(source), |action, error| {
                    action.merge(Self::foreground(error))
                })
            }
            HarnessError::TurnCancelled(_)
            | HarnessError::TurnRetracted(_)
            | HarnessError::Io(_)
            | HarnessError::InputRejection(_)
            | HarnessError::StaleTask(_) => Self::Interrupt,
            HarnessError::ProviderError(error) => match Self::provider(error) {
                // Outside native completion an unrelated operation can fail while work is live.
                Self::Keep => Self::Interrupt,
                recovery => recovery,
            },
            HarnessError::ExecutionFault(fault) => Self::Replace(RestartCause::Execution(fault.kind())),
            HarnessError::Settlement(_) => Self::Replace(RestartCause::MutationUnconfirmed),
            HarnessError::StorageError(_) | HarnessError::CommandJournalError(_) => Self::Block,
            _ if super::failure::storage_failure(error) => Self::Block,
            _ => Self::Replace(RestartCause::ForegroundLost),
        }
    }

    /// Fence work when a driver failure bypassed broker settlement.
    pub(super) fn unsettled(error: &HarnessError) -> Self {
        match Self::foreground(error) {
            Self::Keep | Self::Interrupt => Self::Replace(RestartCause::CollectionFailed),
            recovery => recovery,
        }
    }

    /// Require independent evidence of successful cleanup before reusing a binding.
    pub(crate) fn settled(self, cleanup: Option<&ProviderError>, secondary: &[HarnessError]) -> Self {
        let mut action = self;
        if let Some(error) = cleanup {
            action = action
                .merge(Self::provider(error))
                .merge(Self::Replace(RestartCause::CollectionFailed));
        }
        for error in secondary {
            action = action.merge(Self::foreground(error));
        }
        match action {
            Self::Interrupt => Self::Keep,
            other => other,
        }
    }

    /// Keep the first replacement cause unless local state prevents any restart.
    fn merge(self, other: Self) -> Self {
        match (self, other) {
            (Self::Block, _) | (_, Self::Block) => Self::Block,
            (Self::BlockHost, _) | (_, Self::BlockHost) => Self::BlockHost,
            (Self::Replace(_), _) => self,
            (_, Self::Replace(_)) => other,
            (Self::Interrupt, _) | (_, Self::Interrupt) => Self::Interrupt,
            _ => Self::Keep,
        }
    }

    fn provider(error: &ProviderError) -> Self {
        use ProviderError as Error;
        match error.outcome() {
            Error::NotConsumed | Error::Unsupported(_) => Self::Keep,
            Error::PreparationFailed(cause) => Self::provider(cause),
            Error::MutationUnconfirmed => Self::Replace(RestartCause::MutationUnconfirmed),
            Error::Execution(fault) => Self::Replace(RestartCause::Execution(fault.kind())),
            Error::Delivery(_) => Self::Replace(RestartCause::DeliveryFailed),
            Error::Cleanup(_) => Self::Replace(RestartCause::CollectionFailed),
            Error::Combined { primary, secondary } => {
                Self::collection_failed(primary, secondary)
            }
            Error::PreparationCleanup { cause, cleanup } => {
                Self::collection_failed(cause, std::slice::from_ref(cleanup.as_ref()))
            }
            Error::Failure { failure, .. } => Self::disposition(*failure),
            Error::Retryable(retry) => match retry.result().failure_error() {
                Some(failure) => Self::provider(&failure),
                None => Self::Replace(RestartCause::ForegroundLost),
            },
            _ => Self::Replace(RestartCause::ForegroundLost),
        }
    }

    fn collection_failed(primary: &ProviderError, secondary: &[ProviderError]) -> Self {
        if Self::provider(primary) == Self::Block
            || secondary.iter().any(|error| Self::provider(error) == Self::Block)
        {
            return Self::Block;
        }
        Self::Replace(RestartCause::CollectionFailed)
    }

    fn disposition(failure: ProviderFailure) -> Self {
        use ProviderFailureKind as Kind;
        match failure.kind() {
            Kind::Persistence => Self::Block,
            Kind::BindingClosed | Kind::BindingInvalidated | Kind::ExecutionActive
            | Kind::ExecutionNotTerminal | Kind::WrongInvocation | Kind::SessionMissing => {
                Self::Replace(RestartCause::BindingInvalidated)
            }
            _ => match failure.disposition() {
                FailureDisposition::Unchanged => Self::Keep,
                FailureDisposition::Uncertain => Self::Replace(RestartCause::DeliveryUncertain),
                FailureDisposition::Invalidated | FailureDisposition::Closed => {
                    Self::Replace(RestartCause::BindingInvalidated)
                }
            },
        }
    }
}

impl RestartCause {
    /// Name the decision in the session trace and interruption diagnostics.
    pub(super) fn code(self) -> &'static str {
        match self {
            Self::StreamClosed => "stream_closed",
            Self::MissingSettlement => "missing_settlement",
            Self::DeliveryFailed => "event_delivery_failed",
            Self::Execution(kind) => {
                use forge_provider_api::ExecutionFaultKind::*;
                match kind {
                    CompletionUnconfirmed => "completion_unconfirmed",
                    ExecutionTaskLost => "execution_task_lost",
                    TransportDisconnected => "transport_disconnected",
                    EventStreamClosed => "event_stream_closed",
                    EventStreamOverflow => "event_stream_overflow",
                    EventSequenceGap { .. } => "event_sequence_gap",
                    UnpublishedEvent => "unpublished_event",
                    InvalidRequiredEvent => "invalid_required_event",
                    ExecutionOwnershipConflict => "execution_ownership_conflict",
                    UnexpectedExecution => "unexpected_execution",
                }
            }
            Self::DeliveryUncertain => "delivery_uncertain",
            Self::MutationUnconfirmed => "mutation_unconfirmed",
            Self::BindingInvalidated => "binding_invalidated",
            Self::CollectionFailed => "collection_failed",
            Self::ForegroundLost => "turn_lost",
            Self::StopFailed => "stop_failed",
            Self::StopLost => "stop_lost",
            Self::InputStopFailed => "input_stop_failed",
            Self::InputStopLost => "input_stop_lost",
            Self::InterruptFailed => "stop_interrupt_failed",
            Self::InterruptTimeout => "stop_interrupt_timeout",
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn secondary_read_failure_preserves_collection_and_host_authority() {
        let read = std::io::Error::from(std::io::ErrorKind::NotFound).into();
        let secondary = &[read];
        assert_eq!(Recovery::Interrupt.settled(None, secondary), Recovery::Keep);
        let lost = Recovery::Replace(RestartCause::MissingSettlement);
        assert_eq!(lost.settled(None, secondary), lost);
        assert_eq!(
            Recovery::BlockHost.settled(Some(&ProviderError::MutationUnconfirmed), secondary),
            Recovery::BlockHost
        );
    }
}
