//! Decide which failures invalidate execution, independently of how an adapter stops work.
use crate::error::HarnessError;
use forge_provider_api::{FailureDisposition, ProviderError, ProviderOperationError, ProviderErrorKind};

/// Select the smallest scope that can settle the failed operation.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Recovery {
    /// The provider finished the attempt or positively refused it.
    Keep,
    /// Collect only the selected exchange and commit its settlement ticket.
    Interrupt,
    /// Fence this generation until its replacement is ready.
    ReplaceSession,
    /// Block further execution until the session is reopened.
    Block(BlockReason),
}

/// Explain which host evidence must be resolved before execution can resume.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum BlockReason {
    /// A required write or persisted state could not be verified.
    Storage,
    /// Host effects or authority could not be settled independently of provider health.
    Host,
}

impl Recovery {
    /// Classify a returned native result before choosing whether to close its reader.
    pub(crate) fn native(
        error: &ProviderError,
        ticket: Option<&crate::session::provider::threads::SettlementTicket>,
    ) -> Self {
        use ProviderErrorKind as Kind;
        // Terminal evidence permits reuse only. Delivery and retry policy stay unchanged.
        if let ProviderError::Failure { failure, .. } = error.outcome()
            && ticket.and_then(|ticket| ticket.terminal_failure) == Some(*failure)
            && failure.operation() == forge_provider_api::ProviderOperation::TurnStart
            && failure.phase() == forge_provider_api::ProviderPhase::Observation
            && failure.disposition() == FailureDisposition::Uncertain
            && matches!(
                failure.kind(),
                Kind::Quota
                    | Kind::ContextLimit
                    | Kind::RateLimited
                    | Kind::Authentication
                    | Kind::Rejected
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
            ProviderError::InputNotConsumed(_) => Self::Keep,
            _ => Self::ReplaceSession,
        }
    }

    /// Recognize refusals before a foreground invocation was admitted.
    pub(crate) fn turn_start(error: &HarnessError) -> Self {
        match error {
            HarnessError::Context { source, .. } => Self::turn_start(source),
            HarnessError::PromptRejectedError(_)
            | HarnessError::RequestAdmissionError(_)
            | HarnessError::InputRejectedError(_) => Self::Keep,
            HarnessError::ProviderError(error) => Self::native(error, None),
            _ => Self::unsettled(error),
        }
    }

    /// Classify host failures without inferring a terminal result from an error message.
    pub(crate) fn foreground(error: &HarnessError) -> Self {
        match error {
            HarnessError::Context { source, .. } => Self::foreground(source),
            HarnessError::Classified { classification, .. } => Self::foreground(classification),
            HarnessError::Combined { source, secondary } => secondary
                .iter()
                .fold(Self::foreground(source), |action, error| {
                    action.merge(Self::foreground(error))
                }),
            HarnessError::TurnCancelledError(_)
            | HarnessError::TaskProgressRolledBack(_)
            | HarnessError::TurnWithdrawnError(_)
            | HarnessError::Io(_)
            | HarnessError::InputRejectedError(_)
            | HarnessError::StaleTaskError(_) => Self::Interrupt,
            HarnessError::ProviderError(error) => match Self::provider(error) {
                // Outside native completion an unrelated operation can fail while work is live.
                Self::Keep => Self::Interrupt,
                recovery => recovery,
            },
            HarnessError::ExecutionError(_) => Self::ReplaceSession,
            HarnessError::Settlement(_) => Self::ReplaceSession,
            HarnessError::StorageError(_) | HarnessError::CommandRecordError(_) => {
                Self::Block(BlockReason::Storage)
            }
            _ if super::failure::storage_failure(error) => Self::Block(BlockReason::Storage),
            _ => Self::ReplaceSession,
        }
    }

    /// Fence work when a driver failure bypassed session state settlement.
    pub(super) fn unsettled(error: &HarnessError) -> Self {
        match Self::foreground(error) {
            Self::Keep | Self::Interrupt => Self::ReplaceSession,
            recovery => recovery,
        }
    }

    /// Require independent evidence of successful cleanup before reusing a binding.
    pub(crate) fn settled(
        self,
        cleanup: Option<&ProviderError>,
        secondary: &[HarnessError],
    ) -> Self {
        let mut action = self;
        if let Some(error) = cleanup {
            action = action
                .merge(Self::provider(error))
                .merge(Self::ReplaceSession);
        }
        for error in secondary {
            action = action.merge(Self::foreground(error));
        }
        match action {
            Self::Interrupt => Self::Keep,
            other => other,
        }
    }

    /// Prefer blocking over replacement when local state prevents further work.
    fn merge(self, other: Self) -> Self {
        match (self, other) {
            (Self::Block(BlockReason::Storage), _) | (_, Self::Block(BlockReason::Storage)) => {
                Self::Block(BlockReason::Storage)
            }
            (Self::Block(BlockReason::Host), _) | (_, Self::Block(BlockReason::Host)) => {
                Self::Block(BlockReason::Host)
            }
            (Self::ReplaceSession, _) | (_, Self::ReplaceSession) => Self::ReplaceSession,
            (Self::Interrupt, _) | (_, Self::Interrupt) => Self::Interrupt,
            _ => Self::Keep,
        }
    }

    fn provider(error: &ProviderError) -> Self {
        use crate::session::provider::threads::UnconfirmedToolError;
        use ProviderError as Error;
        if error
            .attached_sources()
            .iter()
            .any(|source| source.is::<UnconfirmedToolError>())
        {
            return if error
                .primary_failure()
                .is_some_and(|failure| failure.kind() == ProviderErrorKind::Persistence)
            {
                Self::Block(BlockReason::Storage)
            } else {
                Self::Block(BlockReason::Host)
            };
        }
        match error.outcome() {
            Error::InputNotConsumed(None) | Error::Unsupported(_) => Self::Keep,
            Error::InputNotConsumed(Some(cause)) => Self::provider(cause),
            Error::Combined { primary, secondary } => Self::collection_failed(primary, secondary),
            Error::OperationAndCleanupFailed { cause, cleanup } => {
                Self::collection_failed(cause, std::slice::from_ref(cleanup.as_ref()))
            }
            Error::Cleanup(report) => report.origin().map_or(Self::ReplaceSession, |origin| {
                Self::provider(origin).merge(Self::ReplaceSession)
            }),
            Error::Failure { failure, .. } => Self::disposition(*failure),
            Error::Retryable(retry) => match retry.result().failure_error() {
                Some(failure) => Self::provider(&failure),
                None => Self::ReplaceSession,
            },
            _ => Self::ReplaceSession,
        }
    }

    fn collection_failed(primary: &ProviderError, secondary: &[ProviderError]) -> Self {
        secondary.iter().fold(
            Self::provider(primary).merge(Self::ReplaceSession),
            |recovery, error| recovery.merge(Self::provider(error)),
        )
    }

    fn disposition(failure: ProviderOperationError) -> Self {
        use ProviderErrorKind as Kind;
        match failure.kind() {
            Kind::Persistence => Self::Block(BlockReason::Storage),
            Kind::BindingClosed
            | Kind::BindingInvalidated
            | Kind::ExecutionActive
            | Kind::ExecutionNotTerminal
            | Kind::WrongInvocation
            | Kind::SessionMissing => Self::ReplaceSession,
            _ => match failure.disposition() {
                FailureDisposition::Unchanged => Self::Keep,
                FailureDisposition::Uncertain
                | FailureDisposition::Invalidated
                | FailureDisposition::Closed => Self::ReplaceSession,
            },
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
        let lost = Recovery::ReplaceSession;
        assert_eq!(lost.settled(None, secondary), lost);
        assert_eq!(
            Recovery::Block(BlockReason::Host)
                .settled(Some(&ProviderError::MutationUnconfirmed), secondary),
            Recovery::Block(BlockReason::Host)
        );
    }
}
