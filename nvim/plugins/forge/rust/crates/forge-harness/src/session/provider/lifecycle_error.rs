//! Classify provider failures for retry, interruption and recovery.

use super::ProviderError;
use forge_provider_api::error::{ProviderOperationError, ProviderErrorKind, ProviderOperation};
/// Keep typed failures available for recovery and withhold private provider details.
pub(crate) fn classify(
    operation: ProviderOperation,
    error: crate::error::HarnessError,
) -> ProviderError {
    match error {
        crate::HarnessError::Combined { source, secondary } => ProviderError::Combined {
            primary: Box::new(classify(operation, *source)),
            secondary: secondary
                .into_iter()
                .map(|error| classify(operation, error))
                .collect(),
        },
        crate::HarnessError::Classified {
            classification,
            source,
        } => classify(operation, *classification).with_source(*source),
        crate::HarnessError::ExecutionError(failure) => ProviderError::Execution(*failure),
        crate::error::HarnessError::ProviderError(error) => *error,
        crate::error::HarnessError::RetryableError(error) => ProviderError::Retryable(error),
        crate::error::HarnessError::TurnCancelledError(_) => ProviderError::Cancelled,
        crate::error::HarnessError::RuntimeVersionError(error) => {
            ProviderError::RuntimeVersion(*error)
        }
        crate::error::HarnessError::UnsupportedCapabilityError(error) => {
            ProviderError::Unsupported(error)
        }
        crate::error::HarnessError::EventSendError(error) => ProviderError::EventSend(error),
        error => {
            let classified = classify_source(operation, &error);
            classified.with_source(error)
        }
    }
}

/// Report a provider protocol failure while managing a turn.
pub(super) fn turn_protocol_error() -> ProviderError {
    ProviderError::failure(ProviderOperation::TurnStart, ProviderErrorKind::Protocol)
}

/// Losing the binding did not confirm that its host tools stopped.
#[derive(Debug, thiserror::Error)]
#[error("host tool collection could not be confirmed after binding loss")]
pub(crate) struct UnconfirmedToolError;

/// Preserve the normalized primary failure without flattening its operation, phase, or disposition.
pub(crate) fn diagnostic(
    operation: ProviderOperation,
    source: &(dyn std::error::Error + 'static),
) -> ProviderOperationError {
    let classified;
    let error = if let Some(error) = source.downcast_ref::<ProviderError>() {
        error
    } else {
        classified = classify_source(operation, source);
        &classified
    };
    let kind = match error.primary_cause() {
        ProviderError::Failure { failure, .. } => return *failure,
        ProviderError::Combined { .. }
        | ProviderError::WithSource { .. }
        | ProviderError::InputNotConsumed(Some(_))
        | ProviderError::OperationAndCleanupFailed { .. } => {
            unreachable!("primary cause is unwrapped")
        }
        ProviderError::Contract(_) => ProviderErrorKind::Protocol,
        ProviderError::Cleanup(_)
        | ProviderError::Execution(_)
        | ProviderError::EventSend(_)
        | ProviderError::MutationUnconfirmed
        | ProviderError::Retryable(_) => ProviderErrorKind::Transport,
        ProviderError::Unsupported(_)
        | ProviderError::InputNotConsumed(None)
        | ProviderError::Cancelled
        | ProviderError::Interrupted => ProviderErrorKind::Rejected,
        ProviderError::RuntimeVersion(_) | ProviderError::RuntimeLaunch { .. } => {
            ProviderErrorKind::Initialization
        }
    };
    ProviderOperationError::new(operation, kind)
}

/// Preserve recognized typed causes without copying arbitrary external text.
pub(crate) fn classify_source(
    operation: ProviderOperation,
    source: &(dyn std::error::Error + 'static),
) -> ProviderError {
    let mut source = Some(source);
    while let Some(cause) = source {
        if let Some(error) = cause
            .downcast_ref::<ProviderError>()
            .or_else(|| cause.downcast_ref::<Box<ProviderError>>().map(Box::as_ref))
        {
            return error.clone();
        }
        if cause.is::<forge_provider_api::error::TurnCancelledError>() {
            return ProviderError::Cancelled;
        }
        let kind = if cause.is::<forge_provider_api::access::AccessPolicyError>()
            || cause.is::<crate::session::InputTimeoutError>()
        {
            Some(ProviderErrorKind::Rejected)
        } else if let Some(error) = cause.downcast_ref::<std::io::Error>() {
            Some(match error.kind() {
                std::io::ErrorKind::PermissionDenied => ProviderErrorKind::Authorization,
                std::io::ErrorKind::TimedOut => ProviderErrorKind::Timeout,
                std::io::ErrorKind::NotFound => ProviderErrorKind::SessionMissing,
                _ => ProviderErrorKind::Transport,
            })
        } else if cause.is::<tokio::time::error::Elapsed>() {
            Some(ProviderErrorKind::Timeout)
        } else if cause.is::<tokio::task::JoinError>()
            || cause.is::<super::threads::CleanupJoinError>()
        {
            // A stopped cleanup worker does not prove cancellation of provider execution.
            Some(ProviderErrorKind::Runtime)
        } else {
            None
        };
        if let Some(kind) = kind {
            return ProviderError::failure(operation, kind);
        }
        source = cause.source();
    }
    ProviderError::failure(operation, ProviderErrorKind::Unknown)
}

/// Preserve the first cleanup failure and attach failures from later steps.
pub(crate) fn combine_cleanup_errors(errors: Vec<ProviderError>) -> Result<(), ProviderError> {
    let mut errors = errors.into_iter();
    let Some(primary) = errors.next() else {
        return Ok(());
    };
    let secondary: Vec<_> = errors.collect();
    if secondary.is_empty() {
        return Err(primary);
    }
    Err(ProviderError::Combined {
        primary: Box::new(primary),
        secondary,
    })
}
