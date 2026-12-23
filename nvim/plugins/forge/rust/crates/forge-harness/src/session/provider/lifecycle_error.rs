//! Classify the existing host adapter's legacy orchestration at lifecycle boundaries.

use super::ProviderError;
use forge_provider_api::error::{ProviderFailure, ProviderFailureKind, ProviderOperation};

/// Render the complete safe Harness diagnostic.
pub(crate) fn display(error: &crate::error::HarnessError) -> String {
    format!("{error:#}")
}

/// Get the diagnostic when its cause chain ends at a provider error.
pub(crate) fn provider_display(error: &crate::error::HarnessError) -> Option<String> {
    let (message, provider) = error.diagnostic();
    provider.then_some(message)
}

/// Preserve known recovery identities while discarding unclassified external details.
///
/// This is the explicit compatibility boundary for existing host orchestration,
/// not an engine error channel. Provider and engine contracts never store unclassified errors.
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
        crate::HarnessError::ExecutionFault(failure) => ProviderError::Execution(*failure),
        crate::error::HarnessError::ProviderError(error) => *error,
        crate::error::HarnessError::RetryableFailure(error) => ProviderError::Retryable(error),
        crate::error::HarnessError::TurnCancelled(_) => ProviderError::Cancelled,
        crate::error::HarnessError::RuntimeVersionError(error) => {
            ProviderError::RuntimeVersion(*error)
        }
        crate::error::HarnessError::UnsupportedCapability(error) => {
            ProviderError::Unsupported(error)
        }
        crate::error::HarnessError::EventDeliveryError(error) => ProviderError::Delivery(error),
        error => {
            let classified = classify_source(operation, &error);
            classified.with_source(error)
        }
    }
}

/// Preserve the normalized primary failure without flattening its operation, phase, or disposition.
pub(crate) fn diagnostic(
    operation: ProviderOperation,
    source: &(dyn std::error::Error + 'static),
) -> ProviderFailure {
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
        ProviderError::Contract(_) => ProviderFailureKind::Protocol,
        ProviderError::Cleanup(_)
        | ProviderError::Execution(_)
        | ProviderError::Delivery(_)
        | ProviderError::MutationUnconfirmed
        | ProviderError::Retryable(_) => ProviderFailureKind::Transport,
        ProviderError::Unsupported(_)
        | ProviderError::InputNotConsumed(None)
        | ProviderError::Cancelled
        | ProviderError::Interrupted => ProviderFailureKind::Rejected,
        ProviderError::RuntimeVersion(_) | ProviderError::RuntimeLaunch { .. } => {
            ProviderFailureKind::Initialization
        }
    };
    ProviderFailure::new(operation, kind)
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
        if cause.is::<forge_provider_api::error::TurnCancelled>() {
            return ProviderError::Cancelled;
        }
        let kind = if cause.is::<forge_provider_api::access::AccessPolicyError>()
            || cause.is::<crate::session::InputTimeoutError>()
        {
            Some(ProviderFailureKind::Rejected)
        } else if let Some(error) = cause.downcast_ref::<std::io::Error>() {
            Some(match error.kind() {
                std::io::ErrorKind::PermissionDenied => ProviderFailureKind::Authorization,
                std::io::ErrorKind::TimedOut => ProviderFailureKind::Timeout,
                std::io::ErrorKind::NotFound => ProviderFailureKind::SessionMissing,
                _ => ProviderFailureKind::Transport,
            })
        } else if cause.is::<tokio::time::error::Elapsed>() {
            Some(ProviderFailureKind::Timeout)
        } else if cause.is::<tokio::task::JoinError>()
            || cause.is::<super::session_execution::CleanupJoinFailure>()
        {
            // A stopped cleanup worker does not prove cancellation of provider execution.
            Some(ProviderFailureKind::Runtime)
        } else {
            None
        };
        if let Some(kind) = kind {
            return ProviderError::failure(operation, kind);
        }
        source = cause.source();
    }
    ProviderError::failure(operation, ProviderFailureKind::Unknown)
}
