//! Classify the existing host adapter's legacy orchestration at lifecycle boundaries.

use super::ProviderError;
use forge_provider_api::error::{ProviderFailure, ProviderFailureKind, ProviderOperation};

/// Render host context up to the first provider error, which displays its own causes.
pub(crate) fn display(error: &anyhow::Error) -> String {
    provider_display(error).unwrap_or_else(|| format!("{error:#}"))
}

/// Get the diagnostic through the first cause that renders the complete provider error.
pub(crate) fn provider_display(error: &anyhow::Error) -> Option<String> {
    use crate::exchange::provider_lifecycle::ProviderLifecycleFailure;

    let end = error.chain().position(|cause| {
        // Transparent startup errors forward the provider's source.
        cause.is::<ProviderError>()
            || cause.is::<crate::broker::ForegroundFailureContext>()
            || matches!(
                cause.downcast_ref::<ProviderLifecycleFailure>(),
                Some(ProviderLifecycleFailure::Provider(_))
            )
    })?;
    Some(
        error
            .chain()
            .take(end + 1)
            .map(ToString::to_string)
            .collect::<Vec<_>>()
            .join(": "),
    )
}

/// Preserve known recovery identities while discarding unclassified external details.
///
/// This is the explicit compatibility boundary for existing host orchestration,
/// not an engine error channel. Provider and engine contracts never store anyhow.
pub(crate) fn classify(operation: ProviderOperation, error: anyhow::Error) -> ProviderError {
    let error = match error.downcast::<ProviderError>() {
        Ok(error) => return error,
        Err(error) => error,
    };
    let error = match error.downcast::<forge_provider_api::retry::RetryableFailure>() {
        Ok(error) => return ProviderError::Retryable(Box::new(error)),
        Err(error) => error,
    };
    let error = match error.downcast::<forge_provider_api::error::TurnCancelled>() {
        Ok(_) => return ProviderError::Cancelled,
        Err(error) => error,
    };
    let error = match error.downcast::<forge_provider_api::version::RuntimeVersionError>() {
        Ok(error) => return ProviderError::RuntimeVersion(error),
        Err(error) => error,
    };
    let error = match error.downcast::<forge_provider_api::capability::UnsupportedCapability>() {
        Ok(error) => return ProviderError::Unsupported(error),
        Err(error) => error,
    };
    let error = match error.downcast::<forge_provider_api::events::EventDeliveryError>() {
        Ok(error) => return ProviderError::Delivery(error),
        Err(error) => error,
    };
    let classified = classify_source(operation, error.as_ref());
    tracing::error!(target: "forge::provider", event_name = "provider.normalization",
        operation = ?operation, kind = ?diagnostic(operation, &classified).kind());
    classified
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
        | ProviderError::PreparationFailed(_)
        | ProviderError::PreparationCleanup { .. } => unreachable!("primary cause is unwrapped"),
        ProviderError::Contract(_) => ProviderFailureKind::Protocol,
        ProviderError::Cleanup(_)
        | ProviderError::Observation(_)
        | ProviderError::Delivery(_)
        | ProviderError::MutationUnconfirmed
        | ProviderError::Retryable(_) => ProviderFailureKind::Transport,
        ProviderError::Unsupported(_)
        | ProviderError::NotConsumed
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
        if let Some(error) = cause.downcast_ref::<ProviderError>() {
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

#[cfg(test)]
mod tests {
    use super::*;
    use crate::exchange::provider_lifecycle::ProviderLifecycleFailure;

    #[test]
    fn provider_error_message_preserves_context_and_stops_at_provider_display() {
        let failure = ProviderFailure::new(
            ProviderOperation::ThreadOpen,
            ProviderFailureKind::ResourceConflict,
        );
        let error = ProviderError::from_failure(failure, Some("writer α\nthread 42".into()));
        let expected = format!("opening: {error}");
        for cause in [
            anyhow::Error::new(error.clone()),
            anyhow::Error::new(ProviderLifecycleFailure::Provider(error)),
        ] {
            let wrapped = cause.context("opening");
            assert_eq!(display(&wrapped), expected);
            assert_eq!(crate::storage::error_message(&wrapped), expected);
        }
        let external = anyhow::anyhow!("external detail").context("outer");
        assert_eq!(display(&external), format!("{external:#}"));
        assert_eq!(
            classify_source(ProviderOperation::ThreadOpen, external.as_ref()).message(),
            None
        );
    }
}
