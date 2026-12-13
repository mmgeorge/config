use forge_provider_api::error::{ProviderFailureKind, ProviderOperation};
use forge_provider_api::{ProviderError, ProviderFailure};

/// Render a native cause chain only at the diagnostic boundary, without debug payloads.
pub struct Diagnostic<'cause>(pub &'cause (dyn std::error::Error + 'static));

impl std::fmt::Display for Diagnostic<'_> {
    /// Preserve each source before provider normalization discards native details.
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        std::fmt::Display::fmt(self.0, formatter)?;
        let mut cause = self.0.source();
        while let Some(error) = cause {
            write!(formatter, ": {error}")?;
            cause = error.source();
        }
        Ok(())
    }
}

/// Build a typed failure for `operation` at admission with unchanged effects.
pub fn failure(operation: ProviderOperation, kind: ProviderFailureKind) -> ProviderError {
    ProviderError::failure(operation, kind)
}

/// Build a typed failure attributed to starting a turn, the operation most adapter faults belong to.
pub fn provider_failure(kind: ProviderFailureKind) -> ProviderError {
    failure(ProviderOperation::TurnStart, kind)
}

/// Read the wall clock in Unix milliseconds without a narrowing integer cast.
pub fn now_ms() -> i64 {
    i64::try_from(
        std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .unwrap_or_default()
            .as_millis(),
    )
    .unwrap_or(i64::MAX)
}

/// Attach independent cleanup failures to the requested operation's failure.
///
/// Aggregates flatten into one ordered list so each typed leaf cause survives, and a single
/// failure is returned unchanged.
pub fn with_cleanup(primary: ProviderError, cleanup: Vec<ProviderError>) -> ProviderError {
    let mut failures = Vec::new();
    flatten_failures(primary, &mut failures);
    for failure in cleanup {
        flatten_failures(failure, &mut failures);
    }
    let primary = failures.remove(0);
    if failures.is_empty() {
        primary
    } else {
        ProviderError::Combined {
            primary: Box::new(primary),
            secondary: failures,
        }
    }
}

/// Preserve the first failure when several independent lifecycle phases failed.
///
/// `failures` must not be empty.
pub fn combine_errors(mut failures: Vec<ProviderError>) -> ProviderError {
    let primary = failures.remove(0);
    with_cleanup(primary, failures)
}

/// Flatten only aggregate reports while retaining each typed leaf cause and its order.
fn flatten_failures(error: ProviderError, failures: &mut Vec<ProviderError>) {
    match error {
        ProviderError::Combined { primary, secondary } => {
            flatten_failures(*primary, failures);
            for failure in secondary {
                flatten_failures(failure, failures);
            }
        }
        error => failures.push(error),
    }
}

/// Preserve a typed native cause while classifying the requested operation and authority effect.
///
/// An explanation is the provider's own statement of a refusal and is what the user acts on,
/// so it survives the reclassification.
pub fn operation_failure(
    operation: ProviderOperation,
    error: &ProviderError,
    phase: forge_provider_api::ProviderPhase,
    disposition: forge_provider_api::FailureDisposition,
) -> ProviderError {
    let failure = match error {
        ProviderError::Failure { failure, .. } => failure.for_operation(operation),
        ProviderError::Cancelled => ProviderFailure::new(operation, ProviderFailureKind::Cancelled),
        ProviderError::Contract(_)
        | ProviderError::Combined { .. }
        | ProviderError::Cleanup(_)
        | ProviderError::Unsupported(_)
        | ProviderError::Observation(_)
        | ProviderError::RuntimeVersion(_)
        | ProviderError::RuntimeLaunch { .. }
        | ProviderError::PreparationFailed(_)
        | ProviderError::PreparationCleanup { .. }
        | ProviderError::NotConsumed
        | ProviderError::MutationUnconfirmed
        | ProviderError::Interrupted
        | ProviderError::Retryable(_)
        | ProviderError::Delivery(_) => {
            ProviderFailure::new(operation, ProviderFailureKind::Unknown)
        }
    };
    ProviderError::from_failure(
        failure.at_phase(phase, disposition),
        error.message().map(str::to_owned),
    )
}

/// Record positive local no-send evidence while retaining an independent journal failure.
pub async fn reject_before_dispatch(
    receipt: &std::sync::Arc<dyn forge_provider_api::submission::InputReceipt>,
    cause: ProviderError,
) -> ProviderError {
    match receipt.clone().record_rejected(cause.clone()).await {
        Ok(()) => ProviderError::PreparationFailed(Box::new(cause)),
        Err(cleanup) => ProviderError::PreparationCleanup {
            cause: Box::new(cause),
            cleanup: Box::new(cleanup),
        },
    }
}

/// Lock a standard mutex, recovering the data after a panicking holder.
///
/// Adapter state stays usable after one task panics, so a poisoned lock never propagates a second
/// panic. Use it for `std::sync::Mutex` only; async mutexes do not poison.
pub trait LockUnpoisoned<T: ?Sized> {
    /// Acquire the lock exclusively, ignoring poisoning.
    fn lock_unpoisoned(&self) -> std::sync::MutexGuard<'_, T>;
}

impl<T: ?Sized> LockUnpoisoned<T> for std::sync::Mutex<T> {
    fn lock_unpoisoned(&self) -> std::sync::MutexGuard<'_, T> {
        self.lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
    }
}

/// Extract MCP display text without including structured error data.
pub fn mcp_error_detail(error: &serde_json::Value) -> Option<forge_provider_api::SanitizedMessage> {
    error
        .as_str()
        .or_else(|| error.get("message")?.as_str())
        .and_then(forge_provider_api::SanitizedMessage::mcp_detail)
}

#[cfg(test)]
mod startup_diagnostic_tests {
    use super::*;

    /// Preserve leaf details while projecting a composite cause to the existing unknown category.
    #[test]
    fn provider_error_message_operation_failure() {
        use forge_provider_api::terminal::TerminalInventoryError;
        use forge_provider_api::{FailureDisposition, ProviderPhase};

        let original = ProviderFailure::terminal_inventory(
            ProviderOperation::TurnStart,
            TerminalInventoryError::MissingIdentity,
        );
        let error = ProviderError::from_failure(original, Some("missing identity".into()));
        let operation = ProviderOperation::ThreadOpen;
        let project = |cause: &ProviderError| {
            operation_failure(
                operation,
                cause,
                ProviderPhase::Preparation,
                FailureDisposition::Unchanged,
            )
        };
        let leaf = project(&error);
        assert_eq!(leaf.message(), error.message());
        assert_eq!(
            leaf.primary_failure(),
            Some(
                &original
                    .for_operation(operation)
                    .at_phase(ProviderPhase::Preparation, FailureDisposition::Unchanged,)
            )
        );
        let wrapped = project(&ProviderError::PreparationFailed(Box::new(error)));
        assert_eq!(wrapped.message(), leaf.message());
        assert_eq!(
            wrapped.primary_failure().unwrap().kind(),
            ProviderFailureKind::Unknown
        );
        assert_eq!(
            project(&ProviderError::Cancelled)
                .primary_failure()
                .unwrap()
                .kind(),
            ProviderFailureKind::Cancelled
        );
    }
}
