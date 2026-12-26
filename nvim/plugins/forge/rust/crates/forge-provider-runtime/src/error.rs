use forge_provider_api::error::{ProviderErrorKind, ProviderOperation};
use forge_provider_api::{ProviderError, ProviderOperationError};

/// Build a typed failure for `operation` at admission with unchanged effects.
pub fn failure(operation: ProviderOperation, kind: ProviderErrorKind) -> ProviderError {
    ProviderError::failure(operation, kind)
}

/// Build a typed failure attributed to starting a turn, the operation most adapter faults belong to.
pub fn provider_failure(kind: ProviderErrorKind) -> ProviderError {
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
    let failure = match error.outcome() {
        ProviderError::Failure { failure, .. } => failure.for_operation(operation),
        ProviderError::Cancelled => {
            ProviderOperationError::new(operation, ProviderErrorKind::Cancelled)
        }
        ProviderError::Contract(_)
        | ProviderError::Combined { .. }
        | ProviderError::Cleanup(_)
        | ProviderError::Unsupported(_)
        | ProviderError::Execution(_)
        | ProviderError::RuntimeVersion(_)
        | ProviderError::RuntimeLaunch { .. }
        | ProviderError::InputNotConsumed(_)
        | ProviderError::UnsentAndUnrecorded { .. }
        | ProviderError::MutationUnconfirmed
        | ProviderError::Interrupted
        | ProviderError::Retryable(_)
        | ProviderError::EventSend(_)
        | ProviderError::WithSource { .. } => {
            ProviderOperationError::new(operation, ProviderErrorKind::Unknown)
        }
    };
    ProviderError::from_failure(
        failure.at_phase(phase, disposition),
        error.message().map(str::to_owned),
    )
    .with_source(error.clone())
}

/// Record positive local no-send evidence while retaining an independent journal failure.
pub async fn reject_before_send(
    receipt: &std::sync::Arc<dyn forge_provider_api::submission::InputReceipt>,
    cause: ProviderError,
) -> ProviderError {
    match receipt.clone().record_rejected(cause.clone()).await {
        Ok(()) => ProviderError::InputNotConsumed(Some(Box::new(cause))),
        Err(record_error) => ProviderError::UnsentAndUnrecorded {
            cause: Box::new(cause),
            record_error: Box::new(record_error),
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

/// Native MCP errors can carry display text alongside private structured data.
#[derive(Clone, Debug, PartialEq, serde::Deserialize)]
#[serde(untagged)]
pub enum McpError {
    Text(String),
    Detail { message: String },
    Unknown(serde::de::IgnoredAny),
}

impl McpError {
    /// Extract display text without including structured error data.
    pub fn detail(&self) -> Option<forge_provider_api::SanitizedMessage> {
        match self {
            Self::Text(message) | Self::Detail { message } => {
                forge_provider_api::SanitizedMessage::mcp_detail(message)
            }
            Self::Unknown(_) => None,
        }
    }
}
