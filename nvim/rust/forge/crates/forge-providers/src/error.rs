use crate::acp::{AcpConnectionError, AcpRemoteFailure};
use crate::codex::CodexConnectionError;
use forge_provider_api::error::{ProviderFailureKind, ProviderOperation};
use forge_provider_api::{ProviderError, ProviderFailure};

/// Render a native cause chain only at the diagnostic boundary, without debug payloads.
pub(crate) struct Diagnostic<'cause>(pub(crate) &'cause (dyn std::error::Error + 'static));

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
pub(crate) fn failure(operation: ProviderOperation, kind: ProviderFailureKind) -> ProviderError {
    ProviderError::failure(operation, kind)
}

/// Build a typed failure attributed to starting a turn, the operation most adapter faults belong to.
pub(crate) fn provider_failure(kind: ProviderFailureKind) -> ProviderError {
    failure(ProviderOperation::TurnStart, kind)
}

/// Read the wall clock in Unix milliseconds without a narrowing integer cast.
pub(crate) fn now_ms() -> i64 {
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
pub(crate) fn with_cleanup(primary: ProviderError, cleanup: Vec<ProviderError>) -> ProviderError {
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
pub(crate) fn combine_errors(mut failures: Vec<ProviderError>) -> ProviderError {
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
pub(crate) fn operation_failure(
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
        | ProviderError::Delivery(_) => ProviderFailure::new(operation, ProviderFailureKind::Unknown),
    };
    ProviderError::from_failure(
        failure.at_phase(phase, disposition),
        error.message().map(str::to_owned),
    )
}

/// Record positive local no-send evidence while retaining an independent journal failure.
pub(crate) async fn reject_before_dispatch(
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
pub(crate) trait LockUnpoisoned<T: ?Sized> {
    /// Acquire the lock exclusively, ignoring poisoning.
    fn lock_unpoisoned(&self) -> std::sync::MutexGuard<'_, T>;
}

impl<T: ?Sized> LockUnpoisoned<T> for std::sync::Mutex<T> {
    fn lock_unpoisoned(&self) -> std::sync::MutexGuard<'_, T> {
        self.lock().unwrap_or_else(std::sync::PoisonError::into_inner)
    }
}

/// Normalize a Codex transport failure at its requested operation boundary.
///
/// A connection this side released is the expected end of every binding's reader, so it is
/// recorded at debug level rather than as a provider failure; its waiters still fail.
pub(crate) fn codex(error: CodexConnectionError, operation: ProviderOperation) -> ProviderError {
    if matches!(error, CodexConnectionError::Released) {
        tracing::debug!(target: "forge::provider", event_name = "provider.connection_released",
            provider = "codex", operation = ?operation);
    } else {
        tracing::error!(target: "forge::provider", event_name = "provider.failure",
            provider = "codex", operation = ?operation, error = %Diagnostic(&error));
    }
    let kind = match error {
        CodexConnectionError::Overflow => {
            return ProviderError::Observation(
                forge_provider_api::lifecycle::ObservationFailure::Overflow,
            );
        }
        CodexConnectionError::Encoding(_) => ProviderFailureKind::Protocol,
        CodexConnectionError::Transport { .. }
        | CodexConnectionError::Closed(_)
        | CodexConnectionError::Released => ProviderFailureKind::Transport,
    };
    ProviderError::from(
        ProviderFailure::new(operation, kind).at_phase(
            forge_provider_api::ProviderPhase::Observation,
            forge_provider_api::FailureDisposition::Uncertain,
        ),
    )
}

/// Preserve explicit ACP messages without exposing process output or structured response data.
pub(crate) fn acp(error: AcpConnectionError, operation: ProviderOperation) -> ProviderError {
    let (summary, remote_failure, os_error) = match &error {
        AcpConnectionError::Configuration(message)
        | AcpConnectionError::Startup { message, .. } => (*message, None, None),
        AcpConnectionError::Process { operation, source } => {
            (*operation, None, source.raw_os_error())
        }
        AcpConnectionError::StartupExit { .. } => {
            ("ACP process exited during initialization", None, None)
        }
        AcpConnectionError::Protocol { .. } => ("could not encode ACP request", None, None),
        AcpConnectionError::Remote { failure, .. } => ("ACP request failed", *failure, None),
        AcpConnectionError::Collection { .. } => ("ACP collection failed", None, None),
        AcpConnectionError::Callback(_) => ("ACP callback failed", None, None),
    };
    tracing::error!(target: "forge::provider", event_name = "provider.failure",
        provider = "antigravity", operation = ?operation, summary, remote_failure = ?remote_failure,
        os_error);
    let mut message = None;
    let (kind, phase, disposition) = match error {
        AcpConnectionError::Protocol { .. } => (
            ProviderFailureKind::Protocol,
            forge_provider_api::ProviderPhase::Observation,
            forge_provider_api::FailureDisposition::Uncertain,
        ),
        AcpConnectionError::Remote { source, failure, .. } => {
            let native = acp_message(source.as_ref());
            message = if failure == Some(AcpRemoteFailure::AuthenticationRequired) {
                let remedy = "Antigravity is not signed in. Run `agy acp --login` and retry.";
                Some(match native {
                    Some(text) if !text.trim().is_empty() => format!("{text}\n{remedy}"),
                    _ => remedy.to_owned(),
                })
            } else {
                native.map(str::to_owned)
            };
            let kind = match failure {
                Some(AcpRemoteFailure::AuthenticationRequired) => {
                    ProviderFailureKind::Authentication
                }
                Some(AcpRemoteFailure::RequestCancelled | AcpRemoteFailure::Rejected) => {
                    ProviderFailureKind::Rejected
                }
                Some(AcpRemoteFailure::ResourceNotFound) => ProviderFailureKind::SessionMissing,
                Some(AcpRemoteFailure::Protocol) => ProviderFailureKind::Protocol,
                None => ProviderFailureKind::Unknown,
            };
            (
                kind,
                forge_provider_api::ProviderPhase::Observation,
                forge_provider_api::FailureDisposition::Uncertain,
            )
        }
        AcpConnectionError::Callback(_) => (
            ProviderFailureKind::Unknown,
            forge_provider_api::ProviderPhase::Observation,
            forge_provider_api::FailureDisposition::Uncertain,
        ),
        AcpConnectionError::Configuration(_) => (
            ProviderFailureKind::Rejected,
            forge_provider_api::ProviderPhase::Admission,
            forge_provider_api::FailureDisposition::Unchanged,
        ),
        AcpConnectionError::Process { .. } | AcpConnectionError::Startup { .. } => (
            ProviderFailureKind::Runtime,
            forge_provider_api::ProviderPhase::Preparation,
            forge_provider_api::FailureDisposition::Unchanged,
        ),
        AcpConnectionError::StartupExit { reason } => {
            message = Some(reason.to_string());
            (
                ProviderFailureKind::Runtime,
                forge_provider_api::ProviderPhase::Preparation,
                forge_provider_api::FailureDisposition::Unchanged,
            )
        }
        AcpConnectionError::Collection { process, reader } => {
            let normalized = |disposition| {
                ProviderError::from(
                    ProviderFailure::new(operation, ProviderFailureKind::Runtime)
                        .at_phase(forge_provider_api::ProviderPhase::Collection, disposition),
                )
            };
            return match (process, reader) {
                (Some(_), Some(_)) => ProviderError::Combined {
                    primary: Box::new(normalized(
                        forge_provider_api::FailureDisposition::Invalidated,
                    )),
                    secondary: vec![normalized(forge_provider_api::FailureDisposition::Closed)],
                },
                (Some(_), None) => normalized(forge_provider_api::FailureDisposition::Invalidated),
                (None, Some(_)) | (None, None) => {
                    normalized(forge_provider_api::FailureDisposition::Closed)
                }
            };
        }
    };
    ProviderError::from_failure(
        ProviderFailure::new(operation, kind).at_phase(phase, disposition),
        message,
    )
}

/// Extract MCP display text without including structured error data.
pub(crate) fn mcp_error_detail(
    error: &serde_json::Value,
) -> Option<forge_provider_api::SanitizedMessage> {
    error
        .as_str()
        .or_else(|| error.get("message")?.as_str())
        .and_then(forge_provider_api::SanitizedMessage::mcp_detail)
}

/// Read only the ACP error's message through any transport wrappers.
fn acp_message<'a>(source: &'a (dyn std::error::Error + 'static)) -> Option<&'a str> {
    let mut cause = Some(source);
    while let Some(error) = cause {
        if let Some(remote) = error.downcast_ref::<agent_client_protocol::Error>() {
            return Some(&remote.message);
        }
        cause = error.source();
    }
    None
}

#[cfg(test)]
mod startup_diagnostic_tests {
    use super::*;

    /// Preserve the ACP classification without publishing RPC data.
    #[test]
    fn startup_diagnostic_acp_remote_rejection() {
        let mut remote =
            agent_client_protocol::Error::new(-32602, "Working directory does not exist");
        remote.data = Some(serde_json::json!({"credential":"secret-marker"}));
        let error = acp(
            AcpConnectionError::Remote {
                method: "session/new".into(),
                failure: Some(AcpRemoteFailure::Rejected),
                source: Box::new(remote),
            },
            ProviderOperation::ThreadOpen,
        );
        let text = error.to_string();
        assert!(text.contains("Working directory does not exist"), "{text}");
        assert!(!text.contains("secret-marker"), "{text}");
        assert_eq!(error.message(), Some("Working directory does not exist"));
        assert_eq!(
            error.primary_failure().unwrap().kind(),
            ProviderFailureKind::Rejected
        );
    }

    /// Preserve unfamiliar messages outside startup and exclude unrelated response fields.
    #[test]
    fn provider_error_message_acp_remote() {
        for (failure, kind, text, expected) in [
            (
                None,
                ProviderFailureKind::Unknown,
                "  unknown Ω\n42 ",
                Some("  unknown Ω\n42 "),
            ),
            (None, ProviderFailureKind::Unknown, " \t", None),
            (
                Some(AcpRemoteFailure::AuthenticationRequired),
                ProviderFailureKind::Authentication,
                "expired",
                Some("expired\nAntigravity is not signed in. Run `agy acp --login` and retry."),
            ),
        ] {
            let mut remote = agent_client_protocol::Error::new(-32099, text);
            remote.data = Some(serde_json::json!({"credential":"secret-marker"}));
            let error = acp(
                AcpConnectionError::Remote {
                    method: "session/prompt".into(),
                    failure,
                    source: Box::new(remote),
                },
                ProviderOperation::TurnStart,
            );
            assert_eq!(error.message(), expected);
            assert!(!error.to_string().contains("secret-marker"));
            assert_eq!(
                error.primary_failure(),
                Some(&ProviderFailure::new(ProviderOperation::TurnStart, kind).at_phase(
                    forge_provider_api::ProviderPhase::Observation,
                    forge_provider_api::FailureDisposition::Uncertain,
                ))
            );
        }
    }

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
            Some(&original.for_operation(operation).at_phase(
                ProviderPhase::Preparation,
                FailureDisposition::Unchanged,
            ))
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
