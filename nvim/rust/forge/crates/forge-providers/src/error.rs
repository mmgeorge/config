use crate::acp::{AcpConnectionError, AcpRemoteFailure};
use crate::codex::CodexConnectionError;
use forge_provider_api::error::{ProviderFailureKind, ProviderOperation};
use forge_provider_api::{ProviderError, SanitizedMessage};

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

/// Build a typed failure for `operation` without a phase or disposition.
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
    let kind = match error {
        ProviderError::Failure(failure) => failure.kind(),
        ProviderError::Cancelled => ProviderFailureKind::Cancelled,
        ProviderError::Explained { cause, explanation } => {
            return ProviderError::Explained {
                cause: Box::new(operation_failure(operation, cause, phase, disposition)),
                explanation: explanation.clone(),
            };
        }
        _ => ProviderFailureKind::Unknown,
    };
    ProviderError::Failure(
        forge_provider_api::ProviderFailure::new(operation, kind).at_phase(phase, disposition),
    )
}

/// Reclassify a normalized typed cause at the public operation that requested it.
///
/// The cause keeps its phase and disposition, and an explanation stays attached.
pub(crate) fn with_operation(operation: ProviderOperation, error: ProviderError) -> ProviderError {
    match error {
        ProviderError::Failure(failure) => ProviderError::Failure(
            forge_provider_api::ProviderFailure::new(operation, failure.kind())
                .at_phase(failure.phase(), failure.disposition()),
        ),
        ProviderError::Explained { cause, explanation } => ProviderError::Explained {
            cause: Box::new(with_operation(operation, *cause)),
            explanation,
        },
        error => error,
    }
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
    ProviderError::Failure(
        forge_provider_api::ProviderFailure::new(operation, kind).at_phase(
            forge_provider_api::ProviderPhase::Observation,
            forge_provider_api::FailureDisposition::Uncertain,
        ),
    )
}

/// Normalize an ACP transport failure without retaining native diagnostics or inventing delivery proof.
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
    let explanation = match &error {
        AcpConnectionError::Remote {
            failure: Some(AcpRemoteFailure::AuthenticationRequired),
            ..
        } => Some(SanitizedMessage::new(
            "Antigravity is not signed in. Run `agy acp --login` and retry.",
        )),
        AcpConnectionError::StartupExit { reason } => {
            Some(SanitizedMessage::new(reason.to_string()))
        }
        AcpConnectionError::Remote { source, .. } if operation == ProviderOperation::ThreadOpen => {
            let mut current: Option<&(dyn std::error::Error + 'static)> = Some(source.as_ref());
            while let Some(error) = current {
                if error.is::<agent_client_protocol::Error>() {
                    break;
                }
                current = error.source();
            }
            current
                .and_then(|error| error.downcast_ref::<agent_client_protocol::Error>())
                .and_then(|error| native_error_detail(&error.message))
                .map(Ok)
        }
        _ => None,
    }
    .map(|explanation| explanation.expect("normalized ACP explanation is nonempty"));
    tracing::error!(target: "forge::provider", event_name = "provider.failure",
        provider = "antigravity", operation = ?operation, summary, remote_failure = ?remote_failure,
        os_error, explanation = explanation.as_ref().map(SanitizedMessage::as_str));
    let (kind, phase, disposition) = match error {
        AcpConnectionError::Protocol { .. } => (
            ProviderFailureKind::Protocol,
            forge_provider_api::ProviderPhase::Observation,
            forge_provider_api::FailureDisposition::Uncertain,
        ),
        AcpConnectionError::Remote { failure, .. } => {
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
        AcpConnectionError::Process { .. }
        | AcpConnectionError::Startup { .. }
        | AcpConnectionError::StartupExit { .. } => (
            ProviderFailureKind::Runtime,
            forge_provider_api::ProviderPhase::Preparation,
            forge_provider_api::FailureDisposition::Unchanged,
        ),
        AcpConnectionError::Collection { process, reader } => {
            let normalized = |disposition| {
                ProviderError::Failure(
                    forge_provider_api::ProviderFailure::new(
                        operation,
                        ProviderFailureKind::Runtime,
                    )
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
    let cause = ProviderError::Failure(
        forge_provider_api::ProviderFailure::new(operation, kind).at_phase(phase, disposition),
    );
    match explanation {
        Some(explanation) => ProviderError::Explained {
            cause: Box::new(cause),
            explanation,
        },
        None => cause,
    }
}
/// Admit known startup wording without forwarding arbitrary native error contents.
pub(crate) fn native_error_detail(message: &str) -> Option<SanitizedMessage> {
    if message
        .chars()
        .any(|character| character.is_control() && !matches!(character, '\r' | '\n' | '\t'))
    {
        return None;
    }
    let text = message.split_whitespace().collect::<Vec<_>>().join(" ");
    let safe = match text.as_str() {
        "Working directory does not exist"
        | "Working directory does not exist."
        | "No conversation found"
        | "No conversation found."
        | "No conversation found to resume." => text.as_str(),
        text if text.starts_with("no rollout found for thread id ") => "no rollout found",
        text if text.starts_with("thread not found: ") => "thread not found",
        _ => return None,
    };
    SanitizedMessage::new(safe).ok()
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
        assert!(matches!(error, ProviderError::Explained { cause, .. }
            if matches!(*cause, ProviderError::Failure(failure) if failure.kind() == ProviderFailureKind::Rejected)));
    }

    /// Exclude arbitrary provider messages and do not copy private suffixes.
    #[test]
    fn startup_diagnostic_omits_unrecognized_native_text() {
        for text in [
            "unexpected native failure",
            "Working directory does not exist: secret-marker",
            "\x1b[31mWorking directory does not exist",
        ] {
            assert!(native_error_detail(text).is_none(), "{text:?}");
        }
        assert_eq!(
            native_error_detail("no rollout found for thread id secret-marker")
                .unwrap()
                .as_str(),
            "no rollout found"
        );
    }
}
