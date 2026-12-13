use super::{AcpConnectionError, AcpRemoteFailure};
use forge_provider_api::error::{ProviderFailureKind, ProviderOperation};
use forge_provider_api::{ProviderError, ProviderFailure};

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
        AcpConnectionError::Remote {
            source, failure, ..
        } => {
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
    #[derive(serde::Serialize)]
    struct Credential {
        credential: &'static str,
    }
    use super::*;

    /// Preserve the ACP classification without publishing RPC data.
    #[test]
    fn startup_diagnostic_acp_remote_rejection() {
        let mut remote =
            agent_client_protocol::Error::new(-32602, "Working directory does not exist");
        remote.data = Some(
            serde_json::to_value(Credential {
                credential: "secret-marker",
            })
            .unwrap(),
        );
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
            remote.data = Some(
                serde_json::to_value(Credential {
                    credential: "secret-marker",
                })
                .unwrap(),
            );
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
                Some(
                    &ProviderFailure::new(ProviderOperation::TurnStart, kind).at_phase(
                        forge_provider_api::ProviderPhase::Observation,
                        forge_provider_api::FailureDisposition::Uncertain,
                    )
                )
            );
        }
    }
}
