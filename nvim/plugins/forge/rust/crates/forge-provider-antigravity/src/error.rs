use super::{AcpConnectionError, AcpRemoteFailure};
use forge_provider_api::error::{ProviderErrorKind, ProviderOperation};
use forge_provider_api::{ProviderError, ProviderOperationError};

/// Preserve explicit ACP messages without exposing process output or structured response data.
pub(crate) fn acp(error: AcpConnectionError, operation: ProviderOperation) -> ProviderError {
    if let AcpConnectionError::StartupCleanup { startup, cleanup } = error {
        let primary = acp(*startup, operation);
        let secondary = acp(*cleanup, operation);
        return ProviderError::Combined {
            primary: Box::new(primary),
            secondary: vec![secondary],
        };
    }
    if let AcpConnectionError::Combined { primary, secondary } = error {
        return ProviderError::Combined {
            primary: Box::new(acp(*primary, operation)),
            secondary: vec![acp(*secondary, operation)],
        };
    }
    if let AcpConnectionError::Collection {
        process,
        reader,
        driver,
        stderr,
    } = error
    {
        let normalized = |disposition| {
            ProviderError::from(
                ProviderOperationError::new(operation, ProviderErrorKind::Runtime)
                    .at_phase(forge_provider_api::ProviderPhase::Collection, disposition),
            )
        };
        let process_error = process.map(|source| {
            normalized(forge_provider_api::FailureDisposition::Invalidated).with_source(source)
        });
        let reader_error = reader.map(|source| {
            normalized(forge_provider_api::FailureDisposition::Closed).with_source(source)
        });
        let driver_error = driver.map(|source| {
            ProviderError::failure(operation, ProviderErrorKind::Protocol).with_source(*source)
        });
        let stderr_error = stderr.map(|source| {
            normalized(forge_provider_api::FailureDisposition::Closed).with_source(source)
        });
        let mut failures = [process_error, reader_error, driver_error, stderr_error]
            .into_iter()
            .flatten();
        let Some(primary) = failures.next() else {
            return normalized(forge_provider_api::FailureDisposition::Closed);
        };
        let secondary = failures.collect::<Vec<_>>();
        return if secondary.is_empty() {
            primary
        } else {
            ProviderError::Combined {
                primary: Box::new(primary),
                secondary,
            }
        };
    }
    if let AcpConnectionError::Callback(source) = error {
        if let Some(provider) = source.downcast_ref::<ProviderError>() {
            return provider.clone();
        }
        return ProviderError::from_failure(
            ProviderOperationError::new(operation, ProviderErrorKind::Unknown).at_phase(
                forge_provider_api::ProviderPhase::ReadingResult,
                forge_provider_api::FailureDisposition::Uncertain,
            ),
            None,
        )
        .with_source(AcpConnectionError::Callback(source));
    }

    let mut message = None;
    let (kind, phase, disposition) = match &error {
        AcpConnectionError::Protocol { .. } => (
            ProviderErrorKind::Protocol,
            forge_provider_api::ProviderPhase::ReadingResult,
            forge_provider_api::FailureDisposition::Uncertain,
        ),
        AcpConnectionError::Remote {
            source, failure, ..
        } => {
            let native = acp_message(source.as_ref());
            message = if failure.as_ref() == Some(&AcpRemoteFailure::AuthenticationRequired) {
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
                    ProviderErrorKind::Authentication
                }
                Some(AcpRemoteFailure::Rejected)
                    if operation == ProviderOperation::ThreadConfigure =>
                {
                    ProviderErrorKind::Protocol
                }
                Some(AcpRemoteFailure::RequestCancelled | AcpRemoteFailure::Rejected) => {
                    ProviderErrorKind::Rejected
                }
                Some(AcpRemoteFailure::ResourceNotFound) => ProviderErrorKind::SessionMissing,
                Some(AcpRemoteFailure::Protocol) => ProviderErrorKind::Protocol,
                None => ProviderErrorKind::Unknown,
            };
            (
                kind,
                forge_provider_api::ProviderPhase::ReadingResult,
                forge_provider_api::FailureDisposition::Uncertain,
            )
        }
        AcpConnectionError::Callback(_) => unreachable!("callback errors were classified above"),
        AcpConnectionError::Configuration(_) => (
            ProviderErrorKind::Rejected,
            forge_provider_api::ProviderPhase::Admission,
            forge_provider_api::FailureDisposition::Unchanged,
        ),
        AcpConnectionError::Process { .. } | AcpConnectionError::Startup { .. } => (
            ProviderErrorKind::Runtime,
            forge_provider_api::ProviderPhase::TransportSetup,
            forge_provider_api::FailureDisposition::Unchanged,
        ),
        AcpConnectionError::StartupExit { reason } => {
            message = Some(reason.to_string());
            (
                ProviderErrorKind::Runtime,
                forge_provider_api::ProviderPhase::TransportSetup,
                forge_provider_api::FailureDisposition::Unchanged,
            )
        }
        AcpConnectionError::Collection { .. } => unreachable!("collection was classified above"),
        AcpConnectionError::StartupCleanup { .. } | AcpConnectionError::Combined { .. } => {
            unreachable!("aggregate failures were classified above")
        }
    };
    ProviderError::from_failure(
        ProviderOperationError::new(operation, kind).at_phase(phase, disposition),
        message,
    )
    .with_source(error)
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
            ProviderErrorKind::Rejected
        );
        let source = std::error::Error::source(&error).expect("ACP source is retained");
        assert!(source.downcast_ref::<AcpConnectionError>().is_some());
    }

    /// Keep cleanup source types while excluding process paths and panic text from display.
    #[tokio::test]
    async fn collection_failure_retains_both_native_sources() {
        let reader = tokio::spawn(async {
            panic!("private reader detail");
        })
        .await
        .expect_err("reader task panics");
        let stderr = tokio::spawn(async {
            panic!("private stderr detail");
        })
        .await
        .expect_err("stderr task panics");
        let error = acp(
            AcpConnectionError::Collection {
                process: Some(std::io::Error::other("private process path")),
                reader: Some(reader),
                driver: Some(Box::new(
                    agent_client_protocol::Error::internal_error().data("private driver detail"),
                )),
                stderr: Some(stderr),
            },
            ProviderOperation::ThreadClose,
        );
        let ProviderError::Combined { primary, secondary } = &error else {
            panic!("both collection failures remain independent");
        };
        assert_eq!(secondary.len(), 3);
        assert!(
            std::error::Error::source(primary.as_ref())
                .is_some_and(|source| source.downcast_ref::<std::io::Error>().is_some())
        );
        assert!(
            std::error::Error::source(&secondary[0])
                .is_some_and(|source| source.downcast_ref::<tokio::task::JoinError>().is_some())
        );
        assert!(
            std::error::Error::source(&secondary[1]).is_some_and(|source| {
                source
                    .downcast_ref::<agent_client_protocol::Error>()
                    .is_some()
            })
        );
        assert!(
            std::error::Error::source(&secondary[2])
                .is_some_and(|source| source.downcast_ref::<tokio::task::JoinError>().is_some())
        );
        let display = error.to_string();
        assert!(!display.contains("private process path"), "{display}");
        assert!(!display.contains("private reader detail"), "{display}");
        assert!(!display.contains("private driver detail"), "{display}");
        assert!(!display.contains("private stderr detail"), "{display}");
    }

    /// Preserve internal callback classification across the ACP driver boundary.
    #[test]
    fn callback_error_retains_provider_classification() {
        let callback =
            ProviderError::failure(ProviderOperation::TurnStart, ProviderErrorKind::Rejected)
                .with_source(std::io::Error::other("private callback detail"));
        let error = acp(
            AcpConnectionError::Callback(Box::new(callback)),
            ProviderOperation::TurnStart,
        );
        assert_eq!(
            error.primary_failure().unwrap().kind(),
            ProviderErrorKind::Rejected
        );
        assert!(!error.to_string().contains("private callback detail"));
    }

    /// Preserve unfamiliar messages outside startup and exclude unrelated response fields.
    #[test]
    fn provider_error_message_acp_remote() {
        for (failure, kind, text, expected) in [
            (
                None,
                ProviderErrorKind::Unknown,
                "  unknown Ω\n42 ",
                Some("  unknown Ω\n42 "),
            ),
            (None, ProviderErrorKind::Unknown, " \t", None),
            (
                Some(AcpRemoteFailure::AuthenticationRequired),
                ProviderErrorKind::Authentication,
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
                    &ProviderOperationError::new(ProviderOperation::TurnStart, kind).at_phase(
                        forge_provider_api::ProviderPhase::ReadingResult,
                        forge_provider_api::FailureDisposition::Uncertain,
                    )
                )
            );
        }
    }
}
