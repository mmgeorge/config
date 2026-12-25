use forge_provider_api::{ProviderError, ProviderOperationError, ProviderErrorKind, ProviderOperation};

/// Extract the SDK message without the CLI's outer request label or response data.
pub(super) fn sdk_message(error: &copilot_sdk::Error) -> Option<&str> {
    let message = error.message()?;
    Some(
        message
            .strip_prefix("Request ")
            .and_then(|request| request.split_once(" failed with message: "))
            .filter(|(method, _)| !method.is_empty() && !method.contains(char::is_whitespace))
            .map_or(message, |(_, reason)| reason),
    )
}

/// Attach only explicitly supplied SDK text to the adapter's failure classification.
pub(super) fn sdk_failure(
    operation: ProviderOperation,
    kind: ProviderErrorKind,
    error: copilot_sdk::Error,
) -> ProviderError {
    let message = sdk_message(&error).map(str::to_owned);
    ProviderError::from_failure(ProviderOperationError::new(operation, kind), message).with_source(error)
}

/// Report a subscription collection failure without exposing native reader payloads.
pub(crate) fn subscription_cleanup_failure(error: crate::failure::CopilotError) -> ProviderError {
    error.into_provider().unwrap_or_else(|error| {
        let reason = match error.kind() {
            crate::failure::CopilotError::Join(source) if source.is_panic() => {
                "the Copilot subscription reader panicked during collection"
            }
            _ => "the Copilot subscription reader could not be collected",
        };
        ProviderError::from_failure(
            ProviderOperationError::new(
                ProviderOperation::ThreadClose,
                ProviderErrorKind::Transport,
            ),
            Some(reason.into()),
        )
        .with_source(error)
    })
}

/// Project the original SDK or adapter message through an operation's context.
pub(super) fn contextual_failure(
    operation: ProviderOperation,
    kind: ProviderErrorKind,
    error: crate::CopilotError,
) -> ProviderError {
    let message = match error.kind() {
        crate::CopilotError::Sdk(source) => sdk_message(source),
        crate::CopilotError::Provider(source) => source.message(),
        _ => None,
    };
    ProviderError::from_failure(
        ProviderOperationError::new(operation, kind),
        message.map(str::to_owned),
    )
    .with_source(error)
}

/// Preserve the first SDK shutdown failure and subsequent cleanup errors in order.
pub(super) fn shutdown_failure(errors: copilot_sdk::StopErrors) -> ProviderError {
    let messages = errors
        .errors()
        .iter()
        .map(|error| sdk_message(error).map(str::to_owned))
        .collect::<Vec<_>>();
    let mut messages = messages.into_iter();
    let primary = ProviderError::from_failure(
        ProviderOperationError::new(ProviderOperation::Shutdown, ProviderErrorKind::Transport),
        messages.next().flatten(),
    )
    .with_source(errors);
    let secondary = messages
        .map(|message| {
            ProviderError::from_failure(
                ProviderOperationError::new(ProviderOperation::Shutdown, ProviderErrorKind::Transport),
                message,
            )
        })
        .collect::<Vec<_>>();
    if secondary.is_empty() {
        primary
    } else {
        ProviderError::Combined {
            primary: Box::new(primary),
            secondary,
        }
    }
}

/// Retain each independent close or configuration failure in the order it occurred.
pub(super) fn combine(primary: ProviderError, secondary: ProviderError) -> ProviderError {
    match primary {
        ProviderError::Combined {
            primary,
            secondary: mut causes,
        } => {
            causes.push(secondary);
            ProviderError::Combined {
                primary,
                secondary: causes,
            }
        }
        primary => ProviderError::Combined {
            primary: Box::new(primary),
            secondary: vec![secondary],
        },
    }
}

#[derive(Default, serde::Deserialize)]
#[serde(default, rename_all = "camelCase")]
pub(super) struct SessionError<'a> {
    #[serde(borrow, deserialize_with = "crate::transport::wire::optional")]
    error_type: Option<&'a str>,
    #[serde(deserialize_with = "crate::transport::wire::optional")]
    status_code: Option<u64>,
    #[serde(borrow, deserialize_with = "crate::transport::wire::optional")]
    message: Option<&'a str>,
}

/// Classify a native session failure without retaining its message, event, or payload.
fn session_failure_kind(data: &SessionError) -> ProviderErrorKind {
    match data.error_type {
        Some("authentication") => ProviderErrorKind::Authentication,
        Some("authorization") => ProviderErrorKind::Authorization,
        Some("policy") => ProviderErrorKind::Policy,
        Some("quota") => ProviderErrorKind::Quota,
        Some("rate_limit") => ProviderErrorKind::RateLimited,
        Some("context_limit") => ProviderErrorKind::ContextLimit,
        Some("query") => match data.status_code {
            Some(401) => ProviderErrorKind::Authentication,
            Some(403) => ProviderErrorKind::Authorization,
            Some(408 | 504) => ProviderErrorKind::Timeout,
            Some(429) => ProviderErrorKind::RateLimited,
            Some(400 | 422) => ProviderErrorKind::Rejected,
            Some(500 | 502 | 503) => ProviderErrorKind::Transport,
            _ => ProviderErrorKind::Unknown,
        },
        _ => ProviderErrorKind::Unknown,
    }
}

/// Preserve native session failures as nonterminal observations of their mapped thread.
pub(crate) fn session_error(
    thread_id: forge_provider_api::ThreadId,
    contents: SessionError<'_>,
) -> forge_provider_api::AdapterActivity {
    forge_provider_api::AdapterActivity::Thread {
        thread_id,
        event: forge_provider_api::ThreadEvent::Error {
            message: contents
                .message
                .filter(|message| !message.trim().is_empty())
                .map(str::to_owned),
            error: ProviderOperationError::new(
                ProviderOperation::TurnStart,
                session_failure_kind(&contents),
            )
            .at_phase(
                forge_provider_api::ProviderPhase::ReadingResult,
                forge_provider_api::FailureDisposition::Uncertain,
            ),
        },
    }
}

/// Classify native tool diagnostics independently of the tool's actual output.
pub(crate) fn tool_failure_kind(data: &crate::transport::wire::ToolEvent) -> ProviderErrorKind {
    match data.error.as_ref().and_then(|error| error.code) {
        Some("denied" | "rejected") => ProviderErrorKind::Authorization,
        Some("timeout") => ProviderErrorKind::Timeout,
        Some("execution") => ProviderErrorKind::Runtime,
        _ => ProviderErrorKind::Unknown,
    }
}

/// Preserve SDK transport diagnostics without exposing structured response data.
pub(crate) fn transport_failure(
    operation: ProviderOperation,
    error: copilot_sdk::Error,
) -> ProviderError {
    sdk_failure(operation, ProviderErrorKind::Transport, error)
}

/// Convert one native outcome into its normalized operation and failure category.
pub(crate) fn native_failure(
    operation: ProviderOperation,
    kind: ProviderErrorKind,
) -> ProviderError {
    ProviderError::failure(operation, kind)
}

/// A committed input frame prevents a generic native failure from proving nonconsumption.
/// Keep explicit no-consumption evidence and independent cleanup causes intact.
pub(crate) fn after_input_send(
    error: ProviderError,
    operation: ProviderOperation,
) -> ProviderError {
    match error {
        ProviderError::Failure {
            failure,
            message,
            source,
        } if failure.disposition() == forge_provider_api::FailureDisposition::Unchanged
            && matches!(
                failure.phase(),
                forge_provider_api::ProviderPhase::Admission
                    | forge_provider_api::ProviderPhase::TransportSetup
            ) =>
        {
            ProviderError::Failure {
                failure: failure.for_operation(operation).at_phase(
                    forge_provider_api::ProviderPhase::ReadingResult,
                    forge_provider_api::FailureDisposition::Uncertain,
                ),
                message,
                source,
            }
        }
        ProviderError::Combined { primary, secondary } => ProviderError::Combined {
            primary: Box::new(after_input_send(*primary, operation)),
            secondary,
        },
        retained => retained,
    }
}

/// Reclassify a configuration refusal while retaining independent cleanup or admission failures.
pub(super) fn configuration_failure(primary: ProviderError, cause: ProviderError) -> ProviderError {
    match (primary, cause) {
        (
            ProviderError::Failure {
                failure: classification,
                message: None,
                source: None,
            },
            ProviderError::Failure {
                failure,
                message,
                source,
            },
        ) if classification.kind() == failure.kind()
            && matches!(
                failure.operation(),
                ProviderOperation::ThreadConfigure
                    | ProviderOperation::ThreadOpen
                    | ProviderOperation::TerminalList
            ) =>
        {
            ProviderError::Failure {
                failure: failure
                    .for_operation(classification.operation())
                    .at_phase(classification.phase(), classification.disposition()),
                message,
                source,
            }
        }
        (primary, cause) => ProviderError::Combined {
            primary: Box::new(primary),
            secondary: vec![cause],
        },
    }
}

/// Preserve an existing normalized category when recording nested adapter failures.
pub(crate) fn trace_failure_kind(error: &ProviderError) -> ProviderErrorKind {
    match error.primary_cause() {
        ProviderError::Failure { failure, .. } => failure.kind(),
        ProviderError::Combined { .. }
        | ProviderError::WithSource { .. }
        | ProviderError::InputNotConsumed(_)
        | ProviderError::OperationAndCleanupFailed { .. }
        | ProviderError::Contract(_)
        | ProviderError::Cleanup(_)
        | ProviderError::Unsupported(_)
        | ProviderError::Execution(_)
        | ProviderError::RuntimeVersion(_)
        | ProviderError::RuntimeLaunch { .. }
        | ProviderError::MutationUnconfirmed
        | ProviderError::Cancelled
        | ProviderError::Interrupted
        | ProviderError::Retryable(_)
        | ProviderError::EventSend(_) => ProviderErrorKind::Unknown,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Preserve SDK text when a committed send rules out a clean admission rejection.
    #[test]
    fn provider_error_message_committed_input_remains_uncertain() {
        for (message, expected) in [
            ("  λ\nnext  ", Some("  λ\nnext  ")),
            ("  ", None),
            (
                "plain failed with message: detail",
                Some("plain failed with message: detail"),
            ),
            (
                "Request send failed with message: Request nested failed with message: why",
                Some("Request nested failed with message: why"),
            ),
        ] {
            let error = copilot_sdk::Error::with_message(
                copilot_sdk::ErrorKind::Rpc { code: -32603 },
                message,
            );
            let cause = sdk_failure(
                ProviderOperation::TurnStart,
                ProviderErrorKind::Rejected,
                error,
            );
            let retained = after_input_send(cause, ProviderOperation::TurnSteer);
            assert_eq!(retained.message(), expected);
            assert!(
                std::error::Error::source(&retained).is_some_and(|source| {
                    source.downcast_ref::<copilot_sdk::Error>().is_some()
                })
            );
            let facts = retained.primary_failure().unwrap();
            assert_eq!(facts.operation(), ProviderOperation::TurnSteer);
            assert_eq!(
                facts.phase(),
                forge_provider_api::ProviderPhase::ReadingResult
            );
            assert_eq!(
                facts.disposition(),
                forge_provider_api::FailureDisposition::Uncertain
            );
        }
    }

    /// Keep a direct model refusal on the invalidated configuration operation.
    #[test]
    fn provider_error_message_configuration_keeps_invalidation() {
        use forge_provider_api::{FailureDisposition, ProviderPhase};
        let facts = ProviderOperationError::new(
            ProviderOperation::ThreadConfigure,
            ProviderErrorKind::Transport,
        );
        let invalidated =
            facts.at_phase(ProviderPhase::ReadingResult, FailureDisposition::Invalidated);
        for message in [None, Some("unrecognized switch refusal")] {
            let cause = ProviderError::from_failure(facts, message.map(str::to_owned));
            let error = configuration_failure(invalidated.into(), cause);
            assert_eq!(error.primary_failure(), Some(&invalidated));
            assert_eq!(error.message(), message);
        }
    }
}
