//! Decode native RPC results and classify provider rejections.

use super::present;
use forge_provider_api::{
    ProviderError, ProviderErrorKind, ProviderOperation, ProviderOperationError,
};
use serde::Deserialize;
use serde_json::Value;

/// Distinguish a runtime that lacks a request method from every answered reply.
pub(crate) enum MethodReply<Response> {
    /// The runtime answered the request; the value is its decoded `result`.
    Answered(serde_json::Result<Response>),
    /// The runtime predates the method and rejected its name before reading the request.
    UnknownMethod,
    /// An older rate-limit method requires an account-wide request without parameters.
    LegacyUsageParameters,
    /// The rate-limit method parsed and rejected an invalid thread selector.
    InvalidUsageThread,
    /// The provider explicitly has no quota for the requested account or thread.
    UsageUnavailable,
}

/// Decode a reply while retaining the specific rejection reasons callers can recover from.
pub(super) fn decode_reply<Response: serde::de::DeserializeOwned>(
    result: &Value,
    operation: ProviderOperation,
    method: &str,
) -> Result<MethodReply<Response>, ProviderError> {
    let rejection = RejectedRequest::deserialize(result).ok();
    if rejection
        .as_ref()
        .is_some_and(|reply| reply.unknown_method(method))
    {
        return Ok(MethodReply::UnknownMethod);
    }
    if method == "account/rateLimits/read"
        && let Some(reply) = rejection.and_then(RejectedRequest::usage_rejection)
    {
        return Ok(reply);
    }
    decode_result(result, operation, method).map(MethodReply::Answered)
}

impl<Response> MethodReply<Response> {
    /// Require this method to be available and its selectors to be accepted.
    pub(super) fn required(
        self,
        operation: ProviderOperation,
    ) -> Result<serde_json::Result<Response>, ProviderError> {
        match self {
            Self::Answered(result) => Ok(result),
            Self::UnknownMethod
            | Self::LegacyUsageParameters
            | Self::InvalidUsageThread
            | Self::UsageUnavailable => Err(failure(operation, ProviderErrorKind::Rejected)),
        }
    }
}

#[derive(Deserialize)]
struct RejectedRequest<'a> {
    #[serde(default, deserialize_with = "present")]
    result: Option<serde::de::IgnoredAny>,
    #[serde(borrow)]
    error: RequestError<'a>,
}

#[derive(Deserialize, Default)]
struct RequestError<'a> {
    code: Option<i64>,
    #[serde(default, borrow, deserialize_with = "error_message")]
    message: Option<&'a str>,
    #[serde(default, borrow, deserialize_with = "error_data")]
    data: Option<ErrorData<'a>>,
}

#[derive(Deserialize)]
struct ErrorData<'a> {
    reason: Option<&'a str>,
}

// A malformed optional explanation must not discard the native error code.
fn error_message<'de, D: serde::Deserializer<'de>>(input: D) -> Result<Option<&'de str>, D::Error> {
    Ok(<&str>::deserialize(input)
        .ok()
        .filter(|text| !text.trim().is_empty()))
}

fn error_data<'de, D: serde::Deserializer<'de>>(
    input: D,
) -> Result<Option<ErrorData<'de>>, D::Error> {
    Ok(ErrorData::deserialize(input).ok())
}

impl RejectedRequest<'_> {
    fn unknown_method(&self, method: &str) -> bool {
        !method.is_empty()
            && self.error.code == Some(-32600)
            && self
                .error
                .message
                .is_some_and(|text| text.contains(&format!("unknown variant `{method}`")))
    }

    fn usage_rejection<Response>(self) -> Option<MethodReply<Response>> {
        if self.result.is_some() {
            return None;
        }
        let code = self.error.code?;
        let detail = self.error.message;
        if code == -32600 {
            if self.error.data.and_then(|data| data.reason) == Some("usageUnavailable")
                || matches!(
                    detail,
                    Some(
                        "codex account authentication required to read rate limits"
                            | "chatgpt authentication required to read rate limits"
                    )
                )
            {
                return Some(MethodReply::UsageUnavailable);
            }
            if detail.is_some_and(|detail| detail.starts_with("invalid thread id: ")) {
                return Some(MethodReply::InvalidUsageThread);
            }
        }
        if matches!(code, -32600 | -32602)
            && detail.is_some_and(|detail| detail.contains("invalid type: map, expected unit"))
        {
            return Some(MethodReply::LegacyUsageParameters);
        }
        None
    }
}

/// A successful envelope may contain a malformed result. Preserve that distinction
/// for callers that must reconcile an acknowledged mutation before reporting errors.
fn response_payload<'de, D: serde::Deserializer<'de>, Response: Deserialize<'de>>(
    input: D,
) -> Result<Option<serde_json::Result<Response>>, D::Error> {
    Ok(Some(
        Response::deserialize(input).map_err(serde::de::Error::custom),
    ))
}

#[derive(Deserialize)]
#[serde(bound(deserialize = "Response: Deserialize<'de>"))]
struct NativeResponse<'a, Response> {
    #[serde(default, deserialize_with = "response_payload")]
    result: Option<serde_json::Result<Response>>,
    #[serde(default, borrow, deserialize_with = "present")]
    error: Option<Option<RequestError<'a>>>,
}

fn decode_result<Response: serde::de::DeserializeOwned>(
    message: &Value,
    operation: ProviderOperation,
    method: &str,
) -> Result<serde_json::Result<Response>, ProviderError> {
    let response = NativeResponse::deserialize(message)
        .map_err(|source| failure(operation, ProviderErrorKind::Protocol).with_source(source))?;
    let error = match (response.result, response.error) {
        (Some(result), None) => return Ok(result),
        (None, Some(error)) => error.unwrap_or_default(),
        _ => return Err(failure(operation, ProviderErrorKind::Protocol)),
    };
    let code = error.code;
    let native_message = error.message;

    let kind = match (method, code, native_message) {
        ("thread/resume" | "thread/fork", Some(-32600), Some(text))
            if text.starts_with("thread ") && text.ends_with(" already has an active writer") =>
        {
            ProviderErrorKind::ResourceConflict
        }
        ("thread/resume", Some(-32600), Some(text))
            if text.starts_with("no rollout found for thread id ")
                || text.starts_with("thread not found: ") =>
        {
            ProviderErrorKind::SessionMissing
        }
        ("turn/start", Some(-32602..=-32600), _) => ProviderErrorKind::Rejected,
        (_, Some(-32600 | -32602), _) => ProviderErrorKind::Rejected,
        (_, Some(-32700 | -32601 | -32603), _) => ProviderErrorKind::Protocol,
        _ => ProviderErrorKind::Unknown,
    };
    let failure = if kind == ProviderErrorKind::ResourceConflict {
        ProviderOperationError::new(operation, kind).at_phase(
            forge_provider_api::ProviderPhase::TransportSetup,
            forge_provider_api::FailureDisposition::Unchanged,
        )
    } else {
        result_read_error(operation, kind)
    };
    Err(ProviderError::from_failure(
        failure,
        native_message.map(str::to_owned),
    ))
}

pub(super) fn failure(operation: ProviderOperation, kind: ProviderErrorKind) -> ProviderError {
    result_read_error(operation, kind).into()
}

/// Preserve the effect evidence available when observing a reply or connection failure.
fn result_read_error(
    operation: ProviderOperation,
    kind: ProviderErrorKind,
) -> ProviderOperationError {
    let disposition = if operation == ProviderOperation::UsageRead
        || matches!(
            kind,
            ProviderErrorKind::Rejected | ProviderErrorKind::ResourceConflict
        ) {
        forge_provider_api::error::FailureDisposition::Unchanged
    } else {
        forge_provider_api::error::FailureDisposition::Uncertain
    };
    ProviderOperationError::new(operation, kind).at_phase(
        forge_provider_api::error::ProviderPhase::ReadingResult,
        disposition,
    )
}

#[cfg(test)]
mod tests {
    use super::super::{CallbackId, Header, Reply, Request};
    use super::*;
    use serde::Serialize;

    use ProviderErrorKind::{Protocol, Rejected, ResourceConflict, SessionMissing, Unknown};
    use ProviderOperation::{McpList, ThreadFork, ThreadOpen, TurnStart, UsageRead};
    use forge_provider_api::{
        FailureDisposition::{self, Uncertain, Unchanged},
        ProviderPhase::{self, ReadingResult, TransportSetup},
    };

    #[derive(Serialize)]
    struct MalformedReply {
        id: u64,
        #[serde(skip_serializing_if = "Option::is_none")]
        result: Option<()>,
        #[serde(skip_serializing_if = "Option::is_none")]
        error: Option<MalformedError>,
    }

    #[derive(Serialize)]
    struct MalformedError {
        code: i32,
        #[serde(skip_serializing_if = "Option::is_none")]
        message: Option<InvalidMessage>,
    }

    #[derive(Serialize)]
    #[serde(untagged)]
    enum InvalidMessage {
        Null,
        Blank(&'static str),
        Details { reason: &'static str },
    }

    #[derive(Serialize)]
    struct FailureFrame<'a> {
        id: u64,
        error: FailureDetails<'a>,
    }

    #[derive(Serialize)]
    struct FailureDetails<'a> {
        code: i32,
        message: &'a str,
        data: &'a str,
    }

    fn assert_rpc_failure(
        operation: ProviderOperation,
        method: &str,
        code: i32,
        message: &str,
        expected: (ProviderErrorKind, ProviderPhase, FailureDisposition),
    ) {
        let error = decode_result::<()>(
            &serde_json::to_value(FailureFrame {
                id: 17,
                error: FailureDetails {
                    code,
                    message,
                    data: "private-native-payload",
                },
            })
            .unwrap(),
            operation,
            method,
        )
        .unwrap_err();
        let failure = error.primary_failure().unwrap();
        assert_eq!(failure.operation(), operation, "{method}");
        assert_eq!(
            (failure.kind(), failure.phase(), failure.disposition()),
            expected,
            "{method} {code}: {message}"
        );
        assert_eq!(error.message(), Some(message));
        assert_eq!(error.to_string().matches(message).count(), 1);
        assert!(!format!("{error:?} {error}").contains("private-native-payload"));
        if method == "thread/resume" {
            assert_eq!(
                crate::provider::history::lacks_saved_thread(&error),
                expected.0 == SessionMissing,
                "{message}"
            );
        }
    }

    #[test]
    fn rpc_errors_preserve_operation_and_bound_recovery() {
        for (operation, method, code, message) in [
            (
                ThreadOpen,
                "thread/start",
                -32602,
                "Working directory does not exist",
            ),
            (
                McpList,
                "mcpServerStatus/list",
                -32602,
                "invalid configuration",
            ),
            (
                TurnStart,
                "turn/start",
                -32601,
                "  unexpected reply Î”\nsecond line  ",
            ),
        ] {
            assert_rpc_failure(
                operation,
                method,
                code,
                message,
                (Rejected, ReadingResult, Unchanged),
            );
        }
    }

    #[test]
    fn writer_conflict_requires_a_matching_operation_and_code() {
        let conflict = "thread private-native-id already has an active writer";
        for (operation, method) in [(ThreadOpen, "thread/resume"), (ThreadFork, "thread/fork")] {
            assert_rpc_failure(
                operation,
                method,
                -32600,
                conflict,
                (ResourceConflict, TransportSetup, Unchanged),
            );
        }
        for (method, code) in [("thread/resume", -32602), ("thread/read", -32600)] {
            assert_rpc_failure(
                ThreadOpen,
                method,
                code,
                conflict,
                (Rejected, ReadingResult, Unchanged),
            );
        }
    }

    #[test]
    fn missing_history_allows_recovery_only_on_resume() {
        let absent = "thread not found: private-native-id";
        for message in ["no rollout found for thread id fixture", absent] {
            assert_rpc_failure(
                ThreadOpen,
                "thread/resume",
                -32600,
                message,
                (SessionMissing, ReadingResult, Uncertain),
            );
        }
        assert_rpc_failure(
            ThreadOpen,
            "thread/unsubscribe",
            -32600,
            absent,
            (Rejected, ReadingResult, Unchanged),
        );
    }

    #[test]
    fn unknown_usage_errors_leave_the_thread_unchanged() {
        assert_rpc_failure(
            ThreadOpen,
            "thread/read",
            -32603,
            "bad frame",
            (Protocol, ReadingResult, Uncertain),
        );
        assert_rpc_failure(
            ThreadOpen,
            "thread/read",
            -32099,
            "unrecognized",
            (Unknown, ReadingResult, Uncertain),
        );
        assert_rpc_failure(
            UsageRead,
            "account/rateLimits/read",
            -32099,
            "usage reply Î”",
            (Unknown, ReadingResult, Unchanged),
        );
    }

    /// Use the typed fallback when the provider supplied no usable explanation.
    #[test]
    fn provider_error_message_excludes_payload_and_log_placeholders() {
        for message in [
            None,
            Some(InvalidMessage::Null),
            Some(InvalidMessage::Blank(" \n ")),
            Some(InvalidMessage::Details {
                reason: "payload-marker",
            }),
        ] {
            let reply = serde_json::to_value(MalformedReply {
                id: 17,
                result: None,
                error: Some(MalformedError {
                    code: -32602,
                    message,
                }),
            })
            .unwrap();
            let error = decode_result::<()>(&reply, ProviderOperation::ThreadOpen, "thread/resume")
                .unwrap_err();
            assert_eq!(error.message(), None);
            let failure = error.primary_failure().unwrap();
            assert_eq!(failure.kind(), ProviderErrorKind::Rejected);
            assert_eq!(error.to_string(), failure.to_string());
            assert!(!format!("{error:?}").contains("payload-marker"));
        }
    }

    /// Reject ambiguous envelopes before selecting a provider message.
    #[test]
    fn provider_error_message_requires_an_error_envelope() {
        let callback = Request {
            id: Some(17),
            method: "item/tool/call",
            params: crate::transport::requests::Empty {},
        };
        assert_eq!(
            Header::deserialize(&serde_json::to_value(callback).unwrap())
                .unwrap()
                .response_id(),
            None
        );
        assert!(
            decode_result::<()>(
                &serde_json::to_value(Reply {
                    id: &CallbackId::Number(17.into()),
                    result: ()
                })
                .unwrap(),
                ProviderOperation::TurnStart,
                "turn/start"
            )
            .unwrap()
            .is_ok()
        );
        for frame in [
            MalformedReply {
                id: 17,
                result: None,
                error: None,
            },
            MalformedReply {
                id: 17,
                result: Some(()),
                error: Some(MalformedError {
                    code: -32602,
                    message: None,
                }),
            },
            MalformedReply {
                id: 17,
                result: Some(()),
                error: Some(MalformedError {
                    code: -32602,
                    message: Some(InvalidMessage::Details {
                        reason: "payload-marker",
                    }),
                }),
            },
        ] {
            let malformed = serde_json::to_value(frame).unwrap();
            let error = decode_result::<()>(&malformed, ProviderOperation::TurnStart, "turn/start")
                .unwrap_err();
            assert_eq!(error.message(), None);
            assert_eq!(
                error.primary_failure().unwrap().kind(),
                ProviderErrorKind::Protocol
            );
        }
    }
}
