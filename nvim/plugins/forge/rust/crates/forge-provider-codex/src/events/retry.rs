use crate::events::decode::NativeField;
use forge_provider_api::{ProviderFailureKind, retry::RetryCategory};
use serde::Deserialize;

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
pub(crate) struct Failure<'a> {
    #[serde(default, borrow)]
    pub(crate) message: NativeField<'a>,
    #[serde(borrow)]
    codex_error_info: Option<ErrorInfo<'a>>,
}

#[derive(Deserialize)]
#[serde(untagged)]
enum ErrorInfo<'a> {
    Code(&'a str),
    Connection(ConnectionError),
    Extension(#[serde(borrow)] std::collections::BTreeMap<&'a str, serde::de::IgnoredAny>),
    Other(serde::de::IgnoredAny),
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
enum ConnectionError {
    HttpConnectionFailed(ConnectionFailure),
    ResponseStreamConnectionFailed(ConnectionFailure),
    ResponseStreamDisconnected(ConnectionFailure),
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct ConnectionFailure {
    // A reported null denotes a transport failure. A missing field is not retry evidence.
    #[serde(deserialize_with = "Option::deserialize")]
    http_status_code: Option<u64>,
}

impl ErrorInfo<'_> {
    fn kind(&self) -> ProviderFailureKind {
        use ProviderFailureKind as Kind;
        match self {
            Self::Code("contextWindowExceeded") => Kind::ContextLimit,
            Self::Code("usageLimitExceeded") => Kind::Quota,
            Self::Code("rateLimitExceeded") => Kind::RateLimited,
            Self::Code("unauthorized") => Kind::Authentication,
            Self::Code("badRequest") => Kind::Rejected,
            Self::Code("sandboxError") => Kind::Policy,
            Self::Code("serverOverloaded" | "internalServerError") => Kind::Transport,
            Self::Code(_) | Self::Extension(_) | Self::Other(_) => Kind::Unknown,
            Self::Connection(
                ConnectionError::HttpConnectionFailed(detail)
                | ConnectionError::ResponseStreamConnectionFailed(detail)
                | ConnectionError::ResponseStreamDisconnected(detail),
            ) => match detail.http_status_code {
                None | Some(500 | 502 | 503) => Kind::Transport,
                Some(401) => Kind::Authentication,
                Some(403) => Kind::Authorization,
                Some(408 | 504) => Kind::Timeout,
                Some(429) => Kind::RateLimited,
                Some(400 | 422) => Kind::Rejected,
                Some(_) => Kind::Unknown,
            },
        }
    }
}

impl Failure<'_> {
    /// Classify only typed codes, never provider message text.
    pub(crate) fn kind(&self) -> ProviderFailureKind {
        self.codex_error_info
            .as_ref()
            .map_or(ProviderFailureKind::Unknown, ErrorInfo::kind)
    }

    /// Classify a failed completion without treating response stream loss as a refusal.
    pub(crate) fn terminal_kind(&self) -> ProviderFailureKind {
        match &self.codex_error_info {
            Some(ErrorInfo::Connection(
                ConnectionError::ResponseStreamConnectionFailed(_)
                | ConnectionError::ResponseStreamDisconnected(_),
            )) => ProviderFailureKind::Transport,
            _ => self.kind(),
        }
    }

    /// Get a stable diagnostic label without echoing unknown provider data.
    pub(crate) fn code(&self) -> Option<&'static str> {
        match self.codex_error_info.as_ref()? {
            ErrorInfo::Code("contextWindowExceeded") => Some("contextWindowExceeded"),
            ErrorInfo::Code("usageLimitExceeded") => Some("usageLimitExceeded"),
            ErrorInfo::Code("rateLimitExceeded") => Some("rateLimitExceeded"),
            ErrorInfo::Code("unauthorized") => Some("unauthorized"),
            ErrorInfo::Code("badRequest") => Some("badRequest"),
            ErrorInfo::Code("sandboxError") => Some("sandboxError"),
            ErrorInfo::Code("serverOverloaded") => Some("serverOverloaded"),
            ErrorInfo::Code("internalServerError") => Some("internalServerError"),
            ErrorInfo::Code(_) => Some("unknownCode"),
            ErrorInfo::Connection(ConnectionError::HttpConnectionFailed(_)) => {
                Some("httpConnectionFailed")
            }
            ErrorInfo::Connection(ConnectionError::ResponseStreamConnectionFailed(_)) => {
                Some("responseStreamConnectionFailed")
            }
            ErrorInfo::Connection(ConnectionError::ResponseStreamDisconnected(_)) => {
                Some("responseStreamDisconnected")
            }
            ErrorInfo::Extension(fields) if fields.len() == 1 => Some("extensionError"),
            _ => None,
        }
    }
}

/// Classify only documented connection and capacity codes, never message text.
pub fn transient_category(error: &Failure<'_>) -> Option<RetryCategory> {
    let info = error.codex_error_info.as_ref()?;
    match info {
        ErrorInfo::Code("serverOverloaded") => Some(RetryCategory::TemporaryCapacity),
        ErrorInfo::Connection(_)
            if matches!(
                info.kind(),
                ProviderFailureKind::Transport | ProviderFailureKind::Timeout
            ) =>
        {
            Some(RetryCategory::TemporaryTransport)
        }
        _ => None,
    }
}

#[cfg(test)]
mod tests {
    use super::Failure;

    #[test]
    fn reports_only_safe_codex_error_codes() {
        let known: Failure<'_> = serde_json::from_str(r#"{"codexErrorInfo":"serverOverloaded"}"#)
            .expect("known error code deserializes");
        assert_eq!(known.code(), Some("serverOverloaded"));

        let unknown: Failure<'_> =
            serde_json::from_str(r#"{"codexErrorInfo":"secret-bearing-provider-text"}"#)
                .expect("unknown error code deserializes");
        assert_eq!(unknown.code(), Some("unknownCode"));

        let extension: Failure<'_> =
            serde_json::from_str(r#"{"codexErrorInfo":{"futureCode":{"detail":"private"}}}"#)
                .expect("extension error deserializes");
        assert_eq!(extension.code(), Some("extensionError"));
    }
}
