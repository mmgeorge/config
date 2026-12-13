use forge_provider_api::{ProviderFailureKind, retry::RetryCategory};
use serde::Deserialize;

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
pub(crate) struct Failure<'a> {
    pub(crate) message: Option<&'a str>,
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

    /// Preserve the native variant label for diagnostics even for newer provider codes.
    pub(crate) fn code(&self) -> Option<&str> {
        match self.codex_error_info.as_ref()? {
            ErrorInfo::Code(code) => Some(code),
            ErrorInfo::Connection(ConnectionError::HttpConnectionFailed(_)) => {
                Some("httpConnectionFailed")
            }
            ErrorInfo::Connection(ConnectionError::ResponseStreamConnectionFailed(_)) => {
                Some("responseStreamConnectionFailed")
            }
            ErrorInfo::Connection(ConnectionError::ResponseStreamDisconnected(_)) => {
                Some("responseStreamDisconnected")
            }
            ErrorInfo::Extension(fields) if fields.len() == 1 => fields.keys().next().copied(),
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
