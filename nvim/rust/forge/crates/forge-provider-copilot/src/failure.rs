//! Failures at the Copilot adapter boundary.

/// Preserve the failure type while adding operation details for diagnostics.
#[derive(Debug, thiserror::Error)]
pub enum CopilotError {
    /// The operation rejected its input or current state.
    #[error("{0}")]
    Rejected(String),
    /// The operation failed with a more specific cause.
    #[error("{message}")]
    Context {
        message: String,
        source: Box<Self>,
    },
    #[error("{0}")]
    Io(#[from] std::io::Error),
    #[error("{0}")]
    Json(#[from] serde_json::Error),
    #[error(transparent)]
    Toml(#[from] toml::de::Error),
    #[error(transparent)]
    Diff(#[from] forge_diff::patch::PatchParseError),
    #[error(transparent)]
    IntegerConversion(#[from] std::num::TryFromIntError),
    #[error(transparent)]
    BindingId(#[from] forge_provider_api::session::BindingIdError),
    #[error(transparent)]
    SessionId(#[from] forge_provider_api::provider_session_id::ProviderSessionIdError),
    #[error(transparent)]
    Delivery(#[from] forge_provider_api::events::EventDeliveryError),
    #[error("{0}")]
    Join(#[from] tokio::task::JoinError),
    #[error("{0}")]
    Elapsed(#[from] tokio::time::error::Elapsed),
    #[error("{0}")]
    Sdk(#[source] Box<github_copilot_sdk::Error>),
    #[error("{0}")]
    Provider(#[source] Box<forge_provider_api::ProviderError>),
}

/// Use the boundary error unless the operation has a narrower failure contract.
pub type Result<T, E = CopilotError> = std::result::Result<T, E>;

impl CopilotError {
    /// Attach diagnostic context without changing the recovery decision.
    pub fn context(self, message: impl Into<String>) -> Self {
        Self::Context { message: message.into(), source: Box::new(self) }
    }

    /// Get the classified failure beneath operation descriptions.
    pub fn kind(&self) -> &Self {
        let mut failure = self;
        while let Self::Context { source, .. } = failure {
            failure = source;
        }
        failure
    }

    /// Take the classified failure when recovery needs its payload.
    pub fn into_kind(mut self) -> Self {
        while let Self::Context { source, .. } = self {
            self = *source;
        }
        self
    }

    /// Get a normalized failure if the operation already classified it.
    pub(crate) fn provider(&self) -> Option<&forge_provider_api::ProviderError> {
        match self.kind() {
            Self::Provider(error) => Some(error),
            _ => None,
        }
    }

    /// Preserve an existing provider failure before applying an operation-specific fallback.
    pub(crate) fn into_provider(self) -> Result<forge_provider_api::ProviderError> {
        match self.into_kind() {
            Self::Provider(error) => Ok(*error),
            other => Err(other),
        }
    }

    /// Visit diagnostic sources in order from the failed operation to its cause.
    pub fn chain(&self) -> impl Iterator<Item = &(dyn std::error::Error + 'static)> {
        std::iter::successors(Some(self as &(dyn std::error::Error + 'static)), |error| error.source())
    }
}

impl From<github_copilot_sdk::Error> for CopilotError {
    fn from(source: github_copilot_sdk::Error) -> Self {
        Self::Sdk(Box::new(source))
    }
}

impl From<forge_provider_api::ProviderError> for CopilotError {
    fn from(source: forge_provider_api::ProviderError) -> Self {
        Self::Provider(Box::new(source))
    }
}

/// Record the operation that failed or the required value that was absent.
pub trait Context<T> {
    /// Describe the failed operation.
    fn context(self, message: impl Into<String>) -> Result<T> where Self: Sized {
        self.with_context(|| message)
    }

    /// Build the description only on failure.
    fn with_context<M: Into<String>>(self, message: impl FnOnce() -> M) -> Result<T>;
}

impl<T, E: Into<CopilotError>> Context<T> for Result<T, E> {
    fn with_context<M: Into<String>>(self, message: impl FnOnce() -> M) -> Result<T> {
        self.map_err(|error| error.into().context(message()))
    }
}

impl<T> Context<T> for Option<T> {
    fn with_context<M: Into<String>>(self, message: impl FnOnce() -> M) -> Result<T> {
        self.ok_or_else(|| CopilotError::Rejected(message().into()))
    }
}

macro_rules! bail {
    ($message:literal $($args:tt)*) => {
        return Err($crate::failure::CopilotError::Rejected(format!($message $($args)*)))
    };
    ($error:expr $(,)?) => {
        return Err($crate::failure::CopilotError::from($error))
    };
}

macro_rules! ensure {
    ($condition:expr, $($reason:tt)+) => {
        if !$condition {
            $crate::failure::bail!($($reason)+)
        }
    };
}

pub(crate) use {bail, ensure};
