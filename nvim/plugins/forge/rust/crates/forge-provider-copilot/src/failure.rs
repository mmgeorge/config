//! Failures at the Copilot adapter boundary.

/// Preserve the failure type while adding operation details for diagnostics.
#[derive(Debug, thiserror::Error)]
pub(crate) enum CopilotError {
    /// The operation rejected its input or current state.
    #[error("{0}")]
    Rejected(String),
    /// The operation failed with a more specific cause.
    #[error("{message}")]
    Context { message: String, source: Box<Self> },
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
    EventSend(#[from] forge_provider_api::events::EventSendError),
    #[error(transparent)]
    Lifecycle(#[from] forge_provider_api::lifecycle::LifecycleError),
    #[error("{0}")]
    Join(#[from] tokio::task::JoinError),
    #[error("{0}")]
    Elapsed(#[from] tokio::time::error::Elapsed),
    #[error("{0}")]
    Sdk(#[source] Box<copilot_sdk::Error>),
    #[error("{0}")]
    Provider(#[source] Box<forge_provider_api::ProviderError>),
}

/// Use the boundary error unless the operation has a narrower failure contract.
pub(crate) type Result<T, E = CopilotError> = std::result::Result<T, E>;

impl CopilotError {
    /// Attach diagnostic context without changing the recovery decision.
    pub(crate) fn context(self, message: impl Into<String>) -> Self {
        Self::Context {
            message: message.into(),
            source: Box::new(self),
        }
    }

    /// Get the classified failure beneath operation descriptions.
    pub(crate) fn kind(&self) -> &Self {
        let mut failure = self;
        while let Self::Context { source, .. } = failure {
            failure = source;
        }
        failure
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
        if let Some(provider) = self.provider().cloned() {
            return Ok(if matches!(&self, Self::Context { .. }) {
                provider.with_source(self)
            } else {
                provider
            });
        }
        Err(self)
    }
}

impl From<copilot_sdk::Error> for CopilotError {
    fn from(source: copilot_sdk::Error) -> Self {
        Self::Sdk(Box::new(source))
    }
}

impl From<forge_provider_api::ProviderError> for CopilotError {
    fn from(source: forge_provider_api::ProviderError) -> Self {
        Self::Provider(Box::new(source))
    }
}

/// Record the operation that failed or the required value that was absent.
pub(crate) trait Context<T> {
    /// Describe the failed operation.
    fn context(self, message: impl Into<String>) -> Result<T>
    where
        Self: Sized,
    {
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

pub(crate) use bail;
pub(crate) use ensure;
