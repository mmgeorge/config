//! Failures at the forge-exchange boundary.

/// Preserve the failure type while adding operation details for diagnostics.
#[derive(Debug, thiserror::Error)]
pub enum ExchangeError {
    /// The host callback failed while applying this operation.
    #[error("{0}")]
    Callback(#[source] Box<dyn std::error::Error + Send + Sync>),
    #[error("{0}")]
    ToolCall(#[from] forge_provider_api::host_tools::InvalidToolCallIdError),
    #[error("{0}")]
    TurnResult(#[from] forge_provider_api::TurnResultError),
    #[error("{0}")]
    Identity(#[from] forge_provider_api::identity::IdentityError),
    #[error("{0}")]
    Usage(#[from] forge_provider_api::UsageReportError),
    #[error("{0}")]
    ToolStore(#[from] crate::turn::ToolStoreLoadError),
    #[error("{0}")]
    Plan(#[from] forge_plan::PlanError),
    /// The operation rejected its input or current state.
    #[error("{0}")]
    Rejected(String),
    /// The operation failed with a more specific cause.
    #[error("{message}: {source}")]
    Context { message: String, source: Box<Self> },
    #[error("{0}")]
    Io(#[from] std::io::Error),
    #[error("{0}")]
    Json(#[from] serde_json::Error),
    #[error("{0}")]
    ParseInt(#[from] std::num::ParseIntError),
    #[error("{0}")]
    TryFromInt(#[from] std::num::TryFromIntError),
    #[error("{0}")]
    Check(#[source] Box<forge_checks::CheckError>),
    #[error("{0}")]
    Provider(#[source] Box<forge_provider_api::ProviderError>),
    #[error("{0}")]
    Uuid(#[from] uuid::Error),
}

/// Use the boundary error unless the operation has a narrower failure contract.
pub type Result<T, E = ExchangeError> = std::result::Result<T, E>;

impl ExchangeError {
    /// Attach diagnostic context without changing the recovery decision.
    pub fn context(self, message: impl Into<String>) -> Self {
        Self::Context {
            message: message.into(),
            source: Box::new(self),
        }
    }

    /// Get the classified failure beneath operation descriptions.
    pub fn kind(&self) -> &Self {
        let mut failure = self;
        while let Self::Context { source, .. } = failure {
            failure = source;
        }
        failure
    }

    /// Visit diagnostic sources in order from the failed operation to its cause.
    pub fn chain(&self) -> impl Iterator<Item = &(dyn std::error::Error + 'static)> {
        std::iter::successors(Some(self as &(dyn std::error::Error + 'static)), |error| {
            error.source()
        })
    }
}

impl From<forge_checks::CheckError> for ExchangeError {
    fn from(source: forge_checks::CheckError) -> Self {
        Self::Check(Box::new(source))
    }
}

impl From<forge_provider_api::ProviderError> for ExchangeError {
    fn from(source: forge_provider_api::ProviderError) -> Self {
        Self::Provider(Box::new(source))
    }
}

/// Record the operation that failed or the required value that was absent.
pub trait Context<T> {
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

impl<T, E: Into<ExchangeError>> Context<T> for Result<T, E> {
    fn with_context<M: Into<String>>(self, message: impl FnOnce() -> M) -> Result<T> {
        self.map_err(|error| error.into().context(message()))
    }
}

impl<T> Context<T> for Option<T> {
    fn with_context<M: Into<String>>(self, message: impl FnOnce() -> M) -> Result<T> {
        self.ok_or_else(|| ExchangeError::Rejected(message().into()))
    }
}

macro_rules! rejected {
    ($($args:tt)*) => { $crate::error::ExchangeError::Rejected(format!($($args)*)) };
}

macro_rules! bail {
    ($message:literal $($args:tt)*) => {
        return Err($crate::error::ExchangeError::Rejected(format!($message $($args)*)).into())
    };
    ($error:expr $(,)?) => {
        return Err($crate::error::ExchangeError::from($error))
    };
}

macro_rules! ensure {
    ($condition:expr, $($reason:tt)+) => {
        if !$condition {
            $crate::error::bail!($($reason)+)
        }
    };
}

pub(crate) use {bail, ensure, rejected};
