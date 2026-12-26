//! Failures at the forge-checks boundary.

/// Preserve the failure type while adding operation details for diagnostics.
#[derive(Debug, thiserror::Error)]
pub enum CheckError {
    /// The operation rejected its input or current state.
    #[error("{0}")]
    Rejected(String),
    /// The operation failed with a more specific cause.
    #[error("{message}: {source}")]
    Context { message: String, source: Box<Self> },
    #[error("{0}")]
    Io(#[from] std::io::Error),
    #[error("{0}")]
    Toml(#[from] toml::de::Error),
    #[error("{0}")]
    Utf8(#[from] std::str::Utf8Error),
    #[error("{0}")]
    Json(#[from] serde_json::Error),
    /// A check adapter rejected the operation.
    #[error("{0}")]
    Adapter(#[from] crate::adapter::AdapterError),
    /// A path lies outside the expected base.
    #[error("{0}")]
    StripPrefix(#[from] std::path::StripPrefixError),
}

/// Use the boundary error unless the operation has a narrower failure contract.
pub type Result<T, E = CheckError> = std::result::Result<T, E>;

impl CheckError {
    /// Attach diagnostic context without changing the recovery decision.
    pub fn context(self, message: impl Into<String>) -> Self {
        Self::Context {
            message: message.into(),
            source: Box::new(self),
        }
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

impl<T, E: Into<CheckError>> Context<T> for Result<T, E> {
    fn with_context<M: Into<String>>(self, message: impl FnOnce() -> M) -> Result<T> {
        self.map_err(|error| error.into().context(message()))
    }
}

impl<T> Context<T> for Option<T> {
    fn with_context<M: Into<String>>(self, message: impl FnOnce() -> M) -> Result<T> {
        self.ok_or_else(|| CheckError::Rejected(message().into()))
    }
}

macro_rules! rejected {
    ($($args:tt)*) => { $crate::error::CheckError::Rejected(format!($($args)*)) };
}

macro_rules! bail {
    ($message:literal $($args:tt)*) => {
        return Err($crate::error::CheckError::Rejected(format!($message $($args)*)))
    };
    ($error:expr $(,)?) => {
        return Err($crate::error::CheckError::from($error))
    };
}

macro_rules! ensure {
    ($condition:expr, $($reason:tt)+) => {
        if !$condition {
            $crate::error::bail!($($reason)+)
        }
    };
}

pub(crate) use bail;
pub(crate) use ensure;
pub(crate) use rejected;
