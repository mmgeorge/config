/// Reports a failure while preparing, editing, or recovering a pull request review.
#[derive(Debug, thiserror::Error)]
pub enum ReviewDocumentError {
    /// Reports the operation where the cause arose.
    #[error("{message}: {source}")]
    Context { message: String, #[source] source: Box<Self> },
    /// Reports a rejected review state or input.
    #[error("{0}")]
    Invalid(String),
    /// Reports a buffer contract failure.
    #[error(transparent)]
    Buffer(#[from] forge_buffer::ContractError),
    /// Reports an edit-state failure.
    #[error(transparent)]
    Edit(#[from] forge_buffer::edit::EditError),
    /// Reports a failure in the underlying GitHub service.
    #[error(transparent)]
    Github(#[from] forge_github::error::GithubError),
    /// Reports a filesystem failure.
    #[error(transparent)]
    Io(#[from] std::io::Error),
    /// Reports a JSON encoding or decoding failure.
    #[error(transparent)]
    Json(#[from] serde_json::Error),
    /// Reports a hash encoding failure.
    #[error(transparent)]
    Hex(#[from] hex::FromHexError),
    /// Reports a failed background operation.
    #[error(transparent)]
    Join(#[from] tokio::task::JoinError),
    /// Reports a UTF-8 decoding failure.
    #[error(transparent)]
    Utf8(#[from] std::str::Utf8Error),
}

impl From<String> for ReviewDocumentError {
    fn from(message: String) -> Self { Self::Invalid(message) }
}
impl From<&str> for ReviewDocumentError {
    fn from(message: &str) -> Self { Self::Invalid(message.to_owned()) }
}
impl ReviewDocumentError {
    fn context(self, message: impl Into<String>) -> Self {
        Self::Context { message: message.into(), source: Box::new(self) }
    }
}

/// Result type for review document operations.
pub type Result<T, E = ReviewDocumentError> = std::result::Result<T, E>;

/// Add context while retaining the concrete error.
pub trait Context<T> {
    /// Describe a failed operation.
    fn context(self, message: impl Into<String>) -> Result<T>;
    /// Build context only when the operation fails.
    fn with_context<M: Into<String>>(self, message: impl FnOnce() -> M) -> Result<T>;
}
impl<T, E: Into<ReviewDocumentError>> Context<T> for Result<T, E> {
    fn context(self, message: impl Into<String>) -> Result<T> {
        self.map_err(|error| error.into().context(message))
    }
    fn with_context<M: Into<String>>(self, message: impl FnOnce() -> M) -> Result<T> {
        self.context(message())
    }
}
impl<T> Context<T> for Option<T> {
    fn context(self, message: impl Into<String>) -> Result<T> {
        self.ok_or_else(|| ReviewDocumentError::Invalid(message.into()))
    }
    fn with_context<M: Into<String>>(self, message: impl FnOnce() -> M) -> Result<T> {
        self.context(message())
    }
}

macro_rules! bail {
    ($message:literal $($args:tt)*) => {
        return Err($crate::error::ReviewDocumentError::Invalid(format!($message $($args)*)))
    };
    ($error:expr $(,)?) => { return Err($crate::error::ReviewDocumentError::from($error)) };
}
macro_rules! ensure {
    ($condition:expr, $($reason:tt)+) => {
        if !$condition { $crate::error::bail!($($reason)+) }
    };
}
pub(crate) use {bail, ensure};
