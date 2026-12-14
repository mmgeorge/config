/// Reports a failure while opening or updating a GitHub notification document.
#[derive(Debug, thiserror::Error)]
pub enum NotificationDocumentError {
    /// Reports the operation where the cause arose.
    #[error("{message}: {source}")]
    Context { message: String, #[source] source: Box<Self> },
    /// Reports a rejected notification state or input.
    #[error("{0}")]
    Invalid(String),
    /// Reports a buffer contract failure.
    #[error(transparent)]
    Buffer(#[from] forge_buffer::ContractError),
    /// Reports a failure in the underlying GitHub service.
    #[error(transparent)]
    Github(#[from] forge_github::error::GithubError),
    /// Reports a filesystem failure.
    #[error(transparent)]
    Io(#[from] std::io::Error),
    /// Reports a notification identifier that is not a valid integer.
    #[error(transparent)]
    ParseInt(#[from] std::num::ParseIntError),
}

impl From<NotificationDocumentError> for forge_github::error::GithubError {
    fn from(source: NotificationDocumentError) -> Self {
        Self::Document(Box::new(source))
    }
}

impl From<String> for NotificationDocumentError {
    fn from(message: String) -> Self { Self::Invalid(message) }
}
impl From<&str> for NotificationDocumentError {
    fn from(message: &str) -> Self { Self::Invalid(message.to_owned()) }
}
impl NotificationDocumentError {
    fn context(self, message: impl Into<String>) -> Self {
        Self::Context { message: message.into(), source: Box::new(self) }
    }
}

/// Result type for notification document operations.
pub type Result<T, E = NotificationDocumentError> = std::result::Result<T, E>;

/// Add context while retaining the concrete error.
pub trait Context<T> {
    /// Describe a failed operation.
    fn context(self, message: impl Into<String>) -> Result<T>;
    /// Build context only when the operation fails.
    fn with_context<M: Into<String>>(self, message: impl FnOnce() -> M) -> Result<T>;
}
impl<T, E: Into<NotificationDocumentError>> Context<T> for Result<T, E> {
    fn context(self, message: impl Into<String>) -> Result<T> {
        self.map_err(|error| error.into().context(message))
    }
    fn with_context<M: Into<String>>(self, message: impl FnOnce() -> M) -> Result<T> {
        self.context(message())
    }
}
impl<T> Context<T> for Option<T> {
    fn context(self, message: impl Into<String>) -> Result<T> {
        self.ok_or_else(|| NotificationDocumentError::Invalid(message.into()))
    }
    fn with_context<M: Into<String>>(self, message: impl FnOnce() -> M) -> Result<T> {
        self.context(message())
    }
}

macro_rules! bail {
    ($message:literal $($args:tt)*) => {
        return Err($crate::error::NotificationDocumentError::Invalid(format!($message $($args)*)))
    };
    ($error:expr $(,)?) => { return Err($crate::error::NotificationDocumentError::from($error)) };
}
macro_rules! ensure {
    ($condition:expr, $($reason:tt)+) => {
        if !$condition { $crate::error::bail!($($reason)+) }
    };
}
pub(crate) use {bail, ensure};
