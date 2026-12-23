/// Reports a failure while preparing, editing, or recovering a GitHub issue document.
#[derive(Debug, thiserror::Error)]
pub enum IssueDocumentError {
    #[error("{0}")]
    Admission(#[from] tokio::sync::TryAcquireError),
    #[error("{0}")]
    WorkerReply(#[from] tokio::sync::oneshot::error::RecvError),
    #[error("{0}")]
    IntegerRange(#[from] std::num::TryFromIntError),
    /// Reports the operation where the cause arose.
    #[error("{message}: {source}")]
    Context {
        message: String,
        #[source]
        source: Box<Self>,
    },
    /// Reports a rejected document state or input.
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
    /// Reports a failed background operation.
    #[error(transparent)]
    Join(#[from] tokio::task::JoinError),
    /// Reports that analysis work stopped at cancellation or its deadline.
    #[error("issue analysis stopped: {0:?}")]
    AnalysisStopped(forge_syntax::workers::WorkStop),
    /// Reports that issue analysis could not enter the syntax worker pool.
    #[error("issue analysis admission failed: {0}")]
    AnalysisAdmission(#[from] forge_syntax::workers::PoolError),
    /// Reports a UTF-8 decoding failure.
    #[error(transparent)]
    Utf8(#[from] std::str::Utf8Error),
    /// Reports a string UTF-8 decoding failure.
    #[error(transparent)]
    FromUtf8(#[from] std::string::FromUtf8Error),
}

impl From<IssueDocumentError> for forge_github::error::GithubError {
    fn from(source: IssueDocumentError) -> Self {
        Self::Document(Box::new(source))
    }
}

impl From<String> for IssueDocumentError {
    fn from(message: String) -> Self {
        Self::Invalid(message)
    }
}
impl From<&str> for IssueDocumentError {
    fn from(message: &str) -> Self {
        Self::Invalid(message.to_owned())
    }
}
impl IssueDocumentError {
    fn context(self, message: impl Into<String>) -> Self {
        Self::Context {
            message: message.into(),
            source: Box::new(self),
        }
    }
}

/// Result type for issue document operations.
pub type Result<T, E = IssueDocumentError> = std::result::Result<T, E>;

/// Add context while retaining the concrete error.
pub trait Context<T> {
    /// Describe a failed operation.
    fn context(self, message: impl Into<String>) -> Result<T>;
    /// Build context only when the operation fails.
    fn with_context<M: Into<String>>(self, message: impl FnOnce() -> M) -> Result<T>;
}
impl<T, E: Into<IssueDocumentError>> Context<T> for Result<T, E> {
    fn context(self, message: impl Into<String>) -> Result<T> {
        self.map_err(|error| error.into().context(message))
    }
    fn with_context<M: Into<String>>(self, message: impl FnOnce() -> M) -> Result<T> {
        self.context(message())
    }
}
impl<T> Context<T> for Option<T> {
    fn context(self, message: impl Into<String>) -> Result<T> {
        self.ok_or_else(|| IssueDocumentError::Invalid(message.into()))
    }
    fn with_context<M: Into<String>>(self, message: impl FnOnce() -> M) -> Result<T> {
        self.context(message())
    }
}

macro_rules! bail {
    ($message:literal $($args:tt)*) => {
        return Err($crate::issues::error::IssueDocumentError::Invalid(format!($message $($args)*)))
    };
    ($error:expr $(,)?) => { return Err($crate::issues::error::IssueDocumentError::from($error)) };
}
macro_rules! ensure {
    ($condition:expr, $($reason:tt)+) => {
        if !$condition { $crate::issues::error::bail!($($reason)+) }
    };
}
pub(crate) use {bail, ensure};
