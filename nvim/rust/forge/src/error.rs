//! Failures at the editor connection boundary.

/// Preserve the failure type while adding operation details for diagnostics.
#[derive(Debug, thiserror::Error)]
pub enum HostError {
    /// Diagram conversion failed in the font or image backend.
    #[error("{operation}: {source}")]
    Diagram {
        operation: &'static str,
        #[source]
        source: Box<dyn std::error::Error + Send + Sync>,
    },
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
    #[error("{0}")]
    Join(#[from] tokio::task::JoinError),
    #[error("{0}")]
    Elapsed(#[from] tokio::time::error::Elapsed),
    #[error("{0}")]
    Receive(#[from] tokio::sync::oneshot::error::RecvError),
    #[error("{0}")]
    Base64(#[from] base64::DecodeError),
    #[error("{0}")]
    Trace(#[source] Box<forge_trace::TraceError>),
    #[error("{0}")]
    Harness(#[source] Box<forge_harness::HarnessError>),
    #[error("{0}")]
    Render(#[source] Box<merman::RenderError>),
    #[error("{0}")]
    Git(#[source] Box<forge_git::GitError>),
    #[error("{0}")]
    Status(#[source] Box<forge_git_status::StatusError>),
    #[error("{0}")]
    Github(#[source] Box<forge_github::error::GithubError>),
    #[error("{0}")]
    Walkthrough(#[source] Box<forge_walkthrough::WalkthroughError>),
    #[error("{0}")]
    SourceView(#[source] Box<forge_source_view::SourceViewError>),
    #[error("{0}")]
    Contract(#[from] forge_buffer::ContractError),
}

impl From<forge_git::GitError> for HostError {
    fn from(source: forge_git::GitError) -> Self {
        Self::Git(Box::new(source))
    }
}

impl From<forge_git_status::StatusError> for HostError {
    fn from(source: forge_git_status::StatusError) -> Self {
        Self::Status(Box::new(source))
    }
}

impl From<forge_github::error::GithubError> for HostError {
    fn from(source: forge_github::error::GithubError) -> Self {
        Self::Github(Box::new(source))
    }
}

impl From<forge_walkthrough::WalkthroughError> for HostError {
    fn from(source: forge_walkthrough::WalkthroughError) -> Self {
        Self::Walkthrough(Box::new(source))
    }
}

impl From<forge_source_view::SourceViewError> for HostError {
    fn from(source: forge_source_view::SourceViewError) -> Self {
        Self::SourceView(Box::new(source))
    }
    #[error("{0}")]
    Issue(#[source] Box<forge_github_issues::error::IssueDocumentError>),
    #[error("{0}")]
    Notification(#[source] Box<forge_github_notifications::error::NotificationDocumentError>),
    #[error("{0}")]
    Review(#[source] Box<forge_github_review::error::ReviewDocumentError>),
}

impl From<forge_github_issues::error::IssueDocumentError> for HostError {
    fn from(source: forge_github_issues::error::IssueDocumentError) -> Self {
        Self::Issue(Box::new(source))
    }
}

impl From<forge_github_notifications::error::NotificationDocumentError> for HostError {
    fn from(source: forge_github_notifications::error::NotificationDocumentError) -> Self {
        Self::Notification(Box::new(source))
    }
}

impl From<forge_github_review::error::ReviewDocumentError> for HostError {
    fn from(source: forge_github_review::error::ReviewDocumentError) -> Self {
        Self::Review(Box::new(source))
    }
}

/// Use the boundary error unless the operation has a narrower failure contract.
pub type Result<T, E = HostError> = std::result::Result<T, E>;

impl HostError {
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

    /// Visit diagnostic sources in order from the failed operation to its cause.
    pub fn chain(&self) -> impl Iterator<Item = &(dyn std::error::Error + 'static)> {
        std::iter::successors(Some(self as &(dyn std::error::Error + 'static)), |error| error.source())
    }
}

impl From<forge_trace::TraceError> for HostError {
    fn from(source: forge_trace::TraceError) -> Self {
        Self::Trace(Box::new(source))
    }
}

impl From<forge_harness::HarnessError> for HostError {
    fn from(source: forge_harness::HarnessError) -> Self {
        Self::Harness(Box::new(source))
    }
}

impl From<merman::RenderError> for HostError {
    fn from(source: merman::RenderError) -> Self {
        Self::Render(Box::new(source))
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

impl<T, E: Into<HostError>> Context<T> for Result<T, E> {
    fn with_context<M: Into<String>>(self, message: impl FnOnce() -> M) -> Result<T> {
        self.map_err(|error| error.into().context(message()))
    }
}

impl<T> Context<T> for Option<T> {
    fn with_context<M: Into<String>>(self, message: impl FnOnce() -> M) -> Result<T> {
        self.ok_or_else(|| HostError::Rejected(message().into()))
    }
}

macro_rules! bail {
    ($message:literal $($args:tt)*) => {
        return Err($crate::error::HostError::Rejected(format!($message $($args)*)))
    };
    ($error:expr $(,)?) => {
        return Err($crate::error::HostError::from($error))
    };
}

macro_rules! ensure {
    ($condition:expr, $($reason:tt)+) => {
        if !$condition {
            $crate::error::bail!($($reason)+)
        }
    };
}

pub(crate) use {bail, ensure};
