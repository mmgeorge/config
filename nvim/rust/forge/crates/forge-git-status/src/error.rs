//! Failures at the forge-git-status boundary.

/// Preserve the failure type while adding operation details for diagnostics.
#[derive(Debug, thiserror::Error)]
pub enum StatusError {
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
    Utf8(#[from] std::str::Utf8Error),
    #[error("{0}")]
    FromUtf8(#[from] std::string::FromUtf8Error),
    #[error("{0}")]
    ParseInt(#[from] std::num::ParseIntError),
    #[error("{0}")]
    TryFromInt(#[from] std::num::TryFromIntError),
    #[error("{0}")]
    Git(#[source] Box<forge_git::GitError>),
    #[error("{0}")]
    Contract(#[from] forge_buffer::ContractError),
    #[error("{0}")]
    Input(#[from] crate::protocol::StatusInputError),
    /// Admission to a Git read failed.
    #[error("{0}")]
    ReadAdmission(#[from] forge_git::read_pool::ReadAdmissionError),
    /// A Status operation exceeded its deadline.
    #[error("{0}")]
    Deadline(#[from] tokio::time::error::Elapsed),
    /// A Status worker closed before returning its result.
    #[error("{0}")]
    Receive(#[from] tokio::sync::oneshot::error::RecvError),
    /// A Status notification stream closed.
    #[error("{0}")]
    Watch(#[from] tokio::sync::watch::error::RecvError),
    /// A local path lay outside the worktree.
    #[error("{0}")]
    PathPrefix(#[from] std::path::StripPrefixError),
    /// A Status edit was invalid.
    #[error("{0}")]
    Edit(#[from] forge_diff::edit::EditError),
    /// The remote tracking reference could not be resolved.
    #[error("{0}")]
    TrackingReference(#[from] gix::repository::branch_remote_tracking_ref_name::Error),
    /// The saved configuration could not be parsed.
    #[error("{0}")]
    ConfigParse(#[from] jsonc_parser::errors::ParseError),
    /// A private path store could not be locked.
    #[error("{0}")]
    FileLock(#[from] std::fs::TryLockError),
    /// A source comparison failed.
    #[error("{0}")]
    Source(#[from] forge_syntax::source::SourceError),
}

/// Use the boundary error unless the operation has a narrower failure contract.
pub type Result<T, E = StatusError> = std::result::Result<T, E>;

impl StatusError {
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

    /// Visit diagnostic sources in order from the failed operation to its cause.
    pub fn chain(&self) -> impl Iterator<Item = &(dyn std::error::Error + 'static)> {
        std::iter::successors(Some(self as &(dyn std::error::Error + 'static)), |error| error.source())
    }
}

impl From<forge_git::GitError> for StatusError {
    fn from(source: forge_git::GitError) -> Self {
        Self::Git(Box::new(source))
    }
}

impl From<gix::reference::find::existing::Error> for StatusError {
    fn from(source: gix::reference::find::existing::Error) -> Self {
        forge_git::GitError::from(source).into()
    }
}

impl From<gix::reference::find::Error> for StatusError {
    fn from(source: gix::reference::find::Error) -> Self {
        forge_git::GitError::from(source).into()
    }
}

impl From<gix::object::find::existing::Error> for StatusError {
    fn from(source: gix::object::find::existing::Error) -> Self {
        forge_git::GitError::from(source).into()
    }
}

impl From<gix::object::try_into::Error> for StatusError {
    fn from(source: gix::object::try_into::Error) -> Self {
        forge_git::GitError::from(source).into()
    }
}

impl From<gix::objs::decode::Error> for StatusError {
    fn from(source: gix::objs::decode::Error) -> Self {
        forge_git::GitError::from(source).into()
    }
}

impl From<gix::object::commit::Error> for StatusError {
    fn from(source: gix::object::commit::Error) -> Self {
        forge_git::GitError::from(source).into()
    }
}

impl From<gix::hash::hasher::Error> for StatusError {
    fn from(source: gix::hash::hasher::Error) -> Self {
        forge_git::GitError::from(source).into()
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

impl<T, E: Into<StatusError>> Context<T> for Result<T, E> {
    fn with_context<M: Into<String>>(self, message: impl FnOnce() -> M) -> Result<T> {
        self.map_err(|error| error.into().context(message()))
    }
}

impl<T> Context<T> for Option<T> {
    fn with_context<M: Into<String>>(self, message: impl FnOnce() -> M) -> Result<T> {
        self.ok_or_else(|| StatusError::Rejected(message().into()))
    }
}

macro_rules! rejected {
    ($($args:tt)*) => { $crate::error::StatusError::Rejected(format!($($args)*)) };
}

macro_rules! bail {
    ($message:literal $($args:tt)*) => {
        return Err($crate::error::StatusError::Rejected(format!($message $($args)*)))
    };
    ($error:expr $(,)?) => {
        return Err($crate::error::StatusError::from($error))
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
impl From<forge_git::content::SourceUnavailable> for StatusError {
    fn from(source: forge_git::content::SourceUnavailable) -> Self {
        Self::from(forge_git::GitError::from(source))
    }
}

impl StatusError {
    /// Identify a missing source that still permits whole-file operations.
    pub(crate) fn source_unavailable(&self) -> bool {
        matches!(self.kind(), Self::Git(error) if matches!(error.kind(), forge_git::GitError::SourceUnavailable(_)))
    }
}
