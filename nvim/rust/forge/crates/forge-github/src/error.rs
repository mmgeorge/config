use crate::remote::RemoteFailureKind;

/// Reports a GitHub operation failure while retaining its classified cause.
#[derive(Debug, thiserror::Error)]
pub enum GithubError {
    /// Reports a failure from a document operation owned by a client crate.
    #[error("{0}")]
    Document(#[source] Box<dyn std::error::Error + Send + Sync>),
    /// Reports a failure with its operation context.
    #[error("{context}: {source}")]
    Context {
        context: String,
        #[source]
        source: Box<Self>,
    },
    /// Reports that the operation failed before the remote write began.
    #[error("{source}")]
    NotStarted {
        #[source]
        source: Box<Self>,
    },
    /// Reports a request failure known to have occurred before sending.
    #[error("{0}")]
    RequestNotSent(#[from] RequestNotSent),
    /// Reports a classified failure returned by the GitHub remote.
    #[error(transparent)]
    Remote(#[from] crate::remote::RemoteFailure),
    /// Reports an input or state that violates the operation contract.
    #[error("{0}")]
    Invalid(String),
    /// Reports an operating-system failure.
    #[error(transparent)]
    Io(#[from] std::io::Error),
    /// Reports a JSON encoding or decoding failure.
    #[error(transparent)]
    Json(#[from] serde_json::Error),
    /// Reports an HTTP client failure.
    #[error(transparent)]
    Http(#[from] reqwest::Error),
    /// Reports an invalid HTTP method.
    #[error("{0}")]
    HttpMethod(#[source] <reqwest::Method as std::str::FromStr>::Err),
    /// Reports failure to enter an active Tokio runtime.
    #[error(transparent)]
    Runtime(#[from] tokio::runtime::TryCurrentError),
    /// Reports a worker that ended before delivering its result.
    #[error(transparent)]
    WorkerReply(#[from] tokio::sync::oneshot::error::RecvError),
    /// Reports a worker that could not be joined.
    #[error(transparent)]
    WorkerJoin(#[from] tokio::task::JoinError),
    /// Reports an elapsed deadline.
    #[error(transparent)]
    Deadline(#[from] tokio::time::error::Elapsed),
    /// Reports a wall clock outside the supported range.
    #[error(transparent)]
    Clock(#[from] std::time::SystemTimeError),
    /// Reports a value outside the supported integer range.
    #[error(transparent)]
    IntegerRange(#[from] std::num::TryFromIntError),
    /// Reports failure to acquire a filesystem lease.
    #[error(transparent)]
    FileLock(#[from] std::fs::TryLockError),
    /// Reports failure to inspect the checkout.
    #[error(transparent)]
    Git(#[from] forge_git::GitError),
    /// Reports invalid UTF-8 in command output.
    #[error(transparent)]
    Utf8(#[from] std::string::FromUtf8Error),
    /// Reports a path outside its expected base directory.
    #[error(transparent)]
    PathPrefix(#[from] std::path::StripPrefixError),
    /// Reports failure to publish a temporary file.
    #[error(transparent)]
    Publish(#[from] tempfile::PersistError),
    /// Reports a redb database failure.
    #[error(transparent)]
    RedbDatabase(#[from] redb::DatabaseError),
    /// Reports a redb transaction failure.
    #[error("{0}")]
    RedbTransaction(#[source] Box<redb::TransactionError>),
    /// Reports a redb commit failure.
    #[error("{0}")]
    RedbCommit(#[from] redb::CommitError),
    /// Reports a redb table failure.
    #[error(transparent)]
    RedbTable(#[from] redb::TableError),
    /// Reports a redb storage failure.
    #[error(transparent)]
    RedbStorage(#[from] redb::StorageError),
}

impl From<String> for GithubError {
    fn from(message: String) -> Self {
        Self::Invalid(message)
    }
}

impl From<&str> for GithubError {
    fn from(message: &str) -> Self {
        Self::Invalid(message.to_owned())
    }
}

/// Result type for GitHub operations.
pub type Result<T, E = GithubError> = std::result::Result<T, E>;

impl From<redb::TransactionError> for GithubError {
    fn from(error: redb::TransactionError) -> Self {
        Self::RedbTransaction(Box::new(error))
    }
}

/// Add diagnostic context while retaining the concrete error.
pub trait Context<T> {
    /// Describe a failed operation.
    fn context(self, context: impl Into<String>) -> Result<T>;

    /// Build context only when the operation fails.
    fn with_context<M: Into<String>>(self, context: impl FnOnce() -> M) -> Result<T>;
}

impl<T, E: Into<GithubError>> Context<T> for Result<T, E> {
    fn context(self, context: impl Into<String>) -> Result<T> {
        self.map_err(|error| error.into().context(context))
    }

    fn with_context<M: Into<String>>(self, context: impl FnOnce() -> M) -> Result<T> {
        self.map_err(|error| error.into().context(context()))
    }
}

impl<T> Context<T> for Option<T> {
    fn context(self, context: impl Into<String>) -> Result<T> {
        self.ok_or_else(|| GithubError::Invalid(context.into()))
    }

    fn with_context<M: Into<String>>(self, context: impl FnOnce() -> M) -> Result<T> {
        self.ok_or_else(|| GithubError::Invalid(context().into()))
    }
}

macro_rules! bail {
    ($message:literal $($args:tt)*) => {
        return Err($crate::error::GithubError::Invalid(format!($message $($args)*)))
    };
    ($error:expr $(,)?) => {
        return Err($crate::error::GithubError::from($error))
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

impl GithubError {
    /// Attach operation context while preserving the classified source.
    pub fn context(self, context: impl Into<String>) -> Self {
        Self::Context {
            context: context.into(),
            source: Box::new(self),
        }
    }

    /// Mark a failure as occurring before the remote write boundary.
    pub fn not_started(self) -> Self {
        Self::NotStarted {
            source: Box::new(self),
        }
    }

    /// Whether the mutation failed before the remote write began.
    pub fn is_not_started(&self) -> bool {
        match self {
            Self::NotStarted { .. } => true,
            Self::Context { source, .. } => source.is_not_started(),
            _ => false,
        }
    }

    /// Create an error for a violated operation contract.
    pub fn invalid(message: impl Into<String>) -> Self {
        Self::Invalid(message.into())
    }

    /// Get the request category when the transport proves that no request was sent.
    pub fn request_not_sent_kind(&self) -> Option<RemoteFailureKind> {
        match self {
            Self::RequestNotSent(error) => Some(error.kind),
            Self::Context { source, .. } | Self::NotStarted { source } => {
                source.request_not_sent_kind()
            }
            Self::Document(_)
            | Self::Invalid(_)
            | Self::Io(_)
            | Self::Json(_)
            | Self::Http(_)
            | Self::HttpMethod(_)
            | Self::Runtime(_)
            | Self::WorkerReply(_)
            | Self::WorkerJoin(_)
            | Self::Deadline(_)
            | Self::Clock(_)
            | Self::IntegerRange(_)
            | Self::FileLock(_)
            | Self::Git(_)
            | Self::Utf8(_)
            | Self::PathPrefix(_)
            | Self::Publish(_)
            | Self::RedbDatabase(_)
            | Self::RedbTransaction(_)
            | Self::RedbTable(_)
            | Self::RedbStorage(_)
            | Self::RedbCommit(_)
            | Self::Remote(_) => None,
        }
    }
}

/// Describes a request failure that happened before its bytes could reach GitHub.
#[derive(Debug)]
pub struct RequestNotSent {
    pub(crate) kind: RemoteFailureKind,
    pub(crate) message: String,
}

impl RequestNotSent {
    /// Create a classified failure for a request that was not sent.
    pub(crate) fn new(kind: RemoteFailureKind, message: String) -> Self {
        Self { kind, message }
    }

    /// Get the remote failure category associated with this unsent request.
    pub fn kind(&self) -> RemoteFailureKind {
        self.kind
    }
}

impl std::fmt::Display for RequestNotSent {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter.write_str(&self.message)
    }
}

impl std::error::Error for RequestNotSent {}
