//! Failures at the forge-git boundary.

/// Preserve the failure type while adding operation details for diagnostics.
#[derive(Debug, thiserror::Error)]
pub enum GitError {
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
    SourceUnavailable(#[from] crate::content::SourceUnavailable),
    #[error("{0}")]
    Open(#[source] Box<gix::open::Error>),
    #[error("{0}")]
    Discover(#[source] Box<gix::discover::Error>),
    #[error("{0}")]
    Find(#[source] Box<gix::object::find::existing::Error>),
    #[error("{0}")]
    Decode(#[source] Box<gix::object::decode::Error>),
    #[error("{0}")]
    Persist(#[from] tempfile::PersistError),
    /// The selected status provider changed between observation scans.
    #[error("status provider changed during observation")]
    StatusProviderChangedDuringObservation,
    /// The observed changed paths changed between status scans.
    #[error("status changed during observation")]
    StatusChangedDuringObservation,
    /// A worktree path's metadata changed during observation.
    #[error("worktree metadata changed during observation")]
    WorktreeMetadataChangedDuringObservation,
    /// A rename source changed during observation.
    #[error("rename origin changed during observation")]
    RenameOriginChangedDuringObservation,
    /// The index changed during observation.
    #[error("index changed during observation")]
    IndexChangedDuringObservation,
    /// HEAD changed during observation.
    #[error("HEAD changed during observation")]
    HeadChangedDuringObservation,
    /// The repository generation changed while collecting a snapshot.
    #[error("snapshot was invalidated")]
    SnapshotInvalidated,
    /// The repository generation changed before a read result could be published.
    #[error("repository read was superseded by invalidation")]
    RepositoryReadSupersededByInvalidation,
    /// The repository generation changed while acquiring content.
    #[error("content acquisition was invalidated")]
    ContentAcquisitionInvalidated,
    /// The repository generation changed while collecting an observation.
    #[error("observation was invalidated")]
    ObservationInvalidated,
    /// Repository configuration changed during canonical conversion.
    #[error("configuration changed during canonical conversion")]
    ConfigurationChangedDuringCanonicalConversion,
    /// The index changed during canonical conversion.
    #[error("index changed during canonical conversion")]
    IndexChangedDuringCanonicalConversion,
    /// Attributes changed during canonical conversion.
    #[error("attributes changed during canonical conversion")]
    AttributesChangedDuringCanonicalConversion,
    /// Worktree metadata changed before content acquisition.
    #[error("worktree changed before content acquisition")]
    WorktreeChangedBeforeContentAcquisition,
    /// Worktree metadata changed during content acquisition.
    #[error("worktree changed during content acquisition")]
    WorktreeChangedDuringContentAcquisition,
    /// The requested worktree path changed during content acquisition.
    #[error("worktree path changed during content acquisition")]
    WorktreePathChangedDuringContentAcquisition,
    /// Worktree metadata changed during canonical conversion.
    #[error("worktree changed during conversion")]
    WorktreeChangedDuringConversion,
}

/// Use the boundary error unless the operation has a narrower failure contract.
pub type Result<T, E = GitError> = std::result::Result<T, E>;

impl GitError {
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

impl From<gix::open::Error> for GitError {
    fn from(source: gix::open::Error) -> Self {
        Self::Open(Box::new(source))
    }
}

impl From<gix::discover::Error> for GitError {
    fn from(source: gix::discover::Error) -> Self {
        Self::Discover(Box::new(source))
    }
}

impl From<gix::object::find::existing::Error> for GitError {
    fn from(source: gix::object::find::existing::Error) -> Self {
        Self::Find(Box::new(source))
    }
}

impl From<gix::object::decode::Error> for GitError {
    fn from(source: gix::object::decode::Error) -> Self {
        Self::Decode(Box::new(source))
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

impl<T, E: Into<GitError>> Context<T> for Result<T, E> {
    fn with_context<M: Into<String>>(self, message: impl FnOnce() -> M) -> Result<T> {
        self.map_err(|error| error.into().context(message()))
    }
}

impl<T> Context<T> for Option<T> {
    fn with_context<M: Into<String>>(self, message: impl FnOnce() -> M) -> Result<T> {
        self.ok_or_else(|| GitError::Rejected(message().into()))
    }
}

macro_rules! rejected {
    ($($args:tt)*) => { $crate::error::GitError::Rejected(format!($($args)*)) };
}

macro_rules! bail {
    ($message:literal $($args:tt)*) => {
        return Err($crate::error::GitError::Rejected(format!($message $($args)*)))
    };
    ($error:expr $(,)?) => {
        return Err($crate::error::GitError::from($error))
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
