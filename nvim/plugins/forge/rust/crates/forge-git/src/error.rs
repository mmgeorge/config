//! Failures at the forge-git boundary.

/// Preserve the failure type while adding operation details for diagnostics.
#[derive(Debug, thiserror::Error)]
pub enum GitError {
    /// A checkpoint needs exactly one state for each requested attribute.
    #[error("unexpected checkpoint attribute count: {}", .0.len())]
    CheckpointAttributes(Vec<gix::attrs::State>),
    /// The operation rejected its input or current state.
    #[error("{0}")]
    Rejected(String),
    /// The operation failed with a more specific cause.
    #[error("{message}: {source}")]
    Context { message: String, source: Box<Self> },
    /// An operation failed outside the concrete Git error conversions.
    #[error("{operation}: {source}")]
    External {
        operation: String,
        #[source]
        source: Box<dyn std::error::Error + Send + Sync>,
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
    SourceUnavailableError(#[from] crate::content::SourceUnavailableError),
    /// A Git library operation failed.
    #[error("{0}")]
    Git(#[source] Box<dyn std::error::Error + Send + Sync>),
    /// A Git operation could not reserve memory.
    #[error("{0}")]
    Reserve(#[from] std::collections::TryReserveError),
    /// The Git writer closed before sending its result.
    #[error("{0}")]
    ReceiveWriteOutcome(#[from] tokio::sync::oneshot::error::RecvError),
    /// A Git notification channel closed.
    #[error("{0}")]
    WatchChanged(#[from] tokio::sync::watch::error::RecvError),
    /// The Git operation could not access the Tokio runtime.
    #[error("{0}")]
    CurrentRuntime(#[from] tokio::runtime::TryCurrentError),
    /// A Git source version could not be constructed.
    #[error("{0}")]
    Source(#[from] forge_syntax::source::SourceError),
    /// A Git read could not obtain admission.
    #[error("{0}")]
    ReadAdmission(#[from] crate::read_pool::ReadAdmissionError),
    /// A Git patch could not be decoded or encoded.
    #[error("{0}")]
    Patch(#[from] forge_diff::PatchError),
    /// A Git edit could not be applied.
    #[error("{0}")]
    Edit(#[from] forge_diff::edit::EditError),
    /// Changes could not be merged without a conflict.
    #[error("{0}")]
    MergeConflictError(#[from] crate::revision::comparison::MergeConflictError),
    #[error("{0}")]
    Persist(#[from] tempfile::PersistError),
    /// The list of changed paths differed between status scans.
    #[error("status changed during the status scan")]
    StatusChangedDuringScan,
    /// A worktree path's metadata changed during the status scan.
    #[error("worktree metadata changed during the status scan")]
    WorktreeMetadataChangedDuringScan,
    /// A rename source changed during the status scan.
    #[error("rename origin changed during the status scan")]
    RenameOriginChangedDuringScan,
    /// The index changed during the status scan.
    #[error("index changed during the status scan")]
    IndexChangedDuringScan,
    /// HEAD changed during the status scan.
    #[error("HEAD changed during the status scan")]
    HeadChangedDuringScan,
    /// The repository generation changed while collecting a snapshot.
    #[error("snapshot was invalidated")]
    SnapshotInvalidated,
    /// The repository generation changed before a read result could be published.
    #[error("repository read was superseded by invalidation")]
    RepositoryReadSupersededByInvalidation,
    /// The repository generation changed while acquiring content.
    #[error("content acquisition was invalidated")]
    ContentAcquisitionInvalidated,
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
    /// Preserve an external error while adding the Git operation that encountered it.
    pub fn external(
        operation: impl Into<String>,
        source: impl std::error::Error + Send + Sync + 'static,
    ) -> Self {
        Self::External {
            operation: operation.into(),
            source: Box::new(source),
        }
    }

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
    pub(crate) fn chain(&self) -> impl Iterator<Item = &(dyn std::error::Error + 'static)> {
        std::iter::successors(Some(self as &(dyn std::error::Error + 'static)), |error| {
            error.source()
        })
    }
}

macro_rules! from_gix_errors {
    ($($source:ty),+ $(,)?) => {
        $(
            impl From<$source> for GitError {
                fn from(source: $source) -> Self {
                    Self::Git(Box::new(source))
                }
            }
        )+
    };
}

from_gix_errors!(
    gix::open::Error,
    gix::discover::Error,
    gix::object::find::existing::Error,
    gix::objs::decode::Error,
    gix::object::try_into::Error,
    gix::object::find::existing::with_conversion::Error,
    gix::revision::walk::Error,
    gix::revision::walk::iter::Error,
    gix::hash::decode::Error,
    gix::hash::hasher::Error,
    gix::reference::head_tree_id::Error,
    gix::reference::find::existing::Error,
    gix::repository::filter::pipeline::Error,
    gix::worktree::open_index::Error,
    gix::index::file::init::Error,
    gix::odb::pack::index::init::Error,
    gix::status::Error,
    gix::status::into_iter::Error,
    gix::status::iter::Error,
    gix::filter::plumbing::worktree::encoding::for_label::Error,
    gix::object::find::Error,
    gix::reference::find::Error,
    gix::reference::iter::Error,
    gix::reference::iter::init::Error,
    gix::reference::peel::Error,
    gix::traverse::tree::breadthfirst::Error,
    gix::revision::spec::parse::single::Error,
    gix::repository::merge_base::Error,
    gix::shallow::read::Error,
    gix::validate::reference::name::Error,
    gix::refs::file::transaction::prepare::Error,
    gix::refs::file::transaction::commit::Error,
    gix::lock::acquire::Error,
    gix::lock::commit::Error<gix::lock::File>,
    gix::object::tree::editor::init::Error,
    gix::objs::tree::editor::Error,
    gix::object::tree::editor::write::Error,
    gix::reference::head_id::Error,
    gix::object::write::Error,
    gix::object::commit::Error,
    gix::config::time::Error,
    gix::date::Error,
    gix::pathspec::defaults::from_environment::Error,
    gix::path::realpath::Error,
    gix::filter::plumbing::eol::convert_to_worktree::Error,
    gix::filter::plumbing::pipeline::convert::to_git::Error,
    gix::config::value::Error,
);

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

pub(crate) use bail;
pub(crate) use ensure;
pub(crate) use rejected;
