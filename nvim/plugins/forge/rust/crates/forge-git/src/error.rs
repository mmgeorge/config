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
    #[error("{0}")]
    Open(#[source] Box<gix::open::Error>),
    #[error("{0}")]
    Discover(#[source] Box<gix::discover::Error>),
    #[error("{0}")]
    Find(#[source] Box<gix::object::find::existing::Error>),
    #[error("{0}")]
    Decode(#[source] Box<gix::objs::decode::Error>),
    /// A Git object had an unexpected kind.
    #[error("{0}")]
    ObjectKind(#[source] Box<gix::object::try_into::Error>),
    /// A typed Git object could not be loaded.
    #[error("{0}")]
    FindTypedObject(#[source] Box<gix::object::find::existing::with_conversion::Error>),
    /// A Git revision walk could not be started.
    #[error("{0}")]
    StartRevisionWalk(#[source] Box<gix::revision::walk::Error>),
    /// A Git revision walk could not resolve its next commit.
    #[error("{0}")]
    WalkRevision(#[source] Box<gix::revision::walk::iter::Error>),
    /// A Git object ID could not be decoded.
    #[error("{0}")]
    DecodeObjectId(#[source] Box<gix::hash::decode::Error>),
    /// A Git object hash could not be finalized.
    #[error("{0}")]
    HashObject(#[source] Box<gix::hash::hasher::Error>),
    /// The Git tree at HEAD could not be resolved.
    #[error("{0}")]
    HeadTree(#[source] Box<gix::reference::head_tree_id::Error>),
    /// A Git reference could not be found.
    #[error("{0}")]
    FindReference(#[source] Box<gix::reference::find::existing::Error>),
    /// A repository filter pipeline could not be configured.
    #[error("{0}")]
    FilterPipeline(#[source] Box<gix::repository::filter::pipeline::Error>),
    /// The worktree index could not be opened.
    #[error("{0}")]
    OpenIndex(#[source] Box<gix::worktree::open_index::Error>),
    /// An index file could not be loaded.
    #[error("{0}")]
    DecodeIndex(#[source] Box<gix::index::file::init::Error>),
    /// A pack index could not be opened.
    #[error("{0}")]
    OpenPackIndex(#[source] Box<gix::odb::pack::index::init::Error>),
    /// Repository status could not be configured.
    #[error("{0}")]
    Status(#[source] Box<gix::status::Error>),
    /// Repository status traversal could not be started.
    #[error("{0}")]
    StartStatusWalk(#[source] Box<gix::status::into_iter::Error>),
    /// Repository status traversal could not resolve its next item.
    #[error("{0}")]
    WalkStatus(#[source] Box<gix::status::iter::Error>),
    /// A worktree encoding could not be resolved.
    #[error("{0}")]
    FilterEncoding(#[source] Box<gix::filter::plumbing::worktree::encoding::for_label::Error>),
    /// A lookup for an optional Git object failed.
    #[error("{0}")]
    TryFindObject(#[source] Box<gix::object::find::Error>),
    /// A lookup for an optional Git reference failed.
    #[error("{0}")]
    TryFindReference(#[source] Box<gix::reference::find::Error>),
    /// Git references could not be enumerated.
    #[error("{0}")]
    EnumerateReferences(#[source] Box<gix::reference::iter::Error>),
    /// A Git reference walk could not be started.
    #[error("{0}")]
    StartReferenceWalk(#[source] Box<gix::reference::iter::init::Error>),
    /// A Git reference could not be peeled.
    #[error("{0}")]
    PeelReference(#[source] Box<gix::reference::peel::Error>),
    /// A Git tree could not be traversed.
    #[error("{0}")]
    WalkTree(#[source] Box<gix::traverse::tree::breadthfirst::Error>),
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
    /// A single revision could not be resolved.
    #[error("{0}")]
    ParseRevision(#[source] Box<gix::revision::spec::parse::single::Error>),
    /// A merge base could not be determined.
    #[error("{0}")]
    MergeBase(#[source] Box<gix::repository::merge_base::Error>),
    /// Shallow repository boundaries could not be read.
    #[error("{0}")]
    ShallowCommits(#[source] Box<gix::shallow::read::Error>),
    /// A reference name failed validation.
    #[error("{0}")]
    ValidateReferenceName(#[source] Box<gix::validate::reference::name::Error>),
    /// A reference transaction could not be prepared.
    #[error("{0}")]
    PrepareReferenceEdit(#[source] Box<gix::refs::file::transaction::prepare::Error>),
    /// A reference transaction could not be committed.
    #[error("{0}")]
    CommitReferenceEdit(#[source] Box<gix::refs::file::transaction::commit::Error>),
    /// A repository lock could not be acquired.
    #[error("{0}")]
    AcquireLock(#[source] Box<gix::lock::acquire::Error>),
    /// A locked file could not be committed.
    #[error("{0}")]
    CommitLock(#[source] Box<gix::lock::commit::Error<gix::lock::File>>),
    /// A Git tree editor could not be initialized.
    #[error("{0}")]
    InitializeTreeEditor(#[source] Box<gix::object::tree::editor::init::Error>),
    /// A Git tree edit could not be applied.
    #[error("{0}")]
    EditTree(#[source] Box<gix::objs::tree::editor::Error>),
    /// An edited Git tree could not be written.
    #[error("{0}")]
    WriteTree(#[source] Box<gix::object::tree::editor::write::Error>),
    /// The object ID at HEAD could not be resolved.
    #[error("{0}")]
    HeadId(#[source] Box<gix::reference::head_id::Error>),
    /// A Git object could not be written.
    #[error("{0}")]
    WriteObject(#[source] Box<gix::object::write::Error>),
    /// A Git commit could not be written.
    #[error("{0}")]
    CommitObject(#[source] Box<gix::object::commit::Error>),
    /// A configured Git author or committer time was invalid.
    #[error("{0}")]
    ConfigTime(#[source] Box<gix::config::time::Error>),
    /// A Git signature time was invalid.
    #[error("{0}")]
    SignatureTime(#[source] Box<gix::date::Error>),
    /// Git pathspec defaults could not be resolved.
    #[error("{0}")]
    PathspecDefaults(#[source] Box<gix::pathspec::defaults::from_environment::Error>),
    /// The canonical repository path could not be resolved.
    #[error("{0}")]
    RealPath(#[source] Box<gix::path::realpath::Error>),
    /// Line endings could not be converted for the worktree.
    #[error("{0}")]
    WorktreeLineEndings(#[source] Box<gix::filter::plumbing::eol::convert_to_worktree::Error>),
    /// Content could not be converted to the canonical Git representation.
    #[error("{0}")]
    FilterToGit(#[source] Box<gix::filter::plumbing::pipeline::convert::to_git::Error>),
    /// A Git configuration value was invalid.
    #[error("{0}")]
    ConfigValue(#[source] Box<gix::config::value::Error>),
    #[error("{0}")]
    Persist(#[from] tempfile::PersistError),
    /// The selected status provider changed between observation scans.
    #[error("status provider changed during observation")]
    StatusProviderChangedDuringObservation,
    /// The list of changed paths differed between status scans.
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
    pub fn chain(&self) -> impl Iterator<Item = &(dyn std::error::Error + 'static)> {
        std::iter::successors(Some(self as &(dyn std::error::Error + 'static)), |error| {
            error.source()
        })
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

impl From<gix::objs::decode::Error> for GitError {
    fn from(source: gix::objs::decode::Error) -> Self {
        Self::Decode(Box::new(source))
    }
}

impl From<gix::object::try_into::Error> for GitError {
    fn from(source: gix::object::try_into::Error) -> Self {
        Self::ObjectKind(Box::new(source))
    }
}

impl From<gix::object::find::existing::with_conversion::Error> for GitError {
    fn from(source: gix::object::find::existing::with_conversion::Error) -> Self {
        Self::FindTypedObject(Box::new(source))
    }
}

impl From<gix::revision::walk::Error> for GitError {
    fn from(source: gix::revision::walk::Error) -> Self {
        Self::StartRevisionWalk(Box::new(source))
    }
}

impl From<gix::revision::walk::iter::Error> for GitError {
    fn from(source: gix::revision::walk::iter::Error) -> Self {
        Self::WalkRevision(Box::new(source))
    }
}

impl From<gix::hash::decode::Error> for GitError {
    fn from(source: gix::hash::decode::Error) -> Self {
        Self::DecodeObjectId(Box::new(source))
    }
}

impl From<gix::hash::hasher::Error> for GitError {
    fn from(source: gix::hash::hasher::Error) -> Self {
        Self::HashObject(Box::new(source))
    }
}

impl From<gix::reference::head_tree_id::Error> for GitError {
    fn from(source: gix::reference::head_tree_id::Error) -> Self {
        Self::HeadTree(Box::new(source))
    }
}

impl From<gix::reference::find::existing::Error> for GitError {
    fn from(source: gix::reference::find::existing::Error) -> Self {
        Self::FindReference(Box::new(source))
    }
}

impl From<gix::repository::filter::pipeline::Error> for GitError {
    fn from(source: gix::repository::filter::pipeline::Error) -> Self {
        Self::FilterPipeline(Box::new(source))
    }
}

impl From<gix::worktree::open_index::Error> for GitError {
    fn from(source: gix::worktree::open_index::Error) -> Self {
        Self::OpenIndex(Box::new(source))
    }
}

impl From<gix::index::file::init::Error> for GitError {
    fn from(source: gix::index::file::init::Error) -> Self {
        Self::DecodeIndex(Box::new(source))
    }
}

impl From<gix::odb::pack::index::init::Error> for GitError {
    fn from(source: gix::odb::pack::index::init::Error) -> Self {
        Self::OpenPackIndex(Box::new(source))
    }
}

impl From<gix::status::Error> for GitError {
    fn from(source: gix::status::Error) -> Self {
        Self::Status(Box::new(source))
    }
}

impl From<gix::status::into_iter::Error> for GitError {
    fn from(source: gix::status::into_iter::Error) -> Self {
        Self::StartStatusWalk(Box::new(source))
    }
}

impl From<gix::status::iter::Error> for GitError {
    fn from(source: gix::status::iter::Error) -> Self {
        Self::WalkStatus(Box::new(source))
    }
}

impl From<gix::filter::plumbing::worktree::encoding::for_label::Error> for GitError {
    fn from(source: gix::filter::plumbing::worktree::encoding::for_label::Error) -> Self {
        Self::FilterEncoding(Box::new(source))
    }
}

impl From<gix::object::find::Error> for GitError {
    fn from(source: gix::object::find::Error) -> Self {
        Self::TryFindObject(Box::new(source))
    }
}

impl From<gix::reference::find::Error> for GitError {
    fn from(source: gix::reference::find::Error) -> Self {
        Self::TryFindReference(Box::new(source))
    }
}

impl From<gix::reference::iter::Error> for GitError {
    fn from(source: gix::reference::iter::Error) -> Self {
        Self::EnumerateReferences(Box::new(source))
    }
}

impl From<gix::reference::iter::init::Error> for GitError {
    fn from(source: gix::reference::iter::init::Error) -> Self {
        Self::StartReferenceWalk(Box::new(source))
    }
}

impl From<gix::reference::peel::Error> for GitError {
    fn from(source: gix::reference::peel::Error) -> Self {
        Self::PeelReference(Box::new(source))
    }
}

impl From<gix::traverse::tree::breadthfirst::Error> for GitError {
    fn from(source: gix::traverse::tree::breadthfirst::Error) -> Self {
        Self::WalkTree(Box::new(source))
    }
}

impl From<gix::revision::spec::parse::single::Error> for GitError {
    fn from(source: gix::revision::spec::parse::single::Error) -> Self {
        Self::ParseRevision(Box::new(source))
    }
}

impl From<gix::repository::merge_base::Error> for GitError {
    fn from(source: gix::repository::merge_base::Error) -> Self {
        Self::MergeBase(Box::new(source))
    }
}

impl From<gix::shallow::read::Error> for GitError {
    fn from(source: gix::shallow::read::Error) -> Self {
        Self::ShallowCommits(Box::new(source))
    }
}

impl From<gix::validate::reference::name::Error> for GitError {
    fn from(source: gix::validate::reference::name::Error) -> Self {
        Self::ValidateReferenceName(Box::new(source))
    }
}

impl From<gix::refs::file::transaction::prepare::Error> for GitError {
    fn from(source: gix::refs::file::transaction::prepare::Error) -> Self {
        Self::PrepareReferenceEdit(Box::new(source))
    }
}

impl From<gix::refs::file::transaction::commit::Error> for GitError {
    fn from(source: gix::refs::file::transaction::commit::Error) -> Self {
        Self::CommitReferenceEdit(Box::new(source))
    }
}

impl From<gix::lock::acquire::Error> for GitError {
    fn from(source: gix::lock::acquire::Error) -> Self {
        Self::AcquireLock(Box::new(source))
    }
}

impl From<gix::lock::commit::Error<gix::lock::File>> for GitError {
    fn from(source: gix::lock::commit::Error<gix::lock::File>) -> Self {
        Self::CommitLock(Box::new(source))
    }
}

impl From<gix::object::tree::editor::init::Error> for GitError {
    fn from(source: gix::object::tree::editor::init::Error) -> Self {
        Self::InitializeTreeEditor(Box::new(source))
    }
}

impl From<gix::objs::tree::editor::Error> for GitError {
    fn from(source: gix::objs::tree::editor::Error) -> Self {
        Self::EditTree(Box::new(source))
    }
}

impl From<gix::object::tree::editor::write::Error> for GitError {
    fn from(source: gix::object::tree::editor::write::Error) -> Self {
        Self::WriteTree(Box::new(source))
    }
}

impl From<gix::reference::head_id::Error> for GitError {
    fn from(source: gix::reference::head_id::Error) -> Self {
        Self::HeadId(Box::new(source))
    }
}

impl From<gix::object::write::Error> for GitError {
    fn from(source: gix::object::write::Error) -> Self {
        Self::WriteObject(Box::new(source))
    }
}

impl From<gix::object::commit::Error> for GitError {
    fn from(source: gix::object::commit::Error) -> Self {
        Self::CommitObject(Box::new(source))
    }
}

impl From<gix::config::time::Error> for GitError {
    fn from(source: gix::config::time::Error) -> Self {
        Self::ConfigTime(Box::new(source))
    }
}

impl From<gix::date::Error> for GitError {
    fn from(source: gix::date::Error) -> Self {
        Self::SignatureTime(Box::new(source))
    }
}

impl From<gix::pathspec::defaults::from_environment::Error> for GitError {
    fn from(source: gix::pathspec::defaults::from_environment::Error) -> Self {
        Self::PathspecDefaults(Box::new(source))
    }
}

impl From<gix::path::realpath::Error> for GitError {
    fn from(source: gix::path::realpath::Error) -> Self {
        Self::RealPath(Box::new(source))
    }
}

impl From<gix::filter::plumbing::eol::convert_to_worktree::Error> for GitError {
    fn from(source: gix::filter::plumbing::eol::convert_to_worktree::Error) -> Self {
        Self::WorktreeLineEndings(Box::new(source))
    }
}

impl From<gix::filter::plumbing::pipeline::convert::to_git::Error> for GitError {
    fn from(source: gix::filter::plumbing::pipeline::convert::to_git::Error) -> Self {
        Self::FilterToGit(Box::new(source))
    }
}

impl From<gix::config::value::Error> for GitError {
    fn from(source: gix::config::value::Error) -> Self {
        Self::ConfigValue(Box::new(source))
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
