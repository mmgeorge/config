//! Failures at the forge-walkthrough boundary.

/// Preserve the failure type while adding operation details for diagnostics.
#[derive(Debug, thiserror::Error)]
pub enum WalkthroughError {
    /// The operation rejected its input or current state.
    #[error("{0}")]
    Rejected(String),
    /// The operation failed with a more specific cause.
    #[error("{message}")]
    Context { message: String, source: Box<Self> },
    #[error("{0}")]
    Io(#[from] std::io::Error),
    #[error("{0}")]
    Json(#[from] serde_json::Error),
    #[error("{0}")]
    TryFromInt(#[from] std::num::TryFromIntError),
    #[error("{0}")]
    Contract(#[from] forge_buffer::ContractError),
    #[error("{0}")]
    Join(#[from] tokio::task::JoinError),
    #[error("{0}")]
    Git(#[source] Box<forge_git::GitError>),
    /// The repository read pool could not admit the Walkthrough operation.
    #[error("{0}")]
    ReadAdmission(#[from] forge_git::read_pool::ReadAdmissionError),
    /// An inventory filename was not UTF-8.
    #[error("{0}")]
    FromUtf8(#[from] std::string::FromUtf8Error),
    /// Walkthrough content could not be represented as a source version.
    #[error("{0}")]
    Source(#[from] forge_syntax::source::SourceError),
    /// Syntax worker admission failed before source comparison could begin.
    #[error("Walkthrough syntax admission failed: {0}")]
    SyntaxAdmission(#[from] forge_syntax::workers::PoolError),
    /// A source comparison failed after admission.
    #[error("Walkthrough source comparison failed: {0}")]
    Diff(#[from] forge_diff::engine::EngineError),
    /// A diff-view action was rejected by its state machine.
    #[error("Walkthrough diff control failed: {0:?}")]
    DiffControl(forge_diff_view::view::DiffViewError),
    /// The projection worker exited without returning a result.
    #[error("{0}")]
    ProjectionDelivery(#[from] tokio::sync::oneshot::error::RecvError),
    /// The inventory command stopped after its owner rejected continued collection.
    #[error("{source}\nInventory command: {command}")]
    InventoryInterrupted {
        source: Box<Self>,
        command: Box<forge_git::GitError>,
    },
}

/// Use the boundary error unless the operation has a narrower failure contract.
pub type Result<T, E = WalkthroughError> = std::result::Result<T, E>;

impl WalkthroughError {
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

impl From<forge_git::GitError> for WalkthroughError {
    fn from(source: forge_git::GitError) -> Self {
        Self::Git(Box::new(source))
    }
}

impl From<forge_diff_view::view::DiffViewError> for WalkthroughError {
    fn from(source: forge_diff_view::view::DiffViewError) -> Self {
        Self::DiffControl(source)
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

impl<T, E: Into<WalkthroughError>> Context<T> for Result<T, E> {
    fn with_context<M: Into<String>>(self, message: impl FnOnce() -> M) -> Result<T> {
        self.map_err(|error| error.into().context(message()))
    }
}

impl<T> Context<T> for Option<T> {
    fn with_context<M: Into<String>>(self, message: impl FnOnce() -> M) -> Result<T> {
        self.ok_or_else(|| WalkthroughError::Rejected(message().into()))
    }
}

macro_rules! bail {
    ($message:literal $($args:tt)*) => {
        return Err($crate::error::WalkthroughError::Rejected(format!($message $($args)*)))
    };
    ($error:expr $(,)?) => {
        return Err($crate::error::WalkthroughError::from($error))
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
