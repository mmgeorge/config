//! Failures at the forge-plan-review boundary.

/// Preserve the failure type while adding operation details for diagnostics.
#[derive(Debug, thiserror::Error)]
pub enum PlanReviewError {
    /// The host callback failed while applying this operation.
    #[error("{0}")]
    Callback(#[source] Box<dyn std::error::Error + Send + Sync>),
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
    Plan(#[source] Box<forge_plan::PlanError>),
    /// A source version could not be created or compared.
    #[error("{0}")]
    Source(#[from] forge_syntax::source::SourceError),
    /// Syntax decorations could not be prepared for review.
    #[error("{0}")]
    Decoration(#[from] forge_diff_view::code::CodeDecorationError),
    /// A review source was not valid UTF-8.
    #[error("{0}")]
    Utf8(#[from] std::string::FromUtf8Error),
    /// A numeric review field was invalid.
    #[error("{0}")]
    ParseInt(#[from] std::num::ParseIntError),
    /// A review check could not be resolved.
    #[error("{0}")]
    Check(#[from] forge_checks::CheckError),
    /// Syntax analysis failed while projecting a declaration or code reference.
    #[error("{0}")]
    Syntax(#[from] forge_syntax::syntax::SyntaxError),
    /// A declaration comparison could not retain its diff analysis result.
    #[error("diff analysis cache failed: {0:?}")]
    DiffCache(forge_diff::cache::CacheError),
    /// A shared review resource lock was poisoned.
    #[error("{0}")]
    Poisoned(&'static str),
}

impl From<forge_diff::cache::CacheError> for PlanReviewError {
    fn from(source: forge_diff::cache::CacheError) -> Self {
        Self::DiffCache(source)
    }
}

/// Use the boundary error unless the operation has a narrower failure contract.
pub type Result<T, E = PlanReviewError> = std::result::Result<T, E>;

impl PlanReviewError {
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

impl From<forge_plan::PlanError> for PlanReviewError {
    fn from(source: forge_plan::PlanError) -> Self {
        Self::Plan(Box::new(source))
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

impl<T, E: Into<PlanReviewError>> Context<T> for Result<T, E> {
    fn with_context<M: Into<String>>(self, message: impl FnOnce() -> M) -> Result<T> {
        self.map_err(|error| error.into().context(message()))
    }
}

impl<T> Context<T> for Option<T> {
    fn with_context<M: Into<String>>(self, message: impl FnOnce() -> M) -> Result<T> {
        self.ok_or_else(|| PlanReviewError::Rejected(message().into()))
    }
}

macro_rules! rejected {
    ($($args:tt)*) => { $crate::error::PlanReviewError::Rejected(format!($($args)*)) };
}

macro_rules! bail {
    ($message:literal $($args:tt)*) => {
        return Err($crate::error::PlanReviewError::Rejected(format!($message $($args)*)))
    };
    ($error:expr $(,)?) => {
        return Err($crate::error::PlanReviewError::from($error))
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
