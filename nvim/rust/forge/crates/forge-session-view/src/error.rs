//! Failures at the forge-session-view boundary.

/// Preserve the failure type while adding operation details for diagnostics.
#[derive(Debug, thiserror::Error)]
pub enum SessionViewError {
    /// The host failed to render a requested row.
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
    Transcript(#[source] Box<forge_transcript::TranscriptError>),
    #[error("{0}")]
    Exchange(#[source] Box<forge_exchange::ExchangeError>),
    #[error("{0}")]
    Projection(#[from] crate::TranscriptProjectionFailure),
    /// Source syntax could not be analyzed for excerpt context.
    #[error("{0}")]
    Syntax(#[from] forge_syntax::syntax::SyntaxError),
    /// Excerpt source bytes could not be validated.
    #[error("{0}")]
    Source(#[from] forge_syntax::source::SourceError),
}

/// Use the boundary error unless the operation has a narrower failure contract.
pub type Result<T, E = SessionViewError> = std::result::Result<T, E>;

impl SessionViewError {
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

impl From<forge_transcript::TranscriptError> for SessionViewError {
    fn from(source: forge_transcript::TranscriptError) -> Self {
        Self::Transcript(Box::new(source))
    }
}

impl From<forge_exchange::ExchangeError> for SessionViewError {
    fn from(source: forge_exchange::ExchangeError) -> Self {
        Self::Exchange(Box::new(source))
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

impl<T, E: Into<SessionViewError>> Context<T> for Result<T, E> {
    fn with_context<M: Into<String>>(self, message: impl FnOnce() -> M) -> Result<T> {
        self.map_err(|error| error.into().context(message()))
    }
}

impl<T> Context<T> for Option<T> {
    fn with_context<M: Into<String>>(self, message: impl FnOnce() -> M) -> Result<T> {
        self.ok_or_else(|| SessionViewError::Rejected(message().into()))
    }
}

macro_rules! bail {
    ($message:literal $($args:tt)*) => {
        return Err($crate::error::SessionViewError::Rejected(format!($message $($args)*)))
    };
    ($error:expr $(,)?) => {
        return Err($crate::error::SessionViewError::from($error))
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
