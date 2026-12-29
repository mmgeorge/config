//! Failures at the forge-source-view boundary.

/// Preserve the failure type while adding operation details for diagnostics.
#[derive(Debug, thiserror::Error)]
pub enum SourceViewError {
  #[error("{0}")]
  SavedDiff(#[from] forge_diff_view::saved_diff::SavedDiffViewError),
  /// The operation rejected its input or current state.
  #[error("{0}")]
  Rejected(String),
  /// The operation failed with a more specific cause.
  #[error("{message}")]
  Context { message: String, source: Box<Self> },
  #[error("{0}")]
  Io(#[from] std::io::Error),
  #[error("{0}")]
  Contract(#[from] forge_buffer::ContractError),
  /// A source preparation worker ended without a result.
  #[error("{0}")]
  Receive(#[from] tokio::sync::oneshot::error::RecvError),
  #[error("source preparation task failed")]
  Join(#[from] tokio::task::JoinError),
  /// The requested text could not be represented as source.
  #[error("{0}")]
  InvalidSource(#[from] forge_syntax::source::SourceError),
  /// An editor-supplied repository path could not be decoded.
  #[error("source path is not valid base64: {0}")]
  InvalidEncodedPath(#[from] base64::DecodeError),
  #[error("{0}")]
  Git(#[source] Box<forge_git::GitError>),
}

/// Use the boundary error unless the operation has a narrower failure contract.
pub(crate) type Result<T, E = SourceViewError> = std::result::Result<T, E>;

impl SourceViewError {
  /// Attach diagnostic context without changing the recovery decision.
  fn context(self, message: impl Into<String>) -> Self {
    Self::Context {
      message: message.into(),
      source: Box::new(self),
    }
  }
}

impl From<forge_git::GitError> for SourceViewError {
  fn from(source: forge_git::GitError) -> Self {
    Self::Git(Box::new(source))
  }
}

/// Record the operation that failed or the required value that was absent.
pub(crate) trait Context<T> {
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

impl<T, E: Into<SourceViewError>> Context<T> for Result<T, E> {
  fn with_context<M: Into<String>>(self, message: impl FnOnce() -> M) -> Result<T> {
    self.map_err(|error| error.into().context(message()))
  }
}

impl<T> Context<T> for Option<T> {
  fn with_context<M: Into<String>>(self, message: impl FnOnce() -> M) -> Result<T> {
    self.ok_or_else(|| SourceViewError::Rejected(message().into()))
  }
}

macro_rules! rejected {
    ($($args:tt)*) => { $crate::error::SourceViewError::Rejected(format!($($args)*)) };
}

macro_rules! bail {
    ($message:literal $($args:tt)*) => {
        return Err($crate::error::SourceViewError::Rejected(format!($message $($args)*)))
    };
    ($error:expr $(,)?) => {
        return Err($crate::error::SourceViewError::from($error))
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
