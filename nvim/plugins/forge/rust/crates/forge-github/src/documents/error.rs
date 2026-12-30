/// Reports a failure while preparing, editing, or recovering an issue or
/// review.
#[derive(Debug, thiserror::Error)]
pub enum GithubViewError {
  /// Reports the operation where the cause arose.
  #[error("{message}: {source}")]
  Context {
    message: String,
    #[source]
    source: Box<Self>,
  },
  /// Reports a rejected document state or input.
  #[error("{0}")]
  Invalid(String),
  /// Reports a buffer contract failure.
  #[error(transparent)]
  Buffer(#[from] forge_buffer::ContractError),
  /// Reports an edit-state failure.
  #[error(transparent)]
  Edit(#[from] forge_buffer::edit::EditError),
  /// Reports a failure in the underlying GitHub service.
  #[error(transparent)]
  Github(#[from] crate::error::GithubError),
  /// Reports a failure while inspecting the checkout.
  #[error(transparent)]
  Git(#[from] forge_git::GitError),
  /// Reports failure to acquire an available document permit.
  #[error(transparent)]
  Admission(#[from] tokio::sync::TryAcquireError),
  /// Reports a worker that ended without delivering its result.
  #[error(transparent)]
  WorkerReply(#[from] tokio::sync::oneshot::error::RecvError),
  /// Reports a classified failure returned by a GitHub remote.
  #[error(transparent)]
  Remote(#[from] crate::remote::RemoteError),
  /// The project field still has its original value.
  #[error("Original project state still present")]
  ProjectChangeUnchanged,
  /// The project state differs from the captured edit baseline.
  #[error("GitHub project state changed")]
  ProjectChangeConflict,
  /// Applying the change failed before the remote write began.
  #[error(transparent)]
  ProjectChangeNotStarted(Box<crate::error::GithubError>),
  /// Encoding an issue synchronization update failed.
  #[error(transparent)]
  ProgressEncode(serde_json::Error),
  /// Sending an issue synchronization update failed.
  #[error(transparent)]
  ProgressSend(std::io::Error),
  /// Reports failure to enter a Tokio runtime.
  #[error(transparent)]
  Runtime(#[from] tokio::runtime::TryCurrentError),
  /// Reports an integer conversion failure.
  #[error(transparent)]
  IntegerRange(#[from] std::num::TryFromIntError),
  /// Reports invalid source representation or identity.
  #[error(transparent)]
  Source(#[from] forge_syntax::source::SourceError),
  /// Reports a filesystem failure.
  #[error(transparent)]
  Io(#[from] std::io::Error),
  /// Reports a JSON encoding or decoding failure.
  #[error(transparent)]
  Json(#[from] serde_json::Error),
  /// Reports a syntax analysis failure with its classified reason.
  #[error("PR description syntax analysis failed: {0:?}")]
  SyntaxAnalysis(forge_syntax::syntax::SyntaxError),
  /// Reports a diff control rejected by the document.
  #[error("review diff control failed: {0:?}")]
  DiffControl(forge_diff_view::view::DiffViewError),
  /// Reports a source comparison failure while preparing a review file.
  #[error("review diff analysis failed: {0}")]
  DiffAnalysis(#[source] forge_diff::engine::EngineError),
  /// Reports a failed background operation.
  #[error(transparent)]
  Join(#[from] tokio::task::JoinError),
  /// Retain all worker failures when a document service shuts down.
  #[error(
    "{unfinished} unfinished document jobs, worker failed: {source}{details}",
    details = additional.iter().map(|error| format!(", {error}")).collect::<String>()
  )]
  Shutdown {
    unfinished: usize,
    #[source]
    source: std::sync::Arc<tokio::task::JoinError>,
    additional: Vec<std::sync::Arc<tokio::task::JoinError>>,
  },
  /// Reports that analysis work stopped at cancellation or its deadline.
  #[error("GitHub document analysis stopped: {0:?}")]
  AnalysisStopped(forge_syntax::workers::WorkStop),
  /// Reports that review analysis could not enter the syntax worker pool.
  #[error("GitHub document analysis admission failed: {0}")]
  AnalysisAdmission(#[from] forge_syntax::workers::PoolError),
  /// Reports a UTF-8 decoding failure.
  #[error(transparent)]
  Utf8(#[from] std::str::Utf8Error),
}

impl From<String> for GithubViewError {
  fn from(message: String) -> Self {
    Self::Invalid(message)
  }
}
impl From<&str> for GithubViewError {
  fn from(message: &str) -> Self {
    Self::Invalid(message.to_owned())
  }
}
impl GithubViewError {
  fn context(self, message: impl Into<String>) -> Self {
    Self::Context {
      message: message.into(),
      source: Box::new(self),
    }
  }
}

/// Result type for GitHub document operations.
pub(crate) type Result<T, E = GithubViewError> = std::result::Result<T, E>;

impl From<GithubViewError> for crate::error::GithubError {
  fn from(error: GithubViewError) -> Self {
    Self::Document(Box::new(error))
  }
}

/// Add context while retaining the concrete error.
pub(crate) trait Context<T> {
  /// Describe a failed operation.
  fn context(self, message: impl Into<String>) -> Result<T>;
  /// Build context only when the operation fails.
  fn with_context<M: Into<String>>(self, message: impl FnOnce() -> M) -> Result<T>;
}
impl<T, E: Into<GithubViewError>> Context<T> for Result<T, E> {
  fn context(self, message: impl Into<String>) -> Result<T> {
    self.map_err(|error| error.into().context(message))
  }

  fn with_context<M: Into<String>>(self, message: impl FnOnce() -> M) -> Result<T> {
    self.map_err(|error| error.into().context(message()))
  }
}
impl<T> Context<T> for Option<T> {
  fn context(self, message: impl Into<String>) -> Result<T> {
    self.ok_or_else(|| GithubViewError::Invalid(message.into()))
  }

  fn with_context<M: Into<String>>(self, message: impl FnOnce() -> M) -> Result<T> {
    self.ok_or_else(|| GithubViewError::Invalid(message().into()))
  }
}

macro_rules! bail {
    ($message:literal $($args:tt)*) => {
        return Err($crate::documents::error::GithubViewError::Invalid(format!($message $($args)*)))
    };
    ($error:expr $(,)?) => { return Err($crate::documents::error::GithubViewError::from($error)) };
}
macro_rules! ensure {
    ($condition:expr, $($reason:tt)+) => {
        if !$condition { $crate::documents::error::bail!($($reason)+) }
    };
}
pub(crate) use {bail, ensure};
