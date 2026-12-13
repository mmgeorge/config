//! Failures at the Harness orchestration boundary.

/// Preserve the failure type while adding operation details for diagnostics.
#[derive(Debug, thiserror::Error)]
pub enum HarnessError {
    /// HEAD or the active branch changed while collecting generation inputs.
    #[error("repository changed during commit comparison")]
    ComparisonChanged,
    /// The operation rejected its input or current state.
    #[error("{0}")]
    Rejected(String),
    /// The operation failed with a more specific cause.
    #[error("{classification}")]
    Classified {
        classification: Box<Self>,
        source: Box<Self>,
    },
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
    Sqlite(#[from] rusqlite::Error),
    #[error("{0}")]
    Join(#[from] tokio::task::JoinError),
    #[error("{0}")]
    Elapsed(#[from] tokio::time::error::Elapsed),
    #[error("{0}")]
    Yaml(#[from] serde_yaml_ng::Error),
    #[error("{0}")]
    Toml(#[from] toml::de::Error),
    #[error("{0}")]
    Utf8(#[from] std::str::Utf8Error),
    #[error("{0}")]
    FromUtf8(#[from] std::string::FromUtf8Error),
    #[error("{0}")]
    ParseInt(#[from] std::num::ParseIntError),
    #[error("{0}")]
    TryFromInt(#[from] std::num::TryFromIntError),
    #[error("{0}")]
    Uuid(#[from] uuid::Error),
    #[error("{0}")]
    Receive(#[from] tokio::sync::oneshot::error::RecvError),
    #[error("{0}")]
    ProviderError(#[source] Box<forge_provider_api::error::ProviderError>),
    #[error("{0}")]
    TurnCancelled(#[from] forge_provider_api::error::TurnCancelled),
    #[error("{0}")]
    SessionLeaseConflict(#[from] crate::session::SessionLeaseConflict),
    #[error("{0}")]
    TranscriptProjectionFailure(#[from] crate::buffer::TranscriptProjectionFailure),
    #[error("{0}")]
    StaleTask(#[from] crate::task::StaleTask),
    #[error("{0}")]
    ResolutionTimeout(#[from] forge_plan::resolution_deadline::ResolutionTimeout),
    #[error("{0}")]
    RequestNotAdmitted(#[from] crate::broker::RequestNotAdmitted),
    #[error("{0}")]
    PromptRefused(#[from] crate::broker::PromptRefused),
    #[error("{0}")]
    SessionNotFound(#[from] crate::broker::SessionNotFound),
    #[error("{0}")]
    TurnRetracted(#[from] crate::broker::TurnRetracted),
    #[error("{0}")]
    CompactionEvidenceError(#[from] crate::broker::compaction::CompactionEvidenceError),
    #[error("{0}")]
    ToolTimeout(#[from] crate::provider::tool_timeout::ToolTimeout),
    #[error("{0}")]
    SessionOwnerUnavailable(#[from] crate::session::SessionOwnerUnavailable),
    #[error("{0}")]
    ExistingCompactionOwner(#[from] crate::storage::ExistingCompactionOwner),
    #[error("{0}")]
    ProviderLifecycleFailure(#[source] Box<crate::exchange::provider_lifecycle::ProviderLifecycleFailure>),
    #[error("{0}")]
    RepositoryAccessError(#[from] crate::workspace_lock::RepositoryAccessError),
    #[error("{0}")]
    WorkingDocumentChanged(#[from] crate::plan::WorkingDocumentChanged),
    #[error("{0}")]
    StorageError(#[source] Box<forge_harness_storage::StorageError>),
}

impl From<forge_harness_storage::StorageError> for HarnessError {
    fn from(source: forge_harness_storage::StorageError) -> Self {
        Self::StorageError(Box::new(source))
    }
    #[error("{0}")]
    CommandFailure(#[source] Box<crate::exchange::command::CommandFailure>),
    #[error("{0}")]
    ConfigurationRejection(#[from] crate::exchange::command::ConfigurationRejection),
    #[error("{0}")]
    TaskCommandFailure(#[source] Box<crate::exchange::command::TaskCommandFailure>),
    #[error("{0}")]
    CommandJournalError(#[source] Box<crate::exchange::journal::CommandJournalError>),
    #[error("{0}")]
    InputRejection(#[source] Box<crate::input::InputRejection>),
    #[error("{0}")]
    CommandAnalysisError(#[from] forge_provider_api::permissions::CommandAnalysisError),
    #[error("{0}")]
    ObservationFailure(#[source] Box<forge_provider_api::lifecycle::ObservationFailure>),
    #[error("{0}")]
    RuntimeVersionError(#[source] Box<forge_provider_api::version::RuntimeVersionError>),
    #[error("{0}")]
    UnsupportedCapability(#[from] forge_provider_api::capability::UnsupportedCapability),
    #[error("{0}")]
    RetryableFailure(#[source] Box<forge_provider_api::retry::RetryableFailure>),
    #[error("{0}")]
    EventDeliveryError(#[from] forge_provider_api::events::EventDeliveryError),
    #[error("{0}")]
    ThreadOwnerError(#[from] forge_thread_identity::ThreadOwnerError),
    #[error("{0}")]
    HistoryWriteFailure(#[from] crate::storage::writer::HistoryWriteFailure),
    #[error("{0}")]
    DescendantUnsettled(#[from] crate::storage::DescendantUnsettled),
    #[error("{0}")]
    TraceError(#[source] Box<forge_trace::TraceError>),
    #[error("{0}")]
    ContractError(#[from] forge_buffer::ContractError),
    #[error("{0}")]
    InputTimeoutError(#[from] crate::session::InputTimeoutError),
}

impl From<crate::exchange::command::CommandFailure> for HarnessError {
    fn from(source: crate::exchange::command::CommandFailure) -> Self {
        Self::CommandFailure(Box::new(source))
    }
}

impl From<crate::exchange::command::TaskCommandFailure> for HarnessError {
    fn from(source: crate::exchange::command::TaskCommandFailure) -> Self {
        Self::TaskCommandFailure(Box::new(source))
    }
}

impl From<crate::exchange::journal::CommandJournalError> for HarnessError {
    fn from(source: crate::exchange::journal::CommandJournalError) -> Self {
        Self::CommandJournalError(Box::new(source))
    }
}

impl From<crate::input::InputRejection> for HarnessError {
    fn from(source: crate::input::InputRejection) -> Self {
        Self::InputRejection(Box::new(source))
    }
}

impl From<forge_provider_api::lifecycle::ObservationFailure> for HarnessError {
    fn from(source: forge_provider_api::lifecycle::ObservationFailure) -> Self {
        Self::ObservationFailure(Box::new(source))
    }
}

impl From<forge_provider_api::version::RuntimeVersionError> for HarnessError {
    fn from(source: forge_provider_api::version::RuntimeVersionError) -> Self {
        Self::RuntimeVersionError(Box::new(source))
    }
}

impl From<forge_provider_api::retry::RetryableFailure> for HarnessError {
    fn from(source: forge_provider_api::retry::RetryableFailure) -> Self {
        Self::RetryableFailure(Box::new(source))
    }
}

impl From<forge_trace::TraceError> for HarnessError {
    fn from(source: forge_trace::TraceError) -> Self {
        Self::TraceError(Box::new(source))
    }
    #[error("{0}")]
    GitError(#[source] Box<forge_git::GitError>),
    #[error("{0}")]
    CheckpointError(#[source] Box<forge_checkpoint::CheckpointError>),
    #[error("{0}")]
    ExchangeError(#[source] Box<forge_exchange::ExchangeError>),
    #[error("{0}")]
    CheckError(#[source] Box<forge_checks::CheckError>),
    #[error("{0}")]
    PlanError(#[source] Box<forge_plan::PlanError>),
    #[error("{0}")]
    PlanReviewError(#[source] Box<forge_plan_review::PlanReviewError>),
    #[error("{0}")]
    SessionViewError(#[source] Box<forge_session_view::SessionViewError>),
    #[error("{0}")]
    TranscriptError(#[source] Box<forge_transcript::TranscriptError>),
}

impl From<forge_git::GitError> for HarnessError {
    fn from(source: forge_git::GitError) -> Self {
        Self::GitError(Box::new(source))
    }
}

impl From<forge_checkpoint::CheckpointError> for HarnessError {
    fn from(source: forge_checkpoint::CheckpointError) -> Self {
        Self::CheckpointError(Box::new(source))
    }
}

impl From<forge_exchange::ExchangeError> for HarnessError {
    fn from(source: forge_exchange::ExchangeError) -> Self {
        Self::ExchangeError(Box::new(source))
    }
}

impl From<forge_checks::CheckError> for HarnessError {
    fn from(source: forge_checks::CheckError) -> Self {
        Self::CheckError(Box::new(source))
    }
}

impl From<forge_plan::PlanError> for HarnessError {
    fn from(source: forge_plan::PlanError) -> Self {
        Self::PlanError(Box::new(source))
    }
}

impl From<forge_plan_review::PlanReviewError> for HarnessError {
    fn from(source: forge_plan_review::PlanReviewError) -> Self {
        Self::PlanReviewError(Box::new(source))
    }
}

impl From<forge_session_view::SessionViewError> for HarnessError {
    fn from(source: forge_session_view::SessionViewError) -> Self {
        Self::SessionViewError(Box::new(source))
    }
}

impl From<forge_transcript::TranscriptError> for HarnessError {
    fn from(source: forge_transcript::TranscriptError) -> Self {
        Self::TranscriptError(Box::new(source))
    }
    #[error("{0}")]
    ForegroundFailureContext(#[source] Box<crate::broker::ForegroundFailureContext>),
}

impl From<crate::broker::ForegroundFailureContext> for HarnessError {
    fn from(source: crate::broker::ForegroundFailureContext) -> Self {
        Self::ForegroundFailureContext(Box::new(source))
    }
    #[error("{0}")]
    CheckFailure(#[from] crate::checks::failure::CheckFailure),
    #[error("{0}")]
    CommandTimeout(#[from] crate::checks::CommandTimeout),
    #[error("{0}")]
    TuiTestDisabled(#[from] crate::provider::approval::TuiTestDisabled),
}

/// Use the boundary error unless the operation has a narrower failure contract.
pub type Result<T, E = HarnessError> = std::result::Result<T, E>;

impl From<String> for HarnessError {
    fn from(message: String) -> Self {
        Self::Rejected(message)
    }
}

impl From<&str> for HarnessError {
    fn from(message: &str) -> Self {
        Self::Rejected(message.to_owned())
    }
}

impl HarnessError {
    /// Attach diagnostic context without changing the recovery decision.
    pub fn context(self, message: impl Into<HarnessError>) -> Self {
        let source = Box::new(self);
        match message.into() {
            Self::Rejected(message) => Self::Context { message, source },
            classification => Self::Classified { classification: Box::new(classification), source },
        }
    }

    /// Get the classified failure beneath operation descriptions.
    pub fn kind(&self) -> &Self {
        let mut failure = self;
        while let Self::Context { source, .. } = failure {
            failure = source;
        }
        if let Self::Classified { classification, .. } = failure {
            return classification.kind();
        }
        failure
    }

    /// Take the classified failure when recovery needs its payload.
    pub fn into_kind(mut self) -> Self {
        while let Self::Context { source, .. } = self {
            self = *source;
        }
        if let Self::Classified { classification, .. } = self {
            return classification.into_kind();
        }
        self
    }

    /// Visit diagnostic sources in order from the failed operation to its cause.
    pub fn chain(&self) -> impl Iterator<Item = &(dyn std::error::Error + 'static)> {
        std::iter::successors(Some(self as &(dyn std::error::Error + 'static)), |error| error.source())
    }
}

impl From<forge_provider_api::error::ProviderError> for HarnessError {
    fn from(source: forge_provider_api::error::ProviderError) -> Self {
        Self::ProviderError(Box::new(source))
    }
}

impl From<crate::exchange::provider_lifecycle::ProviderLifecycleFailure> for HarnessError {
    fn from(source: crate::exchange::provider_lifecycle::ProviderLifecycleFailure) -> Self {
        Self::ProviderLifecycleFailure(Box::new(source))
    }
}

/// Record the operation that failed or the required value that was absent.
pub trait Context<T> {
    /// Describe the failed operation.
    fn context(self, message: impl Into<HarnessError>) -> Result<T> where Self: Sized {
        self.with_context(|| message)
    }

    /// Build the description only on failure.
    fn with_context<M: Into<HarnessError>>(self, message: impl FnOnce() -> M) -> Result<T>;
}

impl<T, E: Into<HarnessError>> Context<T> for Result<T, E> {
    fn with_context<M: Into<HarnessError>>(self, message: impl FnOnce() -> M) -> Result<T> {
        self.map_err(|error| error.into().context(message()))
    }
}

impl<T> Context<T> for Option<T> {
    fn with_context<M: Into<HarnessError>>(self, message: impl FnOnce() -> M) -> Result<T> {
        self.ok_or_else(|| message().into())
    }
}

#[macro_export]
macro_rules! bail {
    ($message:literal $($args:tt)*) => {
        return Err($crate::error::HarnessError::Rejected(format!($message $($args)*)))
    };
    ($error:expr $(,)?) => {
        return Err($crate::error::HarnessError::from($error))
    };
}

#[macro_export]
macro_rules! ensure {
    ($condition:expr, $($reason:tt)+) => {
        if !$condition {
            $crate::error::bail!($($reason)+)
        }
    };
}

pub use {bail, ensure};
