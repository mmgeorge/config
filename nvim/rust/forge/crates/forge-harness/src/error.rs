//! Failures at the Harness orchestration boundary.

/// Parser diagnostics may include the native server configuration and credentials.
#[derive(thiserror::Error)]
pub enum NativeMcpError {
    #[error("native MCP TOML is invalid at byte range {:?}", .0.span())]
    Toml(#[source] toml::de::Error),
    #[error("native MCP source must be JSON or TOML")]
    Json(#[source] serde_json::Error),
}

impl std::fmt::Debug for NativeMcpError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        std::fmt::Display::fmt(self, formatter)
    }
}

/// Preserve the failure type while adding operation details for diagnostics.
#[derive(Debug, thiserror::Error)]
pub enum HarnessError {
    /// Preserve errors crossing a component boundary without exposing the owning type.
    External(#[source] Box<dyn std::error::Error + Send + Sync>),
    ChannelClosed,
    ProviderIdentity(#[from] forge_provider_api::IdentityError),
    ProviderId(#[from] forge_provider_api::ProviderIdError),
    TurnResult(#[from] forge_provider_api::TurnResultError),
    UsageReport(#[from] forge_provider_api::UsageReportError),
    SourceVersion(#[from] forge_syntax::source::SourceError),
    Pool(#[from] forge_syntax::workers::PoolError),
    /// HEAD or the active branch changed while collecting generation inputs.
    ComparisonChanged,
    /// Effective checks changed after the planner sealed its submission.
    PlanChecksChanged,
    /// A child completed but its provider could not confirm collection.
    ChildShutdownUnconfirmed,
    /// The operation rejected its input or current state.
    Rejected(String),
    /// The protected state cannot be used after its owner panicked.
    Poisoned(&'static str),
    /// Keep the original recovery decision and every independent later failure.
    Combined {
        source: Box<Self>,
        secondary: Vec<Self>,
    },
    SyntaxError(#[from] forge_syntax::syntax::SyntaxError),
    CheckpointFailure(#[from] forge_checkpoint::CheckpointFailure),
    Settlement(#[source] Box<crate::provider::session_execution::SettlementError>),
    ExecutionRegistry(#[source] Box<crate::provider::session_execution::RegistryError>),
    /// The operation failed with a more specific cause.
    Classified {
        classification: Box<Self>,
        source: Box<Self>,
    },
    Context {
        message: String,
        source: Box<Self>,
    },
    Io(#[from] std::io::Error),
    Json(#[from] serde_json::Error),
    Sqlite(#[from] rusqlite::Error),
    Database(#[from] forge_harness_storage::database::DatabaseError),
    Join(#[from] tokio::task::JoinError),
    Elapsed(#[from] tokio::time::error::Elapsed),
    Yaml(#[from] serde_yaml_ng::Error),
    Toml(#[from] toml::de::Error),
    Utf8(#[from] std::str::Utf8Error),
    FromUtf8(#[from] std::string::FromUtf8Error),
    ParseInt(#[from] std::num::ParseIntError),
    TryFromInt(#[from] std::num::TryFromIntError),
    Uuid(#[from] uuid::Error),
    Receive(#[from] tokio::sync::oneshot::error::RecvError),
    ProviderError(#[source] Box<forge_provider_api::error::ProviderError>),
    TurnCancelled(#[from] forge_provider_api::error::TurnCancelled),
    SessionLeaseConflict(#[from] crate::session::SessionLeaseConflict),
    TranscriptProjectionFailure(#[from] crate::buffer::TranscriptProjectionFailure),
    StaleTask(#[from] crate::task::StaleTask),
    ResolutionTimeout(#[from] forge_plan::resolution_deadline::ResolutionTimeout),
    RequestNotAdmitted(#[from] crate::broker::RequestNotAdmitted),
    PromptRefused(#[from] crate::broker::PromptRefused),
    SessionNotFound(#[from] crate::broker::SessionNotFound),
    TurnRetracted(#[from] crate::broker::TurnRetracted),
    CompactionEvidenceError(#[from] crate::broker::compaction::CompactionEvidenceError),
    ToolTimeout(#[source] Box<crate::provider::tool_timeout::ToolTimeout>),
    SessionOwnerUnavailable(#[from] crate::session::SessionOwnerUnavailable),
    ExistingCompactionOwner(#[from] crate::storage::ExistingCompactionOwner),
    ProviderLifecycleFailure(
        #[source] Box<crate::exchange::provider_lifecycle::ProviderLifecycleFailure>,
    ),
    RepositoryAccessError(#[source] Box<crate::workspace_lock::RepositoryAccessError>),
    WorkingDocumentChanged(#[from] crate::plan::WorkingDocumentChanged),
    StorageError(#[source] Box<forge_harness_storage::StorageError>),
    CommandFailure(#[source] Box<crate::exchange::command::CommandFailure>),
    ConfigurationRejection(#[from] crate::exchange::command::ConfigurationRejection),
    TaskCommandFailure(#[source] Box<crate::exchange::command::TaskCommandFailure>),
    CommandJournalError(#[source] Box<crate::exchange::journal::CommandJournalError>),
    InputRejection(#[source] Box<crate::input::InputRejection>),
    CommandAnalysisError(#[from] forge_provider_api::permissions::CommandAnalysisError),
    PermissionPattern(#[from] forge_shell::command::CommandTokenError),
    LspTarget(#[from] forge_tools::lsp::request::TargetError),
    PermissionPath(#[from] forge_permissions::directory::ResolvePathError),
    PermissionDocument(#[from] forge_permissions::document::PermissionDocumentError),
    NativeMcp(#[from] NativeMcpError),
    ObservationFailure(#[source] Box<forge_provider_api::lifecycle::ObservationFailure>),
    RuntimeVersionError(#[source] Box<forge_provider_api::version::RuntimeVersionError>),
    UnsupportedCapability(#[from] forge_provider_api::capability::UnsupportedCapability),
    RetryableFailure(#[source] Box<forge_provider_api::retry::RetryableFailure>),
    EventDeliveryError(#[from] forge_provider_api::events::EventDeliveryError),
    ThreadOwnerError(#[from] forge_thread_identity::ThreadOwnerError),
    HistoryWriteFailure(#[from] crate::storage::writer::HistoryWriteFailure),
    DescendantUnsettled(#[from] crate::storage::DescendantUnsettled),
    TraceError(#[source] Box<forge_trace::TraceError>),
    ContractError(#[from] forge_buffer::ContractError),
    InputTimeoutError(#[from] crate::session::InputTimeoutError),
    GitError(#[source] Box<forge_git::GitError>),
    ReadAdmission(#[from] forge_git::read_pool::ReadAdmissionError),
    CheckpointError(#[source] Box<forge_checkpoint::CheckpointError>),
    ExchangeError(#[source] Box<forge_exchange::ExchangeError>),
    CheckError(#[source] Box<forge_checks::CheckError>),
    PlanError(#[source] Box<forge_plan::PlanError>),
    PlanReviewError(#[source] Box<forge_plan_review::PlanReviewError>),
    SessionViewError(#[source] Box<forge_session_view::SessionViewError>),
    TranscriptError(#[source] Box<forge_transcript::TranscriptError>),
    ForegroundFailureContext(#[source] Box<crate::broker::ForegroundFailureContext>),
    CheckFailure(#[from] crate::checks::failure::CheckFailure),
    CommandTimeout(#[from] crate::checks::CommandTimeout),
    TuiTestDisabled(#[from] crate::provider::approval::TuiTestDisabled),
}

impl std::fmt::Display for HarnessError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        if formatter.alternate() {
            return formatter.write_str(&self.diagnostic().0);
        }
        match self {
            Self::ComparisonChanged => formatter.write_str("repository changed during commit comparison"),
            Self::PlanChecksChanged => formatter.write_str(
                "Configured checks changed during planning submission. Submit the current draft again.",
            ),
            Self::External(error) => std::fmt::Display::fmt(error, formatter),
            Self::ChannelClosed => formatter.write_str("channel closed"),
            Self::ChildShutdownUnconfirmed => formatter.write_str("Child provider shutdown failed"),
            Self::Rejected(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::Poisoned(message) => formatter.write_str(message),
            Self::Combined { source, secondary } => {
                write!(formatter, "{source:#}")?;
                for error in secondary {
                    write!(formatter, "\n{error:#}")?;
                }
                Ok(())
            }
            Self::ProviderIdentity(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::ProviderId(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::TurnResult(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::UsageReport(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::SourceVersion(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::Pool(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::SyntaxError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::CheckpointFailure(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::Settlement(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::ExecutionRegistry(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::Classified { classification, .. } => std::fmt::Display::fmt(classification, formatter),
            Self::Context { message, .. } => formatter.write_str(message),
            Self::Io(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::Json(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::Sqlite(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::Database(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::Join(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::Elapsed(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::Yaml(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::Toml(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::Utf8(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::FromUtf8(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::ParseInt(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::TryFromInt(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::Uuid(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::Receive(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::ProviderError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::TurnCancelled(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::SessionLeaseConflict(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::TranscriptProjectionFailure(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::StaleTask(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::ResolutionTimeout(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::RequestNotAdmitted(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::PromptRefused(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::SessionNotFound(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::TurnRetracted(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::CompactionEvidenceError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::ToolTimeout(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::SessionOwnerUnavailable(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::ExistingCompactionOwner(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::ProviderLifecycleFailure(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::RepositoryAccessError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::WorkingDocumentChanged(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::StorageError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::CommandFailure(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::ConfigurationRejection(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::TaskCommandFailure(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::CommandJournalError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::InputRejection(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::CommandAnalysisError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::PermissionPattern(cause) => write!(formatter, "invalid command permission pattern: {cause}"),
            Self::LspTarget(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::PermissionPath(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::PermissionDocument(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::NativeMcp(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::ObservationFailure(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::RuntimeVersionError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::UnsupportedCapability(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::RetryableFailure(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::EventDeliveryError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::ThreadOwnerError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::HistoryWriteFailure(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::DescendantUnsettled(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::TraceError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::ContractError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::InputTimeoutError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::GitError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::ReadAdmission(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::CheckpointError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::ExchangeError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::CheckError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::PlanError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::PlanReviewError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::SessionViewError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::TranscriptError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::ForegroundFailureContext(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::CheckFailure(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::CommandTimeout(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::TuiTestDisabled(cause) => std::fmt::Display::fmt(cause, formatter),
        }
    }
}

impl From<crate::provider::session_execution::SettlementError> for HarnessError {
    fn from(source: crate::provider::session_execution::SettlementError) -> Self {
        Self::Settlement(Box::new(source))
    }
}

impl From<crate::provider::session_execution::RegistryError> for HarnessError {
    fn from(source: crate::provider::session_execution::RegistryError) -> Self {
        Self::ExecutionRegistry(Box::new(source))
    }
}

// A failed send returns the undelivered command, which may own live resources.
impl<T> From<tokio::sync::mpsc::error::SendError<T>> for HarnessError {
    fn from(_: tokio::sync::mpsc::error::SendError<T>) -> Self {
        Self::ChannelClosed
    }
}

macro_rules! external_sources {
    ($($source:ty),+ $(,)?) => {
        $(impl From<$source> for HarnessError {
            fn from(error: $source) -> Self {
                Self::External(Box::new(error))
            }
        })+
    };
}

external_sources!(
    tokio::sync::mpsc::error::TryRecvError,
    tokio::sync::oneshot::error::TryRecvError,
    forge_provider_api::session::BindingIdError,
    crate::command::ExecutionClosed,
    crate::plan::question_answer::PlanQuestionAnswerError,
    forge_provider_api::CheckpointIdError,
    forge_provider_api::access::AccessPolicyError,
    forge_provider_api::model::AccessCapabilityError,
    forge_provider_api::McpToolNameError,
    forge_provider_api::ProviderSessionIdError,
    forge_exchange::approval::ApprovalChoiceError,
    forge_exchange::input::InputMessageError,
    std::env::VarError,
    std::path::StripPrefixError,
    std::array::TryFromSliceError,
    crate::input::InputAuthorityError,
    crate::exchange::command::SettingsPatchError,
    crate::question::QuestionCreationReplayError,
    crate::question::QuestionWaitError,
    tokio::sync::watch::error::RecvError,
    tokio::sync::AcquireError,
    tokio::sync::TryAcquireError,
    tokio::sync::TryLockError,
    std::fs::TryLockError,
    std::time::SystemTimeError,
    serde::de::value::Error,
    hex::FromHexError,
    forge_provider_api::service_tier::ServiceTierError,
    forge_provider_api::registry::ProviderResolutionError,
    forge_provider_api::agent::AgentIdError,
    forge_provider_api::control::InvalidToolCallId,
    forge_provider_api::diagnostic::SanitizedMessageError,
    forge_provider_api::testing::TestHoldIdError,
    forge_provider_api::lifecycle::LifecycleError,
    forge_exchange::input::EmptyIdentity,
    forge_exchange::checks::CheckOwnerFailure<HarnessError>,
    forge_checks::adapter::AdapterError,
    forge_diff::engine::EngineError,
    forge_diff::patch::PatchParseError,
    forge_diff_view::code::CodeDecorationError,
    forge_diff_view::saved_projection::SavedDiffProjectionError,
    forge_tools::lsp::request::WorkspaceSelectionError,
    forge_tools::ArgumentError,
    crate::tools::ToolError,
    crate::provider::session_execution::CleanupError,
    crate::provider::session_execution::RetainedCleanupFailure,
    crate::settings::ModelSelectionError,
    crate::agent::ObservedAgentError,
);

impl From<crate::workspace_lock::RepositoryAccessError> for HarnessError {
    fn from(source: crate::workspace_lock::RepositoryAccessError) -> Self {
        Self::RepositoryAccessError(Box::new(source))
    }
}

impl From<HarnessError> for forge_exchange::ExchangeError {
    fn from(source: HarnessError) -> Self {
        Self::Callback(Box::new(source))
    }
}

impl From<HarnessError> for forge_plan_review::PlanReviewError {
    fn from(source: HarnessError) -> Self {
        Self::Callback(Box::new(source))
    }
}

impl From<HarnessError> for forge_transcript::TranscriptError {
    fn from(source: HarnessError) -> Self {
        Self::Callback(Box::new(source))
    }
}

// Preserve callback classifications on the round trip through the writer.
impl From<HarnessError> for forge_harness_storage::StorageError {
    fn from(error: HarnessError) -> Self {
        match error {
            HarnessError::StorageError(error) => *error,
            other => Self::Owner(Box::new(other)),
        }
    }
}

impl From<forge_harness_storage::StorageError> for HarnessError {
    fn from(source: forge_harness_storage::StorageError) -> Self {
        use forge_harness_storage::StorageError;
        match source {
            StorageError::Owner(source) => match source.downcast::<Self>() {
                Ok(error) => *error,
                Err(source) => Self::StorageError(Box::new(StorageError::Owner(source))),
            },
            other => Self::StorageError(Box::new(other)),
        }
    }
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
        match source {
            forge_exchange::ExchangeError::Callback(error) => match error.downcast::<Self>() {
                Ok(error) => *error,
                Err(error) => Self::External(error),
            },
            other => Self::ExchangeError(Box::new(other)),
        }
    }
}

impl From<forge_checks::CheckError> for HarnessError {
    fn from(source: forge_checks::CheckError) -> Self {
        Self::CheckError(Box::new(source))
    }
}

impl From<forge_plan::PlanError> for HarnessError {
    fn from(source: forge_plan::PlanError) -> Self {
        match source {
            forge_plan::PlanError::Timeout(timeout) => Self::ResolutionTimeout(timeout),
            error => Self::PlanError(Box::new(error)),
        }
    }
}

impl From<forge_plan_review::PlanReviewError> for HarnessError {
    fn from(source: forge_plan_review::PlanReviewError) -> Self {
        match source {
            forge_plan_review::PlanReviewError::Callback(error) => match error.downcast::<Self>() {
                Ok(error) => *error,
                Err(error) => Self::External(error),
            },
            other => Self::PlanReviewError(Box::new(other)),
        }
    }
}

impl From<forge_session_view::SessionViewError> for HarnessError {
    fn from(source: forge_session_view::SessionViewError) -> Self {
        Self::SessionViewError(Box::new(source))
    }
}

impl From<forge_transcript::TranscriptError> for HarnessError {
    fn from(source: forge_transcript::TranscriptError) -> Self {
        match source {
            forge_transcript::TranscriptError::Callback(error) => match error.downcast::<Self>() {
                Ok(error) => *error,
                Err(error) => Self::External(error),
            },
            other => Self::TranscriptError(Box::new(other)),
        }
    }
}

impl From<crate::broker::ForegroundFailureContext> for HarnessError {
    fn from(source: crate::broker::ForegroundFailureContext) -> Self {
        Self::ForegroundFailureContext(Box::new(source))
    }
}

/// Use the boundary error unless the operation has a narrower failure contract.
pub type Result<T, E = HarnessError> = std::result::Result<T, E>;

impl From<crate::provider::tool_timeout::ToolTimeout> for HarnessError {
    fn from(error: crate::provider::tool_timeout::ToolTimeout) -> Self {
        Self::ToolTimeout(Box::new(error))
    }
}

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
    /// Report all completed operations in order, keeping the first failure primary.
    pub(crate) fn collect_failures(results: impl IntoIterator<Item = Result<()>>) -> Result<()> {
        results
            .into_iter()
            .filter_map(Result::err)
            .reduce(Self::with_secondary)
            .map_or(Ok(()), Err)
    }

    /// Attach diagnostic context without changing the recovery decision.
    pub fn context(self, message: impl Into<HarnessError>) -> Self {
        let source = Box::new(self);
        match message.into() {
            Self::Rejected(message) => Self::Context { message, source },
            classification => Self::Classified {
                classification: Box::new(classification),
                source,
            },
        }
    }

    /// Append an independent failure without changing the original classification.
    pub fn with_secondary(self, secondary: impl Into<Self>) -> Self {
        let additional = secondary.into();
        match self {
            Self::Combined {
                source,
                mut secondary,
            } => {
                secondary.push(additional);
                Self::Combined { source, secondary }
            }
            primary => Self::Combined {
                source: Box::new(primary),
                secondary: vec![additional],
            },
        }
    }

    /// Retain a cleanup fault when recovering from a failed operation.
    pub(crate) fn after_cleanup<E: Into<Self>>(self, cleanup: Result<(), E>) -> Self {
        match cleanup {
            Ok(()) => self,
            Err(error) => self.with_secondary(error.into().context("cleanup failed")),
        }
    }

    /// Get the classified failure beneath operation descriptions.
    pub fn kind(&self) -> &Self {
        let mut failure = self;
        while let Self::Context { source, .. } | Self::Combined { source, .. } = failure {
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

    /// Render safe causes once and report whether a provider diagnostic supplied the last cause.
    pub(crate) fn diagnostic(&self) -> (String, bool) {
        Self::render_diagnostic(self)
    }

    /// Render the public chain, stopping before private adapter evidence.
    pub(crate) fn render_diagnostic(error: &(dyn std::error::Error + 'static)) -> (String, bool) {
        use crate::exchange::provider_lifecycle::ProviderLifecycleFailure;
        use forge_provider_api::ProviderError;

        let mut message = String::new();
        for cause in std::iter::successors(Some(error), |cause| cause.source()) {
            // A boxed source can appear as the box itself in the standard error chain.
            // Inspect its owner before following a provider's private source.
            let harness = cause
                .downcast_ref::<Self>()
                .or_else(|| cause.downcast_ref::<Box<Self>>().map(Box::as_ref));
            let detail = cause.to_string();
            if !detail.is_empty()
                && message != detail
                && !message
                    .strip_suffix(&detail)
                    .is_some_and(|prefix| prefix.ends_with(": "))
            {
                if !message.is_empty() {
                    message.push_str(": ");
                }
                message.push_str(&detail);
            }

            if let Some(Self::Combined { source, .. }) = harness {
                return (message, source.diagnostic().1);
            }
            // Stop before private parser input and provider payloads.
            if cause.is::<NativeMcpError>() {
                return (message, false);
            }
            if matches!(
                harness,
                Some(
                    Self::ProviderError(_)
                        | Self::ObservationFailure(_)
                        | Self::ForegroundFailureContext(_)
                )
            ) || cause.is::<ProviderError>()
                || cause.is::<Box<ProviderError>>()
                || cause.is::<Box<forge_provider_api::lifecycle::ObservationFailure>>()
                || cause.is::<forge_provider_api::lifecycle::ObservationFailure>()
                || cause.is::<forge_provider_api::events::EventDeliveryError>()
                || cause.is::<crate::broker::ForegroundFailureContext>()
                || matches!(
                    cause.downcast_ref::<ProviderLifecycleFailure>(),
                    Some(ProviderLifecycleFailure::Provider(_))
                )
            {
                return (message, true);
            }
        }
        (message, false)
    }

    /// Visit diagnostic sources in order from the failed operation to its cause.
    pub fn chain(&self) -> impl Iterator<Item = &(dyn std::error::Error + 'static)> {
        std::iter::successors(Some(self as &(dyn std::error::Error + 'static)), |error| {
            error.source()
        })
    }
}

impl From<forge_permissions::matcher::PermissionEvaluationError> for HarnessError {
    fn from(error: forge_permissions::matcher::PermissionEvaluationError) -> Self {
        use forge_permissions::matcher::PermissionEvaluationError;
        match error {
            PermissionEvaluationError::Command(error) => error.into(),
            PermissionEvaluationError::Pattern(error) => error.into(),
            PermissionEvaluationError::Path(error) => error.into(),
        }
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
    fn context(self, message: impl Into<HarnessError>) -> Result<T>
    where
        Self: Sized,
    {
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
