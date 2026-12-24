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
    Settlement(#[source] Box<crate::session::provider::threads::SettlementError>),
    /// SQLite confirmed rollback of a failed task progress update.
    TaskProgressRolledBack(#[source] Box<Self>),
    ExecutionRegistry(#[source] Box<crate::session::provider::threads::RegistryError>),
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
    Database(#[from] forge_history::database::DatabaseError),
    Join(#[from] tokio::task::JoinError),
    Elapsed(#[from] tokio::time::error::Elapsed),
    ProviderError(#[source] Box<forge_provider_api::error::ProviderError>),
    TurnCancelledError(#[from] forge_provider_api::error::TurnCancelledError),
    SessionLeaseConflictError(#[from] crate::session::SessionLeaseConflictError),
    StaleTaskError(#[from] crate::session::tasks::StaleTaskError),
    ResolutionTimeoutError(#[from] forge_plan::resolution_deadline::ResolutionTimeoutError),
    RequestAdmissionError(#[from] crate::session::RequestAdmissionError),
    PromptRejectedError(#[from] crate::session::PromptRejectedError),
    SessionNotFoundError(#[from] SessionNotFoundError),
    TurnWithdrawnError(#[from] crate::session::TurnWithdrawnError),
    CompactionEvidenceError(#[from] crate::session::compaction_history::CompactionEvidenceError),
    SessionUnavailableError(#[from] crate::session::SessionUnavailableError),
    CompactionConflictError(#[from] forge_history::compaction::CompactionConflictError),
    ProviderLifecycleError(
        #[source] Box<crate::session::provider_lifecycle::ProviderLifecycleError>,
    ),
    RepositoryAccessError(#[source] Box<crate::workspace_lock::RepositoryAccessError>),
    WorkingDocumentChangedError(#[from] crate::session::planning::WorkingDocumentChangedError),
    StorageError(#[source] Box<forge_history::StorageError>),
    CommandError(#[source] Box<crate::session::command::CommandError>),
    ConfigurationError(#[from] crate::session::command::ConfigurationError),
    TaskCommandError(#[source] Box<crate::session::command::TaskCommandError>),
    CommandRecordError(#[source] Box<crate::session::command_records::CommandRecordError>),
    InputRejectedError(#[source] Box<crate::session::input::InputRejectedError>),
    CommandAnalysisError(#[from] forge_provider_api::permissions::CommandAnalysisError),
    PermissionPattern(#[from] forge_shell::command::CommandTokenError),
    PermissionDocument(#[from] forge_permissions::document::PermissionDocumentError),
    NativeMcp(#[from] NativeMcpError),
    ExecutionError(#[source] Box<forge_provider_api::lifecycle::ExecutionError>),
    RuntimeVersionError(#[source] Box<forge_provider_api::version::RuntimeVersionError>),
    UnsupportedCapabilityError(#[from] forge_provider_api::capability::UnsupportedCapabilityError),
    RetryableError(#[source] Box<forge_provider_api::retry::RetryableError>),
    EventSendError(#[from] forge_provider_api::events::EventSendError),
    ThreadIdentityError(#[from] forge_thread_identity::ThreadIdentityError),
    HistoryWriteError(#[from] forge_history::writer::HistoryWriteError),
    UnsettledChildError(#[from] forge_history::exchange::rollback::UnsettledChildError),
    TraceError(#[source] Box<forge_trace::TraceError>),
    InputTimeoutError(#[from] forge_protocol::timeout::InputTimeoutError),
    GitError(#[source] Box<forge_git::GitError>),
    CheckpointError(#[source] Box<forge_checkpoint::CheckpointError>),
    ExchangeError(#[source] Box<forge_exchange::ExchangeError>),
    CheckError(#[source] Box<forge_checks::CheckError>),
    PlanError(#[source] Box<forge_plan::PlanError>),
    PlanReviewError(#[source] Box<forge_plan_review::PlanReviewError>),
    TranscriptError(#[source] Box<forge_transcript::TranscriptError>),
    TurnExecutionError(#[source] Box<crate::session::TurnExecutionError>),
    TuiTestDisabledError(#[from] crate::session::provider::approval::TuiTestDisabledError),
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
            Self::Settlement(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::TaskProgressRolledBack(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::ExecutionRegistry(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::Classified { classification, .. } => std::fmt::Display::fmt(classification, formatter),
            Self::Context { message, .. } => formatter.write_str(message),
            Self::Io(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::Json(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::Sqlite(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::Database(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::Join(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::Elapsed(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::ProviderError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::TurnCancelledError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::SessionLeaseConflictError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::StaleTaskError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::ResolutionTimeoutError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::RequestAdmissionError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::PromptRejectedError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::SessionNotFoundError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::TurnWithdrawnError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::CompactionEvidenceError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::SessionUnavailableError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::CompactionConflictError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::ProviderLifecycleError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::RepositoryAccessError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::WorkingDocumentChangedError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::StorageError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::CommandError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::ConfigurationError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::TaskCommandError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::CommandRecordError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::InputRejectedError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::CommandAnalysisError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::PermissionPattern(cause) => write!(formatter, "invalid command permission pattern: {cause}"),
            Self::PermissionDocument(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::NativeMcp(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::ExecutionError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::RuntimeVersionError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::UnsupportedCapabilityError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::RetryableError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::EventSendError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::ThreadIdentityError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::HistoryWriteError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::UnsettledChildError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::TraceError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::InputTimeoutError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::GitError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::CheckpointError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::ExchangeError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::CheckError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::PlanError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::PlanReviewError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::TranscriptError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::TurnExecutionError(cause) => std::fmt::Display::fmt(cause, formatter),
            Self::TuiTestDisabledError(cause) => std::fmt::Display::fmt(cause, formatter),
        }
    }
}

impl From<crate::session::provider::threads::SettlementError> for HarnessError {
    fn from(source: crate::session::provider::threads::SettlementError) -> Self {
        Self::Settlement(Box::new(source))
    }
}

impl From<crate::session::provider::threads::RegistryError> for HarnessError {
    fn from(source: crate::session::provider::threads::RegistryError) -> Self {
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
        $(impl From<$source> for $crate::error::HarnessError {
            fn from(error: $source) -> Self {
                Self::External(Box::new(error))
            }
        })+
    };
}
pub(crate) use external_sources;

external_sources!(
    forge_provider_api::IdentityError,
    forge_provider_api::ProviderIdError,
    forge_provider_api::TurnResultError,
    forge_provider_api::UsageReportError,
    forge_syntax::source::SourceError,
    forge_syntax::workers::PoolError,
    forge_syntax::syntax::SyntaxError,
    forge_checkpoint::CheckpointCaptureError,
    serde_yaml_ng::Error,
    toml::de::Error,
    std::str::Utf8Error,
    std::string::FromUtf8Error,
    std::num::ParseIntError,
    std::num::TryFromIntError,
    uuid::Error,
    tokio::sync::oneshot::error::RecvError,
    forge_tools::lsp::request::TargetError,
    forge_permissions::directory::ResolvePathError,
    forge_buffer::ContractError,
    forge_git::read_pool::ReadAdmissionError,
    tokio::sync::mpsc::error::TryRecvError,
    tokio::sync::oneshot::error::TryRecvError,
    forge_provider_api::session::BindingIdError,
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
    forge_provider_api::control::InvalidToolCallIdError,
    forge_provider_api::diagnostic::SanitizedMessageError,
    forge_provider_api::testing::TestHoldIdError,
    forge_provider_api::lifecycle::LifecycleError,
    forge_exchange::input::EmptyIdentityError,
    forge_exchange::checks::CheckRequestError<HarnessError>,
    forge_checks::adapter::AdapterError,
    forge_diff::engine::EngineError,
    forge_diff::patch::PatchParseError,
    forge_diff_view::code::CodeDecorationError,
    forge_diff_view::saved_diff::SavedDiffViewError,
    forge_tools::lsp::request::WorkspaceSelectionError,
    forge_tools::ArgumentError,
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
impl From<HarnessError> for forge_history::StorageError {
    fn from(error: HarnessError) -> Self {
        match error {
            HarnessError::StorageError(error) => *error,
            other => Self::Backend(Box::new(other)),
        }
    }
}

impl From<forge_history::StorageError> for HarnessError {
    fn from(source: forge_history::StorageError) -> Self {
        use forge_history::StorageError;
        match source {
            StorageError::Backend(source) => match source.downcast::<Self>() {
                Ok(error) => *error,
                Err(source) => Self::StorageError(Box::new(StorageError::Backend(source))),
            },
            other => Self::StorageError(Box::new(other)),
        }
    }
}

impl From<crate::session::command::CommandError> for HarnessError {
    fn from(source: crate::session::command::CommandError) -> Self {
        Self::CommandError(Box::new(source))
    }
}

impl From<crate::session::command::TaskCommandError> for HarnessError {
    fn from(source: crate::session::command::TaskCommandError) -> Self {
        Self::TaskCommandError(Box::new(source))
    }
}

impl From<crate::session::command_records::CommandRecordError> for HarnessError {
    fn from(source: crate::session::command_records::CommandRecordError) -> Self {
        Self::CommandRecordError(Box::new(source))
    }
}

impl From<crate::session::input::InputRejectedError> for HarnessError {
    fn from(source: crate::session::input::InputRejectedError) -> Self {
        Self::InputRejectedError(Box::new(source))
    }
}

impl From<forge_provider_api::lifecycle::ExecutionError> for HarnessError {
    fn from(source: forge_provider_api::lifecycle::ExecutionError) -> Self {
        Self::ExecutionError(Box::new(source))
    }
}

impl From<forge_provider_api::version::RuntimeVersionError> for HarnessError {
    fn from(source: forge_provider_api::version::RuntimeVersionError) -> Self {
        Self::RuntimeVersionError(Box::new(source))
    }
}

impl From<forge_provider_api::retry::RetryableError> for HarnessError {
    fn from(source: forge_provider_api::retry::RetryableError) -> Self {
        Self::RetryableError(Box::new(source))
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
            forge_plan::PlanError::Timeout(timeout) => Self::ResolutionTimeoutError(timeout),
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

impl From<forge_transcript::TranscriptError> for HarnessError {
    fn from(source: forge_transcript::TranscriptError) -> Self {
        match source {
            forge_transcript::TranscriptError::Callback(error) => match error.downcast::<Self>() {
                Ok(error) => *error,
                Err(error) => Self::External(error),
            },
            forge_transcript::TranscriptError::Storage(error) => Self::from(*error),
            forge_transcript::TranscriptError::PlanPatch(error) => Self::from(error),
            other => Self::TranscriptError(Box::new(other)),
        }
    }
}

impl From<crate::session::TurnExecutionError> for HarnessError {
    fn from(source: crate::session::TurnExecutionError) -> Self {
        Self::TurnExecutionError(Box::new(source))
    }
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
    /// Render the user-facing failure and explain SQLite lock contention when it prevented the operation.
    pub fn display_message(&self) -> String {
        let (reason, provider) = self.diagnostic();
        if provider {
            return reason;
        }
        let sqlite = match self.kind() {
            Self::Sqlite(error) => Some(error),
            Self::StorageError(error) => storage_sqlite_error(error),
            _ => None,
        };
        match sqlite {
            Some(rusqlite::Error::SqliteFailure(code, _))
                if matches!(
                    code.code,
                    rusqlite::ErrorCode::DatabaseBusy | rusqlite::ErrorCode::DatabaseLocked
                ) =>
            {
                format!(
                    "SQLite contention prevented this operation (configured lock wait: 5 seconds). The operation failed; it was not silently retried. {reason}"
                )
            }
            Some(rusqlite::Error::SqliteFailure(..)) => format!("SQLite storage failure: {reason}"),
            _ => reason,
        }
    }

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
    fn diagnostic(&self) -> (String, bool) {
        Self::render_diagnostic(self)
    }

    /// Render the public chain, stopping before private adapter evidence.
    fn render_diagnostic(error: &(dyn std::error::Error + 'static)) -> (String, bool) {
        use crate::session::provider_lifecycle::ProviderLifecycleError;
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
                        | Self::ExecutionError(_)
                        | Self::TurnExecutionError(_)
                )
            ) || cause.is::<ProviderError>()
                || cause.is::<Box<ProviderError>>()
                || cause.is::<Box<forge_provider_api::lifecycle::ExecutionError>>()
                || cause.is::<forge_provider_api::lifecycle::ExecutionError>()
                || cause.is::<forge_provider_api::events::EventSendError>()
                || cause.is::<crate::session::TurnExecutionError>()
                || matches!(
                    cause.downcast_ref::<ProviderLifecycleError>(),
                    Some(ProviderLifecycleError::Provider(_))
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

/// Render public causes, omitting repeated messages and private provider details.
pub(crate) fn display_error_chain(error: &(dyn std::error::Error + 'static)) -> String {
    HarnessError::render_diagnostic(error).0
}

fn storage_sqlite_error(error: &forge_history::StorageError) -> Option<&rusqlite::Error> {
    match error {
        forge_history::StorageError::Sqlite(error) => Some(error),
        forge_history::StorageError::Context { source, .. } => storage_sqlite_error(source),
        _ => None,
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

impl From<crate::session::provider_lifecycle::ProviderLifecycleError> for HarnessError {
    fn from(source: crate::session::provider_lifecycle::ProviderLifecycleError) -> Self {
        Self::ProviderLifecycleError(Box::new(source))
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

#[derive(Debug)]
/// Rejects a request naming a durable session that does not exist, which no retry can repair.
pub struct SessionNotFoundError {
    /// Identifies the requested session.
    pub session_id: String,
}

impl SessionNotFoundError {
    /// Return the loaded session, or the typed absence that clients treat as terminal.
    pub(crate) fn require<Session>(session: Option<Session>, session_id: &str) -> Result<Session> {
        session.ok_or_else(|| {
            Self {
                session_id: session_id.to_owned(),
            }
            .into()
        })
    }
}

impl std::fmt::Display for SessionNotFoundError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(formatter, "session not found: {}", self.session_id)
    }
}

impl std::error::Error for SessionNotFoundError {}
