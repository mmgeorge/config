//! Share typed operation failure classes across caller commands and internal input work.

use super::command::{CommandError, ContextCompactionError};
use super::provider::ProviderError;

/// Preserve uncertainty about Stop separately from a failure the session can record.
#[derive(Debug, thiserror::Error)]
pub(super) enum StopError {
    #[error(transparent)]
    Rejected(CommandError),
    #[error("native collection exceeded its deadline and remains owned")]
    Overdue,
    #[error("execution collection remains uncertain")]
    Uncertain,
    #[error("execution collection remains uncertain: {0}")]
    UncertainProvider(#[source] ProviderError),
    #[error("cancellation state could not be committed: {0}")]
    Domain(#[source] crate::error::HarnessError),
}

/// Separate uncertain provider work from a failure to save the session.
#[derive(Debug, thiserror::Error)]
pub(super) enum OperationError {
    #[error("context compaction failed: {failure}")]
    Compaction {
        failure: ContextCompactionError,
        #[source]
        cause: crate::session::provider::ProviderError,
    },
    #[error(transparent)]
    Stop(#[from] StopError),
    #[error("could not save the session change")]
    Domain(#[source] crate::error::HarnessError),
    #[error("the provider stopped before confirming the send")]
    SendUnconfirmed,
    /// The turn carrying the input failed before its handoff began, so the provider never saw it.
    #[error("the turn failed before its input was sent: {0}")]
    InputSendRefused(String),
    #[error("the replacement did not confirm steering acceptance")]
    SteeringAcceptanceUnconfirmed,
    #[error("replacement failed before sending input")]
    SteeringUnsent(#[source] crate::error::HarnessError),
    #[error("session storage is unavailable for the next write")]
    StorageUncommitted,
    #[error("the session operation timed out")]
    JobDeadline,
    #[error("the session worker stopped before returning a result")]
    WorkerFailed(#[source] tokio::task::JoinError),
    #[error("the session rejected the requested change")]
    Validation(#[source] crate::error::HarnessError),
    #[error("the provider is unavailable after stopping the turn")]
    ProviderUnavailable,
    #[error("provider settings reconciliation failed")]
    Reconciliation(#[source] crate::session::provider::ProviderError),
}

/// Describe how a command whose work had to be stopped finishes.
pub(super) enum StoppedCommand {
    /// The command finishes with this typed failure.
    Failed(super::command::CommandError),
    /// Session storage could not commit the command's outcome.
    Uncommitted,
}

/// Distinguish a failed storage operation from a rejected command.
///
/// A file read outside the store and a stale receipt say nothing about commit health.
pub(crate) fn storage_failure(error: &crate::error::HarnessError) -> bool {
    error.chain().any(|cause| {
        forge_history::is_storage_error(cause)
            || cause.is::<super::command_records::CommandRecordError>()
            || cause
                .downcast_ref::<super::input::submissions::InputSubmissionError>()
                .is_some_and(super::input::submissions::InputSubmissionError::blocks_provider_work)
            || cause
                .downcast_ref::<super::command::TaskCommandError>()
                .is_some_and(|failure| {
                    matches!(failure, super::command::TaskCommandError::StateUnavailable)
                })
    })
}

impl OperationError {
    /// Classify the outcome of a command that failed while its work was stopped.
    ///
    /// A lost deadline reports a timeout, contention that rolled the outcome back reports a
    /// retryable busy failure, other storage failures leave the outcome uncommitted, an
    /// explicit rejection keeps its own failure, a domain rule that refused the command reports
    /// the operation and its cause, and every other cause means the stop could not prove the provider
    /// idle.
    pub(super) fn into_stopped_command(self, operation: &str) -> StoppedCommand {
        use super::command::CommandError;
        match self {
            // A busy SQLite write rolled back and can be retried. A provider error may
            // carry the same SQLite cause without proving the provider mutation rolled back.
            Self::Domain(error) | Self::Stop(StopError::Domain(error))
                if matches!(error.kind(), crate::error::HarnessError::Sqlite(_))
                    && crate::history::database::storage_busy(&error) =>
            {
                StoppedCommand::Failed(CommandError::StorageBusy)
            }
            Self::Domain(error) | Self::Stop(StopError::Domain(error))
                if !storage_failure(&error) =>
            {
                StoppedCommand::Failed(CommandError::OperationRejected {
                    operation: operation.into(),
                    reason: format!("{error:#}"),
                })
            }
            Self::Domain(_) | Self::StorageUncommitted | Self::Stop(StopError::Domain(_)) => {
                StoppedCommand::Uncommitted
            }
            Self::Stop(StopError::Rejected(failure)) => StoppedCommand::Failed(failure),
            Self::JobDeadline | Self::Stop(StopError::Overdue) => {
                StoppedCommand::Failed(CommandError::StopTimedOut)
            }
            Self::Compaction { .. }
            | Self::SendUnconfirmed
            | Self::InputSendRefused(_)
            | Self::SteeringAcceptanceUnconfirmed
            | Self::SteeringUnsent(_)
            | Self::WorkerFailed(_)
            | Self::Validation(_)
            | Self::ProviderUnavailable
            | Self::Reconciliation(_)
            | Self::Stop(StopError::Uncertain | StopError::UncertainProvider(_)) => {
                StoppedCommand::Failed(CommandError::StopFailed)
            }
        }
    }

    /// Get the command error for a turn command whose provider work may still be running.
    ///
    /// Hand back a failure that depends on whether session storage recorded the outcome.
    pub(super) fn into_command_error(self) -> Result<super::command::CommandError, Self> {
        use super::command::CommandError;
        Ok(match self {
            Self::Compaction { failure, .. } => CommandError::Compaction(failure),
            Self::Reconciliation(error) => {
                let diagnostic = crate::session::provider::lifecycle_error::diagnostic(
                    forge_provider_api::ProviderOperation::ThreadConfigure,
                    &error,
                );
                CommandError::ConfigurationReconcileFailed {
                    kind: diagnostic.kind(),
                    message: error.message().map(str::to_owned),
                }
            }
            Self::ProviderUnavailable => CommandError::ProviderBusy,
            Self::JobDeadline => CommandError::ConfigurationTimedOut,
            Self::SteeringAcceptanceUnconfirmed => CommandError::SteeringAcceptanceUnconfirmed,
            Self::SendUnconfirmed | Self::InputSendRefused(_) => CommandError::SendUnconfirmed,
            failure => return Err(failure),
        })
    }

    /// Get the SQLite or filesystem cause of a storage failure as a stable code.
    pub(super) fn storage_cause(&self) -> Option<&'static str> {
        match self {
            Self::Domain(error) | Self::Stop(StopError::Domain(error)) => {
                crate::history::database::storage_cause(error)
            }
            _ => None,
        }
    }

    /// Get a stable host classification without inspecting provider or diagnostic text.
    pub(super) fn code(&self) -> &'static str {
        match self {
            Self::Compaction { failure, .. } => failure.code(),
            Self::Stop(StopError::Rejected(failure)) => failure.code(),
            Self::Stop(StopError::Overdue) => "execution_collection_timeout",
            Self::Stop(StopError::Uncertain | StopError::UncertainProvider(_)) => {
                "execution_collection_uncertain"
            }
            Self::Stop(StopError::Domain(_)) | Self::Domain(_) => "operation_state_commit_failed",
            Self::SendUnconfirmed => "provider_dispatch_unconfirmed",
            Self::InputSendRefused(_) => "provider_dispatch_refused",
            Self::SteeringAcceptanceUnconfirmed => "steering_acceptance_unconfirmed",
            Self::SteeringUnsent(_) => "steering_replacement_failed",
            Self::StorageUncommitted => "operation_state_uncommitted",
            Self::JobDeadline => "operation_timeout",
            Self::WorkerFailed(_) => "operation_observation_lost",
            Self::Validation(source) => {
                if let Some(reason) = source
                    .chain()
                    .find_map(|cause| cause.downcast_ref::<super::command::ConfigurationError>())
                {
                    reason.code()
                } else if let Some(reason) = source
                    .chain()
                    .find_map(|cause| cause.downcast_ref::<super::command::CommandError>())
                {
                    reason.code()
                } else {
                    "operation_rejected"
                }
            }
            Self::ProviderUnavailable => "session_ownership_unavailable",
            Self::Reconciliation(_) => "configuration_reconciliation_failed",
        }
    }

    /// Render the user-facing reason with its stable command code at publication.
    pub(super) fn diagnostic(&self) -> String {
        let reason = match self {
            Self::Validation(source) => {
                if let Some(reason) = source
                    .chain()
                    .find_map(|cause| cause.downcast_ref::<super::command::ConfigurationError>())
                {
                    reason.to_string()
                } else if let Some(reason) = source
                    .chain()
                    .find_map(|cause| cause.downcast_ref::<super::command::CommandError>())
                {
                    reason.to_string()
                } else {
                    self.to_string()
                }
            }
            Self::Reconciliation(error) => format!("Provider settings application failed: {error}"),
            Self::Stop(StopError::Domain(_)) => {
                "Owner collection state could not be committed".into()
            }
            Self::Compaction { .. }
            | Self::Stop(
                StopError::Rejected(_)
                | StopError::Overdue
                | StopError::Uncertain
                | StopError::UncertainProvider(_),
            )
            | Self::Domain(_)
            | Self::SendUnconfirmed
            | Self::InputSendRefused(_)
            | Self::SteeringAcceptanceUnconfirmed
            | Self::SteeringUnsent(_)
            | Self::StorageUncommitted
            | Self::JobDeadline
            | Self::WorkerFailed(_)
            | Self::ProviderUnavailable => self.to_string(),
        };
        format!("{reason} ({})", self.code())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn busy() -> crate::error::HarnessError {
        rusqlite::Error::SqliteFailure(
            rusqlite::ffi::Error::new(rusqlite::ffi::SQLITE_BUSY),
            Some("database is locked".into()),
        )
        .into()
    }

    /// Only a confirmed rollback makes a busy write safe to retry.
    #[test]
    fn storage_failures_distinguish_busy_from_unconfirmed_send() {
        assert!(matches!(
            OperationError::Domain(busy()).into_stopped_command("task"),
            StoppedCommand::Failed(super::super::command::CommandError::StorageBusy)
        ));
        assert_eq!(
            OperationError::Domain(busy()).storage_cause(),
            Some("sqlite_busy")
        );
        let error = busy().context(crate::session::provider::ProviderError::MutationUnconfirmed);
        assert!(matches!(
            OperationError::Domain(error).into_stopped_command("task"),
            StoppedCommand::Uncommitted
        ));
        let corrupt: crate::error::HarnessError = rusqlite::Error::SqliteFailure(
            rusqlite::ffi::Error::new(rusqlite::ffi::SQLITE_CORRUPT),
            None,
        )
        .into();
        assert!(matches!(
            OperationError::Domain(corrupt).into_stopped_command("task"),
            StoppedCommand::Uncommitted
        ));
    }

    #[test]
    fn rejected_input_and_file_read_do_not_disable_history() {
        use super::super::input::submissions::InputSubmissionError;
        for error in [
            InputSubmissionError::StaleInput.into(),
            std::io::Error::from(std::io::ErrorKind::NotFound).into(),
        ] {
            assert!(matches!(
                OperationError::Domain(error).into_stopped_command("task"),
                StoppedCommand::Failed(
                    super::super::command::CommandError::OperationRejected { .. }
                )
            ));
        }
        assert!(matches!(
            OperationError::Domain(InputSubmissionError::Queue(busy()).into())
                .into_stopped_command("task"),
            StoppedCommand::Uncommitted
        ));
    }
}
