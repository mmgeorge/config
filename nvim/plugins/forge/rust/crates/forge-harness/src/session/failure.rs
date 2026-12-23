//! Share typed operation failure classes across caller commands and internal input work.

use super::{command::ContextCompactionFailure, transition::TransitionFailure};

/// Preserve typed collection/dispatch uncertainty separately from a legacy session state commit cause.
#[derive(Debug, thiserror::Error)]
pub(super) enum OperationFailure {
    /// The live send lost its observation or admission authority.
    #[error("input send observation failed")]
    InputObservation(#[source] crate::session::provider::ProviderError),
    #[error("context compaction failed: {failure}")]
    Compaction {
        failure: ContextCompactionFailure,
        #[source]
        cause: crate::session::provider::ProviderError,
    },
    #[error(transparent)]
    Transition(#[from] TransitionFailure),
    #[error("owner operation state could not be committed")]
    Domain(#[source] crate::error::HarnessError),
    #[error("the provider worker ended before it confirmed the dispatch")]
    DispatchLost,
    /// The turn carrying the input failed before its handoff began, so the provider never saw it.
    #[error("the turn failed before its input was sent: {0}")]
    DispatchRefused(String),
    #[error("the replacement did not confirm steering acceptance")]
    SteeringAcceptanceUnconfirmed,
    #[error("replacement failed before dispatch")]
    SteeringUnsent(#[source] crate::error::HarnessError),
    #[error("owner operation cannot start another effect after storage certification failed")]
    StorageUncommitted,
    #[error("owner operation exceeded its observation deadline")]
    JobDeadline,
    #[error("owner operation worker observation was lost")]
    JobObservationLost(#[source] tokio::task::JoinError),
    #[error("owner operation was rejected before execution was changed")]
    Validation(#[source] crate::error::HarnessError),
    #[error("execution admission became unavailable after collection")]
    ExecutionUnavailable,
    #[error("provider settings reconciliation failed")]
    Reconciliation(#[source] crate::session::provider::ProviderError),
}

/// Describe how a command whose work had to be stopped finishes.
pub(super) enum StoppedCommand {
    /// The command finishes with this typed failure.
    Failed(super::command::CommandFailure),
    /// Owner storage could not commit the command's outcome.
    Uncommitted,
}

/// Mark a domain step that could not run because owner storage already failed.
#[derive(Debug, thiserror::Error)]
#[error("owner storage is unavailable")]
pub(super) struct OwnerStorageUnavailable;

/// Report whether a failure says the provider may hold an effect the host did not commit.
fn mutation_unconfirmed(error: &crate::error::HarnessError) -> bool {
    matches!(error.kind(), crate::error::HarnessError::ProviderError(error)
        if matches!(error.as_ref(), crate::session::provider::ProviderError::MutationUnconfirmed))
}

/// Report whether a domain error came from owner storage rather than from domain validation.
///
/// A file read outside the store and a stale receipt say nothing about commit health.
pub(crate) fn storage_failure(error: &crate::error::HarnessError) -> bool {
    error.chain().any(|cause| {
        cause.is::<rusqlite::Error>()
            || cause.is::<forge_history::StorageError>()
            || cause.is::<crate::history::database::DatabaseError>()
            || cause.is::<crate::history::writer::HistoryWriteFailure>()
            || cause.is::<super::journal::CommandJournalError>()
            || cause
                .downcast_ref::<super::input_receipts::InputReceiptError>()
                .is_some_and(super::input_receipts::InputReceiptError::fences_execution)
            || cause.is::<OwnerStorageUnavailable>()
            || cause
                .downcast_ref::<super::command::TaskCommandFailure>()
                .is_some_and(|failure| {
                    matches!(
                        failure,
                        super::command::TaskCommandFailure::StateUnavailable
                    )
                })
    })
}

impl OperationFailure {
    /// Classify the outcome of a command that failed while its work was stopped.
    ///
    /// A lost deadline reports a timeout, contention that rolled the outcome back reports a
    /// retryable busy failure, other storage failures leave the outcome uncommitted, an
    /// explicit rejection keeps its own failure, a domain rule that refused the command reports
    /// the operation and its cause, and every other cause means the stop could not prove the provider
    /// idle.
    pub(super) fn into_stopped_command(self, operation: &str) -> StoppedCommand {
        use super::command::CommandFailure;
        match self {
            // Contentious writes roll back and can be retried. If a provider mutation may
            // have taken effect, the command stays uncommitted so its caller can settle it.
            Self::Domain(error) | Self::Transition(TransitionFailure::Domain(error))
                if matches!(error.kind(), crate::error::HarnessError::Sqlite(_))
                    && crate::history::database::storage_busy(&error)
                    && !mutation_unconfirmed(&error) =>
            {
                StoppedCommand::Failed(CommandFailure::StorageBusy)
            }
            Self::Domain(error) | Self::Transition(TransitionFailure::Domain(error))
                if !storage_failure(&error) =>
            {
                StoppedCommand::Failed(CommandFailure::OperationRejected {
                    operation: operation.into(),
                    reason: crate::session::provider::lifecycle_error::display(&error),
                })
            }
            Self::Domain(_)
            | Self::StorageUncommitted
            | Self::Transition(TransitionFailure::Domain(_)) => StoppedCommand::Uncommitted,
            Self::Transition(TransitionFailure::Rejected(failure)) => {
                StoppedCommand::Failed(failure)
            }
            Self::JobDeadline | Self::Transition(TransitionFailure::Overdue) => {
                StoppedCommand::Failed(CommandFailure::StopTimedOut)
            }
            Self::InputObservation(_)
            | Self::Compaction { .. }
            | Self::DispatchLost
            | Self::DispatchRefused(_)
            | Self::SteeringAcceptanceUnconfirmed
            | Self::SteeringUnsent(_)
            | Self::JobObservationLost(_)
            | Self::Validation(_)
            | Self::ExecutionUnavailable
            | Self::Reconciliation(_)
            | Self::Transition(
                TransitionFailure::Uncertain | TransitionFailure::UncertainProvider(_),
            ) => StoppedCommand::Failed(CommandFailure::StopFailed),
        }
    }

    /// Get the SQLite or filesystem cause of a storage failure as a stable code.
    pub(super) fn storage_cause(&self) -> Option<&'static str> {
        match self {
            Self::Domain(error) | Self::Transition(TransitionFailure::Domain(error)) => {
                crate::history::database::storage_cause(error)
            }
            _ => None,
        }
    }

    /// Get a stable host classification without inspecting provider or diagnostic text.
    pub(super) fn code(&self) -> &'static str {
        match self {
            Self::InputObservation(_) => "input_send_observation_failed",
            Self::Compaction { failure, .. } => failure.code(),
            Self::Transition(TransitionFailure::Rejected(failure)) => failure.code(),
            Self::Transition(TransitionFailure::Overdue) => "execution_collection_timeout",
            Self::Transition(
                TransitionFailure::Uncertain | TransitionFailure::UncertainProvider(_),
            ) => "execution_collection_uncertain",
            Self::Transition(TransitionFailure::Domain(_)) | Self::Domain(_) => {
                "operation_state_commit_failed"
            }
            Self::DispatchLost => "provider_dispatch_unconfirmed",
            Self::DispatchRefused(_) => "provider_dispatch_refused",
            Self::SteeringAcceptanceUnconfirmed => "steering_acceptance_unconfirmed",
            Self::SteeringUnsent(_) => "steering_replacement_failed",
            Self::StorageUncommitted => "operation_state_uncommitted",
            Self::JobDeadline => "operation_timeout",
            Self::JobObservationLost(_) => "operation_observation_lost",
            Self::Validation(source) => {
                if let Some(reason) = source.chain().find_map(|cause| {
                    cause.downcast_ref::<super::command::ConfigurationRejection>()
                }) {
                    reason.code()
                } else if let Some(reason) = source
                    .chain()
                    .find_map(|cause| cause.downcast_ref::<super::command::CommandFailure>())
                {
                    reason.code()
                } else {
                    "operation_rejected"
                }
            }
            Self::ExecutionUnavailable => "session_ownership_unavailable",
            Self::Reconciliation(_) => "configuration_reconciliation_failed",
        }
    }

    /// Render the user-facing reason with its stable command code at publication.
    pub(super) fn diagnostic(&self) -> String {
        let reason = match self {
            Self::InputObservation(error) => format!("Input send observation failed: {error}"),
            Self::Validation(source) => {
                if let Some(reason) = source.chain().find_map(|cause| {
                    cause.downcast_ref::<super::command::ConfigurationRejection>()
                }) {
                    reason.to_string()
                } else if let Some(reason) = source
                    .chain()
                    .find_map(|cause| cause.downcast_ref::<super::command::CommandFailure>())
                {
                    reason.to_string()
                } else {
                    self.to_string()
                }
            }
            Self::Reconciliation(error) => format!("Provider settings application failed: {error}"),
            Self::Transition(TransitionFailure::Domain(_)) => {
                "Owner collection state could not be committed".into()
            }
            Self::Compaction { .. }
            | Self::Transition(
                TransitionFailure::Rejected(_)
                | TransitionFailure::Overdue
                | TransitionFailure::Uncertain
                | TransitionFailure::UncertainProvider(_),
            )
            | Self::Domain(_)
            | Self::DispatchLost
            | Self::DispatchRefused(_)
            | Self::SteeringAcceptanceUnconfirmed
            | Self::SteeringUnsent(_)
            | Self::StorageUncommitted
            | Self::JobDeadline
            | Self::JobObservationLost(_)
            | Self::ExecutionUnavailable => self.to_string(),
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
    fn storage_failures_distinguish_retryable_contention_from_uncertain_delivery() {
        assert!(matches!(
            OperationFailure::Domain(busy()).into_stopped_command("task"),
            StoppedCommand::Failed(super::super::command::CommandFailure::StorageBusy)
        ));
        assert_eq!(
            OperationFailure::Domain(busy()).storage_cause(),
            Some("sqlite_busy")
        );
        let error = busy().context(crate::session::provider::ProviderError::MutationUnconfirmed);
        assert!(matches!(
            OperationFailure::Domain(error).into_stopped_command("task"),
            StoppedCommand::Uncommitted
        ));
        let corrupt: crate::error::HarnessError = rusqlite::Error::SqliteFailure(
            rusqlite::ffi::Error::new(rusqlite::ffi::SQLITE_CORRUPT),
            None,
        )
        .into();
        assert!(matches!(
            OperationFailure::Domain(corrupt).into_stopped_command("task"),
            StoppedCommand::Uncommitted
        ));
    }

    #[test]
    fn rejected_input_and_file_read_do_not_disable_history() {
        use super::super::input_receipts::InputReceiptError;
        for error in [
            InputReceiptError::StaleInput.into(),
            std::io::Error::from(std::io::ErrorKind::NotFound).into(),
        ] {
            assert!(matches!(
                OperationFailure::Domain(error).into_stopped_command("task"),
                StoppedCommand::Failed(
                    super::super::command::CommandFailure::OperationRejected { .. }
                )
            ));
        }
        assert!(matches!(
            OperationFailure::Domain(InputReceiptError::Queue(busy()).into())
                .into_stopped_command("task"),
            StoppedCommand::Uncommitted
        ));
    }
}
