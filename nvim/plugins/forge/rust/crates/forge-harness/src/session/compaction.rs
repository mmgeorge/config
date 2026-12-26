//! Compact the provider's context for a command or queued input.

use std::time::Duration;

use super::command::{CommandError, ContextCompactionError, ContextCompactionId};
use super::failure::{OperationError, StopError};
use super::provider::{ExchangeId, ProviderError, lifecycle_error};
use super::turn_stop::{StopScope, StopSteps};

const LIMIT: Duration = Duration::from_secs(120);

/// Reject compaction before stopping the turn if the provider can't do it.
pub(super) fn check_compaction(scope: &mut StopScope<'_>) -> Result<(), OperationError> {
    let checked = scope.live.check_manual_compaction();
    checked.map_err(|failure| StopError::Rejected(CommandError::Compaction(failure)).into())
}

/// Compact the context and save the result, even if the caller gives up first.
///
/// `interrupted` is the exchange that paused for this compaction and records it. A provider that
/// answers without compacting gives an inner error, which leaves the session usable.
pub(super) async fn compact_context(
    steps: &StopSteps,
    interrupted: Option<ExchangeId>,
) -> Result<Result<ContextCompactionId, FailedCompaction>, OperationError> {
    let compaction = steps.apply(move |scope| {
        let (compaction, started) = scope
            .live
            .begin_manual_compaction(interrupted.as_ref())
            .map_err(OperationError::Domain)?;
        scope.limit_work(LIMIT, timed_out);
        scope.send_updates(started.into_updates());
        Ok(compaction)
    });
    let compaction = compaction.await?;
    let id = ContextCompactionId::new(compaction.id()).expect("host compaction IDs are nonempty");
    // A panic in the provider must still be recorded as an unknown result.
    let result = match tokio::spawn(compaction.run()).await {
        Ok(result) => result,
        Err(error) => {
            let _ = steps
                .record(
                    move |live, _| {
                        let updates = live.mark_compaction_unconfirmed(id.as_str())?;
                        Ok(((), updates.into_updates()))
                    },
                    |()| None,
                )
                .await;
            return Err(OperationError::WorkerFailed(error));
        }
    };
    let failure = steps.record(
        move |live, _| {
            let (updates, failure) = live.save_manual_compaction_result(&result)?;
            Ok((failure, updates.into_updates()))
        },
        |_| None,
    );
    Ok(match failure.await? {
        None => Ok(id),
        Some(error) => {
            let failure = FailedCompaction {
                failure: ContextCompactionError::from_error(&error),
                cause: lifecycle_error::classify(
                    forge_provider_api::ProviderOperation::ThreadCompact,
                    error,
                ),
            };
            tracing::warn!(?id, cause = %failure.cause, "compaction failed");
            Err(failure)
        }
    })
}

/// Why the provider answered without compacting.
pub(super) struct FailedCompaction {
    pub(super) failure: ContextCompactionError,
    pub(super) cause: ProviderError,
}

impl From<FailedCompaction> for OperationError {
    fn from(error: FailedCompaction) -> Self {
        Self::Compaction {
            failure: error.failure,
            cause: error.cause,
        }
    }
}

fn timed_out() -> OperationError {
    OperationError::Compaction {
        failure: ContextCompactionError::TimedOut,
        cause: ProviderError::MutationUnconfirmed,
    }
}
