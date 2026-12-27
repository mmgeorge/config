//! Compact a provider context and keep its result until the session records it.

use std::pin::Pin;
use std::time::Duration;

use futures_util::future::{MaybeDone, maybe_done};
use tokio::task::JoinHandle;

use super::command::{CommandError, ContextCompactionError, ContextCompactionId};
use super::error::{OperationError, StopError};
use super::provider::{ExchangeId, ProviderError, lifecycle_error};
use super::updates::SessionUpdate;
use super::{CompactionResult, Session};

pub(super) const LIMIT: Duration = Duration::from_secs(120);

/// Check support before interrupting the running turn.
pub(super) fn check_compaction(live: &Session) -> Result<(), OperationError> {
    super::compaction_history::manual::check_manual_compaction(live)
        .map_err(|failure| StopError::Rejected(CommandError::Compaction(failure)).into())
}

pub(super) struct Compaction {
    id: ContextCompactionId,
    work: MaybeDone<JoinHandle<Box<CompactionResult>>>,
}

impl Compaction {
    /// Record the attempt against the paused exchange or the session itself.
    pub(super) fn start(
        live: &mut Session,
        interrupted: Option<&ExchangeId>,
    ) -> crate::error::Result<(Self, Vec<SessionUpdate>)> {
        let (job, started) = super::compaction_history::manual::begin_manual_compaction(live, interrupted)?;
        let id = ContextCompactionId::new(job.id()).expect("host compaction IDs are nonempty");
        let work = maybe_done(tokio::spawn(async move { Box::new(job.run().await) }));
        Ok((Self { id, work }, started.into_updates()))
    }

    pub(super) async fn ready(&mut self) {
        (&mut self.work).await;
    }

    /// Keep the result on a storage error so cleanup can save it after the caller leaves.
    pub(super) fn save(
        &mut self,
        live: &mut Session,
    ) -> crate::error::Result<(Vec<SessionUpdate>, Result<ContextCompactionId, OperationError>)> {
        let mut work = Pin::new(&mut self.work);
        let Ok(result) = work.as_mut().output_mut().expect("compaction is ready") else {
            let updates = super::compaction_history::mark_compaction_unconfirmed(live, self.id.as_str())?;
            let Some(Err(error)) = work.take_output() else { unreachable!() };
            return Ok((updates.into_updates(), Err(OperationError::WorkerFailed(error))));
        };
        let (updates, failure) = super::compaction_history::manual::save_manual_compaction_result(live, result)?;
        let outcome = match failure {
            None => Ok(self.id.clone()),
            Some(error) => {
                let failure = ContextCompactionError::from_error(&error);
                let cause = lifecycle_error::classify(
                    forge_provider_api::ProviderOperation::ThreadCompact, error,
                );
                tracing::warn!(id = ?self.id, %cause, "compaction failed");
                Err(OperationError::Compaction { failure, cause })
            }
        };
        Ok((updates.into_updates(), outcome))
    }
}

pub(super) fn timed_out() -> OperationError {
    OperationError::Compaction {
        failure: ContextCompactionError::TimedOut,
        cause: ProviderError::MutationUnconfirmed,
    }
}
