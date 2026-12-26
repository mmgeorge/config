//! Finish or abandon the opening checkpoint of a failed input.

use super::*;
use crate::session::checkpoints::{CheckpointCaptureError, CheckpointRecord, CheckpointTask};
use crate::session::provider::threads::RetainedWorkError;

/// What to do with the opening checkpoint before the failed exchange closes.
pub(super) enum FailedBaseline {
    /// Tools never ran, so the workspace needs no comparison.
    Abort(AbortedBaseline),
    Save(CheckpointTask),
    Settled,
}

pub(super) enum BaselineResult {
    Aborted(std::result::Result<(), CheckpointCaptureError>),
    Captured(Result<CheckpointRecord>),
    Settled,
}

impl FailedBaseline {
    pub(super) async fn finish(self) -> BaselineResult {
        match self {
            Self::Abort(mut baseline) => BaselineResult::Aborted(baseline.collect().await),
            Self::Save(capture) => BaselineResult::Captured(capture.finish().await),
            Self::Settled => BaselineResult::Settled,
        }
    }
}

impl Session {
    /// Close at once when tools were still waiting for the checkpoint. Otherwise keep it.
    pub(super) fn take_failed_baseline(
        &mut self,
        failing: &mut Failing<'_>,
    ) -> Result<FailedBaseline> {
        let opening = failing.running.is_none();
        let failed = failing.exchange_id();
        let Some(active) = self
            .exchange
            .as_mut()
            .filter(|active| failed.as_ref() == Some(&active.exchange_id))
        else {
            return Ok(FailedBaseline::Settled);
        };
        let capture = active.checkpoint.take();

        let cancelled = failing.failure.cancelled();
        if !active.tools_blocked() || (capture.is_none() && (opening || !cancelled)) {
            return Ok(capture.map_or(FailedBaseline::Settled, FailedBaseline::Save));
        }
        active.close_tool_gate();
        let baseline = AbortedBaseline::new(capture, self.provider_threads());
        // Join the checkpoint worker even if saving the failed exchange also fails.
        let closed = self.with_failed_exchange(failing, |session, exchange, failing| {
            session.cancel_exchange_questions(&exchange.id)?;
            let failure = &*failing.failure;
            let closing = Arc::make_mut(exchange);
            closing.set_awaiting_input(false);
            closing.finalization_error = failure.reason();
            session.save_failed_exchange(exchange, failing, None)
        });
        failing
            .failure
            .record(closed, "close exchange before its tools started");
        Ok(FailedBaseline::Abort(baseline))
    }

    pub(super) fn save_failed_baseline(
        &mut self,
        failing: &mut Failing<'_>,
        result: BaselineResult,
    ) -> Result<()> {
        let checkpoint = match result {
            BaselineResult::Settled => return Ok(()),
            BaselineResult::Aborted(collected) => {
                failing.failure.record(
                    collected.map_err(crate::HarnessError::from),
                    "collect failed opening checkpoint",
                );
                return Ok(());
            }
            BaselineResult::Captured(checkpoint) => checkpoint,
        };
        let saved = if failing.running.is_none() {
            self.update_waiting_exchange(|session, active| {
                session.save_active_checkpoint(active, checkpoint)
            })
        } else {
            let mut active = self
                .exchange
                .take()
                .context("the failed turn has no exchange")?;
            let saved = self.save_active_checkpoint(&mut active, checkpoint);
            self.exchange = Some(active);
            saved
        };
        // Without its opening checkpoint, a prompt that never ran has nothing to compare.
        failing.failure.baseline_missing = saved.is_err() && failing.running.is_none();
        failing
            .failure
            .record(saved, "initial checkpoint failed during cleanup");
        Ok(())
    }
}

/// Transfer an uncollected baseline to the registry if its request waiter disappears.
pub(super) struct AbortedBaseline {
    task: Option<crate::session::checkpoints::CheckpointTask>,
    registry: Arc<crate::session::provider::ProviderRuntime>,
}

impl AbortedBaseline {
    /// Stop the baseline while retaining its handle until an explicit join.
    pub(super) fn new(
        task: Option<crate::session::checkpoints::CheckpointTask>,
        registry: Arc<crate::session::provider::ProviderRuntime>,
    ) -> Self {
        if let Some(task) = &task {
            task.abort();
        }
        Self { task, registry }
    }

    /// Bound request waiting while leaving incomplete work owned for drop recovery.
    async fn collect(
        &mut self,
    ) -> std::result::Result<(), crate::session::checkpoints::CheckpointCaptureError> {
        let Some(task) = self.task.as_mut() else {
            return Ok(());
        };
        match tokio::time::timeout(std::time::Duration::from_secs(30), task.join()).await {
            Ok(result) => {
                self.task.take();
                result
            }
            Err(source) => Err(
                crate::session::checkpoints::CheckpointCaptureError::CollectionDeadline { source },
            ),
        }
    }
}

impl Drop for AbortedBaseline {
    fn drop(&mut self) {
        let Some(mut task) = self.task.take() else {
            return;
        };
        if let Err(error) = self
            .registry
            .retain_work(async move { task.join().await.map_err(RetainedWorkError::Checkpoint) })
        {
            self.registry.record_work_failure(error);
        }
    }
}
