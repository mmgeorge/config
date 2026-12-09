use super::SqliteStore;
use crate::exchange::ExchangeOutcome;
use anyhow::Result;
use serde::{Deserialize, Serialize};

/// Pin the intended terminal outcome before capturing workspace evidence.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub(crate) struct ExchangeCloseIntent {
    /// Outcome that the closing checkpoint and summary will commit with.
    pub(crate) outcome: ExchangeOutcome,
    /// Time of the terminal decision, independent of checkpoint capture latency.
    pub(crate) occurred_at_ms: i64,
}

impl ExchangeCloseIntent {
    /// Preserve the intended outcome when projecting or settling a detached exchange.
    pub(in crate::storage) fn detached_outcome(
        saved: Option<Self>,
        stopped: bool,
    ) -> ExchangeOutcome {
        let detached = if stopped {
            ExchangeOutcome::Cancelled
        } else {
            ExchangeOutcome::Interrupted
        };
        saved.map_or(detached, |intent| intent.outcome)
    }
}

/// Pin the baseline and terminal decision of a detached exchange awaiting capture.
pub(crate) struct DetachedExchangeClose {
    /// Saved exchange identity to close after capturing the workspace.
    pub(crate) exchange_id: i64,
    /// Canonical starting checkpoint used to compare workspace changes.
    pub(crate) baseline_checkpoint_id: String,
    /// Outcome and observation time recovered from the saved exchange.
    pub(crate) intent: ExchangeCloseIntent,
}

impl SqliteStore {
    /// Settle execution that has no runtime owner before publishing a restored session.
    pub(crate) fn interrupt_detached_execution(&mut self, session_id: &str) -> Result<()> {
        let admission = self.session_admission(session_id)?;
        admission.with_task_mutation(|| self.interrupt_detached_execution_locked(session_id))
    }

    /// Recover task state without allowing an admitted plan write to cross the recovery boundary.
    fn interrupt_detached_execution_locked(&mut self, session_id: &str) -> Result<()> {
        self.recover_event_work(session_id, crate::provider::retry::now_ms())?;
        self.refresh_admission_membership(session_id)
    }
}
