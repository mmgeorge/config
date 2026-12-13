use super::SqliteStore;
use crate::error::Result;
pub(crate) use forge_harness_storage::exchange::lifecycle::ExchangeCloseIntent;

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
