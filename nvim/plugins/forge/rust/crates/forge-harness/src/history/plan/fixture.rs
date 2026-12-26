use crate::error::Result;
use crate::history::HistoryStore;
use crate::plan::{PlanExecutionRecord, PlanRecord};
use forge_history::plan::execution_record;
use rusqlite::TransactionBehavior;

impl HistoryStore {
    /// Seed a plan without a task transition and refresh the session cache after commit.
    pub fn save_plan(&mut self, record: &PlanRecord) -> Result<()> {
        let files = self.plan_files()?;
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        Self::write_plan(&transaction, &files, record, &[])?;
        transaction.commit()?;
        self.refresh_session_cache(&record.session_id)
    }

    /// Seed an accepted-plan execution and refresh the session cache after commit.
    pub fn save_plan_execution(&mut self, execution: &PlanExecutionRecord) -> Result<()> {
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let previous = execution_record::get(&transaction, &execution.id)?;
        execution_record::commit(&transaction, execution, previous.as_ref())?;
        transaction.commit()?;
        self.refresh_session_cache(&execution.session_id)
    }
}
