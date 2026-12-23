use crate::error::{Result, ensure};
use forge_provider_api::InvocationScope;
use rusqlite::TransactionBehavior;

use crate::{
    history::SqliteStore,
    session::updates::SessionEventRecord,
    session::{Exchange, HistoryDisposition},
};

use super::super::{admission::row_id, notice};

impl SqliteStore {
    /// Retain the exact task entry admitted from the current resident exchange.
    pub(in crate::history) fn save_event_task_start_acceptance(
        &mut self,
        exchange: &Exchange,
        scope: &InvocationScope,
        event: &SessionEventRecord,
        review_only: bool,
    ) -> Result<bool> {
        self.verify_committed_exchange(exchange)?;
        let prefix = format!("{}:task-start:", exchange.session_id);
        ensure!(
            event
                .id
                .strip_prefix(&prefix)
                .is_some_and(|id| !id.is_empty()),
            "accepted task start has no input identity"
        );
        ensure!(
            !exchange.is_finished() && exchange.disposition() == HistoryDisposition::Current,
            "accepted task start lost its live exchange"
        );

        // Commit the notice and its visibility before the session state releases its resident wait.
        let turn_id = row_id(scope.turn_id.as_str())?;
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let inserted = notice::record_task_acceptance_row(
            &transaction,
            &exchange.session_id,
            review_only,
            turn_id,
            event,
        )?;
        transaction.commit()?;
        Ok(inserted)
    }
}
