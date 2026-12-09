use anyhow::{Result, ensure};
use forge_provider_api::InvocationScope;
use rusqlite::{TransactionBehavior, params};

use crate::{
    exchange::{Exchange, HistoryDisposition},
    storage::SqliteStore,
    timeline::SessionEventRecord,
};

use super::super::{admission::row_id, notice};

impl SqliteStore {
    /// Retain the exact task entry admitted from the current resident exchange.
    pub(in crate::storage) fn save_event_task_start_acceptance(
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

        // Commit the notice and its visibility before the broker releases its resident wait.
        let turn_id = row_id(scope.turn_id.as_str())?;
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let inserted = notice::record_task_acceptance_row(&transaction, turn_id, event)?;
        let matched = transaction.execute(
            "UPDATE notice SET retired_at_ms = CASE WHEN ?3 THEN display_at_ms ELSE NULL END
             WHERE session_id = ?1 AND item_id = ?2
               AND (?4 OR (retired_at_ms IS NOT NULL) = ?3)",
            params![exchange.session_id, event.id, review_only, inserted],
        )?;
        ensure!(matched == 1, "task entry retry changed its presentation");
        transaction.commit()?;
        Ok(inserted)
    }
}
