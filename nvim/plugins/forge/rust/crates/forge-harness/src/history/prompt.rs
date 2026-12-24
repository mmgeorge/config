use std::path::Path;

use crate::{attachment::PromptDraft, error::Result, history::HistoryStore};
use forge_history::prompt;

impl HistoryStore {
    /// Save a user prompt and its attachments for global recall.
    pub fn record_prompt_history(
        &mut self,
        session: &str,
        workspace: &Path,
        draft: &PromptDraft,
    ) -> Result<()> {
        let transaction = self
            .connection
            .transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
        prompt::insert(&transaction, session, workspace, draft)?;
        Ok(transaction.commit()?)
    }

    /// Read one retained submission using the global exclusive recall cursor.
    pub(crate) fn recall_prompt(
        &self,
        before: Option<i64>,
    ) -> Result<Option<(i64, PromptDraft)>> {
        self.read_snapshot(|| {
            Ok(prompt::recall(&self.connection, before)?
                .map(|(id, draft)| (id.get(), draft)))
        })
    }
}
