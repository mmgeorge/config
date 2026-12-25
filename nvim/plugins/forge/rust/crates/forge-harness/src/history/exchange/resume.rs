//! Check whether a saved answer still permits resuming its exchange.

use crate::error::Result;
use forge_exchange::question::QuestionRecord;
use forge_provider_api::QuestionReply;
use rusqlite::TransactionBehavior;

use crate::history::HistoryStore;

impl HistoryStore {
    /// Check the exact saved decision authorized for explicit continuation.
    pub(crate) fn check_required_answer_resume(
        &mut self,
        session_id: &str,
        exchange_id: &str,
        answer: &QuestionRecord,
        reply: &QuestionReply,
    ) -> Result<()> {
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        Self::verify_required_answer(
            &transaction,
            session_id,
            exchange_id,
            answer,
            reply,
        )?;
        transaction.commit()?;
        Ok(())
    }
}
