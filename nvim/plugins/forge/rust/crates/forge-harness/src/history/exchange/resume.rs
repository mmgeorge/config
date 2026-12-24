//! Authorize an exchange to continue under the same live owner.

use crate::error::{Result, ensure};
use forge_exchange::question::QuestionRecord;
use rusqlite::TransactionBehavior;

use crate::{
    history::HistoryStore,
    session::provider::{
        ThreadIdentity,
        submission::{SubmissionStatus, SubmissionRecord},
    },
    session::{Exchange, ExchangeState, HistoryDisposition},
};

impl HistoryStore {
    /// Resume a waiting exchange whose steering receipts already belong to it.
    pub(crate) fn save_resumed_exchange(&mut self, exchange: &Exchange) -> Result<()> {
        ensure!(
            exchange.state() == ExchangeState::Running && exchange.elicitation().is_none(),
            "addressed resume requires an open exchange without elicitation"
        );
        if let Some(failure) = self.history_write_failure(&exchange.session_id) {
            return Err(failure.into());
        }
        validate_resume(exchange)?;
        self.publish_exchange_membership(exchange)
    }

    /// Continue an active clarification under the exchange.
    pub(crate) fn save_question_discussion_resume(&mut self, exchange: &Exchange) -> Result<()> {
        ensure!(
            exchange
                .elicitation()
                .is_some_and(|question| question.clarification_active),
            "clarification has no active question set"
        );
        validate_resume(exchange)?;
        self.publish_exchange_membership(exchange)
    }

    /// Check the exact saved decision authorized for explicit continuation.
    pub(crate) fn save_required_answer_resume(
        &mut self,
        exchange: &Exchange,
        receipt: &forge_provider_api::SubmissionId,
        answer: &QuestionRecord,
        submission: &SubmissionRecord,
    ) -> Result<()> {
        validate_resume(exchange)?;
        ensure!(
            receipt.as_str() == submission.id
                && submission.send_state == SubmissionStatus::Prepared
                && submission.request.thread()? == ThreadIdentity::root(&exchange.session_id)
                && exchange
                    .turn
                    .iter()
                    .all(|turn| turn.state() != forge_exchange::turn::TurnState::Running),
            "continuation receipt changed or the preceding turn is still active"
        );
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        Self::verify_required_answer_continuation(
            &transaction,
            &exchange.session_id,
            &exchange.id,
            answer,
            submission,
        )?;
        transaction.commit()?;
        self.publish_exchange_membership(exchange)
    }
}

fn validate_resume(exchange: &Exchange) -> Result<()> {
    ensure!(
        exchange.state() == ExchangeState::Running
            && exchange.disposition() == HistoryDisposition::Current
            && !exchange.cancellation_requested,
        "resume lost its live exchange owner"
    );
    Ok(())
}
