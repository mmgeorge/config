//! Authorize a resident exchange to continue under the same live owner.

use crate::error::{Context, Result, ensure};
use rusqlite::TransactionBehavior;

use crate::{
    history::SqliteStore,
    session::provider::{
        ThreadOwner,
        submission::{SendAttemptState, SubmissionRecord},
    },
    session::questions::QuestionRecord,
    session::{Exchange, ExchangeResumePredecessor, ExchangeState, HistoryDisposition},
};

impl SqliteStore {
    /// Publish a resume whose native inputs are already retained by their owners.
    pub(in crate::history) fn save_event_exchange_resume(
        &mut self,
        exchange: &Exchange,
        previous: &ExchangeResumePredecessor<'_>,
    ) -> Result<()> {
        validate_resident_resume(exchange, previous)?;
        self.publish_resident_exchange_membership(exchange)
    }

    /// Continue an active clarification under the resident exchange.
    pub(crate) fn save_question_discussion_resume(
        &mut self,
        exchange: &Exchange,
        previous: &ExchangeResumePredecessor<'_>,
    ) -> Result<()> {
        ensure!(
            exchange
                .elicitation()
                .is_some_and(|question| question.clarification_active),
            "clarification has no active question set"
        );
        self.save_event_exchange_resume(exchange, previous)
    }

    /// Check the exact saved decision authorized for explicit continuation.
    pub(crate) fn save_required_answer_resume(
        &mut self,
        exchange: &Exchange,
        previous: &ExchangeResumePredecessor<'_>,
        answer: &QuestionRecord,
        submission: &SubmissionRecord,
    ) -> Result<()> {
        validate_resident_resume(exchange, previous)?;
        ensure!(
            previous.submission.as_str() == submission.id
                && submission.delivery == SendAttemptState::Prepared
                && submission.request.owner()? == ThreadOwner::root(&exchange.session_id)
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
        self.publish_resident_exchange_membership(exchange)
    }
}

fn validate_resident_resume(
    exchange: &Exchange,
    previous: &ExchangeResumePredecessor<'_>,
) -> Result<()> {
    ensure!(
        exchange.state() == ExchangeState::Running
            && exchange.disposition() == HistoryDisposition::Current
            && !exchange.cancellation_requested,
        "resume lost its live exchange owner"
    );
    for (id, _) in &previous.steering {
        let prompt = exchange
            .input_node(id)
            .context("restart lost its input owner")?;
        ensure!(
            prompt.restarted_submission.as_ref() == Some(previous.submission)
                && !prompt.consumption.is_consumed(),
            "restart lost its in-memory steer binding"
        );
    }
    Ok(())
}

#[cfg(test)]
mod tests;
