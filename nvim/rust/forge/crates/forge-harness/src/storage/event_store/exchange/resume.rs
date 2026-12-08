//! Retain an open exchange's resume before the replacement invocation can dispatch.

use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, TransactionBehavior, params};
use serde::{Deserialize, Serialize};

use crate::{
    broker::{Clock, SystemClock},
    exchange::{Exchange, ExchangeResumePredecessor, ExchangeState, HistoryDisposition},
    provider::{
        ThreadOwner,
        submission::{SendAttemptState, SubmissionRecord},
    },
    question::{QuestionRecord, QuestionResolution},
    session::ApprovalMode,
    storage::SqliteStore,
};

use super::super::{question, steering, turn::TurnOwner};
use super::{ExchangeOwner, Opening, hydrate, runtime};

/// Retain the current approval mode and compositor input link of this exchange.
#[derive(Deserialize, Serialize)]
pub(super) struct Resume {
    pub(super) approval_mode: Option<ApprovalMode>,
    pub(super) input_id: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    decision: Option<DecisionIdentity>,
}

#[derive(Deserialize, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
enum DecisionIdentity {
    RequiredAnswer {
        question_id: String,
        message_id: String,
    },
}

impl SqliteStore {
    /// Commit addressed resume control, steering bindings, and the exchange clock together.
    pub(in crate::storage) fn save_event_exchange_resume(
        &mut self,
        exchange: &Exchange,
        previous: &ExchangeResumePredecessor<'_>,
    ) -> Result<()> {
        self.save_indexed_resume(exchange, previous, None, None)
    }

    /// Resume a live interaction for clarification while keeping its decision set open.
    pub(crate) fn save_question_discussion_resume(
        &mut self,
        exchange: &Exchange,
        previous: &ExchangeResumePredecessor<'_>,
    ) -> Result<()> {
        let question = exchange
            .elicitation()
            .filter(|question| question.clarification_active)
            .context("clarification has no active question set")?;
        self.save_indexed_resume(exchange, previous, None, Some(question))
    }

    /// Recheck the addressed decision and retain the resumed cycle before it can dispatch.
    pub(crate) fn save_required_answer_resume(
        &mut self,
        exchange: &Exchange,
        previous: &ExchangeResumePredecessor<'_>,
        answer: &QuestionRecord,
        submission: &SubmissionRecord,
    ) -> Result<()> {
        self.save_indexed_resume(exchange, previous, Some((answer, submission)), None)
    }

    fn save_indexed_resume(
        &mut self,
        exchange: &Exchange,
        previous: &ExchangeResumePredecessor<'_>,
        answer: Option<(&QuestionRecord, &SubmissionRecord)>,
        question: Option<&crate::plan::PlanElicitation>,
    ) -> Result<()> {
        self.verify_committed_exchange(exchange)?;
        let owner = ExchangeOwner {
            session_id: &exchange.session_id,
            exchange_id: &exchange.id,
        };
        let now = SystemClock.now_ms();
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let predecessor = owner.state(&transaction)?;
        ensure!(
            predecessor == ExchangeState::Running,
            "resume lost its durable exchange predecessor"
        );
        verify_predecessor(&transaction, owner, exchange, previous, question)?;
        let decision_identity = if let Some((answer, submission)) = answer {
            ensure!(
                previous.submission.as_str() == submission.id
                    && submission.delivery == SendAttemptState::Prepared,
                "continuation receipt changed"
            );
            Some(verify_required_answer(
                &transaction,
                owner,
                answer,
                submission,
            )?)
        } else {
            None
        };

        let saved = Resume {
            approval_mode: exchange.approval_mode,
            input_id: exchange.input_message_id.clone(),
            decision: decision_identity,
        };
        let details = serde_json::to_string(&saved)?;
        transaction.execute(
            "INSERT INTO session_event (session_id, exchange_id, kind, occurred_at_ms, details)
             VALUES (?1, ?2, 'exchange_resumed', ?3, ?4)",
            params![owner.session_id, owner.exchange_id, now, details],
        )?;
        for (id, _) in &previous.steering {
            let prompt = exchange
                .input_node(id)
                .context("restart lost its input owner")?;
            ensure!(
                prompt.restarted_submission.as_ref() == Some(previous.submission)
                    && !prompt.consumption.is_consumed(),
                "restart lost its in-memory steer binding"
            );
            steering::require_unconsumed(&transaction, owner, prompt)?;
        }
        Self::write_event_task_exchange(&transaction, owner.session_id, exchange, now)?;
        Self::write_event_exchange_clock(&transaction, exchange, now)?;
        transaction.commit()?;
        self.publish_admission_exchange(
            owner.session_id,
            owner.exchange_id,
            Some(question.is_some()),
        )
    }
}

fn verify_required_answer(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    answer: &QuestionRecord,
    submission: &SubmissionRecord,
) -> Result<DecisionIdentity> {
    let latest: String = connection.query_row(
        "SELECT exchange_id FROM session_event AS opened
         WHERE session_id=?1 AND kind='exchange_opened'
           AND NOT EXISTS (SELECT 1 FROM session_event AS retired
               WHERE retired.exchange_id=opened.exchange_id AND retired.kind='exchange_retracted')
         ORDER BY event_id DESC LIMIT 1",
        [owner.session_id],
        |row| super::super::admission::read_id(row, 0),
    )?;
    let native_thread: Option<String> = connection.query_row(
        "SELECT provider_thread_id FROM session WHERE id=?1 AND deleted=0",
        [owner.session_id],
        |row| row.get(0),
    )?;
    ensure!(
        latest == owner.exchange_id
            && submission.request.owner()? == ThreadOwner::root(owner.session_id)
            && submission
                .request
                .provider_session_id
                .as_ref()
                .map(|id| id.as_str())
                == native_thread.as_deref(),
        "continuation does not own the latest exchange and provider thread"
    );
    let unsettled: bool = connection.query_row(
        "SELECT EXISTS(SELECT 1 FROM session_event AS request
           WHERE request.session_id=?1 AND request.exchange_id=?2 AND request.kind='turn_requested'
             AND NOT EXISTS(SELECT 1 FROM session_event AS terminal
               WHERE terminal.turn_id=request.turn_id AND terminal.kind='turn_finished'))",
        params![owner.session_id, owner.exchange_id],
        |row| row.get(0),
    )?;
    ensure!(!unsettled, "continuation has an unsettled preceding turn");

    SqliteStore::verify_required_answer_continuation(
        connection,
        owner.session_id,
        owner.exchange_id,
        answer,
        submission,
    )?;
    let QuestionResolution::Answered { message_id, .. } = &answer.resolution else {
        anyhow::bail!("required answer is unresolved");
    };
    Ok(DecisionIdentity::RequiredAnswer {
        question_id: answer.id.as_str().to_owned(),
        message_id: message_id.clone(),
    })
}

/// Seek the control observation without rehydrating provider messages.
pub(super) fn latest(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    cutoff: i64,
) -> Result<Option<Resume>> {
    let details: Option<String> = connection
        .query_row(
            "SELECT details FROM session_event
         WHERE session_id = ?1 AND exchange_id = ?2 AND kind = 'exchange_resumed'
           AND event_id <= ?3 ORDER BY event_id DESC LIMIT 1",
            params![owner.session_id, owner.exchange_id, cutoff],
            |row| row.get(0),
        )
        .optional()?;
    Ok(details.as_deref().map(serde_json::from_str).transpose()?)
}

fn verify_predecessor(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    exchange: &Exchange,
    previous: &ExchangeResumePredecessor<'_>,
    question: Option<&crate::plan::PlanElicitation>,
) -> Result<()> {
    let retained = runtime::clock_observation(connection, owner, i64::MAX)?
        .context("resume has no durable exchange clock")?;
    let waiting = runtime::task_wait(connection, owner, i64::MAX)?
        .is_some_and(|wait| wait.awaiting_input)
        || hydrate::has_required_question(connection, owner, i64::MAX)?;
    let control = match latest(connection, owner, i64::MAX)? {
        Some(control) => control,
        None => {
            let (opening, input_id): (String, Option<String>) = connection.query_row(
                "SELECT opened.details, work.opening_input_id FROM exchange AS work
                 JOIN session_event AS opened ON opened.event_id = work.opening_source_event_id
                 WHERE work.session_id = ?1 AND work.id = ?2",
                params![owner.session_id, owner.exchange_id],
                |row| Ok((row.get(0)?, row.get(1)?)),
            )?;
            let opening: Opening = serde_json::from_str(&opening)?;
            Resume {
                approval_mode: opening.approval_mode,
                input_id,
                decision: None,
            }
        }
    };
    ensure!(
        owner.disposition(connection, i64::MAX)? == HistoryDisposition::Current
            && retained.clock == previous.clock
            && retained.collection == previous.collection
            && retained.occupancy.user_wait_resume == previous.user_wait_resume
            && retained.cancellation_requested == exchange.cancellation_requested
            && waiting == previous.awaiting_input
            && control.approval_mode == previous.approval
            && control.input_id == previous.input_id
            && question::interaction::active_through(
                connection,
                owner.session_id,
                owner.exchange_id,
                i64::MAX
            )?
            .as_ref()
            .map(|(_, elicitation)| elicitation)
                == question,
        "resume lost its durable exchange predecessor"
    );
    Ok(())
}

#[cfg(test)]
mod tests;
