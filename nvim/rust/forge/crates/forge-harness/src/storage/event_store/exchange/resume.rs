//! Retain an open exchange's resume before the replacement invocation can dispatch.

use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, TransactionBehavior, params};
use serde::{Deserialize, Serialize};

use crate::{
    broker::{Clock, SystemClock},
    exchange::{
        Exchange, ExchangeOutcome, ExchangeResumePredecessor, ExchangeState, HistoryDisposition,
    },
    plan::execution::PlanExecutionLifecycleEvent,
    provider::{
        ThreadOwner,
        submission::{SubmissionRecord, SubmissionState},
    },
    question::{QuestionRecord, QuestionResolution},
    session::ApprovalMode,
    storage::SqliteStore,
    task::{Task, TaskInputDelivery, WorkflowSnapshot},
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

/// Carry the exact retained decision that can continue an already completed exchange.
pub(crate) enum TerminalExchangeDecision<'decision> {
    RequiredAnswer(&'decision QuestionRecord),
    PlanReview { task: &'decision Task },
}

#[derive(Deserialize, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
enum DecisionIdentity {
    RequiredAnswer {
        question_id: String,
        message_id: String,
    },
    PlanReview {
        execution_id: String,
        entry_id: String,
        revision: u32,
    },
}

#[derive(Serialize)]
struct Continued<'decision> {
    previous_close_event_id: i64,
    decision: &'decision DecisionIdentity,
    submission_id: &'decision str,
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
    pub(crate) fn save_terminal_exchange_resume(
        &mut self,
        exchange: &Exchange,
        previous: &ExchangeResumePredecessor<'_>,
        decision: TerminalExchangeDecision<'_>,
        submission: &SubmissionRecord,
    ) -> Result<()> {
        self.save_indexed_resume(exchange, previous, Some((decision, submission)), None)
    }

    fn save_indexed_resume(
        &mut self,
        exchange: &Exchange,
        previous: &ExchangeResumePredecessor<'_>,
        terminal: Option<(TerminalExchangeDecision<'_>, &SubmissionRecord)>,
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
            predecessor == ExchangeState::Running
                || terminal.is_some() && predecessor == ExchangeState::Complete,
            "resume lost its durable exchange predecessor"
        );
        verify_predecessor(
            &transaction,
            owner,
            exchange,
            previous,
            predecessor,
            question,
        )?;
        let decision_identity = if let Some((decision, submission)) = terminal {
            ensure!(
                previous.submission.as_str() == submission.id
                    && submission.delivery == SubmissionState::Prepared,
                "continuation receipt changed"
            );
            let decision = verify_terminal_decision(&transaction, owner, &decision, submission)?;
            if predecessor == ExchangeState::Complete {
                let previous_close = super::latest_local_close(&transaction, owner.session_id)?
                    .filter(|closed| {
                        closed.exchange_id == owner.exchange_id
                            && closed.details.outcome == ExchangeOutcome::Complete
                    })
                    .context("continuation lost the latest completed exchange")?;
                let replayed: bool = transaction.query_row(
                    "SELECT EXISTS(SELECT 1 FROM session_event
                       WHERE session_id=?1 AND exchange_id=?2 AND kind='exchange_resumed'
                         AND json_extract(details,'$.decision')=?3)",
                    params![
                        owner.session_id,
                        owner.exchange_id,
                        serde_json::to_string(&decision)?
                    ],
                    |row| row.get(0),
                )?;
                ensure!(!replayed, "this decision already continued the exchange");
                let continued = Continued {
                    previous_close_event_id: previous_close.event_id,
                    decision: &decision,
                    submission_id: &submission.id,
                };
                owner.continue_completed(&transaction, now, &serde_json::to_string(&continued)?)?;
            }
            Some(decision)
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
            "INSERT INTO session_event (session_id, exchange_id, item_id, kind, occurred_at_ms, details)
             VALUES (?1, ?2, ?3, 'exchange_resumed', ?4, ?5)",
            params![owner.session_id, owner.exchange_id, previous.submission.as_str(), now, details],
        )?;
        for (id, expected) in &previous.steering {
            let prompt = exchange
                .input_node(id)
                .context("restart lost its input owner")?;
            ensure!(
                prompt.restarted_submission.as_ref() == Some(previous.submission)
                    && !prompt.consumption.is_consumed(),
                "restart lost its in-memory steer binding"
            );
            steering::bind_restart(
                &transaction,
                owner,
                prompt,
                expected.as_ref(),
                previous.submission,
                now,
            )?;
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

fn verify_terminal_decision(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    decision: &TerminalExchangeDecision<'_>,
    submission: &SubmissionRecord,
) -> Result<DecisionIdentity> {
    let latest: String = connection.query_row(
        "SELECT exchange_id FROM session_event AS opened
         WHERE session_id=?1 AND kind='exchange_opened'
           AND NOT EXISTS (SELECT 1 FROM session_event AS retired
               WHERE retired.exchange_id=opened.exchange_id AND retired.kind='exchange_retracted')
         ORDER BY event_id DESC LIMIT 1",
        [owner.session_id],
        |row| row.get(0),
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

    match decision {
        TerminalExchangeDecision::RequiredAnswer(question) => {
            SqliteStore::verify_required_answer_continuation(
                connection,
                owner.session_id,
                owner.exchange_id,
                question,
                submission,
            )?;
            let QuestionResolution::Answered { message_id, .. } = &question.resolution else {
                anyhow::bail!("required answer is unresolved");
            };
            Ok(DecisionIdentity::RequiredAnswer {
                question_id: question.id.as_str().to_owned(),
                message_id: message_id.clone(),
            })
        }
        TerminalExchangeDecision::PlanReview { task } => {
            verify_plan_review(connection, owner, task, submission)
        }
    }
}

fn verify_plan_review(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    task: &Task,
    submission: &SubmissionRecord,
) -> Result<DecisionIdentity> {
    let retained: Task = crate::codec::from_str(
        &SqliteStore::event_task_payload(connection, owner.session_id)?
            .context("review task is missing")?,
    )?;
    let entry = task
        .entry
        .as_ref()
        .context("review has no continuation entry")?;
    let current = retained
        .entry
        .as_ref()
        .context("retained review entry is missing")?;
    let (
        WorkflowSnapshot::Implement { execution },
        WorkflowSnapshot::Implement { execution: saved },
    ) = (&task.workflow, &retained.workflow)
    else {
        anyhow::bail!("review no longer owns an implementation task");
    };
    let accepted: Option<u32> = connection.query_row(
        "SELECT accepted_revision FROM plan WHERE session_id=?1 AND id=?2",
        params![owner.session_id, saved.record.plan_id],
        |row| row.get(0),
    )?;
    let review = saved
        .record
        .lifecycle
        .iter()
        .rev()
        .find(|event| matches!(event.event, PlanExecutionLifecycleEvent::Review { .. }));
    ensure!(
        retained.id == task.id && retained.revision == task.revision
            && current.id == entry.id && current.resumed
            && current.delivery == TaskInputDelivery::Pending
            && current.review_exchange.as_deref() == Some(owner.exchange_id)
            && submission.input_message_id.as_deref() == Some(current.id.as_str())
            && submission.request.input.turn().kind() == current.instruction.kind()
            && saved.record.id == execution.record.id
            && saved.record.generation == execution.record.generation
            && saved.record.revision == execution.record.revision
            && saved.record.state == crate::plan::PlanExecutionState::Active
            && saved.record.pending_revision_reason.is_none()
            && accepted == Some(saved.record.revision)
            && review.is_some_and(|review| {
                review.anchor.as_ref().is_some_and(|anchor| anchor.exchange_id == owner.exchange_id)
                    && matches!(&review.event, PlanExecutionLifecycleEvent::Review { revision, .. } if *revision == saved.record.revision)
            }),
        "review decision no longer authorizes this continuation"
    );
    Ok(DecisionIdentity::PlanReview {
        execution_id: execution.record.id.clone(),
        entry_id: entry.id.as_str().to_owned(),
        revision: execution.record.revision,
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

/// Bind a replacement receipt to the invocation which is about to reach the provider.
pub(in crate::storage::event_store) fn bind_dispatch(
    connection: &Connection,
    turn: TurnOwner<'_>,
    record: &SubmissionRecord,
    now: i64,
) -> Result<()> {
    let attempt = serde_json::to_string(&record.attempt_id)?;
    let changed = connection.execute(
        "INSERT INTO session_event (session_id, exchange_id, turn_id, item_id, kind, occurred_at_ms, details)
         SELECT session_id, exchange_id, ?3, item_id, 'exchange_resume_dispatched', ?5, ?6
         FROM session_event
         WHERE session_id = ?1 AND exchange_id = ?2 AND kind = 'exchange_resumed' AND item_id = ?4
         ORDER BY event_id DESC LIMIT 1",
        params![turn.session_id, turn.exchange_id, turn.turn_id, record.id, now, attempt],
    )?;
    ensure!(
        changed == 1
            || record
                .request
                .input
                .turn()
                .restarted_steering_ids()
                .next()
                .is_none(),
        "dispatch has no saved restart for carried steering"
    );
    Ok(())
}

fn verify_predecessor(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    exchange: &Exchange,
    previous: &ExchangeResumePredecessor<'_>,
    state: ExchangeState,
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
            let opening: String = connection.query_row(
                "SELECT details FROM session_event
                 WHERE session_id = ?1 AND exchange_id = ?2 AND kind = 'exchange_opened'",
                params![owner.session_id, owner.exchange_id],
                |row| row.get(0),
            )?;
            let opening: Opening = serde_json::from_str(&opening)?;
            let generated: Option<String> = connection
                .query_row(
                    "SELECT item_id FROM session_event
                 WHERE session_id = ?1 AND exchange_id = ?2 AND kind = 'exchange_generated_input'
                 ORDER BY event_id LIMIT 1",
                    params![owner.session_id, owner.exchange_id],
                    |row| row.get(0),
                )
                .optional()?;
            Resume {
                approval_mode: opening.approval_mode,
                input_id: opening.prompt_id.or(generated),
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
            && (state == ExchangeState::Complete || waiting == previous.awaiting_input)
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
