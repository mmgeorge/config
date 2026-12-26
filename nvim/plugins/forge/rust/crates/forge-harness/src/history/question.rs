//! Save questions and recheck plan answers in the transaction that applies them.
use crate::clock::{Clock as _, SystemClock};
use crate::error::{Context, Result};
use crate::plan::PlanFileStore;
use crate::plan_answer::{
    AnswerPlanQuestion, PlanAnswerReceipt, PlanQuestionAnswerError, PlanQuestionAnswerRequest,
};
use crate::task::{Task, TaskStatus, WorkflowSnapshot};
use forge_exchange::question::QuestionRecord;
pub use forge_history::question::display;
pub(crate) use forge_history::question::retire_for_exchange;
use forge_history::question::{self as stored, QuestionTransaction};
use forge_plan::PlanState;
use forge_provider_api::{QuestionReply, QuestionReplyResponse};
use rusqlite::{Connection, OptionalExtension, TransactionBehavior};

use super::HistoryStore;

impl HistoryStore {
    /// Read a retry record and its questions from one snapshot.
    pub(crate) fn read_questions<'a>(
        &'a self,
        session_id: &'a str,
    ) -> forge_history::Result<QuestionTransaction<'a>> {
        Ok(QuestionTransaction::new(
            self.connection.unchecked_transaction()?,
            session_id,
        ))
    }

    /// Serialize a question edit with task changes and other writes to this session.
    pub(crate) fn edit_questions<'a>(
        &'a mut self,
        session_id: &'a str,
    ) -> forge_history::Result<QuestionTransaction<'a>> {
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        Ok(QuestionTransaction::new(transaction, session_id))
    }
}

impl From<rusqlite::Error> for PlanQuestionAnswerError {
    /// Preserve the SQL cause while keeping the public storage failure category stable.
    fn from(error: rusqlite::Error) -> Self {
        Self::State(error.into())
    }
}

/// Commit a decision, its attached Plan workflow, and the original response in one transaction.
fn answer_plan(
    connection: &Connection,
    files: &PlanFileStore,
    session_id: &str,
    request: &PlanQuestionAnswerRequest,
    prepare: &PreparePlanAnswer<'_>,
) -> Result<PlanAnswerReceipt, PlanQuestionAnswerError> {
    stored::require_transaction(connection)
        .map_err(crate::HarnessError::from)
        .map_err(PlanQuestionAnswerError::State)?;
    let operation = request.operation_id();
    let original = request.answer();
    let previous = stored::plan_answer_receipt(connection, session_id, operation)
        .map_err(crate::HarnessError::from)
        .map_err(PlanQuestionAnswerError::State)?;
    if let Some((previous_request, result)) = previous {
        let previous = crate::codec::from_str::<AnswerPlanQuestion>(&previous_request)
            .map_err(PlanQuestionAnswerError::ReceiptCodec)?;
        if &previous != original {
            return Err(PlanQuestionAnswerError::IdentityConflict);
        }
        return PlanAnswerReceipt::recover(request, &result);
    }
    let rendered;
    let request = if request.has_attachments() {
        let workspace = stored::session_workspace(connection, session_id)
            .map_err(crate::HarnessError::from)
            .map_err(PlanQuestionAnswerError::State)?;
        let mut answer = request.clone();
        prepare(&mut answer, &workspace)?;
        rendered = answer;
        &rendered
    } else {
        request
    };
    let target = &request.answer().target;
    let current = forge_history::session::task_payload(connection, session_id)
        .optional()?
        .flatten();
    let mut task: Option<Task> = current.as_deref().map(serde_json::from_str).transpose()?;
    let mut plan = HistoryStore::read_plan(connection, files, &target.id)
        .map_err(PlanQuestionAnswerError::State)?
        .filter(|plan| plan.session_id == session_id)
        .ok_or(PlanQuestionAnswerError::TargetMissing)?;
    let attached = task.as_ref().is_some_and(|task| matches!(
        &task.workflow, WorkflowSnapshot::Plan { plan: current } if current.artifact.id == plan.id
    ));
    if plan.state != PlanState::AwaitingReview {
        return Err(PlanQuestionAnswerError::TargetMissing);
    }
    let elicitation = plan
        .review
        .as_mut()
        .map(|review| &mut review.elicitation)
        .ok_or(PlanQuestionAnswerError::TargetMissing)?;
    request.apply_to(elicitation)?;
    let now = SystemClock.now_ms();
    let result = PlanAnswerReceipt::new(request, elicitation.clone())?;
    let plan = HistoryStore::write_plan(connection, files, &plan, &[])
        .map_err(PlanQuestionAnswerError::State)?;
    if let Some(task) = task.as_mut().filter(|_| attached) {
        task.apply_plan_answer(plan)
            .map_err(PlanQuestionAnswerError::InvalidAnswer)?;
        super::session::set_task(connection, session_id, Some(task), now)
            .map_err(PlanQuestionAnswerError::State)?;
    }
    stored::retain_plan_answer(connection, session_id, operation, original, &result)
        .map_err(crate::HarnessError::from)
        .map_err(PlanQuestionAnswerError::State)?;
    Ok(result)
}

/// Prepare an authored reply against the destination captured by the transaction.
pub(crate) type PreparePlanAnswer<'a> =
    dyn Fn(&mut PlanQuestionAnswerRequest, &str) -> Result<(), PlanQuestionAnswerError> + 'a;

impl HistoryStore {
    /// Verify the detached answer and its current task against the prepared native input.
    pub(in crate::history) fn verify_required_answer(
        connection: &Connection,
        session_id: &str,
        exchange_id: &str,
        expected: &QuestionRecord,
        reply: &QuestionReply,
    ) -> Result<()> {
        use forge_exchange::question::{
            QuestionMessageKind, QuestionRequirement, QuestionResolution,
        };

        crate::error::ensure!(
            !connection.is_autocommit(),
            "required answer validation requires an admission transaction"
        );
        let current = stored::record(connection, session_id, &expected.id)?
            .context("required answer is missing from its originating session")?;
        let QuestionResolution::Answered { message_id, .. } = &current.resolution else {
            crate::error::bail!("required answer is no longer resolved");
        };
        let QuestionResolution::Answered {
            message_id: expected_message,
            ..
        } = &expected.resolution
        else {
            crate::error::bail!("required answer was unresolved when admitted");
        };
        let message = current
            .discussion
            .iter()
            .find(|message| {
                message.id == *message_id && message.kind == QuestionMessageKind::Answer
            })
            .context("required answer lost its retained message")?;
        crate::error::ensure!(
            current.exchange_id == exchange_id
                && current.exchange_id == expected.exchange_id
                && current.task_id == expected.task_id
                && current.requirement == QuestionRequirement::Required
                && current.content.revision == expected.content.revision
                && message_id == expected_message
                && reply.question_id == current.id.as_str()
                && reply.revision == current.content.revision
                && reply.message_id == *message_id
                && reply.question == current.content.question
                && matches!(&reply.response, QuestionReplyResponse::Answer { answer, .. } if answer == &message.text),
            "required answer authority changed before dispatch"
        );
        let cancelled =
            forge_history::question::exchange_stopped(connection, session_id, exchange_id)?;
        crate::error::ensure!(!cancelled, "required answer's exchange was cancelled");
        let task: Option<Task> = Self::read_task_payload(connection, session_id)?
            .as_deref()
            .map(crate::codec::from_str)
            .transpose()?;
        crate::error::ensure!(
            task.as_ref().map(|task| task.id.as_str()) == current.task_id.as_deref()
                && task.as_ref().is_none_or(|task| task.entry_accepted()
                    && matches!(task.status(), TaskStatus::Running | TaskStatus::Waiting)),
            "required answer task is no longer active"
        );
        Ok(())
    }

    /// Save a validated decision under the task mutation gate.
    pub(crate) fn commit_question_answer(
        &mut self,
        session_id: &str,
        request: &PlanQuestionAnswerRequest,
        prepare: &PreparePlanAnswer<'_>,
    ) -> Result<PlanAnswerReceipt, PlanQuestionAnswerError> {
        let cache = self
            .session_cache(session_id)
            .map_err(PlanQuestionAnswerError::State)?;
        cache
            .with_task_mutation(|| {
                Ok(self.commit_question_answer_locked(session_id, request, prepare))
            })
            .map_err(PlanQuestionAnswerError::State)?
    }

    /// Couple the answer, dependent task snapshot, and immutable retry receipt in one transaction.
    fn commit_question_answer_locked(
        &mut self,
        session_id: &str,
        request: &PlanQuestionAnswerRequest,
        prepare: &PreparePlanAnswer<'_>,
    ) -> Result<PlanAnswerReceipt, PlanQuestionAnswerError> {
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        {
            let files = PlanFileStore::new(&self.data_root, std::path::PathBuf::new())
                .map_err(PlanQuestionAnswerError::State)?;
            let result = self::answer_plan(&transaction, &files, session_id, request, prepare)?;
            transaction.commit()?;
            self.refresh_session_cache(session_id)
                .map_err(PlanQuestionAnswerError::State)?;
            Ok(result)
        }
    }
}
