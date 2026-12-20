//! Revalidate live question authority and apply plan decisions inside their original transaction.
use crate::error::{Context, Result, ensure};
use crate::exchange::command::ExchangeContinuationAuthority as _;
use crate::question::QuestionId;
use rusqlite::{Connection, OptionalExtension};

mod presentation;
use forge_harness_storage::question as stored;
pub(crate) use forge_harness_storage::question::{
    Opening, discuss, display, has_owned_question, interaction, open, position_for_tool, record,
    records, retire_for_exchange, retire_task_questions, revise, settle, stopped_sources,
};
pub(crate) use presentation::SavedQuestionPresentation;

/// Revalidate the latest locally retained exchange and task in one snapshot.
pub(crate) fn continuation_current(
    connection: &Connection,
    session_id: &str,
    selection: &crate::exchange::command::ExchangeContinuationSelection,
) -> Result<bool> {
    let read = connection
        .is_autocommit()
        .then(|| connection.unchecked_transaction())
        .transpose()?;
    let connection = read.as_deref().unwrap_or(connection);
    let latest = stored::latest_exchange(connection, session_id)?;
    if latest.as_deref() != Some(selection.id().as_str()) {
        return Ok(false);
    }
    let Some(exchange) =
        super::exchange::hydrate::load(connection, selection.id().as_str(), None, false)?
    else {
        return Ok(false);
    };
    let task = forge_harness_storage::session::task_payload(connection, session_id)?;
    let task: Option<crate::task::Task> = task.as_deref().map(serde_json::from_str).transpose()?;
    Ok(selection.validate(&exchange, task.as_ref()).is_ok())
}

/// Commit a decision, its attached Plan workflow, and the original response in one transaction.
pub(in crate::storage) fn answer_plan(
    connection: &Connection,
    files: &crate::plan::PlanFileStore,
    session_id: &str,
    request: &crate::plan::PlanQuestionAnswerRequest,
    prepare: &crate::storage::question::PreparePlanAnswer<'_>,
) -> std::result::Result<crate::plan::PlanQuestionAnswerCommit, crate::plan::PlanQuestionAnswerError>
{
    use crate::plan::{
        PlanQuestionAnswerCommit, PlanQuestionAnswerError, PlanQuestionOwner, PlanState,
    };
    use crate::task::{SessionTaskController, Task, WorkflowSnapshot};

    stored::require_transaction(connection)
        .map_err(crate::HarnessError::from)
        .map_err(PlanQuestionAnswerError::State)?;
    let operation = request.operation_id();
    let original = request.receipt();
    let previous = stored::plan_answer_receipt(connection, session_id, operation)
        .map_err(crate::HarnessError::from)
        .map_err(PlanQuestionAnswerError::State)?;
    if let Some((previous_request, result)) = previous {
        let previous = crate::codec::from_str::<crate::plan::question_answer::AnswerPlanQuestion>(
            &previous_request,
        )
        .map_err(PlanQuestionAnswerError::ReceiptCodec)?;
        if &previous != original {
            return Err(PlanQuestionAnswerError::IdentityConflict);
        }
        return PlanQuestionAnswerCommit::recover(request, &result);
    }
    let rendered;
    let request = if request.needs_prompt_preparation() {
        let (workspace, provider) = stored::prompt_context(connection, session_id)
            .map_err(crate::HarnessError::from)
            .map_err(PlanQuestionAnswerError::State)?;
        let mut answer = request.clone();
        prepare(&mut answer, &workspace, &provider)?;
        rendered = answer;
        &rendered
    } else {
        request
    };
    if matches!(request.owner(), PlanQuestionOwner::Interaction) {
        let (_, mut elicitation) = interaction::active(connection, session_id, request.source_id())
            .map_err(crate::HarnessError::from)
            .map_err(PlanQuestionAnswerError::State)?
            .ok_or(PlanQuestionAnswerError::TargetMissing)?;
        crate::storage::question::apply_plan_response(&mut elicitation, request)?;
        let now = crate::provider::retry::now_ms();
        interaction::save(
            connection,
            session_id,
            request.source_id(),
            &elicitation,
            now,
        )
        .map_err(crate::HarnessError::from)
        .map_err(PlanQuestionAnswerError::State)?;
        let result = PlanQuestionAnswerCommit::new(request, elicitation)?;
        stored::retain_plan_answer(connection, session_id, operation, original, &result)
            .map_err(crate::HarnessError::from)
            .map_err(PlanQuestionAnswerError::State)?;
        return Ok(result);
    }

    let current = forge_harness_storage::session::task_payload(connection, session_id)
        .optional()?
        .flatten();
    let mut task: Option<Task> = current.as_deref().map(serde_json::from_str).transpose()?;
    let mut plan =
        crate::storage::SqliteStore::event_plan_read(connection, files, request.source_id())
            .map_err(PlanQuestionAnswerError::State)?
            .filter(|plan| plan.session_id == session_id)
            .ok_or(PlanQuestionAnswerError::TargetMissing)?;
    let attached = task.as_ref().is_some_and(|task| matches!(
        &task.workflow, WorkflowSnapshot::Plan { plan: current } if current.artifact.id == plan.id
    ));
    if matches!(request.owner(), PlanQuestionOwner::Plan) && !attached {
        return Err(PlanQuestionAnswerError::TargetMissing);
    }
    let elicitation = match request.owner() {
        PlanQuestionOwner::Plan if plan.state == PlanState::AwaitingInput => {
            plan.elicitation.as_mut()
        }
        PlanQuestionOwner::PlanReview if plan.state == PlanState::AwaitingReview => {
            plan.review.as_mut().map(|review| &mut review.elicitation)
        }
        _ => None,
    }
    .ok_or(PlanQuestionAnswerError::TargetMissing)?;
    if matches!(request.owner(), PlanQuestionOwner::PlanReview) {
        elicitation.require_review_confirmation();
    }
    crate::storage::question::apply_plan_response(elicitation, request)?;
    let now = crate::provider::retry::now_ms();
    interaction::plan_answer_display(
        connection,
        session_id,
        request.source_id(),
        elicitation,
        now,
    )
    .map_err(crate::HarnessError::from)
    .map_err(PlanQuestionAnswerError::State)?;
    let result = PlanQuestionAnswerCommit::new(request, elicitation.clone())?;
    let plan = crate::storage::SqliteStore::event_plan_write(connection, files, &plan, &[])
        .map_err(PlanQuestionAnswerError::State)?;
    if let Some(task) = task.as_mut().filter(|_| attached) {
        SessionTaskController::apply_plan_answer(task, plan)
            .map_err(PlanQuestionAnswerError::InvalidAnswer)?;
        super::session::set_task(connection, session_id, Some(task), now)
            .map_err(PlanQuestionAnswerError::State)?;
    }
    stored::retain_plan_answer(connection, session_id, operation, original, &result)
        .map_err(crate::HarnessError::from)
        .map_err(PlanQuestionAnswerError::State)?;
    Ok(result)
}

/// Keep the native tool address so its eventual display row can attach the question.
pub(crate) fn open_from_tool(
    connection: &Connection,
    session: &str,
    exchange: &str,
    id: &QuestionId,
    opening: &Opening,
    call: &crate::exchange::QuestionToolCall,
    now: i64,
) -> Result<()> {
    use crate::provider::ScopeOwner;

    let scope = call.scope();
    ensure!(
        scope.owner().session_id().as_str() == session && scope.exchange_id.as_str() == exchange,
        "question tool changed its original exchange"
    );
    let native_item = call
        .item_id()
        .context("question has no original tool item")?;
    open(connection, session, exchange, id, opening, now)?;
    stored::attach_tool(
        connection,
        session,
        id,
        &scope.turn_id,
        native_item,
        call.saved_tool_id(),
    )
    .map_err(crate::HarnessError::from)
}
