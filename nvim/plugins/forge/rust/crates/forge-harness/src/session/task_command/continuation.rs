//! Continue the workflow selected by an exact saved revision.

use crate::session::command::{
    QuestionWorkflow, WorkflowContinuationRequest, validate_question_exchange,
    WorkflowContinuationTarget,
};
use crate::session::tasks::{Task, TaskContinuation};
use crate::session::{ExchangeState, SessionServices};

use super::{OperationError, PlanSourceGuard, TaskCommandError, now_ms, rejected};
use super::task_write::{WorkflowInputReservation, TaskWrite};

/// Check review answers before requesting plan approval.
pub(super) fn validate_review(
    request: &WorkflowContinuationRequest,
    current: Option<&Task>,
    services: &SessionServices,
) -> Result<(), OperationError> {
    let WorkflowContinuationTarget::Questions(selection) = &request.target else {
        return Ok(());
    };
    let QuestionWorkflow::PlanReview(source) = &selection.workflow else {
        return Ok(());
    };
    source.validate_target(current).map_err(rejected)?;
    let store = crate::history::ReadStore::current(&services.observer.data_root)
        .map_err(|error| OperationError::Domain(error.into()))?;
    let plan = store
        .load_plan(source.source().id().as_str())
        .map_err(OperationError::Domain)?
        .ok_or_else(|| rejected(TaskCommandError::PlanMissing))?;
    source.source().validate(&plan).map_err(rejected)?;
    let review = plan.review.ok_or_else(|| rejected(TaskCommandError::Changed))?;
    selection.questions.validate(&review.elicitation).map_err(rejected)
}

/// Prepare continuation input and question consumption without starting native work.
pub(super) fn continue_workflow(
    request: WorkflowContinuationRequest,
    current: Option<&Task>,
    services: &SessionServices,
) -> Result<TaskWrite, OperationError> {
    let store = crate::history::ReadStore::current(&services.observer.data_root)
        .map_err(|error| OperationError::Domain(error.into()))?;
    let now_ms = now_ms()?;
    let prior = current.map(|task| task.permit());
    let mut records = crate::history::TaskRecords::default();
    let instruction;
    let next_task;
    let WorkflowContinuationTarget::Questions(selection) = &request.target else {
        unreachable!("plan approval uses the execution command")
    };
    match &selection.workflow {
        QuestionWorkflow::Plan { source, task } => {
            task.validate(current).map_err(rejected)?;
            let mut plan = store
                .load_plan(source.id().as_str())
                .map_err(OperationError::Domain)?
                .ok_or_else(|| rejected(TaskCommandError::PlanMissing))?;
            source.validate(&plan).map_err(rejected)?;
            let elicitation = plan
                .elicitation
                .as_ref()
                .ok_or_else(|| rejected(TaskCommandError::Changed))?;
            selection.questions.validate(elicitation).map_err(rejected)?;
            if elicitation.has_pending_decisions() {
                let questions = selection.questions.clone();
                return Ok(TaskWrite::WaitForAnswers {
                    request: Box::new(request),
                    prior,
                    questions,
                });
            }
            let elicitation = plan
                .elicitation
                .take()
                .expect("validated plan retains elicitation");
            let feedback = elicitation.feedback();
            for question in &elicitation.question_set.questions {
                let response = elicitation
                    .answer
                    .iter()
                    .find(|answer| answer.question_id == question.id)
                    .map(|answer| answer.response.clone());
                plan.question_ledger.resolve(question, response, now_ms);
            }
            crate::session::planning::state_machine::PlanStateMachine::apply(
                &mut plan,
                crate::session::planning::state_machine::PlanEvent::FeedbackConsumed,
                now_ms,
            )
            .map_err(OperationError::Domain)?;
            plan.generation.reset_no_progress();
            instruction = match crate::session::planning::resolved_questions(&elicitation) {
                Some(answers) => crate::session::planning::PlanPrompt::feedback(answers),
                None => crate::session::planning::PlanPrompt::withdrawn(
                    "no questions were recorded",
                ),
            };
            let latest_exchange = store
                .latest_exchange(services.observer.session_id())
                .map_err(OperationError::Domain)?;
            records.plan.push(plan.clone());
            records
                .lifecycle
                .push(crate::session::planning::PlanLifecycleRecord {
                    id: uuid::Uuid::new_v4().to_string(),
                    session_id: services.observer.session_id().into(),
                    plan_id: plan.id.clone(),
                    title: plan.title.clone(),
                    anchor: latest_exchange
                        .as_ref()
                        .map(crate::session::planning::ExchangeAnchor::capture),
                    kind: crate::session::planning::PlanLifecycleKind::QuestionAnswered,
                    model_revision: plan.model_revision,
                    user_revision: plan.user_revision,
                    overall_comment: None,
                    annotation: Vec::new(),
                    question: Some(elicitation.question_set),
                    answer: Some(feedback),
                    created_at_ms: now_ms,
                });
            records.source_plan = Some(PlanSourceGuard::Working(source.clone()));
            let mut task = current
                .ok_or_else(|| rejected(TaskCommandError::MissingTask))?
                .draft();
            let crate::session::tasks::WorkflowSnapshot::Plan { plan: active } =
                &mut task.workflow
            else {
                return Err(rejected(TaskCommandError::Changed));
            };
            active.artifact = plan;
            let exchange = latest_exchange.ok_or_else(|| rejected(TaskCommandError::Changed))?;
            task.turn = Some(crate::session::tasks::TaskTurn {
                id: crate::session::tasks::TaskTurnId {
                    exchange_ordinal: exchange.ordinal,
                    turn_ordinal: exchange.turn.len(),
                },
                continuation: Some(TaskContinuation::pending(
                    "The planning questions were answered".into(),
                    instruction.clone(),
                )),
            });
            next_task = Some(Task::try_from(task).map_err(OperationError::Domain)?);
        }
        QuestionWorkflow::Exchange(source) => {
            let mut exchange = store
                .load_exchange_metadata(source.id.as_str())
                .map_err(OperationError::Domain)?
                .ok_or_else(|| rejected(TaskCommandError::Changed))?;
            validate_question_exchange(source, &exchange, current).map_err(rejected)?;
            if exchange
                .turn
                .iter()
                .any(|turn| turn.state() == forge_exchange::turn::TurnState::Running)
            {
                return Err(rejected(TaskCommandError::Changed));
            }
            let elicitation = exchange
                .elicitation()
                .ok_or_else(|| rejected(TaskCommandError::Changed))?;
            selection.questions.validate(elicitation).map_err(rejected)?;
            if elicitation.has_pending_decisions() {
                let questions = selection.questions.clone();
                return Ok(TaskWrite::WaitForAnswers {
                    request: Box::new(request),
                    prior,
                    questions,
                });
            }
            let state = exchange.state();
            if !matches!(
                state,
                ExchangeState::Running | ExchangeState::Complete | ExchangeState::Interrupted
            ) {
                return Err(OperationError::Domain(
                    forge_exchange::ExchangeError::Rejected(format!(
                        "input append rejected: exchange={}, state={state:?}, origin=QuestionFeedback, input_id=None, question=true",
                        exchange.id,
                    ))
                    .into(),
                ));
            }
            let resolved = crate::session::planning::resolved_questions(elicitation);
            // The task commit clears the saved question gate and publishes exchange membership.
            exchange.set_elicitation(None);
            exchange.set_awaiting_input(false);
            records.exchange = Some(Box::new(exchange));
            instruction = match resolved {
                Some(answers) => forge_provider_api::forge::TurnInput::new(
                    forge_provider_api::forge::TurnKind::WorkflowAnswers { answers },
                ),
                None => crate::session::planning::task_step(
                    forge_provider_api::forge::TaskStep::AnswersResolved,
                ),
            };
            next_task = continuation_task(
                current,
                &source.completed_turn,
                &instruction,
                now_ms,
            )?;
        }
        QuestionWorkflow::PlanReview(_) => {
            unreachable!("review continuation uses the plan approval path")
        }
    }
    Ok(TaskWrite::Continuation(Box::new(WorkflowInputReservation {
        request,
        prior,
        next_task,
        records,
        instruction,
    })))
}

/// Reserve explicit continuation work while preserving the completed-turn boundary and task identity.
fn continuation_task(
    current: Option<&Task>,
    completed: &crate::session::tasks::TaskTurnId,
    instruction: &forge_provider_api::forge::TurnInput,
    now_ms: i64,
) -> Result<Option<Task>, OperationError> {
    let Some(current) = current else {
        return Ok(None);
    };
    if !current.entry_accepted()
        || !matches!(
            current.status(),
            crate::session::tasks::TaskStatus::Running | crate::session::tasks::TaskStatus::Waiting
        )
    {
        return Err(rejected(TaskCommandError::Changed));
    }
    if current.turn.as_ref().is_some_and(|turn| {
        turn.id > *completed || turn.id == *completed && turn.continuation.is_some()
    }) {
        return Err(rejected(TaskCommandError::Changed));
    }
    let mut task = current.draft();
    task.updated_at_ms = now_ms;
    task.turn = Some(crate::session::tasks::TaskTurn {
        id: completed.clone(),
        continuation: Some(TaskContinuation::pending(
            "The selected workflow was continued".into(),
            instruction.clone(),
        )),
    });
    Task::try_from(task).map(Some).map_err(OperationError::Domain)
}
