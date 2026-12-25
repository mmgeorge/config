//! Save prepared task choices and their records through the session task boundary.

use crate::history::{HistoryStore, ReadStore};
use crate::session::{
    ExchangeState, SessionServices,
    command::{
        Command, CommandRequest, PlanSelection, QuestionWorkflow, TaskCommand,
        TaskCommandCheckpoint, TaskCommandError, ResumeWorkflowRequest,
        WorkflowSelection,
        validate_question_exchange,
    },
    tasks::{SessionTasks, TaskCommitContext},
    timeline::TimelinePlacement,
};
use crate::task::TaskFollowUp;

use super::{
    OperationError, PlanSourceGuard, Task, TaskPermit, now_ms, plan_approval, rejected, task_intent,
};

/// Select a task change that can now be written.
pub(in crate::session) enum TaskWrite {
    Resume(TaskPermit),
    Review {
        prior: Option<TaskPermit>,
        change: Box<crate::session::tasks::ReviewedPlan>,
    },
    WaitForAnswers {
        request: Box<crate::session::command::ResumeWorkflowRequest>,
        prior: Option<TaskPermit>,
        questions: crate::session::command::PlanQuestionSetSelection,
    },
    QuestionInput(Box<QuestionInput>),
    Execution(Box<ExecutionUpdate>),
    LocalChange(TaskPermit),
    OpenCurrentPlan {
        permit: TaskPermit,
        source: PlanSelection,
    },
    Start {
        prior: Option<TaskPermit>,
        task: Task,
        source: Option<PlanSourceGuard>,
    },
}

/// Keep the provider input and records that must be saved with its question replies.
pub(in crate::session) struct QuestionInput {
    request: ResumeWorkflowRequest,
    prior: Option<TaskPermit>,
    next_task: Option<Task>,
    records: crate::history::TaskRecords<'static>,
    instruction: forge_provider_api::forge::TurnInput,
}

/// Record the plan and task changes selected by an execution request.
pub(in crate::session) struct ExecutionUpdate {
    pub(super) selection: crate::session::command::PlanExecutionSelection,
    pub(super) prior: Option<TaskPermit>,
    pub(super) change: crate::session::tasks::ReviewedPlan,
    pub(super) question_set: Option<crate::session::command::PlanQuestionSetSelection>,
}

impl TaskWrite {
    /// Build the write that records resolved questions and queues their provider input.
    pub(super) fn from_answers(
        request: ResumeWorkflowRequest,
        current: Option<&Task>,
        services: &SessionServices,
    ) -> Result<TaskWrite, OperationError> {
        let store = ReadStore::current(&services.view.data_root)
            .map_err(|error| OperationError::Domain(error.into()))?;
        let now_ms = now_ms()?;
        let prior = current.map(|task| task.permit());
        let mut records = crate::history::TaskRecords::default();
        let WorkflowSelection::Questions(selection) = &request.target else {
            unreachable!("plan approval uses the execution command")
        };
        let (instruction, next_task) = match &selection.workflow {
            QuestionWorkflow::Plan { source, task } => {
                crate::task_selection::validate(task, current).map_err(rejected)?;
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
                    return Ok(Self::WaitForAnswers {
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
                crate::plan::state_machine::PlanStateMachine::apply(
                    &mut plan,
                    crate::plan::state_machine::PlanEvent::FeedbackConsumed,
                    now_ms,
                )
                .map_err(OperationError::Domain)?;
                plan.generation.budget.reset_no_progress();
                let instruction = crate::plan::PlanPrompt::feedback(&elicitation);
                let latest_exchange = store
                    .latest_exchange(services.view.session_id())
                    .map_err(OperationError::Domain)?;
                records.plan.push(plan.clone());
                records
                    .lifecycle
                    .push(crate::plan::PlanLifecycleRecord {
                        id: uuid::Uuid::new_v4().to_string(),
                        session_id: services.view.session_id().into(),
                        plan_id: plan.id.clone(),
                        title: plan.title.clone(),
                        anchor: latest_exchange
                            .as_ref()
                            .map(crate::plan::ExchangeAnchor::capture),
                        kind: crate::plan::PlanLifecycleKind::QuestionAnswered,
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
                let crate::task::WorkflowSnapshot::Plan { plan: active } =
                    &mut task.workflow
                else {
                    return Err(rejected(TaskCommandError::Changed));
                };
                active.artifact = plan;
                let exchange = latest_exchange.ok_or_else(|| rejected(TaskCommandError::Changed))?;
                task.turn = Some(crate::task::TaskTurn {
                    id: crate::task::TaskTurnId {
                        exchange_ordinal: exchange.ordinal,
                        turn_ordinal: exchange.turn.len(),
                    },
                    follow_up: Some(TaskFollowUp::pending(
                        "The planning questions were answered".into(),
                        instruction.clone(),
                    )),
                });
                (instruction, Some(Task::try_from(task).map_err(OperationError::Domain)?))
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
                    return Ok(Self::WaitForAnswers {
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
                let instruction = crate::plan::PlanPrompt::workflow_answers(elicitation);
                // Save the cleared question gate with the task input.
                exchange.set_elicitation(None);
                exchange.set_awaiting_input(false);
                records.exchange = Some(Box::new(exchange));
                let next_task = task_with_answer_input(
                    current,
                    &source.completed_turn,
                    &instruction,
                    now_ms,
                )?;
                (instruction, next_task)
            }
            QuestionWorkflow::PlanReview(_) => {
                unreachable!("review answers use the plan approval path")
            }
        };
        Ok(Self::QuestionInput(Box::new(QuestionInput {
            request,
            prior,
            next_task,
            records,
            instruction,
        })))
    }

    /// Find the pending approval notice affected by committing an execution.
    pub(super) fn approval_notice(
        &self,
        store: &HistoryStore,
        session_id: &str,
    ) -> crate::error::Result<Option<TimelinePlacement>> {
        let Self::Execution(prepared) = self else {
            return Ok(None);
        };
        let Some(receipt) = &prepared.change.records.terminal_commit else {
            return Ok(None);
        };
        plan_approval::pending_notice(store, session_id, &receipt.id)
    }

    /// Save the selected transition and return its committed command checkpoint.
    pub(super) fn save(
        self,
        store: &mut HistoryStore,
        tasks: &SessionTasks,
        request: &CommandRequest,
        notice_placement: Option<&TimelinePlacement>,
        now_ms: i64,
    ) -> Result<TaskCommandCheckpoint, TaskCommandError> {
        let id = &request.id;
        let context = TaskCommitContext { id, permit: None, now_ms, notice_placement };
        let finished = |outcome| TaskCommandCheckpoint::Finished {
            outcome: Box::new(outcome),
        };
        match self {
            TaskWrite::Review { prior, change } => tasks.commit_plan_review(
                store,
                TaskCommitContext { permit: prior.as_ref(), ..context },
                task_intent(&request.command),
                *change,
            ),
            TaskWrite::Resume(prior) => {
                let TaskCommand::Resume(request) = task_intent(&request.command) else {
                    unreachable!("resuming requires the captured resume command")
                };
                tasks.resume(
                    store,
                    id,
                    &prior,
                    request,
                    now_ms,
                )
            }
            TaskWrite::WaitForAnswers {
                request,
                prior,
                questions,
            } => tasks
                .commit_question_wait(
                    store,
                    id,
                    &request,
                    prior.as_ref(),
                    questions,
                    now_ms,
                )
                .map(finished),
            TaskWrite::QuestionInput(prepared) => {
                let QuestionInput {
                    request,
                    prior,
                    next_task,
                    records,
                    instruction,
                } = *prepared;
                tasks
                    .reserve_workflow_input(
                        store,
                        TaskCommitContext { permit: prior.as_ref(), notice_placement: None, ..context },
                        &request,
                        next_task,
                        records,
                        instruction,
                    )
            }
            TaskWrite::Execution(prepared) => {
                let ExecutionUpdate {
                    selection,
                    prior,
                    mut change,
                    question_set,
                } = *prepared;
                if let Command::ContinueWorkflow(request) =
                    &request.command
                {
                    change.records.workflow = Some(request.target.clone());
                }
                tasks
                    .commit_plan_execution(
                        store,
                        TaskCommitContext { permit: prior.as_ref(), ..context },
                        &selection,
                        change,
                        question_set,
                    )
            }

            TaskWrite::LocalChange(permit) => tasks
                .save_local_change(
                    store,
                    id,
                    task_intent(&request.command),
                    &permit,
                    now_ms,
                    notice_placement,
                )
                .map(finished),
            TaskWrite::OpenCurrentPlan { permit, source } => tasks
                .confirm_open_plan(
                    store,
                    id,
                    &permit,
                    &source,
                    now_ms,
                )
                .map(finished),
            TaskWrite::Start { prior, task, source } => tasks.start_task(
                store,
                TaskCommitContext { permit: prior.as_ref(), ..context },
                task,
                source,
            ),
        }
    }
}

/// Record input for the task selected by the completed-turn boundary.
fn task_with_answer_input(
    current: Option<&Task>,
    completed: &crate::task::TaskTurnId,
    instruction: &forge_provider_api::forge::TurnInput,
    now_ms: i64,
) -> Result<Option<Task>, OperationError> {
    let Some(current) = current else {
        return Ok(None);
    };
    if !current.entry_accepted()
        || !matches!(
            current.status(),
            crate::task::TaskStatus::Running | crate::task::TaskStatus::Waiting
        )
    {
        return Err(rejected(TaskCommandError::Changed));
    }
    if current.turn.as_ref().is_some_and(|turn| {
        turn.id > *completed || turn.id == *completed && turn.follow_up.is_some()
    }) {
        return Err(rejected(TaskCommandError::Changed));
    }
    let mut task = current.draft();
    task.updated_at_ms = now_ms;
    task.turn = Some(crate::task::TaskTurn {
        id: completed.clone(),
        follow_up: Some(TaskFollowUp::pending(
            "The selected workflow was continued".into(),
            instruction.clone(),
        )),
    });
    Task::try_from(task).map(Some).map_err(OperationError::Domain)
}
