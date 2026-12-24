//! Save prepared task choices and their records through the session task boundary.

use crate::history::HistoryStore;
use crate::session::{
    command::{Command, CommandRequest, PlanSelection, TaskCommand, TaskCommandCheckpoint,
        TaskCommandError},
    tasks::{SessionTasks, TaskCommitContext},
    timeline::TimelinePlacement,
};

use super::{PlanSourceGuard, Task, TaskPermit, plan_approval, task_intent};

/// Select a task change that can now be written.
pub(in crate::session) enum TaskWrite {
    Resume(TaskPermit),
    Review {
        prior: Option<TaskPermit>,
        change: Box<crate::session::tasks::ReviewedPlan>,
    },
    WaitForAnswers {
        request: Box<crate::session::command::WorkflowContinuationRequest>,
        prior: Option<TaskPermit>,
        questions: crate::session::command::PlanQuestionSetSelection,
    },
    Continuation(Box<WorkflowInputReservation>),
    Execution(Box<ExecutionUpdate>),
    Control(TaskPermit),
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

/// Reserve a workflow continuation's input with its task and history records.
pub(in crate::session) struct WorkflowInputReservation {
    pub(super) request: crate::session::command::WorkflowContinuationRequest,
    pub(super) prior: Option<TaskPermit>,
    pub(super) next_task: Option<crate::session::tasks::Task>,
    pub(super) records: crate::history::TaskRecords<'static>,
    pub(super) instruction: forge_provider_api::forge::TurnInput,
}

/// Record the plan and task changes selected by an execution request.
pub(in crate::session) struct ExecutionUpdate {
    pub(super) selection: crate::session::command::PlanExecutionSelection,
    pub(super) prior: Option<TaskPermit>,
    pub(super) change: crate::session::tasks::ReviewedPlan,
    pub(super) question_set: Option<crate::session::command::PlanQuestionSetSelection>,
}

impl TaskWrite {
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
        let finished = |outcome| TaskCommandCheckpoint::Control {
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
                    &request.request(),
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
            TaskWrite::Continuation(prepared) => {
                let WorkflowInputReservation {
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
                    change.records.continuation_guard = Some(request.clone());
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

            TaskWrite::Control(permit) => tasks
                .commit_local_control(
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
