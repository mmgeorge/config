//! Save prepared task choices and their records through the session task boundary.

use crate::history::HistoryStore;
use crate::session::{
    command::{
        CommandRequest, PlanSelection, TaskCommand, TaskCommandCheckpoint, TaskCommandError,
    },
    tasks::{SessionTasks, TaskCommitContext},
    timeline::TimelinePlacement,
};

use super::{Task, TaskPermit, plan_approval, task_intent};

/// Select a task change that can now be written.
pub(in crate::session) enum TaskWrite {
    Resume(TaskPermit),
    Review {
        prior: Option<TaskPermit>,
        change: Box<crate::session::tasks::ReviewedPlan>,
    },
    Execution(Box<ExecutionUpdate>),
    LocalChange(TaskPermit),
    OpenCurrentPlan {
        permit: TaskPermit,
        source: PlanSelection,
    },
    Start {
        prior: Option<TaskPermit>,
        task: Task,
        source: Option<PlanSelection>,
    },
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
        let Some(receipt) = &prepared.change.records.plan_acceptance else {
            return Ok(None);
        };
        plan_approval::pending_notice(store, session_id, receipt)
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
        let command = task_intent(&request.command);
        let permit = self.permit().cloned();
        let context = TaskCommitContext {
            id: &request.id,
            permit: permit.as_ref(),
            now_ms,
            notice_placement,
        };
        match self {
            Self::Resume(_) => {
                let TaskCommand::Resume(request) = command else {
                    unreachable!("resuming requires the captured resume command")
                };
                tasks.resume(store, context, request)
            }
            Self::Review { change, .. } => {
                tasks.commit_plan_review(store, context, command, *change)
            }
            Self::Execution(update) => tasks.commit_plan_execution(
                store,
                context,
                &update.selection,
                update.change,
                update.question_set,
            ),
            Self::LocalChange(_) => tasks.save_local_change(store, context, command),
            Self::OpenCurrentPlan { source, .. } => tasks.confirm_open_plan(store, context, source),
            Self::Start { task, source, .. } => tasks.start_task(store, context, task, source),
        }
    }

    /// Get the task selected when the change was prepared, or none if no task was active.
    fn permit(&self) -> Option<&TaskPermit> {
        match self {
            Self::Review { prior, .. } | Self::Start { prior, .. } => prior.as_ref(),
            Self::Execution(update) => update.prior.as_ref(),
            Self::Resume(permit)
            | Self::LocalChange(permit)
            | Self::OpenCurrentPlan { permit, .. } => Some(permit),
        }
    }
}
