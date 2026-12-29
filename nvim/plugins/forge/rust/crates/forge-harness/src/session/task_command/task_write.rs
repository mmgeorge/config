//! Save prepared task choices and their records through the session task
//! boundary.

use {
  super::{Task, TaskPermit, plan_approval, task_intent},
  crate::{
    history::HistoryStore,
    session::{
      command::{
        CommandRequest, PlanSelection, TaskCommand, TaskCommandCheckpoint, TaskCommandError,
      },
      tasks::{SessionTasks, TaskCommitContext},
      timeline::TimelinePlacement,
    },
  },
};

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
    let Self::Execution(prepared) = self
    else {
      return Ok(None);
    };
    let Some(receipt) = &prepared.change.records.plan_acceptance
    else {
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
    let context = TaskCommitContext {
      id: &request.id,
      permit: None,
      now_ms,
      notice_placement,
    };
    match self {
      Self::Resume(permit) => {
        let TaskCommand::Resume(request) = command
        else {
          unreachable!("resuming requires the captured resume command")
        };
        tasks.resume(store, TaskCommitContext { permit: Some(&permit), ..context }, request)
      },
      Self::Review { prior, change } => {
        tasks.commit_plan_review(
          store,
          TaskCommitContext { permit: prior.as_ref(), ..context },
          command,
          *change,
        )
      },
      Self::Execution(update) => tasks.commit_plan_execution(
        store,
        TaskCommitContext { permit: update.prior.as_ref(), ..context },
        &update.selection,
        update.change,
        update.question_set,
      ),
      Self::LocalChange(permit) => tasks.save_local_change(
        store,
        TaskCommitContext { permit: Some(&permit), ..context },
        command,
      ),
      Self::OpenCurrentPlan { permit, source } => {
        tasks.confirm_open_plan(store, TaskCommitContext { permit: Some(&permit), ..context }, source)
      },
      Self::Start { prior, task, source } => {
        tasks.start_task(store, TaskCommitContext { permit: prior.as_ref(), ..context }, task, source)
      },
    }
  }
}
