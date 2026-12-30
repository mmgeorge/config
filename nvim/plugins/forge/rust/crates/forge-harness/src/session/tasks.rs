use crate::{
  plan::{PlanExecutionRecord, PlanRecord},
  session::Exchange,
  task::{SubmittedApproval, Task},
};

mod callback_permit;
pub(crate) use callback_permit::{TaskCallbackPermit, TaskCallbackState};
mod close;
pub(crate) mod command;
mod task_changes;
pub(crate) use {
  close::{ApprovedPlanClose, PreparedPhaseClose, task_outcome_apply},
  forge_plan::ExecutionRevisionApproval,
  task_changes::{latest_turn_completed_normally, turn_completed_normally},
};
pub(in crate::session) use task_changes::{ExecutionUpdate, TaskWrite};

/// Describe what a review decided about the selected task.
pub(crate) enum ReviewTask {
  /// The review concerns a saved plan outside the selected task.
  KeepCurrent,
  /// Cancel the current planning task.
  CancelPlan,
  /// Revise the selected plan or implementation while retaining its identity.
  Revise(Task),
  /// Start planning or implementation from the selected plan.
  Start(Task),
}

impl ReviewTask {
  /// Select the original task revision if the review leaves its identity and
  /// kind in place.
  pub(crate) fn from_plan(current: Option<&Task>, next: Task) -> Self {
    if current.is_some_and(|current| current.id == next.id && current.kind() == next.kind()) {
      Self::Revise(next)
    }
    else {
      Self::Start(next)
    }
  }
}

/// Commit a proposed execution revision and its artifact under one task
/// revision.
pub(crate) struct ExecutionAmendment<'exchange> {
  pub(crate) record: PlanExecutionRecord,
  pub(crate) plan: PlanRecord,
  pub(crate) plan_files: crate::plan::PlanFileWrite,
  pub(crate) exchange: &'exchange Exchange,
  pub(crate) scope: &'exchange crate::session::provider::InvocationScope,
  pub(crate) artifact: &'exchange crate::session::ArtifactChange,
  /// The approval an automatic task records, or none while review feedback is
  /// unsent.
  pub(crate) approval: Option<SubmittedApproval>,
}

/// Hold a review's task decision and the records saved alongside it.
pub(crate) struct ReviewedPlan {
  pub(crate) task: ReviewTask,
  pub(crate) records: crate::history::TaskRecords<'static>,
}
