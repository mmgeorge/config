use crate::task::Task;

mod callback_permit;
pub(crate) use callback_permit::{TaskCallbackPermit, TaskCallbackState};
mod close;
pub(crate) mod command;
mod session_tasks;
mod plan_amendment;
pub(crate) use plan_amendment::{ExecutionAmendment, ExecutionRevisionApproval};

pub(crate) use close::{ApprovedPlanClose, PreparedPhaseClose, task_outcome_apply};
pub(crate) use session_tasks::{
    TaskCommitContext, SessionTasks, latest_turn_completed_normally, turn_completed_normally,
};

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
    /// Select the original task revision if the review leaves its identity and kind in place.
    pub(crate) fn from_plan(current: Option<&Task>, next: Task) -> Self {
        if current.is_some_and(|current| current.id == next.id && current.kind() == next.kind()) {
            Self::Revise(next)
        } else {
            Self::Start(next)
        }
    }
}

/// Hold a review's task decision and the records saved alongside it.
pub(crate) struct ReviewedPlan {
    pub task: ReviewTask,
    pub records: crate::history::TaskRecords<'static>,
}
