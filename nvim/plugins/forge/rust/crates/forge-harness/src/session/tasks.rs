use crate::task::Task;

mod callback_permit;
pub(crate) use callback_permit::TaskCallbackPermit;
pub(crate) use callback_permit::TaskCallbackState;
mod close;
pub(crate) mod command;
mod plan_amendment;
mod session_tasks;
pub(crate) use plan_amendment::ExecutionAmendment;
pub(crate) use plan_amendment::ExecutionRevisionApproval;

pub(crate) use close::ApprovedPlanClose;
pub(crate) use close::PreparedPhaseClose;
pub(crate) use close::task_outcome_apply;
pub(crate) use session_tasks::SessionTasks;
pub(crate) use session_tasks::TaskCommitContext;
pub(crate) use session_tasks::latest_turn_completed_normally;
pub(crate) use session_tasks::turn_completed_normally;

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
    pub(crate) task: ReviewTask,
    pub(crate) records: crate::history::TaskRecords<'static>,
}
