use serde::{Deserialize, Serialize};

mod task;
mod callback_permit;
pub(crate) use callback_permit::{TaskCallbackPermit, TaskCallbackState};
mod close;
pub(crate) mod command;
mod session_tasks;
mod event;
mod plan_amendment;
pub(crate) use plan_amendment::{
    ExecutionAmendment, ExecutionRevisionApproval,
};
mod state;
pub use task::{
    ExecutionEntry, ExecutionSnapshot, GoalSnapshot, PlanExecutionChoice, PlanSnapshot, Task,
    TaskContinuation, TaskEntry, TaskId, TaskInputStatus, TaskInputId, TaskInputIdentityError,
    TaskOutcome, TaskOutcomeState, TaskPermit, TaskRevision, TaskTurn, TaskTurnId,
    WorkflowSnapshot,
};
pub(crate) use task::{StaleTaskError, SubmittedApproval};
pub(crate) use task::{TaskReceiptInput, TaskReceiptPermit, TaskSnapshot};
pub(crate) use close::{ApprovedPlanClose, PreparedPhaseClose, task_outcome_apply};
pub(crate) use session_tasks::{
    TaskCommitContext, SessionTasks, latest_turn_completed_normally, turn_completed_normally,
};
pub(crate) use event::TaskEvent;
pub use state::{SuspensionReason, TaskPhase};

#[derive(Clone, Copy, Debug, Deserialize, Serialize, PartialEq, Eq)]
#[serde(rename_all = "snake_case")]
/// Records whether a workflow can admit another attempt.
pub enum TaskStatus {
    /// Persisted before its first attempt starts.
    Ready,
    /// Owns an admitted provider attempt.
    Running,
    /// Collects an interrupted attempt before another can start.
    Stopping,
    /// Requires an explicit resume intent.
    Paused,
    /// Requires an answer or plan review.
    Waiting,
    /// Cannot advance without resolving a recorded constraint.
    Blocked,
    /// Satisfied its completion gates and cannot resume.
    Completed,
    /// Was cleared and cannot resume.
    Cancelled,
    /// Retains a failure for inspection before explicit retry.
    Failed,
}

impl TaskStatus {
    /// Check whether the task status allows a request for another model turn.
    pub(crate) fn can_request_turn(self) -> bool {
        matches!(self, Self::Ready | Self::Running)
    }

    /// Terminal tasks retain history but cannot admit new attempts.
    pub fn terminal(self) -> bool {
        matches!(self, Self::Completed | Self::Cancelled)
    }
}

pub use forge_exchange::task::TaskKind;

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
