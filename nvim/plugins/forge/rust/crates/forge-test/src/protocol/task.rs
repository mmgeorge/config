//! Commands for the session's goal or plan task.
use forge_harness::protocol::{
    TaskReceipt,
    plan::{ExecuteSelection, PlanReviewRequest},
};
use forge_protocol::RpcRequest;
use serde::Serialize;

/// Start, control, or review the session's task.
#[derive(Clone, Serialize)]
pub struct TaskCommand {
    operation_id: String,
    #[serde(flatten)]
    action: TaskAction,
}

impl TaskCommand {
    /// Start a goal task.
    pub fn goal(id: impl Into<String>, text: impl Into<String>) -> Self {
        Self::new(id, TaskAction::Goal { text: text.into() })
    }

    /// Start a plan task.
    pub fn plan(id: impl Into<String>, text: impl Into<String>) -> Self {
        Self::new(id, TaskAction::Plan { text: text.into() })
    }

    /// Pause the task.
    pub fn pause(id: impl Into<String>) -> Self {
        Self::new(id, TaskAction::Pause)
    }

    /// Resume the paused task.
    pub fn resume(id: impl Into<String>) -> Self {
        Self::new(id, TaskAction::Resume)
    }

    /// Clear the task.
    pub fn clear(id: impl Into<String>) -> Self {
        Self::new(id, TaskAction::Clear)
    }

    /// Set whether submitted plans are accepted without review.
    pub fn automatic_acceptance(id: impl Into<String>, enabled: bool) -> Self {
        Self::new(id, TaskAction::PlanAccept { enabled })
    }

    /// Reopen a saved plan as a new draft.
    pub fn fork(id: impl Into<String>, plan_id: impl Into<String>) -> Self {
        Self::new(
            id,
            TaskAction::Fork {
                plan_id: plan_id.into(),
            },
        )
    }

    /// Accept the selected plan revision.
    pub fn execute(id: impl Into<String>, selection: ExecuteSelection) -> Self {
        Self::new(id, TaskAction::Execute(Box::new(selection)))
    }

    /// Send the plan back for revision with review comments.
    pub fn request_changes(id: impl Into<String>, review: PlanReviewRequest) -> Self {
        Self::new(id, TaskAction::RequestChanges(Box::new(review)))
    }

    fn new(id: impl Into<String>, action: TaskAction) -> Self {
        Self {
            operation_id: id.into(),
            action,
        }
    }
}

impl RpcRequest for TaskCommand {
    const METHOD: &'static str = "session.active.command.apply";
    type Response = TaskReceipt;
}

#[derive(Clone, Serialize)]
#[serde(tag = "action", rename_all = "snake_case")]
enum TaskAction {
    Goal { text: String },
    Plan { text: String },
    Pause,
    Resume,
    Clear,
    PlanAccept { enabled: bool },
    Fork { plan_id: String },
    Execute(Box<ExecuteSelection>),
    RequestChanges(Box<PlanReviewRequest>),
}
