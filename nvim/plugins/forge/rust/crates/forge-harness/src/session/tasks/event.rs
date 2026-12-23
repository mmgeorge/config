use crate::session::planning::{PlanExecutionRecord, PlanRecord};

/// Report a completed domain operation without exposing mutable task state.
#[derive(Clone, Debug)]
pub(crate) enum TaskEvent {
    PlanArtifactUpdated(Box<PlanRecord>),
    PlanSubmitted {
        artifact: Box<PlanRecord>,
        approval: Option<super::SubmittedApproval>,
    },
    PlanGenerationFailed,
    ExecutionUpdated(Box<PlanExecutionRecord>),
    ExecutionBaselineCaptured(String),
    GoalWorkspaceObserved(String),
    EntryPreparationFinished,
}
