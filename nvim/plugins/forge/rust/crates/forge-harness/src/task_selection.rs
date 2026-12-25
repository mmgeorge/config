//! Capture exact task, plan and question revisions for validation before and during a write.

mod plan;
mod plan_approval;
mod workflow;

pub(crate) use workflow::{
    ExchangeSelection, QuestionSelection, QuestionWorkflow,
    ResumeWorkflowRequest, WorkflowSelection, validate_question_exchange,
};
pub(crate) use plan::{PlanRevisionSelection, PlanSelection, PlanSourceGuard};
pub(crate) use plan_approval::{PlanExecutionSelection, PlanQuestionSetSelection};

pub use forge_exchange::input::TaskSelection;

pub use crate::error::TaskCommandError;
use crate::task::Task;

impl TaskCommandError {
    /// Report the underlying cause of a rejected task operation, preserving stale plan paths.
    pub(crate) fn rejected_with_cause(error: &crate::error::HarnessError) -> Self {
        if let crate::error::HarnessError::TaskCommandError(refused) = error.kind()
            && let Self::CommandRejected { .. } = refused.as_ref()
        {
            return refused.as_ref().clone();
        }
        Self::CommandRejected {
            reason: format!("{error:#}"),
            stale_paths: Vec::new(),
        }
    }
}

/// Require the revision the caller selected.
pub(crate) fn validate(
    selected: &TaskSelection,
    current: Option<&Task>,
) -> Result<(), TaskCommandError> {
    let task = current.ok_or(TaskCommandError::MissingTask)?;
    if task.id != selected.id || task.revision != selected.revision {
        return Err(TaskCommandError::Changed);
    }
    Ok(())
}

/// Allow the task to advance while a pause, resume or settings change waits in the queue.
pub(crate) fn validate_id(
    selected: &TaskSelection,
    current: Option<&Task>,
) -> Result<(), TaskCommandError> {
    if current.ok_or(TaskCommandError::MissingTask)?.id != selected.id {
        return Err(TaskCommandError::Changed);
    }
    Ok(())
}

/// Reject a new task if the caller selected a plan when no task was active.
pub(crate) fn validate_prior(
    prior: Option<&TaskSelection>,
    current: Option<&Task>,
) -> Result<(), TaskCommandError> {
    match prior {
        Some(selected) => validate(selected, current),
        None if current.is_none() => Ok(()),
        None => Err(TaskCommandError::Changed),
    }
}
