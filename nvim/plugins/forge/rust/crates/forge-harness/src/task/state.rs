use crate::error::{Result, ensure};

use super::{TaskSnapshot, TaskStatus, TurnBudget, WorkflowSnapshot};
use crate::plan::{PlanExecutionState, PlanState};

pub(crate) use forge_exchange::task::TaskPhase;

/// Preserve the concrete interruption independently from the workflow's phase.
#[derive(Clone, Debug)]
pub(crate) enum SuspensionReason {
    Paused,
    NoProgress {
        consecutive_turn_count: u8,
    },
    TurnBudget {
        max_turn_count: u32,
    },
    /// The model reported that a goal or implementation cannot continue.
    ReportedBlocked,
    PlanningFailed,
}

impl SuspensionReason {
    /// Name why a blocked task stopped continuing, in the words its transcript row and status
    /// share, or nothing when this suspension is not a block.
    ///
    /// `reported` is the model's own explanation of a block it reported, when one is known.
    pub(crate) fn blocked_cause(&self, reported: Option<&str>) -> Option<String> {
        Some(match self {
            Self::TurnBudget { max_turn_count } => {
                format!("the allowance of {max_turn_count} automatic exchanges is used up")
            }
            Self::NoProgress {
                consecutive_turn_count,
            } => format!("{consecutive_turn_count} consecutive exchanges changed no files"),
            Self::ReportedBlocked => reported
                .map(str::trim)
                .filter(|message| !message.is_empty())
                .map_or_else(
                    || "the model reported that it cannot continue".to_owned(),
                    |message| format!("the model reported: {message}"),
                ),
            Self::Paused | Self::PlanningFailed => return None,
        })
    }
}

/// Reject incomplete workflow data before replacing the current task.
pub(super) fn validate_snapshot(snapshot: &TaskSnapshot) -> Result<()> {
    match &snapshot.workflow {
        WorkflowSnapshot::Plan { plan } if plan.artifact.state == PlanState::AwaitingReview => {
            ensure!(
                plan.artifact.model_revision > 0
                    && plan
                        .artifact
                        .review_digest
                        .as_ref()
                        .is_some_and(|digest| !digest.is_empty()),
                "Review requires an exact artifact revision and frozen review digest"
            );
        }
        WorkflowSnapshot::Implement { execution } => {
            let record = &execution.record;
            ensure!(
                record
                    .baseline_checkpoint
                    .as_ref()
                    .is_none_or(|checkpoint| !checkpoint.is_empty()),
                "captured execution baseline identity must not be empty"
            );
            ensure!(
                !record.id.is_empty()
                    && !record.plan_id.is_empty()
                    && !record.session_id.is_empty()
                    && record.original_revision > 0
                    && record.revision >= record.original_revision,
                "execution requires a valid accepted contract identity"
            );
        }
        WorkflowSnapshot::Goal { .. } | WorkflowSnapshot::Plan { .. } => {}
    }
    Ok(())
}

/// Describe the interruption for a suspended workflow.
pub(crate) fn suspension_reason(
    workflow: &WorkflowSnapshot,
    status: TaskStatus,
) -> SuspensionReason {
    if status == TaskStatus::Paused {
        return SuspensionReason::Paused;
    }
    let stalled = |budget: &TurnBudget| {
        if budget.turn_count >= budget.max_turn_count {
            SuspensionReason::TurnBudget {
                max_turn_count: budget.max_turn_count,
            }
        } else {
            SuspensionReason::NoProgress {
                consecutive_turn_count: budget.consecutive_no_progress,
            }
        }
    };
    match workflow {
        WorkflowSnapshot::Goal { goal } if goal.state == PlanExecutionState::Stalled => {
            stalled(&goal.budget)
        }
        WorkflowSnapshot::Plan { plan } if plan.artifact.generation.budget.exhausted() => {
            stalled(&plan.artifact.generation.budget)
        }
        WorkflowSnapshot::Plan { .. } => SuspensionReason::PlanningFailed,
        WorkflowSnapshot::Implement { execution }
            if execution.record.state == PlanExecutionState::Stalled =>
        {
            stalled(&execution.budget)
        }
        WorkflowSnapshot::Goal { .. } | WorkflowSnapshot::Implement { .. } => {
            SuspensionReason::ReportedBlocked
        }
    }
}

/// Derive a task's status from its workflow record.
pub(super) fn snapshot_status(snapshot: &WorkflowSnapshot) -> TaskStatus {
    match snapshot {
        WorkflowSnapshot::Goal { goal } => match goal.state {
            PlanExecutionState::Active => TaskStatus::Running,
            PlanExecutionState::Paused => TaskStatus::Paused,
            PlanExecutionState::Complete => TaskStatus::Completed,
            PlanExecutionState::Cancelled => TaskStatus::Cancelled,
            PlanExecutionState::Blocked | PlanExecutionState::Stalled => TaskStatus::Blocked,
        },
        WorkflowSnapshot::Plan { plan } if plan.paused => {
            if plan.artifact.generation.budget.exhausted() {
                TaskStatus::Blocked
            } else {
                TaskStatus::Paused
            }
        }
        WorkflowSnapshot::Plan { plan } => match plan.artifact.state {
            PlanState::AwaitingReview => TaskStatus::Waiting,
            PlanState::Failed if plan.artifact.generation.budget.exhausted() => TaskStatus::Blocked,
            PlanState::Failed => TaskStatus::Failed,
            PlanState::Cancelled => TaskStatus::Cancelled,
            PlanState::Accepted => TaskStatus::Completed,
            PlanState::ConfiguringChecks | PlanState::Generating | PlanState::Revising => {
                TaskStatus::Running
            }
        },
        WorkflowSnapshot::Implement { execution } => match execution.record.state {
            PlanExecutionState::Active if execution.record.pending_revision_reason.is_some() => {
                TaskStatus::Waiting
            }
            PlanExecutionState::Active => TaskStatus::Running,
            PlanExecutionState::Complete => TaskStatus::Completed,
            PlanExecutionState::Paused => TaskStatus::Paused,
            PlanExecutionState::Cancelled => TaskStatus::Cancelled,
            PlanExecutionState::Stalled | PlanExecutionState::Blocked => TaskStatus::Blocked,
        },
    }
}
