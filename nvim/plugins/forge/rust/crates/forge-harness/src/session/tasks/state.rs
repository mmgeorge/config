use crate::error::{Result, ensure};
use serde::Serialize;

use super::active::TaskSnapshot;
use super::{TaskStatus, WorkflowSnapshot};
use crate::session::goals::GoalState;
use crate::session::planning::{PlanExecutionState, PlanState};

pub use forge_exchange::task::TaskPhase;

/// Select work from the committed phase rather than from caller-supplied flags.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) enum TaskNextAction {
    Model,
    Wait,
    Finished,
}

/// Preserve the concrete interruption independently from the workflow's phase.
#[derive(Clone, Debug, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum SuspensionReason {
    Paused,
    NoProgress {
        consecutive_turn_count: u8,
    },
    TurnBudget {
        turn_count: u32,
        max_turn_count: u32,
    },
    GoalReportedBlocked,
    ExecutionBlocked {
        findings: Vec<String>,
    },
    PlanningFailed,
    Stopping,
}

impl SuspensionReason {
    /// Name why a blocked task stopped continuing, in the words its transcript row and status
    /// share, or nothing when this suspension is not a block.
    ///
    /// `reported` is the model's own explanation of a block it reported, when one is known.
    pub(crate) fn blocked_cause(&self, reported: Option<&str>) -> Option<String> {
        Some(match self {
            Self::TurnBudget { max_turn_count, .. } => {
                format!("the allowance of {max_turn_count} automatic exchanges is used up")
            }
            Self::NoProgress {
                consecutive_turn_count,
            } => format!("{consecutive_turn_count} consecutive exchanges changed no files"),
            Self::GoalReportedBlocked | Self::ExecutionBlocked { .. } => reported
                .map(str::trim)
                .filter(|message| !message.is_empty())
                .map_or_else(
                    || "the model reported that it cannot continue".to_owned(),
                    |message| format!("the model reported: {message}"),
                ),
            Self::Paused | Self::PlanningFailed | Self::Stopping => return None,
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
pub(super) fn suspension_reason(
    workflow: &WorkflowSnapshot,
    status: TaskStatus,
) -> SuspensionReason {
    if status == TaskStatus::Paused {
        return SuspensionReason::Paused;
    }
    if status == TaskStatus::Stopping {
        return SuspensionReason::Stopping;
    }
    let stalled = |budget: &crate::session::continuation::ContinuationBudget| {
        if budget.turn_count >= budget.max_turn_count {
            SuspensionReason::TurnBudget {
                turn_count: budget.turn_count,
                max_turn_count: budget.max_turn_count,
            }
        } else {
            SuspensionReason::NoProgress {
                consecutive_turn_count: budget.consecutive_no_progress,
            }
        }
    };
    match workflow {
        WorkflowSnapshot::Goal { goal } => match goal.state {
            GoalState::Stalled => stalled(&goal.continuation),
            GoalState::Active
            | GoalState::Paused
            | GoalState::Complete
            | GoalState::Blocked
            | GoalState::Cleared => SuspensionReason::GoalReportedBlocked,
        },
        WorkflowSnapshot::Plan { plan }
            if plan.artifact.generation.budget.turn_count
                >= plan.artifact.generation.budget.max_turn_count
                || plan.artifact.generation.budget.consecutive_no_progress
                    >= plan.artifact.generation.budget.max_consecutive_no_progress =>
        {
            stalled(&plan.artifact.generation.budget)
        }
        WorkflowSnapshot::Plan { .. } => SuspensionReason::PlanningFailed,
        WorkflowSnapshot::Implement { execution }
            if execution.record.state == PlanExecutionState::Stalled =>
        {
            stalled(&execution.continuation)
        }
        WorkflowSnapshot::Implement { execution } => SuspensionReason::ExecutionBlocked {
            findings: execution.record.findings.clone(),
        },
    }
}

/// Interpret legacy artifact statuses only at the snapshot boundary.
pub(super) fn snapshot_status(snapshot: &WorkflowSnapshot) -> TaskStatus {
    match snapshot {
        WorkflowSnapshot::Goal { goal } => match goal.state {
            GoalState::Active => TaskStatus::Running,
            GoalState::Paused => TaskStatus::Paused,
            GoalState::Complete => TaskStatus::Completed,
            GoalState::Cleared => TaskStatus::Cancelled,
            GoalState::Blocked | GoalState::Stalled => TaskStatus::Blocked,
        },
        WorkflowSnapshot::Plan { plan } if plan.paused => {
            if plan.artifact.generation.budget.turn_count
                >= plan.artifact.generation.budget.max_turn_count
                || plan.artifact.generation.budget.consecutive_no_progress
                    >= plan.artifact.generation.budget.max_consecutive_no_progress
            {
                TaskStatus::Blocked
            } else {
                TaskStatus::Paused
            }
        }
        WorkflowSnapshot::Plan { plan } => match plan.artifact.state {
            PlanState::AwaitingInput | PlanState::AwaitingReview => TaskStatus::Waiting,
            PlanState::Failed
                if plan.artifact.generation.budget.turn_count
                    >= plan.artifact.generation.budget.max_turn_count
                    || plan.artifact.generation.budget.consecutive_no_progress
                        >= plan.artifact.generation.budget.max_consecutive_no_progress =>
            {
                TaskStatus::Blocked
            }
            PlanState::Failed => TaskStatus::Failed,
            PlanState::Cancelled | PlanState::Rejected => TaskStatus::Cancelled,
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
