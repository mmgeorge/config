use anyhow::{Result, ensure};
use serde::{Deserialize, Serialize};

use super::active::TaskSnapshot;
use super::{TaskStatus, WorkflowSnapshot};
use crate::plan::{PlanExecutionState, PlanState};

/// Own the selected workflow independently of interruption and terminal outcomes.
#[derive(Clone, Debug)]
pub enum TaskLifecycle {
    Active(WorkflowState),
    Suspended(SuspendedTask),
    Finished(FinishedTask),
}

/// Restrict each task type to the phases defined by its workflow.
#[derive(Clone, Debug)]
pub enum WorkflowState {
    Plan(PlanningState),
    Implement(Implementation),
    Goal(GoalState),
}

/// Separate editable planning from an immutable submitted review.
#[derive(Clone, Debug)]
pub enum PlanningState {
    Draft(PlanDraft),
    Review(PlanReview),
}

/// Keep goal continuation free of execution-specific gates.
#[derive(Clone, Debug)]
pub enum GoalState {
    Work(GoalWork),
}

/// Describe the workflow's current phase without exposing mutation authority.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum TaskPhase {
    Draft,
    Review,
    Implement,
    Work,
}

/// Select work from the committed phase rather than from caller-supplied flags.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) enum TaskNextAction {
    Model,
    Wait,
    Finished,
}

/// Preserve the selected phase and the concrete condition preventing continuation.
#[derive(Clone, Debug)]
pub struct SuspendedTask {
    workflow: WorkflowState,
    reason: SuspensionReason,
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

impl SuspendedTask {
    /// Inspect the interruption without losing its preserved workflow phase.
    pub fn reason(&self) -> &SuspensionReason {
        &self.reason
    }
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

    fn status(&self) -> TaskStatus {
        match self {
            Self::Paused => TaskStatus::Paused,
            Self::PlanningFailed => TaskStatus::Failed,
            Self::Stopping => TaskStatus::Stopping,
            Self::NoProgress { .. }
            | Self::TurnBudget { .. }
            | Self::GoalReportedBlocked
            | Self::ExecutionBlocked { .. } => TaskStatus::Blocked,
        }
    }
}

/// Preserve the final workflow while its outcome is atomically archived.
#[derive(Clone, Debug)]
pub struct FinishedTask {
    workflow: WorkflowState,
    status: TaskStatus,
}

/// Retain a mutable draft and its artifact-owned question or setup operation.
#[derive(Clone, Debug)]
pub struct PlanDraft {
    snapshot: TaskSnapshot,
}

/// Retain the submitted artifact and exact review identity.
#[derive(Clone, Debug)]
pub struct PlanReview {
    snapshot: TaskSnapshot,
}

/// Retain the accepted implementation contract before the automated gate.
#[derive(Clone, Debug)]
pub struct Implementation {
    snapshot: TaskSnapshot,
}

impl Implementation {
    /// Get the accepted execution record held by this workflow.
    pub(crate) fn execution_record(&self) -> &crate::plan::PlanExecutionRecord {
        let WorkflowSnapshot::Implement { execution } = &self.snapshot.workflow else {
            unreachable!("Implement state always owns an execution snapshot");
        };
        &execution.record
    }
}

/// Retain one objective throughout continuation and recovery.
#[derive(Clone, Debug)]
pub struct GoalWork {
    snapshot: TaskSnapshot,
}

impl TaskLifecycle {
    /// Create an encapsulated workflow from a validated persistence snapshot.
    pub(super) fn from_snapshot(snapshot: TaskSnapshot) -> Self {
        let status = snapshot_status(&snapshot.workflow);
        let workflow = match &snapshot.workflow {
            WorkflowSnapshot::Plan { plan } => {
                WorkflowState::Plan(if plan.artifact.state == PlanState::AwaitingReview {
                    PlanningState::Review(PlanReview { snapshot })
                } else {
                    PlanningState::Draft(PlanDraft { snapshot })
                })
            }
            WorkflowSnapshot::Implement { .. } => {
                WorkflowState::Implement(Implementation { snapshot })
            }
            WorkflowSnapshot::Goal { .. } => {
                WorkflowState::Goal(GoalState::Work(GoalWork { snapshot }))
            }
        };
        match status {
            TaskStatus::Running | TaskStatus::Waiting | TaskStatus::Ready => Self::Active(workflow),
            TaskStatus::Stopping
            | TaskStatus::Paused
            | TaskStatus::Blocked
            | TaskStatus::Failed => {
                let reason = suspension_reason(&workflow.snapshot().workflow, status);
                Self::Suspended(SuspendedTask { workflow, reason })
            }
            TaskStatus::Completed | TaskStatus::Cancelled => {
                Self::Finished(FinishedTask { workflow, status })
            }
        }
    }

    /// Get the selected workflow without granting mutation of its phase payload.
    pub fn workflow(&self) -> &WorkflowState {
        match self {
            Self::Active(workflow) => workflow,
            Self::Suspended(task) => &task.workflow,
            Self::Finished(task) => &task.workflow,
        }
    }

    /// Get an artifact snapshot for transport and archive adapters.
    pub(super) fn snapshot(&self) -> &TaskSnapshot {
        self.workflow().snapshot()
    }

    /// Move the snapshot out of a task lifecycle owned by its caller.
    pub(super) fn into_snapshot(self) -> TaskSnapshot {
        match self {
            Self::Active(workflow) => workflow,
            Self::Suspended(task) => task.workflow,
            Self::Finished(task) => task.workflow,
        }
        .into_snapshot()
    }

    /// Get the lifecycle condition while preserving its workflow phase.
    pub fn status(&self) -> TaskStatus {
        match self {
            Self::Active(workflow) => snapshot_status(&workflow.snapshot().workflow),
            Self::Suspended(task) => task.reason.status(),
            Self::Finished(task) => task.status,
        }
    }

    /// Derive the only class of work legal in the current state.
    pub(crate) fn next_action(&self) -> TaskNextAction {
        match self {
            Self::Suspended(_) => TaskNextAction::Wait,
            Self::Finished(_) => TaskNextAction::Finished,
            Self::Active(workflow) => match workflow {
                WorkflowState::Plan(PlanningState::Review(_)) => TaskNextAction::Wait,
                WorkflowState::Plan(PlanningState::Draft(draft)) => {
                    let WorkflowSnapshot::Plan { plan } = &draft.snapshot.workflow else {
                        unreachable!()
                    };
                    if plan.artifact.state == PlanState::AwaitingInput {
                        TaskNextAction::Wait
                    } else {
                        TaskNextAction::Model
                    }
                }
                WorkflowState::Implement(implementation) => {
                    let WorkflowSnapshot::Implement { execution } =
                        &implementation.snapshot.workflow
                    else {
                        unreachable!()
                    };
                    if execution.record.pending_revision_reason.is_some() {
                        TaskNextAction::Wait
                    } else {
                        TaskNextAction::Model
                    }
                }
                WorkflowState::Goal(GoalState::Work(_)) => TaskNextAction::Model,
            },
        }
    }
}

impl WorkflowState {
    /// Get the user-visible phase directly from its state variant.
    pub fn phase(&self) -> TaskPhase {
        match self {
            Self::Plan(PlanningState::Draft(_)) => TaskPhase::Draft,
            Self::Plan(PlanningState::Review(_)) => TaskPhase::Review,
            Self::Implement(_) => TaskPhase::Implement,
            Self::Goal(GoalState::Work(_)) => TaskPhase::Work,
        }
    }

    /// Get the immutable adapter snapshot held by the selected phase.
    fn snapshot(&self) -> &TaskSnapshot {
        match self {
            Self::Plan(PlanningState::Draft(phase)) => &phase.snapshot,
            Self::Plan(PlanningState::Review(phase)) => &phase.snapshot,
            Self::Implement(task) => &task.snapshot,
            Self::Goal(GoalState::Work(phase)) => &phase.snapshot,
        }
    }

    fn into_snapshot(self) -> TaskSnapshot {
        match self {
            Self::Plan(PlanningState::Draft(phase)) => phase.snapshot,
            Self::Plan(PlanningState::Review(phase)) => phase.snapshot,
            Self::Implement(task) => task.snapshot,
            Self::Goal(GoalState::Work(phase)) => phase.snapshot,
        }
    }
}

/// Reject incomplete phase payloads before they acquire a lifecycle variant.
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

/// Translate artifact outcomes once, at construction of the owning suspension payload.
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
            crate::goal::GoalState::Stalled => stalled(&goal.continuation),
            crate::goal::GoalState::Active
            | crate::goal::GoalState::Paused
            | crate::goal::GoalState::Complete
            | crate::goal::GoalState::Blocked
            | crate::goal::GoalState::Cleared => SuspensionReason::GoalReportedBlocked,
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
            crate::goal::GoalState::Active => TaskStatus::Running,
            crate::goal::GoalState::Paused => TaskStatus::Paused,
            crate::goal::GoalState::Complete => TaskStatus::Completed,
            crate::goal::GoalState::Cleared => TaskStatus::Cancelled,
            crate::goal::GoalState::Blocked | crate::goal::GoalState::Stalled => {
                TaskStatus::Blocked
            }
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
