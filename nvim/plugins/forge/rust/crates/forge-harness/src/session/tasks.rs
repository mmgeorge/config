use crate::session::{AccessPolicy, ApprovalMode, DirectoryScope, WriteScope};
use serde::{Deserialize, Serialize};

mod active;
mod authority;
pub(crate) use authority::{TaskAuthority, TaskAuthorityProgress};
mod close;
pub(crate) mod command;
mod controller;
mod event;
mod execution;
mod installation;
pub(crate) use execution::{
    ExecutionRevisionApproval, ExecutionSettlement, ExecutionSettlementKind,
};
pub(crate) use installation::{TaskInstallation, TaskInstallationWork};
mod state;
pub use active::{
    ExecutionEntry, ExecutionSnapshot, GoalSnapshot, PlanExecutionChoice, PlanSnapshot, Task,
    TaskContinuation, TaskEntry, TaskId, TaskInputDelivery, TaskInputId, TaskInputIdentityError,
    TaskOutcome, TaskOutcomeState, TaskPermit, TaskRevision, TaskTurn, TaskTurnId, TaskWork,
    WorkflowSnapshot,
};
pub(crate) use active::{StaleTask, SubmittedApproval, TaskContinuationNotice};
pub(crate) use active::{TaskReceiptInput, TaskReceiptPermit, TaskSnapshot};
pub(crate) use close::{ApprovedPlanClose, PreparedPhaseClose, task_outcome_apply};
pub(crate) use controller::TaskChange;
pub(crate) use controller::{
    OwnerTaskCommit, SessionTaskController, latest_turn_completed_normally, turn_completed_normally,
};
pub(crate) use event::TaskEvent;
pub(crate) use state::TaskNextAction;
pub use state::{SuspensionReason, TaskPhase};

impl PermissionChange {
    /// Apply this intent to candidate state before validation and persistence.
    pub fn apply(
        self,
        access: &mut AccessPolicy,
        approval_mode: &mut ApprovalMode,
        sandbox_supported: bool,
    ) {
        match self {
            Self::ToggleReadScope => {
                access.read_access = match access.read_access {
                    DirectoryScope::Workspace => DirectoryScope::Full,
                    DirectoryScope::Full => DirectoryScope::Workspace,
                }
            }
            Self::ToggleWriteEnabled => {
                access.write_access = match access.write_access {
                    WriteScope::Off => WriteScope::Workspace,
                    WriteScope::Workspace | WriteScope::Full => WriteScope::Off,
                }
            }
            Self::EnableWorkspaceWrites => {
                if access.write_access == WriteScope::Off {
                    access.write_access = WriteScope::Workspace;
                }
            }
            Self::ToggleWriteScope => {
                access.write_access = match access.write_access {
                    WriteScope::Off | WriteScope::Workspace => WriteScope::Full,
                    WriteScope::Full => WriteScope::Workspace,
                }
            }
            Self::SetApproval { mode } => *approval_mode = mode,
            Self::ToggleYolo => {
                let was_yolo = access.read_access == DirectoryScope::Full
                    && access.write_access == WriteScope::Full
                    && *approval_mode == ApprovalMode::Allow
                    && !access.sandbox;
                access.sandbox = was_yolo && sandbox_supported;
                access.read_access = DirectoryScope::Full;
                access.write_access = WriteScope::Full;
                *approval_mode = if was_yolo {
                    ApprovalMode::Ask
                } else {
                    ApprovalMode::Allow
                };
            }
        }
    }
}

#[derive(Clone, Copy, Debug, Deserialize, Serialize, PartialEq, Eq)]
#[serde(deny_unknown_fields)]
/// Retains the cumulative policy selected by admitted permission intents.
pub struct PermissionSelection {
    /// Selected provider sandbox enablement.
    pub sandbox: bool,
    /// Selected read boundary, independent of directory grants.
    pub read_access: DirectoryScope,
    /// Selected write boundary, independent of directory grants.
    pub write_access: WriteScope,
    /// Selected approval behavior.
    pub approval_mode: ApprovalMode,
}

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
    /// Terminal tasks retain history but cannot admit new attempts.
    pub fn terminal(self) -> bool {
        matches!(self, Self::Completed | Self::Cancelled)
    }
}

pub use forge_exchange::task::TaskKind;

#[derive(Clone, Copy, Debug, Deserialize, Serialize, PartialEq, Eq)]
#[serde(tag = "kind", rename_all = "snake_case", deny_unknown_fields)]
/// Captures a policy intent resolved once against authoritative session state.
pub enum PermissionChange {
    /// Toggle workspace and full reads without changing writes or approval.
    ToggleReadScope,
    /// Toggle writes between off and workspace without remembering full scope.
    ToggleWriteEnabled,
    /// Enable workspace writes without reducing an existing write scope or changing approvals.
    EnableWorkspaceWrites,
    /// Toggle enabled writes between workspace and full, enabling full from off.
    ToggleWriteScope,
    /// Change only the tool approval selection.
    SetApproval { mode: ApprovalMode },
    #[serde(rename = "enable_yolo")]
    /// Toggle full unsandboxed Allow to full-access Ask with supported sandboxing.
    ToggleYolo,
}

/// A task transition and the effects committed with it.
pub(crate) struct PreparedTaskChange {
    /// Checked change to the current task.
    pub change: TaskChange,
    /// Effects retained until the transaction completes.
    pub effects: crate::history::TaskEffects<'static>,
}
