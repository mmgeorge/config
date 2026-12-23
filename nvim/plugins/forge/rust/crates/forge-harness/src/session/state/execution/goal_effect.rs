use crate::session::state::*;

/// Explain a completion refused because another owner held the workspace when the turn ended.
pub(crate) const GOAL_WORKSPACE_BUSY: &str = "another operation, such as a check run this turn started, held the workspace when the turn ended, so Harness could not verify the source; review the check results, then request completion again";

/// Source evidence for one goal turn's progress and completion decision.
pub(crate) enum GoalWorkspace {
    /// Protected from source writers until the goal's state transition commits, so a completion
    /// request can be verified against exactly this source.
    Reserved(plan_execution::ReservedWorkspace),
    /// Captured while another owner held the workspace, such as a check run the turn started and
    /// left collecting. It measures progress but cannot certify completion.
    Unprotected {
        checkpoint: crate::session::checkpoints::CheckpointRecord,
    },
}

impl GoalWorkspace {
    /// Capture protected evidence, or unprotected progress evidence while another owner is active.
    ///
    /// A busy workspace is an ordinary state at the end of a goal turn: the model may end its turn
    /// while its own check run still holds the reservation. Failing the turn for it would discard
    /// the check result that is about to start the next turn.
    pub(crate) async fn capture(
        reserved: plan_execution::WorkspaceCaptureJob,
        unprotected: plan_execution::WorkspaceCaptureJob,
    ) -> Result<Self> {
        match reserved.run_reserved().await {
            Ok(workspace) => Ok(Self::Reserved(workspace)),
            Err(error)
                if matches!(
                    error.kind(),
                    crate::error::HarnessError::RepositoryAccessError(error)
                        if error.is_busy()
                ) =>
            {
                Ok(Self::Unprotected {
                    checkpoint: unprotected.run().await?,
                })
            }
            Err(error) => Err(error),
        }
    }

    /// Get the captured source snapshot.
    pub(crate) fn checkpoint(&self) -> &crate::session::checkpoints::CheckpointRecord {
        match self {
            Self::Reserved(workspace) => workspace.checkpoint(),
            Self::Unprotected { checkpoint } => checkpoint,
        }
    }
}

/// Capture workspace evidence while retaining the exact host-effect reservation.
pub(crate) struct GoalProgressJob {
    pub(super) capture: plan_execution::WorkspaceCaptureJob,
    /// Capture used only when another owner holds the workspace reservation.
    pub(super) unprotected_capture: plan_execution::WorkspaceCaptureJob,
    pub(crate) previous: Option<Arc<crate::session::checkpoints::CheckpointRecord>>,
    pub(crate) previous_id: Option<String>,
    pub(crate) permit: crate::session::tasks::TaskPermit,
    pub(crate) guard: crate::session::provider::session_execution::HostEffectGuard,
}

pub(crate) struct GoalProgressResult {
    pub(crate) workspace: GoalWorkspace,
    pub(crate) changed: bool,
    pub(crate) previous_id: Option<String>,
    pub(crate) permit: crate::session::tasks::TaskPermit,
    pub(crate) guard: crate::session::provider::session_execution::HostEffectGuard,
}

impl GoalProgressJob {
    pub(crate) async fn run(self) -> Result<GoalProgressResult> {
        let Self {
            capture,
            unprotected_capture,
            previous,
            previous_id,
            permit,
            guard,
        } = self;
        let workspace = GoalWorkspace::capture(capture, unprotected_capture).await?;
        let changed = previous
            .as_ref()
            .map(|before| before.changed_paths(workspace.checkpoint()))
            .transpose()?
            .is_some_and(|paths| !paths.is_empty());
        Ok(GoalProgressResult {
            workspace,
            changed,
            previous_id,
            permit,
            guard,
        })
    }
}

/// Retain an Execute-plan evidence reservation during an unlocked progress scan.
pub(crate) struct ExecutionProgressJob {
    pub(crate) progress: execution_progress::PlanProgressJob,
    pub(crate) permit: crate::session::tasks::TaskPermit,
    pub(crate) guard: crate::session::provider::session_execution::HostEffectGuard,
}

pub(crate) struct ExecutionProgressResult {
    pub(crate) progress: execution_progress::PlanProgressResult,
    pub(crate) permit: crate::session::tasks::TaskPermit,
    pub(crate) guard: crate::session::provider::session_execution::HostEffectGuard,
}

impl ExecutionProgressJob {
    pub(crate) async fn run(self) -> Result<ExecutionProgressResult> {
        let Self {
            progress,
            permit,
            guard,
        } = self;
        let progress = progress.run().await?;
        Ok(ExecutionProgressResult {
            progress,
            permit,
            guard,
        })
    }
}
