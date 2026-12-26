use super::*;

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

/// Read the planned files after an implementation turn that has no Git checkpoints to compare.
pub(crate) struct PlannedSourcesJob {
    pub(super) files: Arc<PlanFileStore>,
    pub(super) session_id: String,
    pub(super) workspace: PathBuf,
    pub(super) plan_id: String,
    pub(super) revision: u32,
}

impl PlannedSourcesJob {
    /// Get the digest of each readable planned file, by path.
    pub(crate) async fn run(self) -> Result<HashMap<String, String>> {
        tokio::task::spawn_blocking(move || {
            let design = self
                .files
                .read_submitted_document(&self.session_id, &self.plan_id, self.revision)?
                .design;
            Ok(design
                .proposed_source
                .keys()
                .chain(design.baseline.keys())
                .filter_map(|path| {
                    let source = crate::plan::workspace_source(&self.workspace, path).ok()?;
                    let digest = crate::plan::comparison::digest(source.as_deref());
                    Some((path.clone(), digest))
                })
                .collect())
        })
        .await?
    }
}

/// Capture workspace evidence while retaining the exact host-effect reservation.
pub(crate) struct GoalProgressJob {
    pub(super) capture: plan_execution::WorkspaceCaptureJob,
    /// Capture used only when another owner holds the workspace reservation.
    pub(super) unprotected_capture: plan_execution::WorkspaceCaptureJob,
    pub(crate) previous: Option<Arc<crate::session::checkpoints::CheckpointRecord>>,
    pub(crate) permit: crate::task::TaskPermit,
}

pub(crate) struct GoalProgressResult {
    pub(crate) workspace: GoalWorkspace,
    pub(crate) changed: bool,
    pub(crate) permit: crate::task::TaskPermit,
}

impl GoalProgressJob {
    pub(crate) async fn run(self) -> Result<GoalProgressResult> {
        let Self {
            capture,
            unprotected_capture,
            previous,
            permit,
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
            permit,
        })
    }
}
