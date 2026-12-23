use super::SessionState;
use crate::error::{Context, Result};
use crate::session::checkpoints::GitCheckpoint;
use crate::session::goals::GoalState;
use crate::session::planning::comparison::ExecutionComparison;
use crate::session::planning::execution::SemanticProgress;
use crate::session::planning::implementation_report::{ImplementationReport, ReportStore};
use crate::session::planning::{
    PlanExecutionRecord, PlanExecutionState, PlanState, WorkspaceDesign,
};
use crate::session::updates::stream::TimelinePatch;
use crate::session::{Exchange, ExchangeNode};
use forge_plan::verification::ExecutionStatus;
use serde::Serialize;

#[derive(Serialize)]
#[serde(untagged)]
pub enum ExecutionControlReply {
    Requested {
        result: &'static str,
        revision: u32,
    },
    Committed {
        #[serde(flatten)]
        status: ExecutionStatus,
        #[serde(flatten)]
        outcome: ControlOutcome,
        #[serde(skip_serializing_if = "Option::is_none")]
        approved_for_close: Option<bool>,
    },
    Replay(ExecutionStatus),
}

impl ExecutionControlReply {
    pub fn submission(&self) -> Option<(u32, bool)> {
        match self {
            Self::Committed {
                outcome:
                    ControlOutcome::Reviewed {
                        submitted_revision, ..
                    },
                approved_for_close,
                ..
            } => Some((*submitted_revision, approved_for_close.unwrap_or(false))),
            _ => None,
        }
    }

    /// Get the revision acknowledged by this operation.
    pub fn revision(&self) -> u32 {
        match self {
            Self::Requested { revision, .. } => *revision,
            Self::Committed { status, .. } | Self::Replay(status) => status.revision,
        }
    }
}

#[derive(Serialize)]
#[serde(tag = "result", rename_all = "snake_case")]
pub enum ControlOutcome {
    Completed,
    Reviewed {
        submitted_revision: u32,
        plan_state: PlanState,
        manual_changes: Vec<String>,
        approval_comments: Vec<String>,
        document: Box<crate::session::planning::PlanDocument>,
    },
}

use std::{
    collections::BTreeMap,
    path::{Path, PathBuf},
    sync::Arc,
};

/// Explain the reduced progress evidence when no repository baseline exists.
pub(super) const CHECKPOINT_WARNING: &str =
    "Workspace-wide deviation detection is unavailable without a repository checkpoint.";

pub(super) struct ExecutionCapture {
    pub(super) permit: crate::session::tasks::TaskPermit,
    pub(super) record: PlanExecutionRecord,
}

/// Fence control against ownership/finalization changes, not streamed presentation updates.
#[derive(Clone, PartialEq, serde::Deserialize, serde::Serialize)]
struct ExecutionControlExchange {
    scope: crate::session::provider::InvocationScope,
    phase: crate::session::ExchangePhase,
    finalization_error: Option<String>,
}

impl ExecutionControlExchange {
    fn capture(exchange: &Exchange, scope: &crate::session::provider::InvocationScope) -> Self {
        Self {
            scope: scope.clone(),
            phase: exchange.phase.clone(),
            finalization_error: exchange.finalization_error.clone(),
        }
    }

    fn still_current(&self, exchange: &Exchange) -> bool {
        self.scope.exchange_id.as_str() == exchange.id
            && self.phase == exchange.phase
            && self.finalization_error == exchange.finalization_error
    }
}

/// Immutable authority and workspace evidence for a single control operation.
pub(crate) struct ExecutionControlJob {
    execution_id: String,
    generation: u64,
    permit: crate::session::tasks::TaskPermit,
    operation: Box<crate::session::planning::execution::ExecutionOperation>,
    exchange: ExecutionControlExchange,
    execution_digest: String,
    plan_digest: String,
    evidence: Option<ExecutionConformanceJob>,
}

/// Completed control evidence awaiting revision-checked session state application.
pub(crate) struct ExecutionControlEvidence {
    job: ExecutionControlJob,
    comparison: Option<CompletionEvidence>,
    baseline: Option<Arc<crate::session::checkpoints::CheckpointRecord>>,
}

/// A proposed amendment or completion bound to the current execution.
#[derive(Clone, serde::Deserialize, serde::Serialize)]
pub(super) struct ExecutionControlProposal {
    request_id: String,
    execution_id: String,
    permit: crate::session::tasks::TaskPermit,
    exchange: ExecutionControlExchange,
    execution_digest: String,
    plan_digest: String,
    execution: PlanExecutionRecord,
    /// The scan-owned progress `execution` carried when it was loaded, which tells a commit
    /// whether the control replaced it or a later scan's progress should stand.
    loaded_progress: crate::session::planning::execution::SemanticProgress,
    plan: crate::session::planning::PlanRecord,
    nodes: Vec<ExchangeNode>,
    title: String,
    #[serde(default)]
    files: CompletionFiles,
    #[serde(skip)]
    baseline: Option<Arc<crate::session::checkpoints::CheckpointRecord>>,
    now_ms: i64,
}

/// Hold completion until exchange close or publish an amendment immediately.
pub(crate) enum ExecutionControlStage {
    Complete(Box<CommittedExecutionControl>),
    Pending(Box<PendingExecutionPhase>),
}

/// Retain the durable result and its compatible append for independent publication.
pub(crate) struct CommittedExecutionControl {
    pub(super) value: ExecutionControlReply,
    pub(super) review_state: Option<PlanState>,
    pub(super) projection: Option<ExecutionReviewProjection>,
}

/// Identify one committed amendment and the source boundary it followed.
pub(super) struct ExecutionReviewProjection {
    execution_id: String,
    source_start: usize,
    lifecycle: crate::session::planning::execution::PlanExecutionLifecycleRecord,
}

/// Retain a validated phase transition until its native invocation has settled.
#[derive(Clone, serde::Deserialize, serde::Serialize)]
pub(crate) struct PendingExecutionPhase {
    proposal: Box<ExecutionControlProposal>,
    report: ImplementationReportResult,
}

/// Reject a completion whose captured inputs no longer describe the workspace.
#[derive(Debug, thiserror::Error)]
#[error("{0}")]
pub(super) struct CompletionRefused(pub(super) String);

impl From<CompletionRefused> for crate::error::HarnessError {
    fn from(error: CompletionRefused) -> Self {
        Self::External(Box::new(error))
    }
}

impl PendingExecutionPhase {
    /// Get the task revision that requested implementation completion.
    pub(super) fn permit(&self) -> &crate::session::tasks::TaskPermit {
        &self.proposal.permit
    }

    pub(super) fn task_id(&self) -> &crate::session::tasks::TaskId {
        self.proposal.permit.task_id()
    }

    pub(super) fn request_id(&self) -> &str {
        &self.proposal.request_id
    }

    /// Acknowledge intent without exposing the proposed successor phase.
    pub(super) fn acknowledgement(&self) -> ExecutionControlReply {
        ExecutionControlReply::Requested {
            result: "requested",
            revision: self.proposal.execution.revision,
        }
    }
}

/// Record versions of candidate files without storing their contents.
#[derive(Clone, Default, PartialEq, serde::Deserialize, serde::Serialize)]
pub(super) struct CompletionFiles(BTreeMap<String, Option<crate::history::objects::FileStamp>>);

impl CompletionFiles {
    fn read(
        initial: Option<&crate::session::checkpoints::CheckpointRecord>,
        workspace: &Path,
        data_root: &Path,
    ) -> Result<Self> {
        let Some(initial) = initial else {
            return Ok(Self::default());
        };
        let paths = initial.worktree_candidates(workspace, data_root)?;
        let mut files = BTreeMap::new();
        for path in paths {
            let target = workspace.join(&path);
            let stamp = match std::fs::symlink_metadata(&target) {
                Ok(metadata) if metadata.is_file() => {
                    Some(crate::history::objects::source_stamp(&target)?)
                }
                Ok(_) => None,
                Err(error) if error.kind() == std::io::ErrorKind::NotFound => None,
                Err(error) => return Err(error).with_context(|| format!("inspect {path}")),
            };
            files.insert(path, stamp);
        }
        Ok(Self(files))
    }

    /// Explain a refused completion by naming the files that changed since it was requested.
    ///
    /// The workspace is shared, so the change may come from the user, another session, or a
    /// saved approval rather than the implementation.
    fn changed_since(&self, current: &Self) -> String {
        let changed = self
            .0
            .keys()
            .chain(current.0.keys())
            .collect::<std::collections::BTreeSet<_>>()
            .into_iter()
            .filter(|path| self.0.get(*path) != current.0.get(*path))
            .take(5)
            .map(String::as_str)
            .collect::<Vec<_>>();
        let named = if changed.is_empty() {
            String::new()
        } else {
            format!(" Changed: {}.", changed.join(", "))
        };
        format!(
            "Workspace changed while completion was being checked.{named} Another session, \
             an editor, or a saved approval may have edited files. Review the current source and \
             request completion again."
        )
    }
}

/// Revalidate a pending completion under shared source access.
#[cfg(test)]
pub(crate) struct PlanCompletionWorkspace {
    workspace: PathBuf,
    data_root: PathBuf,
    initial: Option<Arc<crate::session::checkpoints::CheckpointRecord>>,
    expected: CompletionFiles,
}

#[cfg(test)]
impl PlanCompletionWorkspace {
    /// Check versions without capturing the workspace, and hold access through commit.
    pub(super) async fn run(self) -> Result<crate::session::checks::CheckReservation> {
        tokio::task::spawn_blocking(move || {
            let reservation = crate::session::checks::CheckReservation::acquire(
                &self.data_root,
                &self.workspace,
                crate::session::checks::CheckPurpose::Verify,
            )?;
            let current =
                CompletionFiles::read(self.initial.as_deref(), &self.workspace, &self.data_root)?;
            if self.expected != current {
                return Err(CompletionRefused(self.expected.changed_since(&current)).into());
            }
            Ok(reservation)
        })
        .await?
    }
}

impl ExecutionControlJob {
    /// Collect phase evidence without holding a session state guard.
    pub(super) async fn run(mut self) -> Result<ExecutionControlEvidence> {
        let baseline = self.evidence.as_ref().and_then(|job| job.initial.clone());
        let comparison = match self.evidence.take() {
            Some(job) => Some(job.run().await?),
            None => None,
        };
        Ok(ExecutionControlEvidence {
            job: self,
            comparison,
            baseline,
        })
    }
}

/// Own the immutable inputs needed to scan one execution without a session state borrow.
pub(crate) struct ExecutionScanJob {
    permit: crate::session::tasks::TaskPermit,
    execution: PlanExecutionRecord,
    design: crate::session::planning::DeclarationDesign,
    workspace: PathBuf,
}

/// Retain the task permit alongside a completed scan until its session state commit.
pub(crate) struct ExecutionScanResult {
    permit: crate::session::tasks::TaskPermit,
    execution_id: String,
    progress: Result<SemanticProgress>,
}

/// Identify why a periodic progress observation no longer owns a publication.
#[derive(Clone, Copy, Debug, serde::Serialize)]
#[serde(rename_all = "snake_case")]
pub(super) enum ScanDiscard {
    TaskChanged,
    PhasePending,
    TurnFinishing,
    Collecting,
}

/// Own workspace checkpoint inputs for an unlocked capture.
pub(crate) struct WorkspaceCaptureJob {
    workspace: PathBuf,
    data_root: PathBuf,
    objects: crate::history::objects::ObjectStore,
    repositories: std::sync::Arc<forge_git::store::RepositoryStore>,
    session_id: String,
    captured_at_ms: i64,
}

/// Keep final source evidence protected until its owning state transition commits.
pub(crate) struct ReservedWorkspace {
    checkpoint: crate::session::checkpoints::CheckpointRecord,
    _reservation: crate::session::checks::CheckReservation,
}

impl ReservedWorkspace {
    /// Get the snapshot captured while this value retained repository read access.
    pub(super) fn checkpoint(&self) -> &crate::session::checkpoints::CheckpointRecord {
        &self.checkpoint
    }
}

impl WorkspaceCaptureJob {
    /// Acquire repository read access outside session state ownership and retain it with the snapshot.
    pub(super) async fn run_reserved(self) -> Result<ReservedWorkspace> {
        let reservation = crate::session::checks::CheckReservation::acquire(
            &self.data_root,
            &self.workspace,
            crate::session::checks::CheckPurpose::Verify,
        )?;
        Ok(ReservedWorkspace {
            checkpoint: self.run().await?,
            _reservation: reservation,
        })
    }

    /// Capture repository or directory state without borrowing the session state.
    pub(super) async fn run(self) -> Result<crate::session::checkpoints::CheckpointRecord> {
        let Self {
            workspace,
            data_root,
            objects,
            repositories,
            session_id,
            captured_at_ms,
        } = self;
        if repositories.open(workspace.clone()).await?.is_some() {
            return GitCheckpoint::new(workspace.clone())
                .capture(&objects, &repositories, &session_id, captured_at_ms)
                .await
                .map_err(Into::into);
        }
        tokio::task::spawn_blocking(move || {
            crate::session::checkpoints::capture_directory(
                &workspace,
                &data_root,
                &objects,
                session_id,
                captured_at_ms,
            )
        })
        .await?
        .map_err(Into::into)
    }
}

/// Own the accepted design and baseline needed for an unlocked conformance scan.
pub(super) struct ExecutionConformanceJob {
    analysis: Arc<crate::session::planning::analysis::PlanAnalysisCache>,
    design: crate::session::planning::DeclarationDesign,
    initial: Option<Arc<crate::session::checkpoints::CheckpointRecord>>,
    workspace: PathBuf,
    data_root: PathBuf,
    objects: crate::history::objects::ObjectStore,
}

struct CompletionEvidence {
    files: CompletionFiles,
    comparison: ExecutionComparison,
}

/// Retain a captured report and the source digests needed at commit.
#[derive(Clone, serde::Deserialize, serde::Serialize)]
pub(super) struct ImplementationReportResult {
    report: ImplementationReport,
    digests: BTreeMap<String, String>,
}

/// Recheck every compared source and export dependency once at the commit boundary.
fn verify_sources(workspace: &Path, expected: &BTreeMap<String, String>) -> Result<()> {
    for (path, digest) in expected {
        let source = crate::session::planning::workspace_source(workspace, path)?;
        if crate::session::planning::comparison::digest(source.as_deref()) != *digest {
            return Err(CompletionRefused(format!(
                "{path} changed while completion was being checked. Another session, an \
                 editor, or a saved approval may have written it. Review the current source \
                 and request completion again."
            ))
            .into());
        }
    }
    Ok(())
}

impl ExecutionConformanceJob {
    async fn run(self) -> Result<CompletionEvidence> {
        let Self {
            analysis,
            design,
            initial,
            workspace,
            data_root,
            objects,
        } = self;
        tokio::task::spawn_blocking(move || {
            analysis.run(|| {
                let files = CompletionFiles::read(initial.as_deref(), &workspace, &data_root)?;
                let comparison = ExecutionComparison::collect(
                    &design,
                    initial.as_deref(),
                    &objects,
                    &workspace,
                    files.0.keys().cloned().collect(),
                    |path| crate::session::planning::workspace_source(&workspace, path),
                )?;
                Ok(CompletionEvidence { files, comparison })
            })
        })
        .await?
    }
}

impl ExecutionScanJob {
    /// Scan immutable inputs without holding the session state or its task-store locks.
    pub(super) async fn run(self) -> ExecutionScanResult {
        let Self {
            permit,
            execution,
            design,
            workspace,
        } = self;
        let progress = tokio::task::spawn_blocking(move || {
            crate::session::planning::execution::scan_progress(&design, &workspace)
        })
        .await
        .context("execution scan worker failed")
        .and_then(|result| result);
        ExecutionScanResult {
            permit,
            execution_id: execution.id,
            progress,
        }
    }
}

/// Fingerprint the execution state a control decided on, leaving out scan-owned progress.
///
/// The foreground rescans progress every few seconds while a turn runs. A control proposed
/// before such a scan still describes the same execution, so the scan must not invalidate it:
/// with progress in the fingerprint, a phase request that waited for its turn to end was refused
/// as changed and failed the turn.
fn control_fence_digest(execution: &PlanExecutionRecord) -> Result<String> {
    // Settled turns refresh these observations independently of the execution contract.
    let mut fenced = execution.clone();
    fenced.progress = SemanticProgress::default();
    fenced.observed_source.clear();
    fenced.observed_document_version = 0;
    Ok(forge_plan::digest_serialized(&fenced)?)
}

impl SessionState {
    /// Stage the lightweight revalidation of an admitted completion request.
    #[cfg(test)]
    pub(super) fn prepare_plan_completion_workspace(
        &self,
        pending: &PendingExecutionPhase,
    ) -> Result<PlanCompletionWorkspace> {
        Ok(PlanCompletionWorkspace {
            workspace: PathBuf::from(&self.session.workspace),
            data_root: self.data_root.clone(),
            initial: pending.proposal.baseline.clone(),
            expected: pending.proposal.files.clone(),
        })
    }

    /// Capture the resources and timestamp needed by an unlocked workspace scan.
    pub(super) fn prepare_workspace_capture(&self) -> WorkspaceCaptureJob {
        WorkspaceCaptureJob {
            workspace: PathBuf::from(&self.session.workspace),
            data_root: self.data_root.clone(),
            objects: self.store.objects.clone(),
            repositories: self.repositories.clone(),
            session_id: self.session.id.clone(),
            captured_at_ms: self.clock.now_ms(),
        }
    }

    /// Seed the baseline for synthetic execution fixtures using the production capture.
    #[cfg(test)]
    pub(crate) async fn ensure_execution_baseline(&mut self) -> Result<()> {
        let task = self
            .task_controller
            .current()?
            .context("execution task is missing")?;
        let crate::session::tasks::WorkflowSnapshot::Implement { execution } = &task.workflow
        else {
            crate::error::bail!("execution admission requires Execute");
        };
        if execution.record.baseline_checkpoint.is_some() {
            return Ok(());
        }
        let mut baseline = self.prepare_workspace_capture().run().await?;
        let checkpoint_id = self.store.save_checkpoint(&baseline)?;
        baseline.id.clone_from(&checkpoint_id);
        self.task_controller.apply(
            &mut self.store,
            &task.permit(),
            crate::session::tasks::TaskEvent::ExecutionBaselineCaptured(checkpoint_id),
            self.clock.now_ms(),
        )?;
        self.resident_task_checkpoint = Some(Arc::new(baseline));
        Ok(())
    }

    /// Capture the execution record and its update permit from the same selected task revision.
    pub(super) fn capture_execution(&self) -> Result<Option<ExecutionCapture>> {
        let Some(task) = self.task_controller.current()? else {
            return Ok(None);
        };
        let permit = task.permit();
        let crate::session::tasks::WorkflowSnapshot::Implement { execution } =
            task.workflow.clone()
        else {
            return Ok(None);
        };
        crate::error::ensure!(
            execution.record.session_id == self.session.id,
            "execution belongs to another session"
        );
        Ok(Some(ExecutionCapture {
            permit,
            record: execution.record,
        }))
    }

    /// Capture conformance inputs for a scan that runs outside session state ownership.
    pub(super) fn prepare_execution_conformance(
        &self,
        execution: &PlanExecutionRecord,
        design: crate::session::planning::DeclarationDesign,
    ) -> Result<ExecutionConformanceJob> {
        let initial = self.execution_baseline(execution)?.cloned();
        Ok(ExecutionConformanceJob {
            analysis: self.plan_file.analysis.clone(),
            design,
            initial,
            workspace: PathBuf::from(&self.session.workspace),
            data_root: self.data_root.clone(),
            objects: self.store.objects.clone(),
        })
    }

    pub(super) fn prepare_execution_scan(&self, execution_id: &str) -> Result<ExecutionScanJob> {
        let ExecutionCapture {
            permit,
            record: execution,
        } = self
            .capture_execution()?
            .filter(|capture| capture.record.id == execution_id)
            .context("execution is missing")?;
        let document = self.plan_file.read_submitted_document(
            &self.session.id,
            &execution.plan_id,
            execution.revision,
        )?;
        let design = document
            .design
            .context("execution requires a semantic design")?;
        Ok(ExecutionScanJob {
            permit,
            execution,
            design,
            workspace: PathBuf::from(&self.session.workspace),
        })
    }

    /// Commit a completed scan only if its captured task permit is still current.
    pub(super) fn commit_execution_scan(
        &mut self,
        scope: &crate::session::provider::InvocationScope,
        result: ExecutionScanResult,
        hold: Option<ScanDiscard>,
    ) -> Result<Option<super::publication::PlanProgressUpdate>> {
        let ExecutionScanResult {
            permit,
            execution_id,
            progress,
        } = result;
        let current = self.task_controller.current()?;
        let stale = permit.validate(current.as_ref()).is_err();
        if let Some(cause) = stale
            .then_some(ScanDiscard::TaskChanged)
            .or(hold)
            .or_else(|| {
                self.turn_cancellation
                    .is_requested()
                    .then_some(ScanDiscard::Collecting)
            })
        {
            tracing::debug!(?cause, turn_id = ?scope.turn_id, "discarding execution scan");
            return Ok(None);
        }
        let current = current.context("execution scan has no task")?;
        let crate::session::tasks::WorkflowSnapshot::Implement { execution } = &current.workflow
        else {
            crate::error::bail!("execution scan requires an execution task");
        };
        crate::error::ensure!(
            execution.record.id == execution_id,
            "scan does not belong to current execution"
        );
        // A periodic scan owns only progress, not the other fields captured before it ran.
        let mut execution = execution.record.clone();
        execution.progress = progress?;
        if execution.baseline_checkpoint.is_none() {
            execution.progress.warning.push(CHECKPOINT_WARNING.into());
        }
        if let Err(error) = self.task_controller.apply(
            &mut self.store,
            &permit,
            crate::session::tasks::TaskEvent::ExecutionUpdated(Box::new(execution.clone())),
            self.clock.now_ms(),
        ) {
            if !matches!(error.kind(), crate::error::HarnessError::StaleTask(_)) {
                return Err(error);
            }
            return Ok(None);
        }
        Ok(Some(super::publication::PlanProgressUpdate {
            execution_id: execution.id,
            revision: execution.revision,
            progress: execution.progress,
        }))
    }

    /// Capture the control authority and all inputs needed by its unlocked evidence job.
    pub(super) fn prepare_execution_control(
        &self,
        execution_id: &str,
        generation: u64,
        task_permit: &crate::session::tasks::TaskPermit,
        operation: crate::session::planning::execution::ExecutionOperation,
        interaction: &Exchange,
        scope: &crate::session::provider::InvocationScope,
    ) -> Result<ExecutionControlJob> {
        use crate::session::planning::execution::ExecutionOperation;
        let (execution, plan) = self.execution_control_authority(execution_id, task_permit)?;
        crate::error::ensure!(
            execution.generation == generation && execution.state == PlanExecutionState::Active,
            "execution state changed: {}",
            serde_json::to_string(&execution.status_response())?
        );
        crate::error::ensure!(
            self.active_goal()?.state == GoalState::Active,
            "execution goal is no longer active"
        );
        crate::error::ensure!(
            self.current_execution()?
                .is_some_and(|current| current.id == execution_id),
            "control belongs to another execution"
        );
        crate::error::ensure!(
            !self.turn_cancellation.is_requested(),
            "execution interrupted"
        );
        let evidence = if matches!(&operation, ExecutionOperation::Complete { .. }) {
            crate::error::ensure!(
                execution.pending_revision_reason.is_none()
                    && plan.state != PlanState::AwaitingReview,
                "review_pending: decide the submitted amendment before requesting completion"
            );
            let document = self.plan_file.read_submitted_document(
                &self.session.id,
                &plan.id,
                execution.revision,
            )?;
            crate::error::ensure!(
                plan.accepted_revision == Some(execution.revision)
                    && plan.accepted_digest.as_deref()
                        == Some(forge_plan::digest_serialized(&document)?.as_str()),
                "accepted plan revision changed outside the revision workflow"
            );
            let design = document
                .design
                .context("execution requires a semantic design")?;
            Some(self.prepare_execution_conformance(&execution, design)?)
        } else {
            None
        };
        Ok(ExecutionControlJob {
            execution_id: execution_id.to_owned(),
            generation,
            permit: task_permit.clone(),
            operation: Box::new(operation),
            exchange: ExecutionControlExchange::capture(interaction, scope),
            execution_digest: control_fence_digest(&execution)?,
            plan_digest: forge_plan::digest_serialized(plan.as_ref())?,
            evidence,
        })
    }

    /// Drive synthetic control fixtures through the production capture and commit stages.
    #[cfg(test)]
    pub(super) async fn handle_execution_control(
        &mut self,
        execution_id: &str,
        generation: u64,
        task_permit: &crate::session::tasks::TaskPermit,
        operation: crate::session::planning::execution::ExecutionOperation,
        current_interaction: &mut Exchange,
        scope: &crate::session::provider::InvocationScope,
    ) -> Result<ExecutionControlReply> {
        let evidence = self
            .prepare_execution_control(
                execution_id,
                generation,
                task_permit,
                operation,
                current_interaction,
                scope,
            )?
            .run()
            .await?;
        match self.apply_execution_control(evidence, current_interaction)? {
            ExecutionControlStage::Complete(committed) => Ok(committed.value),
            ExecutionControlStage::Pending(pending) => {
                self.store.record_terminal_request(
                    &self.session.id,
                    pending.request_id(),
                    &pending,
                )?;
                let workspace = self
                    .prepare_plan_completion_workspace(&pending)?
                    .run()
                    .await?;
                self.commit_execution_control(
                    *pending.proposal,
                    Some(pending.report),
                    current_interaction,
                    Some(&workspace),
                )
                .map(|committed| committed.value)
            }
        }
    }

    pub(crate) fn apply_execution_control(
        &mut self,
        evidence: ExecutionControlEvidence,
        current_interaction: &mut Exchange,
    ) -> Result<ExecutionControlStage> {
        let ExecutionControlEvidence {
            job,
            comparison,
            baseline,
        } = evidence;
        let ExecutionControlJob {
            execution_id,
            generation,
            permit,
            operation,
            exchange,
            execution_digest,
            plan_digest,
            ..
        } = job;
        let task_permit = &permit;
        let execution_id = execution_id.as_str();
        crate::error::ensure!(
            exchange.still_current(current_interaction),
            "exchange changed during execution control"
        );
        let (mut execution, current_plan) =
            self.execution_control_authority(execution_id, task_permit)?;
        crate::error::ensure!(
            control_fence_digest(&execution)? == execution_digest
                && forge_plan::digest_serialized(current_plan.as_ref())? == plan_digest,
            "execution or accepted plan changed during control validation"
        );
        use crate::session::planning::execution::ExecutionOperation;
        let mut nodes = Vec::new();
        let loaded_progress = execution.progress.clone();
        let goal = self.active_goal()?;
        let mut plan = (*current_plan).clone();
        crate::error::ensure!(
            execution.generation == generation
                && execution.state == crate::session::planning::PlanExecutionState::Active
                && goal.state == GoalState::Active,
            "execution state changed: {}",
            serde_json::to_string(&execution.status_response())?
        );
        crate::error::ensure!(
            !self.turn_cancellation.is_requested(),
            "execution interrupted"
        );
        crate::error::ensure!(
            self.current_execution()?
                .is_some_and(|current| current.id == execution_id),
            "control belongs to another execution"
        );
        let now_ms = self.clock.now_ms();
        let title;
        let mut report = None;
        let mut files = CompletionFiles::default();
        match *operation {
            ExecutionOperation::Submit {
                baseline,
                document,
                reason,
                resolution_remaining,
            } => {
                crate::error::ensure!(
                    !reason.trim().is_empty(),
                    "execution revision requires a reason"
                );
                crate::error::ensure!(
                    matches!(plan.state, PlanState::Accepted | PlanState::Revising)
                        && execution.pending_revision_reason.is_none(),
                    "revision submission is stale"
                );
                let previous = self.plan_file.read_submitted_document(
                    &self.session.id,
                    &plan.id,
                    execution.revision,
                )?;
                crate::error::ensure!(
                    *baseline == previous,
                    "amendment base differs from the accepted revision. Preserve the draft and reconcile it before submitting"
                );
                let current = self
                    .plan_file
                    .read_working_document(&self.session.id, &plan.id)?;
                plan.model_revision += 1;
                let deadline =
                    crate::session::planning::resolution_deadline::ResolutionDeadline::new(
                        resolution_remaining,
                    );
                let (document, _, digest) = deadline.scope(|| {
                    self.plan_file.submit_execution_revision_if_unchanged(
                        &self.session.id,
                        &plan.id,
                        plan.model_revision,
                        &current,
                        *document,
                    )
                })?;
                plan.review_digest = Some(digest.clone());
                plan.document_version = document.version;
                plan.submitted_version = Some(document.version);
                let delta = crate::session::planning::revision::DeclarationDelta::between(
                    Some(&previous),
                    document
                        .design
                        .as_ref()
                        .context("accepted execution plan has no declaration design")?,
                )?;
                nodes.push(ExchangeNode::ArtifactChange {
                    change: crate::session::ArtifactChange {
                        id: format!(
                            "{}:artifact:{}",
                            current_interaction.id, plan.model_revision
                        ),
                        path: plan.working_path.clone(),
                        diff_text: delta.files,
                        declaration: Some(crate::session::DeclarationRevision {
                            reason: Some(reason.clone()),
                            plan_id: plan.id.clone(),
                            revision: plan.model_revision,
                            document_diff: delta.document,
                            baseline_paths: delta.baseline_paths,
                        }),
                        created_at_ms: now_ms,
                        revision_request: true,
                    },
                });
                plan.state = PlanState::AwaitingReview;
                execution.pending_revision_reason = Some(reason);
                execution.resume_after_review = true;
                execution.state = PlanExecutionState::Active;
                title = "Plan revision awaiting review";
                execution.generation += 1;
            }
            ExecutionOperation::Complete { markdown } => {
                crate::error::ensure!(!markdown.trim().is_empty(), "implementation.md is empty");
                let evidence = comparison.context("missing completion evidence")?;
                files = evidence.files;
                let comparison = evidence.comparison;
                let progress = comparison.progress;
                if !progress.unverified.is_empty() {
                    let detail = progress.unverified.join("\n");
                    execution.findings = progress.unverified.clone();
                    execution.progress = progress;
                    self.task_controller.apply(
                        &mut self.store,
                        task_permit,
                        crate::session::tasks::TaskEvent::ExecutionUpdated(Box::new(execution)),
                        now_ms,
                    )?;
                    crate::error::bail!("Comparison unavailable. {detail}");
                }
                report = Some(ImplementationReportResult {
                    report: ImplementationReport::new(
                        &execution,
                        markdown,
                        comparison.differences,
                        comparison.workspace_wide,
                    ),
                    digests: comparison.digests,
                });
                execution.progress = progress;
                execution.findings.clear();
                execution.completed_at_ms = Some(now_ms);
                execution.state = PlanExecutionState::Complete;
                execution.generation += 1;
                title = "Plan complete";
            }
        }
        plan.updated_at_ms = now_ms;
        let proposal = ExecutionControlProposal {
            request_id: uuid::Uuid::new_v4().to_string(),
            execution_id: execution_id.to_owned(),
            permit,
            exchange,
            execution_digest,
            plan_digest,
            execution,
            loaded_progress,
            plan,
            nodes,
            title: title.into(),
            files,
            baseline,
            now_ms,
        };
        if let Some(report) = report {
            return Ok(ExecutionControlStage::Pending(Box::new(
                PendingExecutionPhase {
                    proposal: Box::new(proposal),
                    report,
                },
            )));
        }
        Ok(ExecutionControlStage::Complete(Box::new(
            self.commit_execution_control(proposal, None, current_interaction, None)?,
        )))
    }

    /// Check the requested result and prepare its report without changing task state.
    pub(super) fn phase_completion_prepare(
        &self,
        pending: &PendingExecutionPhase,
        interaction: &Exchange,
    ) -> Result<(
        crate::session::tasks::PreparedPhaseClose,
        crate::session::checks::CheckReservation,
    )> {
        let proposal = &pending.proposal;
        let workspace = Path::new(&self.session.workspace);
        let reservation = crate::session::checks::CheckReservation::acquire(
            &self.data_root,
            workspace,
            crate::session::checks::CheckPurpose::Verify,
        )?;
        let current =
            CompletionFiles::read(proposal.baseline.as_deref(), workspace, &self.data_root)?;
        if proposal.files != current {
            return Err(CompletionRefused(proposal.files.changed_since(&current)).into());
        }
        let (current, plan) =
            self.execution_control_authority(&proposal.execution_id, &proposal.permit)?;
        let invalid =
            || CompletionRefused("The implementation changed before exchange close.".into());
        if plan.accepted_revision != Some(current.revision)
            || control_fence_digest(&current)? != proposal.execution_digest
            || forge_plan::digest_serialized(plan.as_ref())? != proposal.plan_digest
            || self.turn_cancellation.is_requested()
            || !interaction.turn.iter().any(|turn| {
                turn.provider().scope == proposal.exchange.scope
                    && crate::session::tasks::turn_completed_normally(turn)
            })
        {
            return Err(invalid().into());
        }
        let document =
            self.plan_file
                .read_submitted_document(&self.session.id, &plan.id, current.revision)?;
        if plan.accepted_digest.as_deref()
            != Some(forge_plan::digest_serialized(&document)?.as_str())
        {
            return Err(invalid().into());
        }
        let ImplementationReportResult { report, digests } = &pending.report;
        verify_sources(workspace, digests)?;
        let mut execution = proposal.execution.clone();
        let report = self.prepare_implementation_report_node(
            &mut execution,
            &interaction.id,
            report.clone(),
        )?;
        Ok((
            crate::session::tasks::PreparedPhaseClose {
                permit: proposal.permit.clone(),
                scope: proposal.exchange.scope.clone(),
                request_id: proposal.request_id.clone(),
                execution,
                title: plan.title.clone(),
                report: Some(report),
            },
            reservation,
        ))
    }
    /// Commit a pending request only across the matching normal native completion boundary.
    #[cfg(test)]
    pub(super) fn settle_execution_phase(
        &mut self,
        mut pending: PendingExecutionPhase,
        reservation: &crate::session::checks::CheckReservation,
        interaction: &mut Exchange,
    ) -> Result<ExecutionControlReply> {
        if let Err(error) = pending
            .proposal
            .permit
            .validate(self.task_controller.current()?.as_ref())
        {
            if let Some(crate::history::TerminalDisposition::Committed {
                result: crate::history::TerminalResult::Execution(result),
            }) = self
                .store
                .terminal_disposition(&self.session.id, pending.request_id())?
            {
                return Ok(ExecutionControlReply::Replay(result));
            }
            return Err(error);
        }
        crate::error::ensure!(
            crate::session::tasks::latest_turn_completed_normally(interaction)
                && !self.requires_explicit_continuation(interaction)?,
            "phase request cannot advance a stopped or non-normal turn"
        );
        let scope = &pending.proposal.exchange.scope;
        let invocation_completed = scope.exchange_id.as_str() == interaction.id
            && interaction.turn.iter().any(|turn| {
                turn.provider().scope == *scope
                    && matches!(
                        turn.state(),
                        forge_exchange::turn::TurnState::Finished {
                            outcome: forge_exchange::turn::TurnOutcome::Completed {
                                stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                            },
                        }
                    )
            });
        if !invocation_completed {
            return Err(CompletionRefused(
                "The invocation that requested completion did not settle normally in this exchange."
                    .into(),
            )
            .into());
        }
        // Collection changes the exchange phase, but not the captured task and
        // accepted-plan fences checked by commit_execution_control.
        pending.proposal.exchange =
            ExecutionControlExchange::capture(interaction, &pending.proposal.exchange.scope);
        pending.proposal.now_ms = self.clock.now_ms();
        let result = self.commit_execution_control(
            *pending.proposal,
            Some(pending.report),
            interaction,
            Some(reservation),
        )?;
        Ok(result.value)
    }

    fn commit_execution_control(
        &mut self,
        proposal: ExecutionControlProposal,
        report: Option<ImplementationReportResult>,
        current_interaction: &mut Exchange,
        reservation: Option<&crate::session::checks::CheckReservation>,
    ) -> Result<CommittedExecutionControl> {
        let ExecutionControlProposal {
            request_id,
            execution_id,
            permit,
            exchange,
            execution_digest,
            plan_digest,
            mut execution,
            loaded_progress,
            plan,
            nodes,
            title,
            files: _,
            baseline: _,
            now_ms,
        } = proposal;
        let phase_completion = report.is_some();
        let (current, current_plan) = self.execution_control_authority(&execution_id, &permit)?;
        crate::error::ensure!(
            exchange.still_current(current_interaction)
                && control_fence_digest(&current)? == execution_digest
                && forge_plan::digest_serialized(current_plan.as_ref())? == plan_digest,
            "execution control changed before commit"
        );
        // A scan that committed after this control was proposed owns the newer progress unless
        // the control computed progress of its own.
        if !phase_completion && execution.progress == loaded_progress {
            execution.progress = current.progress.clone();
        }
        crate::error::ensure!(
            !self.turn_cancellation.is_requested(),
            "execution interrupted during validation"
        );
        crate::error::ensure!(
            self.active_goal()?.state == GoalState::Active
                && self
                    .current_execution()?
                    .is_some_and(|active| active.id == execution_id),
            "execution authority changed during control validation"
        );
        let report = if let Some(ImplementationReportResult { report, digests }) = report {
            reservation.context("phase completion requires reserved workspace access")?;
            let document = self.plan_file.read_submitted_document(
                &self.session.id,
                &current_plan.id,
                current.revision,
            )?;
            crate::error::ensure!(
                current_plan.accepted_revision == Some(current.revision)
                    && current_plan.accepted_digest.as_deref()
                        == Some(forge_plan::digest_serialized(&document)?.as_str()),
                "accepted plan revision changed during control validation"
            );
            verify_sources(Path::new(&self.session.workspace), &digests)?;
            Some(self.prepare_implementation_report_node(
                &mut execution,
                &current_interaction.id,
                report,
            )?)
        } else {
            None
        };
        // Apply only this control's additions to the latest exchange; stream events
        // observed while evidence was collected remain owned by the foreground.
        let source_start = current_interaction.source_node_count();
        let proposal_scope = &exchange.scope;
        let execution =
            current_interaction.commit_execution_content(nodes, report, |exchange| {
                let kind = if phase_completion {
                    let report = exchange
                        .source_node_count()
                        .checked_sub(1)
                        .and_then(|position| exchange.source_node(position))
                        .filter(|node| matches!(node, ExchangeNode::ImplementationReport { .. }))
                        .context("phase settlement has no staged implementation report")?;
                    crate::session::tasks::ExecutionSettlementKind::PhaseFinished {
                        turn_id: proposal_scope.turn_id.as_str(),
                        report: Some(report),
                    }
                } else {
                    let Some(ExchangeNode::ArtifactChange { change }) =
                        exchange.source_node(source_start)
                    else {
                        crate::error::bail!("amendment settlement has no staged artifact");
                    };
                    crate::session::tasks::ExecutionSettlementKind::RevisionSubmitted {
                        scope: proposal_scope,
                        artifact: change,
                    }
                };
                self.task_controller.settle_execution(
                    &mut self.store,
                    &permit,
                    crate::session::tasks::ExecutionSettlement {
                        record: execution,
                        plan,
                        exchange,
                        kind,
                        title,
                        terminal_request: phase_completion.then(|| request_id.clone()),
                    },
                    now_ms,
                )
            })?;
        if phase_completion
            && execution.state == PlanExecutionState::Complete
            && let Some(lifecycle) = execution.lifecycle.last().cloned()
            && let Some((exchange_id, event)) =
                crate::session::updates::execution_event(&execution.id, lifecycle)
            && exchange_id == current_interaction.id
        {
            current_interaction.append_projected_plan_event(std::sync::Arc::new(event));
        }
        let projection = if phase_completion {
            None
        } else {
            execution
                .lifecycle
                .last()
                .cloned()
                .map(|lifecycle| ExecutionReviewProjection {
                    execution_id: execution_id.clone(),
                    source_start,
                    lifecycle,
                })
        };
        let outcome = if !phase_completion && execution.state == PlanExecutionState::Active {
            self.revision_review_response(&execution)?
        } else {
            ControlOutcome::Completed
        };
        let approved_for_close = if phase_completion {
            None
        } else {
            Some(self.task_controller.current()?.is_some_and(|task| {
                task.submitted_approval
                    .as_ref()
                    .is_some_and(|approval| approval.scope == *proposal_scope)
            }))
        };
        let review_state = match &outcome {
            ControlOutcome::Reviewed { plan_state, .. } => Some(*plan_state),
            ControlOutcome::Completed => None,
        };
        let value = ExecutionControlReply::Committed {
            status: execution.status_response(),
            outcome,
            approved_for_close,
        };
        Ok(CommittedExecutionControl {
            value,
            review_state,
            projection,
        })
    }

    /// Read the execution and accepted plan published under the same task revision.
    fn execution_control_authority(
        &self,
        execution_id: &str,
        permit: &crate::session::tasks::TaskPermit,
    ) -> Result<(
        PlanExecutionRecord,
        Arc<crate::session::planning::PlanRecord>,
    )> {
        let runtime = self.observer.admission.runtime()?;
        permit.validate(runtime.active_task.as_ref())?;
        let task = runtime
            .active_task
            .as_ref()
            .context("execution has no active task")?;
        let crate::session::tasks::WorkflowSnapshot::Implement { execution } = &task.workflow
        else {
            crate::error::bail!("the active task does not own an execution");
        };
        crate::error::ensure!(
            execution.record.id == execution_id,
            "control belongs to another execution"
        );
        let plan = runtime
            .active_plan
            .as_ref()
            .filter(|plan| plan.id == execution.record.plan_id)
            .context("execution plan is missing")?;
        Ok((execution.record.clone(), Arc::clone(plan)))
    }

    /// Publish one committed amendment with the status of its owning exchange.
    pub(super) fn present_execution_review(
        &self,
        exchange: &Exchange,
        projection: ExecutionReviewProjection,
    ) -> Result<Option<TimelinePatch>> {
        let status = self.live_interaction_status(Some(exchange))?;
        let status_thoughts = self
            .observer
            .status_thoughts
            .load(std::sync::atomic::Ordering::Relaxed);
        self.presentation
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("session presentation lock poisoned"))?
            .publish_execution_review(
                exchange,
                projection.source_start,
                &projection.execution_id,
                projection.lifecycle,
                &status,
                status_thoughts,
            )
    }

    /// Validate and store captured content before staging its exchange reference.
    fn prepare_implementation_report_node(
        &self,
        execution: &mut PlanExecutionRecord,
        exchange_id: &str,
        mut report: ImplementationReport,
    ) -> Result<ExchangeNode> {
        crate::error::ensure!(
            execution.state != PlanExecutionState::Complete
                || !self.turn_cancellation.is_requested(),
            "execution interrupted while capturing implementation report"
        );
        if let Some(review) = &mut report.review {
            let runs = self
                .store
                .execution_checks(&self.session.id, execution.created_at_ms)?;
            for run in runs {
                for command in run.commands.iter().filter(|command| command.selected) {
                    let label = command
                        .context
                        .as_ref()
                        .map(|context| context.label())
                        .unwrap_or_else(|| command.command.clone());
                    review.checks.push(format!(
                        "- `{label}` · {:?} (run `{}`)",
                        command.state, run.id
                    ));
                }
            }
        }
        let reference = report.save(
            &self.store.objects,
            execution.state != PlanExecutionState::Complete,
        )?;
        execution.implementation_report = Some(reference.clone());
        Ok(ExchangeNode::ImplementationReport {
            id: format!("{exchange_id}:implementation-report"),
            reference,
            report: Some(std::sync::Arc::new(report)),
        })
    }

    fn revision_review_response(&self, execution: &PlanExecutionRecord) -> Result<ControlOutcome> {
        let runtime = self.observer.admission.runtime()?;
        let plan = runtime
            .active_plan
            .as_deref()
            .filter(|plan| plan.id == execution.plan_id)
            .context("review plan is missing")?;
        Ok(ControlOutcome::Reviewed {
            submitted_revision: plan.model_revision,
            plan_state: plan.state,
            manual_changes: plan
                .manual_changes
                .iter()
                .map(ToString::to_string)
                .collect(),
            approval_comments: execution.approval_comments.clone(),
            document: Box::new(
                self.plan_file
                    .read_working_document(&self.session.id, &plan.id)?,
            ),
        })
    }

    /// Build the active execution's phase instructions and accepted design for the task section.
    pub(super) fn amendment_scope(
        &self,
        execution: &PlanExecutionRecord,
    ) -> Result<crate::session::planning::PlanAuthoringScope> {
        let baseline = self
            .execution_baseline(execution)?
            .map(|checkpoint| (checkpoint.as_ref().clone(), self.store.objects.clone()));
        crate::session::planning::PlanAuthoringScope::amendment(
            self.plan_file.clone(),
            &self.session.id,
            &execution.plan_id,
            execution.revision,
            &execution.id,
            baseline,
            self.session.access.write_access,
        )
    }

    pub(super) fn execution_baseline(
        &self,
        execution: &PlanExecutionRecord,
    ) -> Result<Option<&Arc<crate::session::checkpoints::CheckpointRecord>>> {
        execution
            .baseline_checkpoint
            .as_ref()
            .map(|id| {
                self.resident_task_checkpoint
                    .as_ref()
                    .filter(|checkpoint| checkpoint.id == *id)
                    .context("implementation baseline is not resident")
            })
            .transpose()
    }

    /// Build the standing task from the accepted revision.
    pub(super) fn execution_task_instructions(
        &self,
    ) -> Result<Option<crate::session::provider::TaskInstructions>> {
        let runtime = self.observer.admission.runtime()?;
        let Some(crate::session::tasks::WorkflowSnapshot::Implement { execution }) =
            runtime.active_task.as_ref().map(|task| &task.workflow)
        else {
            return Ok(None);
        };
        let execution = &execution.record;
        let plan = runtime
            .active_plan
            .as_deref()
            .filter(|plan| plan.id == execution.plan_id)
            .context("accepted plan record is missing")?;
        let accepted_revision = plan
            .accepted_revision
            .context("accepted plan revision is missing")?;
        let accepted = self.plan_file.read_submitted_document(
            &self.session.id,
            &plan.id,
            accepted_revision,
        )?;
        if self.previous_workspace.is_some() {
            accepted
                .design
                .as_ref()
                .context("execution requires a semantic design")?
                .check_workspace(std::path::Path::new(&self.session.workspace))?;
        }
        Ok(Some(crate::session::provider::TaskInstructions::Execute(
            forge_provider_api::forge::ExecuteTask {
                execution_id: execution.id.clone(),
                plan_id: execution.plan_id.clone(),
                directory: self
                    .plan_file
                    .authoring_directory(
                        &format!("{}/amendments/{}", self.session.id, accepted_revision),
                        &plan.id,
                    )
                    .display()
                    .to_string(),
                revision: execution.revision.into(),
                instructions: format!(
                    "{}\nWrite the editable Markdown execution report to {}. Describe what changed, important decisions, manual verification and limitations. Harness adds recorded checks and the plan deviations. End with a brief completion notice.",
                    execution.instructions(),
                    self.plan_file
                        .report_directory(&self.session.id, &execution.id)
                        .join("implementation.md")
                        .display()
                ),
                findings: execution.findings.clone(),
                approval_comments: execution.approval_comments.clone(),
                design: accepted.execution_json()?,
            },
        )))
    }
}
