use super::HarnessBroker;
use crate::checkpoint::GitCheckpoint;
use crate::exchange::{Exchange, ExchangeNode};
use crate::goal::GoalState;
use crate::plan::comparison::{ExecutionComparison, Observations};
use crate::plan::execution::SemanticProgress;
use crate::plan::implementation_report::ReportStore;
use crate::plan::{PlanExecutionRecord, PlanExecutionState, PlanState};
use crate::timeline::stream::TimelinePatch;
use anyhow::{Context, Result};
use forge_plan::verification::ExecutionStatus;
use serde::Serialize;

#[derive(Serialize)]
#[serde(untagged)]
pub enum ExecutionControlReply {
    Requested {
        result: &'static str,
        revision: u32,
    },
    Explain {
        status: &'static str,
        reason: String,
        deviations: Vec<Deviation>,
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
    pub fn explanations_required(&self) -> bool {
        matches!(self, Self::Explain { .. })
    }
    pub fn revision(&self) -> Option<u32> {
        match self {
            Self::Requested { revision, .. } => Some(*revision),
            Self::Committed { status, .. } | Self::Replay(status) => Some(status.revision),
            Self::Explain { .. } => None,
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
        document: Box<crate::plan::PlanDocument>,
    },
}

#[derive(Serialize)]
struct DiscardedScan<'a> {
    disposition: ScanDiscard,
    exchange_id: &'a crate::provider::ExchangeId,
    turn_id: &'a crate::provider::TurnId,
    execution_id: &'a str,
    task_id: &'a crate::task::TaskId,
    previous_revision: &'a crate::task::TaskRevision,
    current_revision: Option<&'a crate::task::TaskRevision>,
    current_task_id: Option<&'a crate::task::TaskId>,
    success: bool,
}

#[derive(Serialize)]
struct CommittedPhase<'a> {
    operation: &'static str,
    request_id: &'a str,
    task_id: &'a crate::task::TaskId,
    exchange_id: &'a str,
    execution_id: &'a str,
    previous_revision: &'a crate::task::TaskRevision,
    current_revision: Option<&'a crate::task::TaskRevision>,
    state: &'a PlanExecutionState,
    generation: u64,
}

#[derive(Serialize)]
pub struct Deviation {
    id: String,
    path: String,
    changes: Vec<String>,
    internal: Vec<String>,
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
    pub(super) permit: crate::task::TaskPermit,
    pub(super) record: PlanExecutionRecord,
}

/// Fence control against ownership/finalization changes, not streamed presentation updates.
#[derive(Clone, PartialEq, serde::Deserialize, serde::Serialize)]
struct ExecutionControlExchange {
    scope: crate::provider::InvocationScope,
    phase: crate::exchange::ExchangePhase,
    finalization_error: Option<String>,
}

impl ExecutionControlExchange {
    fn capture(exchange: &Exchange, scope: &crate::provider::InvocationScope) -> Self {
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
    permit: crate::task::TaskPermit,
    operation: Box<crate::plan::execution::ExecutionOperation>,
    exchange: ExecutionControlExchange,
    execution_digest: String,
    plan_digest: String,
    evidence: Option<ExecutionConformanceJob>,
}

/// Completed control evidence awaiting revision-checked broker application.
pub(crate) struct ExecutionControlEvidence {
    job: ExecutionControlJob,
    comparison: Option<Arc<ComparisonRetry>>,
    baseline: Option<Arc<crate::checkpoint::CheckpointRecord>>,
}

/// A proposed transition held while its implementation report is captured.
#[derive(Clone, serde::Deserialize, serde::Serialize)]
pub(super) struct ExecutionControlProposal {
    request_id: String,
    execution_id: String,
    permit: crate::task::TaskPermit,
    exchange: ExecutionControlExchange,
    execution_digest: String,
    plan_digest: String,
    execution: PlanExecutionRecord,
    /// The scan-owned progress `execution` carried when it was loaded, which tells a commit
    /// whether the control replaced it or a later scan's progress should stand.
    loaded_progress: crate::plan::execution::SemanticProgress,
    plan: crate::plan::PlanRecord,
    nodes: Vec<ExchangeNode>,
    title: String,
    phase_completion: bool,
    #[serde(default)]
    files: CompletionFiles,
    #[serde(skip)]
    baseline: Option<Arc<crate::checkpoint::CheckpointRecord>>,
    now_ms: i64,
}

/// The synchronous phase either completes or yields an owned report capture.
pub(crate) enum ExecutionControlStage {
    Complete(Box<CommittedExecutionControl>),
    Pending(Box<PendingExecutionPhase>),
    Report(Box<ExecutionControlReportJob>),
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
    lifecycle: crate::plan::execution::PlanExecutionLifecycleRecord,
}

/// Retain a validated phase transition until its native invocation has settled.
#[derive(Clone, serde::Deserialize, serde::Serialize)]
pub(crate) struct PendingExecutionPhase {
    proposal: Box<ExecutionControlProposal>,
    report: Option<ImplementationReportResult>,
}

/// Reject a completion whose captured inputs no longer describe the workspace.
#[derive(Debug, thiserror::Error)]
#[error("{0}")]
pub(super) struct CompletionRefused(pub(super) String);

impl PendingExecutionPhase {
    /// Get the task revision that requested implementation completion.
    pub(super) fn permit(&self) -> &crate::task::TaskPermit {
        &self.proposal.permit
    }

    pub(super) fn task_id(&self) -> &crate::task::TaskId {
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
pub(super) struct CompletionFiles(BTreeMap<String, Option<crate::storage::objects::FileStamp>>);

impl CompletionFiles {
    fn read(
        initial: Option<&crate::checkpoint::CheckpointRecord>,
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
                    Some(crate::storage::objects::source_stamp(&target)?)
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
    initial: Option<Arc<crate::checkpoint::CheckpointRecord>>,
    expected: CompletionFiles,
}

#[cfg(test)]
impl PlanCompletionWorkspace {
    /// Check versions without capturing the workspace, and hold access through commit.
    pub(super) async fn run(self) -> Result<crate::checks::CheckReservation> {
        tokio::task::spawn_blocking(move || {
            let reservation = crate::checks::CheckReservation::acquire(
                &self.data_root,
                &self.workspace,
                crate::checks::CheckPurpose::Verify,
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

/// Capture the report independently while retaining its uncommitted proposal.
pub(crate) struct ExecutionControlReportJob {
    proposal: Box<ExecutionControlProposal>,
    report: ImplementationReportJob,
}

/// Keep an explanation request editable until every current deviation is covered.
pub(super) enum ReportDecision {
    Explain(ExecutionControlReply),
    Ready(Box<PendingExecutionPhase>),
}

pub(crate) struct ExecutionControlReport {
    proposal: Box<ExecutionControlProposal>,
    report: ImplementationReportResult,
}

impl ExecutionControlReportJob {
    pub(super) async fn run(self) -> Result<ExecutionControlReport> {
        Ok(ExecutionControlReport {
            proposal: self.proposal,
            report: self.report.run().await?,
        })
    }
}

impl ExecutionControlJob {
    /// Collect phase evidence without holding a broker guard.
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

/// Own the immutable inputs needed to scan one execution without a broker borrow.
pub(crate) struct ExecutionScanJob {
    permit: crate::task::TaskPermit,
    execution: PlanExecutionRecord,
    design: crate::plan::DeclarationDesign,
    workspace: PathBuf,
}

/// Retain the task permit alongside a completed scan until its broker commit.
pub(crate) struct ExecutionScanResult {
    permit: crate::task::TaskPermit,
    execution_id: String,
    progress: Result<SemanticProgress>,
}

/// Identify why a periodic progress observation no longer owns a publication.
#[derive(Clone, Copy, serde::Serialize)]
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
    objects: crate::storage::objects::ObjectStore,
    repositories: std::sync::Arc<forge_git::store::RepositoryStore>,
    session_id: String,
    captured_at_ms: i64,
}

/// Keep final source evidence protected until its owning state transition commits.
pub(crate) struct ReservedWorkspace {
    checkpoint: crate::checkpoint::CheckpointRecord,
    _reservation: crate::checks::CheckReservation,
}

impl ReservedWorkspace {
    /// Get the snapshot captured while this value retained repository read access.
    pub(super) fn checkpoint(&self) -> &crate::checkpoint::CheckpointRecord {
        &self.checkpoint
    }
}

impl WorkspaceCaptureJob {
    /// Acquire repository read access outside broker ownership and retain it with the snapshot.
    pub(super) async fn run_reserved(self) -> Result<ReservedWorkspace> {
        let reservation = crate::checks::CheckReservation::acquire(
            &self.data_root,
            &self.workspace,
            crate::checks::CheckPurpose::Verify,
        )?;
        Ok(ReservedWorkspace {
            checkpoint: self.run().await?,
            _reservation: reservation,
        })
    }

    /// Capture repository or directory state without borrowing the broker.
    pub(super) async fn run(self) -> Result<crate::checkpoint::CheckpointRecord> {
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
                .await;
        }
        tokio::task::spawn_blocking(move || {
            crate::checkpoint::capture_directory(
                &workspace,
                &data_root,
                &objects,
                session_id,
                captured_at_ms,
            )
        })
        .await?
    }
}

/// Own the accepted design and baseline needed for an unlocked conformance scan.
pub(super) struct ExecutionConformanceJob {
    analysis: Arc<crate::plan::analysis::PlanAnalysisCache>,
    design: crate::plan::DeclarationDesign,
    identity: ComparisonIdentity,
    previous: Option<Arc<ComparisonRetry>>,
    initial: Option<Arc<crate::checkpoint::CheckpointRecord>>,
    workspace: PathBuf,
    data_root: PathBuf,
    objects: crate::storage::objects::ObjectStore,
}

#[derive(PartialEq)]
struct ComparisonIdentity {
    execution: String,
    revision: u32,
    accepted_digest: String,
    checkpoint: Option<String>,
}

pub(super) struct ComparisonRetry {
    identity: ComparisonIdentity,
    files: CompletionFiles,
    sources: Observations,
    comparison: ExecutionComparison,
}

/// Only the verified differences survive a retry. Each request supplies fresh review content.
pub(super) struct ImplementationReportJob {
    verified: Arc<ComparisonRetry>,
    report: crate::plan::implementation_report::ImplementationReport,
}

/// Retain a captured report and the source digests needed at commit.
#[derive(Clone, serde::Deserialize, serde::Serialize)]
pub(super) struct ImplementationReportResult {
    report: crate::plan::implementation_report::ImplementationReport,
    digests: std::collections::BTreeMap<String, String>,
}

/// Recheck every compared source and export dependency once at the commit boundary.
fn verify_sources(
    workspace: &Path,
    progress: &SemanticProgress,
    report: Option<&ImplementationReportResult>,
) -> Result<()> {
    let mut expected = progress.source_digest.iter().collect::<BTreeMap<_, _>>();
    if let Some(report) = report {
        for (path, digest) in &report.digests {
            if let Some(previous) = expected.insert(path, digest) {
                anyhow::ensure!(
                    previous == digest,
                    "{path}: implementation report differs from verification source; retry phase completion"
                );
            }
        }
    }
    for (path, digest) in expected {
        let source = crate::plan::workspace_source(workspace, path)?;
        if crate::plan::comparison::digest(source.as_deref()) != *digest {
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

impl ImplementationReportJob {
    async fn run(self) -> Result<ImplementationReportResult> {
        tokio::task::spawn_blocking(move || {
            let comparison = &self.verified.comparison;
            Ok(ImplementationReportResult {
                report: self.report.project(comparison)?,
                digests: comparison.digests.clone(),
            })
        })
        .await?
    }
}

impl ExecutionConformanceJob {
    async fn run(self) -> Result<Arc<ComparisonRetry>> {
        let Self {
            analysis,
            design,
            identity,
            previous,
            initial,
            workspace,
            data_root,
            objects,
        } = self;
        tokio::task::spawn_blocking(move || {
            analysis.clone().run(|| {
                let started = std::time::Instant::now();
                let files = CompletionFiles::read(initial.as_deref(), &workspace, &data_root)?;
                if let Some(previous) = previous
                    && previous.identity == identity
                    && previous.files == files
                    && previous.sources.current(&workspace)
                {
                    analysis
                        .declarations
                        .log("comparison", &identity.execution, true, started);
                    return Ok(previous);
                }
                let sources = std::cell::RefCell::new(Observations::default());
                let comparison = ExecutionComparison::collect(
                    &design,
                    initial.as_deref(),
                    &objects,
                    &workspace,
                    files.0.keys().cloned().collect(),
                    |path| sources.borrow_mut().read(&workspace, path),
                )?;
                analysis
                    .declarations
                    .log("comparison", &identity.execution, false, started);
                Ok(Arc::new(ComparisonRetry {
                    identity,
                    files,
                    sources: sources.into_inner(),
                    comparison,
                }))
            })
        })
        .await?
    }
}

impl ExecutionScanJob {
    /// Scan immutable inputs without holding the broker or its task-store locks.
    pub(super) async fn run(self) -> ExecutionScanResult {
        let Self {
            permit,
            execution,
            design,
            workspace,
        } = self;
        let progress = tokio::task::spawn_blocking(move || {
            crate::plan::execution::scan_progress(&design, &workspace)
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

impl HarnessBroker {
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
        let crate::task::WorkflowSnapshot::Implement { execution } = &task.workflow else {
            anyhow::bail!("execution admission requires Execute");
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
            crate::task::TaskEvent::ExecutionBaselineCaptured(checkpoint_id),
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
        let crate::task::WorkflowSnapshot::Implement { execution } = task.workflow.clone() else {
            return Ok(None);
        };
        anyhow::ensure!(
            execution.record.session_id == self.session.id,
            "execution belongs to another session"
        );
        Ok(Some(ExecutionCapture {
            permit,
            record: execution.record,
        }))
    }

    /// Capture conformance inputs for a scan that runs outside broker ownership.
    pub(super) fn prepare_execution_conformance(
        &self,
        execution: &PlanExecutionRecord,
        design: crate::plan::DeclarationDesign,
        accepted_digest: String,
    ) -> Result<ExecutionConformanceJob> {
        let initial = self.execution_baseline(execution)?.cloned();
        Ok(ExecutionConformanceJob {
            analysis: self.plan_file.analysis.clone(),
            design,
            identity: ComparisonIdentity {
                execution: execution.id.clone(),
                revision: execution.revision,
                accepted_digest,
                checkpoint: initial.as_ref().map(|record| record.id.clone()),
            },
            previous: self.comparison_retry.clone(),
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
        scope: &crate::provider::InvocationScope,
        result: ExecutionScanResult,
        hold: Option<ScanDiscard>,
    ) -> Result<Option<super::publication::PlanProgressUpdate>> {
        let ExecutionScanResult {
            permit,
            execution_id,
            progress,
        } = result;
        let current = self.task_controller.current()?;
        let scan_ok = progress.is_ok();
        let discarded = |broker: &Self, cause: ScanDiscard, current: Option<&crate::task::Task>| {
            broker.trace.record_info(
                &broker.session.id,
                "execution.scan.discarded",
                &DiscardedScan {
                    disposition: cause,
                    exchange_id: &scope.exchange_id,
                    turn_id: &scope.turn_id,
                    execution_id: &execution_id,
                    task_id: permit.task_id(),
                    previous_revision: permit.revision(),
                    current_revision: current.map(|task| &task.revision),
                    current_task_id: current.map(|task| &task.id),
                    success: scan_ok,
                },
            );
        };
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
            discarded(self, cause, current.as_ref());
            return Ok(None);
        }
        let current = current.context("execution scan has no task")?;
        let crate::task::WorkflowSnapshot::Implement { execution } = &current.workflow else {
            anyhow::bail!("execution scan requires an execution task");
        };
        anyhow::ensure!(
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
            crate::task::TaskEvent::ExecutionUpdated(Box::new(execution.clone())),
            self.clock.now_ms(),
        ) {
            if !error.is::<crate::task::StaleTask>() {
                return Err(error);
            }
            discarded(
                self,
                ScanDiscard::TaskChanged,
                self.task_controller.current()?.as_ref(),
            );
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
        task_permit: &crate::task::TaskPermit,
        operation: crate::plan::execution::ExecutionOperation,
        interaction: &Exchange,
        scope: &crate::provider::InvocationScope,
    ) -> Result<ExecutionControlJob> {
        use crate::plan::execution::ExecutionOperation;
        let (execution, plan) = self.execution_control_authority(execution_id, task_permit)?;
        anyhow::ensure!(
            execution.generation == generation && execution.state == PlanExecutionState::Active,
            "execution state changed: {}",
            serde_json::to_string(&execution.status_response())?
        );
        anyhow::ensure!(
            self.active_goal()?.state == GoalState::Active,
            "execution goal is no longer active"
        );
        anyhow::ensure!(
            self.current_execution()?
                .is_some_and(|current| current.id == execution_id),
            "control belongs to another execution"
        );
        anyhow::ensure!(
            !self.turn_cancellation.is_requested(),
            "execution interrupted"
        );
        let evidence = if matches!(&operation, ExecutionOperation::Complete { .. }) {
            anyhow::ensure!(
                execution.pending_revision_reason.is_none()
                    && plan.state != PlanState::AwaitingReview,
                "review_pending: decide the submitted amendment before requesting completion"
            );
            let document = self.plan_file.read_submitted_document(
                &self.session.id,
                &plan.id,
                execution.revision,
            )?;
            anyhow::ensure!(
                plan.accepted_revision == Some(execution.revision)
                    && plan.accepted_digest.as_deref()
                        == Some(forge_plan::digest_serialized(&document)?.as_str()),
                "accepted plan revision changed outside the revision workflow"
            );
            let design = document
                .design
                .context("execution requires a semantic design")?;
            Some(
                self.prepare_execution_conformance(
                    &execution,
                    design,
                    plan.accepted_digest
                        .clone()
                        .context("missing accepted digest")?,
                )?,
            )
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
        task_permit: &crate::task::TaskPermit,
        operation: crate::plan::execution::ExecutionOperation,
        current_interaction: &mut Exchange,
        scope: &crate::provider::InvocationScope,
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
                    pending.report,
                    current_interaction,
                    Some(&workspace),
                )
                .map(|committed| committed.value)
            }
            ExecutionControlStage::Report(job) => {
                let captured = job.run().await?;
                let pending = match self.defer_execution_control_report(captured)? {
                    ReportDecision::Explain(response) => return Ok(response),
                    ReportDecision::Ready(pending) => pending,
                };
                if pending.proposal.phase_completion {
                    self.store.record_terminal_request(
                        &self.session.id,
                        &pending.proposal.request_id,
                        &pending.proposal,
                    )?;
                }
                let workspace = self
                    .prepare_plan_completion_workspace(&pending)?
                    .run()
                    .await?;
                self.commit_execution_control(
                    *pending.proposal,
                    pending.report,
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
        anyhow::ensure!(
            exchange.still_current(current_interaction),
            "exchange changed during execution control"
        );
        let (mut execution, current_plan) =
            self.execution_control_authority(execution_id, task_permit)?;
        anyhow::ensure!(
            control_fence_digest(&execution)? == execution_digest
                && forge_plan::digest_serialized(current_plan.as_ref())? == plan_digest,
            "execution or accepted plan changed during control validation"
        );
        use crate::plan::execution::ExecutionOperation;
        let mut nodes = Vec::new();
        let loaded_progress = execution.progress.clone();
        let goal = self.active_goal()?;
        let mut plan = (*current_plan).clone();
        anyhow::ensure!(
            execution.generation == generation
                && execution.state == crate::plan::PlanExecutionState::Active
                && goal.state == GoalState::Active,
            "execution state changed: {}",
            serde_json::to_string(&execution.status_response())?
        );
        anyhow::ensure!(
            !self.turn_cancellation.is_requested(),
            "execution interrupted"
        );
        anyhow::ensure!(
            self.current_execution()?
                .is_some_and(|current| current.id == execution_id),
            "control belongs to another execution"
        );
        let now_ms = self.clock.now_ms();
        let title;
        let phase_completion = matches!(operation.as_ref(), ExecutionOperation::Complete { .. });
        let mut report = None;
        self.comparison_retry = None;
        let mut files = CompletionFiles::default();
        match *operation {
            ExecutionOperation::Submit {
                baseline,
                document,
                reason,
                resolution_remaining,
            } => {
                anyhow::ensure!(
                    !reason.trim().is_empty(),
                    "execution revision requires a reason"
                );
                anyhow::ensure!(
                    matches!(plan.state, PlanState::Accepted | PlanState::Revising)
                        && execution.pending_revision_reason.is_none(),
                    "revision submission is stale"
                );
                let previous = self.plan_file.read_submitted_document(
                    &self.session.id,
                    &plan.id,
                    execution.revision,
                )?;
                anyhow::ensure!(
                    *baseline == previous,
                    "amendment base differs from the accepted revision. Preserve the draft and reconcile it before submitting"
                );
                let current = self
                    .plan_file
                    .read_working_document(&self.session.id, &plan.id)?;
                plan.model_revision += 1;
                let deadline =
                    crate::plan::resolution_deadline::ResolutionDeadline::new(resolution_remaining);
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
                let delta = crate::plan::revision::DeclarationDelta::between(
                    Some(&previous),
                    document
                        .design
                        .as_ref()
                        .context("accepted execution plan has no declaration design")?,
                )?;
                nodes.push(ExchangeNode::ArtifactChange {
                    change: crate::exchange::ArtifactChange {
                        id: format!(
                            "{}:artifact:{}",
                            current_interaction.id, plan.model_revision
                        ),
                        path: plan.working_path.clone(),
                        diff_text: delta.files,
                        declaration: Some(crate::exchange::DeclarationRevision {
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
            ExecutionOperation::Complete {
                markdown,
                explanations,
            } => {
                anyhow::ensure!(!markdown.trim().is_empty(), "implementation.md is empty");
                let verified = comparison.context("missing completion evidence")?;
                let progress = verified.comparison.progress.clone();
                files = verified.files.clone();
                if !progress.unverified.is_empty() {
                    let detail = progress.unverified.join("\n");
                    execution.findings = progress.findings();
                    execution.progress = progress;
                    self.task_controller.apply(
                        &mut self.store,
                        task_permit,
                        crate::task::TaskEvent::ExecutionUpdated(Box::new(execution)),
                        now_ms,
                    )?;
                    anyhow::bail!("Comparison unavailable. {detail}");
                }
                let mut job = ImplementationReportJob {
                    verified: verified.clone(),
                    report: crate::plan::implementation_report::ImplementationReport::new(
                        &execution,
                    ),
                };
                self.comparison_retry = Some(verified);
                let review = job
                    .report
                    .review
                    .as_mut()
                    .context("missing execution report")?;
                review.markdown = markdown;
                review.explanations = explanations;
                report = Some(job);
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
            phase_completion,
            files,
            baseline,
            now_ms,
        };
        match report {
            Some(report) => Ok(ExecutionControlStage::Report(Box::new(
                ExecutionControlReportJob {
                    proposal: Box::new(proposal),
                    report,
                },
            ))),
            None if phase_completion => Ok(ExecutionControlStage::Pending(Box::new(
                PendingExecutionPhase {
                    proposal: Box::new(proposal),
                    report: None,
                },
            ))),
            None => Ok(ExecutionControlStage::Complete(Box::new(
                self.commit_execution_control(proposal, None, current_interaction, None)?,
            ))),
        }
    }

    /// Retain a report-backed phase request without publishing its proposed outcome.
    pub(super) fn defer_execution_control_report(
        &mut self,
        captured: ExecutionControlReport,
    ) -> Result<ReportDecision> {
        let ExecutionControlReport { proposal, report } = captured;
        let review = report
            .report
            .review
            .as_ref()
            .context("missing execution report")?;
        let progress = &proposal.execution.progress;
        for (path, digest) in &progress.source_digest {
            anyhow::ensure!(
                report.digests.get(path) == Some(digest),
                "{path}: source changed while comparing the report. Retry plan_complete"
            );
        }
        anyhow::ensure!(
            progress.conforms() || !review.deviations.is_empty(),
            "Comparison unavailable. {}",
            progress.findings().join("\n")
        );
        if let Err(reason) = review.validate() {
            let mut execution = self.current_execution()?.context("execution is missing")?;
            let differences = review
                .deviations
                .iter()
                .zip(&report.report.file)
                .map(|(change, file)| Deviation {
                    id: change.id.to_string(),
                    path: change.path.to_string(),
                    changes: file.contract.clone(),
                    internal: file.internal.clone(),
                })
                .collect::<Vec<_>>();
            let detail = ExecutionControlReply::Explain {
                status: "explanations_required",
                reason: reason.to_string(),
                deviations: differences,
            };
            execution.findings = vec![serde_json::to_string(&detail)?];
            execution.progress = progress.clone();
            self.task_controller.apply(
                &mut self.store,
                &proposal.permit,
                crate::task::TaskEvent::ExecutionUpdated(Box::new(execution)),
                proposal.now_ms,
            )?;
            return Ok(ReportDecision::Explain(detail));
        }
        self.comparison_retry = None;
        Ok(ReportDecision::Ready(Box::new(PendingExecutionPhase {
            proposal,
            report: Some(report),
        })))
    }

    /// Check the requested result and prepare its report without changing task state.
    pub(super) fn phase_completion_prepare(
        &self,
        pending: &PendingExecutionPhase,
        interaction: &Exchange,
    ) -> Result<(
        crate::task::PreparedPhaseClose,
        crate::checks::CheckReservation,
    )> {
        let proposal = &pending.proposal;
        let workspace = Path::new(&self.session.workspace);
        let reservation = crate::checks::CheckReservation::acquire(
            &self.data_root,
            workspace,
            crate::checks::CheckPurpose::Verify,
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
            || self.agent_coordinator.active_count() != 0
            || self.turn_cancellation.is_requested()
            || !interaction.turn.iter().any(|turn| {
                turn.provider().scope == proposal.exchange.scope
                    && crate::task::turn_completed_normally(turn)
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
        verify_sources(
            workspace,
            &proposal.execution.progress,
            pending.report.as_ref(),
        )?;
        let mut execution = proposal.execution.clone();
        let report = pending
            .report
            .clone()
            .map(|report| {
                self.prepare_implementation_report_node(&mut execution, &interaction.id, report)
            })
            .transpose()?;
        Ok((
            crate::task::PreparedPhaseClose {
                permit: proposal.permit.clone(),
                scope: proposal.exchange.scope.clone(),
                request_id: proposal.request_id.clone(),
                execution,
                title: plan.title.clone(),
                report,
            },
            reservation,
        ))
    }
    /// Commit a pending request only across the matching normal native completion boundary.
    #[cfg(test)]
    pub(super) fn settle_execution_phase(
        &mut self,
        mut pending: PendingExecutionPhase,
        reservation: &crate::checks::CheckReservation,
        interaction: &mut Exchange,
    ) -> Result<ExecutionControlReply> {
        if let Err(error) = pending
            .proposal
            .permit
            .validate(self.task_controller.current()?.as_ref())
        {
            if let Some(crate::storage::TerminalDisposition::Committed {
                result: crate::storage::TerminalResult::Execution(result),
            }) = self
                .store
                .terminal_disposition(&self.session.id, pending.request_id())?
            {
                return Ok(ExecutionControlReply::Replay(result));
            }
            return Err(error);
        }
        anyhow::ensure!(
            crate::task::latest_turn_completed_normally(interaction)
                && !self.requires_explicit_continuation(interaction)?,
            "phase request cannot advance a stopped or non-normal turn"
        );
        let scope = &pending.proposal.exchange.scope;
        let invocation_completed = scope.exchange_id.as_str() == interaction.id
            && interaction.turn.iter().any(|turn| {
                turn.provider().scope == *scope
                    && matches!(
                        turn.state(),
                        crate::turn::TurnState::Finished {
                            outcome: crate::turn::TurnOutcome::Completed {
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
            pending.report,
            interaction,
            Some(reservation),
        )?;
        Ok(result.value)
    }

    /// Commit a completed report only if the captured control authority is still current.
    pub(crate) fn commit_execution_control_report(
        &mut self,
        captured: ExecutionControlReport,
        current_interaction: &mut Exchange,
    ) -> Result<CommittedExecutionControl> {
        self.commit_execution_control(
            *captured.proposal,
            Some(captured.report),
            current_interaction,
            None,
        )
    }

    fn commit_execution_control(
        &mut self,
        proposal: ExecutionControlProposal,
        report: Option<ImplementationReportResult>,
        current_interaction: &mut Exchange,
        reservation: Option<&crate::checks::CheckReservation>,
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
            phase_completion,
            files: _,
            baseline: _,
            now_ms,
        } = proposal;
        let (current, current_plan) = self.execution_control_authority(&execution_id, &permit)?;
        anyhow::ensure!(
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
        anyhow::ensure!(
            !self.turn_cancellation.is_requested(),
            "execution interrupted during validation"
        );
        anyhow::ensure!(
            self.active_goal()?.state == GoalState::Active
                && self
                    .current_execution()?
                    .is_some_and(|active| active.id == execution_id),
            "execution authority changed during control validation"
        );
        if phase_completion {
            reservation.context("phase completion requires reserved workspace access")?;
            anyhow::ensure!(
                self.agent_coordinator.active_count() == 0,
                "child execution must settle before completing a plan phase"
            );
            let document = self.plan_file.read_submitted_document(
                &self.session.id,
                &current_plan.id,
                current.revision,
            )?;
            anyhow::ensure!(
                current_plan.accepted_revision == Some(current.revision)
                    && current_plan.accepted_digest.as_deref()
                        == Some(forge_plan::digest_serialized(&document)?.as_str()),
                "accepted plan revision changed during control validation"
            );
            verify_sources(
                Path::new(&self.session.workspace),
                &execution.progress,
                report.as_ref(),
            )?;
        }
        // Apply only this control's additions to the latest exchange; stream events
        // observed while evidence was collected remain owned by the foreground.
        let source_start = current_interaction.source_node_count();
        let report = report
            .map(|report| {
                self.prepare_implementation_report_node(
                    &mut execution,
                    &current_interaction.id,
                    report,
                )
            })
            .transpose()?;
        let proposal_scope = &exchange.scope;
        let has_report = report.is_some();
        let execution =
            current_interaction.commit_execution_content(nodes, report, |exchange| {
                let kind = if phase_completion {
                    let report = if has_report {
                        Some(
                            exchange
                                .source_node_count()
                                .checked_sub(1)
                                .and_then(|position| exchange.source_node(position))
                                .filter(|node| {
                                    matches!(node, ExchangeNode::ImplementationReport { .. })
                                })
                                .context("phase settlement has no staged implementation report")?,
                        )
                    } else {
                        None
                    };
                    crate::task::ExecutionSettlementKind::PhaseFinished {
                        turn_id: proposal_scope.turn_id.as_str(),
                        report,
                    }
                } else {
                    let Some(ExchangeNode::ArtifactChange { change }) =
                        exchange.source_node(source_start)
                    else {
                        anyhow::bail!("amendment settlement has no staged artifact");
                    };
                    crate::task::ExecutionSettlementKind::RevisionSubmitted {
                        scope: proposal_scope,
                        artifact: change,
                    }
                };
                self.task_controller.settle_execution(
                    &mut self.store,
                    &permit,
                    crate::task::ExecutionSettlement {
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
        if phase_completion {
            if execution.state == PlanExecutionState::Complete
                && let Some(lifecycle) = execution.lifecycle.last().cloned()
                && let Some((exchange_id, event)) =
                    crate::timeline::execution_event(&execution.id, lifecycle)
                && exchange_id == current_interaction.id
            {
                current_interaction.append_projected_plan_event(std::sync::Arc::new(event));
            }
            let task = self.task_controller.current()?;
            self.trace.record_info(
                &self.session.id,
                "execution.phase_committed",
                &CommittedPhase {
                    operation: "plan_complete",
                    request_id: &request_id,
                    task_id: permit.task_id(),
                    exchange_id: &current_interaction.id,
                    execution_id: &execution.id,
                    previous_revision: permit.revision(),
                    current_revision: task.as_ref().map(|t| &t.revision),
                    state: &execution.state,
                    generation: execution.generation,
                },
            );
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
        permit: &crate::task::TaskPermit,
    ) -> Result<(PlanExecutionRecord, Arc<crate::plan::PlanRecord>)> {
        let runtime = self.observer.admission.runtime()?;
        permit.validate(runtime.active_task.as_ref())?;
        let task = runtime
            .active_task
            .as_ref()
            .context("execution has no active task")?;
        let crate::task::WorkflowSnapshot::Implement { execution } = &task.workflow else {
            anyhow::bail!("the active task does not own an execution");
        };
        anyhow::ensure!(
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
            .map_err(|_| anyhow::anyhow!("session presentation lock poisoned"))?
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
        captured: ImplementationReportResult,
    ) -> Result<ExchangeNode> {
        let mut report = captured.report;
        anyhow::ensure!(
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
    ) -> Result<crate::plan::PlanAuthoringScope> {
        let baseline = self
            .execution_baseline(execution)?
            .map(|checkpoint| (checkpoint.as_ref().clone(), self.store.objects.clone()));
        crate::plan::PlanAuthoringScope::amendment(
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
    ) -> Result<Option<&Arc<crate::checkpoint::CheckpointRecord>>> {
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
    ) -> Result<Option<crate::provider::TaskInstructions>> {
        let runtime = self.observer.admission.runtime()?;
        let Some(crate::task::WorkflowSnapshot::Implement { execution }) =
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
        Ok(Some(crate::provider::TaskInstructions::Execute(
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
