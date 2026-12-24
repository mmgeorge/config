mod callbacks;
pub(crate) use callbacks::{ExecutionControl, ExecutionOperation};
pub use callbacks::ExecutionControlSender;

use super::Session;
use crate::error::{Context, Result};
use crate::session::checkpoints::GitCheckpoint;
use crate::session::planning::comparison::ExecutionComparison;
use forge_plan::{ExecutionStatus, SemanticProgress};
use crate::session::planning::implementation_report::{ImplementationReport, ReportStore};
use crate::session::planning::{
    PlanExecutionRecord, PlanExecutionState, PlanState, WorkspaceDesign,
};
use crate::session::{Exchange, ExchangeNode};
use serde::Serialize;

#[derive(Serialize)]
#[serde(tag = "result", rename_all = "snake_case")]
pub enum ExecutionControlReply {
    Requested {
        revision: u32,
    },
    Reviewed {
        #[serde(flatten)]
        status: ExecutionStatus,
        submitted_revision: u32,
        plan_state: PlanState,
        manual_changes: Vec<String>,
        approval_comments: Vec<String>,
        document: Box<crate::session::planning::PlanDocument>,
        approved_for_close: bool,
    },
}

impl ExecutionControlReply {
    pub fn submission(&self) -> Option<(u32, bool)> {
        match self {
            Self::Reviewed {
                submitted_revision,
                approved_for_close,
                ..
            } => Some((*submitted_revision, *approved_for_close)),
            _ => None,
        }
    }

    /// Get the revision acknowledged by this operation.
    pub fn revision(&self) -> u32 {
        match self {
            Self::Requested { revision, .. } => *revision,
            Self::Reviewed { status, .. } => status.revision,
        }
    }
}

use std::{
    collections::BTreeMap,
    path::{Path, PathBuf},
    sync::Arc,
};

/// Explain the reduced progress evidence when no repository baseline exists.
pub(super) const CHECKPOINT_WARNING: &str =
    "Workspace-wide deviation detection is unavailable without a repository checkpoint.";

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
    operation: Box<ExecutionOperation>,
    exchange: ExecutionControlExchange,
    execution_digest: String,
    plan_digest: String,
    evidence: Option<ExecutionConformanceJob>,
}

/// Completed control evidence awaiting revision-checked session state application.
pub(crate) struct ExecutionControlEvidence {
    job: ExecutionControlJob,
    comparison: Option<ImplementationReview>,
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
    loaded_progress: SemanticProgress,
    plan: crate::session::planning::PlanRecord,
    nodes: Vec<ExchangeNode>,
    title: String,
    #[serde(default)]
    files: FileVersions,
    #[serde(skip)]
    baseline: Option<Arc<crate::session::checkpoints::CheckpointRecord>>,
    now_ms: i64,
}

/// Apply a reviewed amendment now or finish the requested phase at exchange close.
pub(crate) enum ExecutionControlStage {
    Amendment(Box<ExecutionControlReply>),
    FinishRequested(Box<PendingExecutionPhase>),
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
pub(super) struct PlanVerificationError(pub(super) String);

impl From<PlanVerificationError> for crate::error::HarnessError {
    fn from(error: PlanVerificationError) -> Self {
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
            revision: self.proposal.execution.revision,
        }
    }
}

/// Record versions of candidate files without storing their contents.
#[derive(Clone, Default, PartialEq, serde::Deserialize, serde::Serialize)]
pub(super) struct FileVersions(BTreeMap<String, Option<crate::history::objects::FileStamp>>);

impl FileVersions {
    fn read(
        initial: Option<&crate::session::checkpoints::CheckpointRecord>,
        workspace: &Path,
        data_root: &Path,
    ) -> Result<Self> {
        let Some(initial) = initial else {
            return Ok(Self::default());
        };
        let paths = initial.worktree_paths_to_compare(workspace, data_root)?;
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
    execution_id: String,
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

struct ImplementationReview {
    files: FileVersions,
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
            return Err(PlanVerificationError(format!(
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
    async fn run(self) -> Result<ImplementationReview> {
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
                let files = FileVersions::read(initial.as_deref(), &workspace, &data_root)?;
                let comparison = ExecutionComparison::collect(
                    &design,
                    initial.as_deref(),
                    &objects,
                    &workspace,
                    files.0.keys().cloned().collect(),
                    |path| crate::session::planning::workspace_source(&workspace, path),
                )?;
                Ok(ImplementationReview { files, comparison })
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
            execution_id,
            design,
            workspace,
        } = self;
        let progress = tokio::task::spawn_blocking(move || {
            crate::session::planning::comparison::scan_progress(&design, &workspace)
        })
        .await
        .context("execution scan worker failed")
        .and_then(|result| result);
        ExecutionScanResult {
            permit,
            execution_id,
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
    fenced.scanned_sources.clear();
    fenced.scanned_draft_version = 0;
    Ok(forge_plan::digest_serialized(&fenced)?)
}

impl Session {
    /// Capture the resources and timestamp needed by an unlocked workspace scan.
    pub(super) fn prepare_workspace_capture(&self) -> WorkspaceCaptureJob {
        WorkspaceCaptureJob {
            workspace: PathBuf::from(&self.info.workspace),
            data_root: self.observer.data_root.clone(),
            objects: self.store.objects.clone(),
            repositories: self.runtime.repositories.clone(),
            session_id: self.info.id.clone(),
            captured_at_ms: self.clock.now_ms(),
        }
    }

    /// Borrow the execution record from this session's task.
    pub(super) fn execution_record<'task>(
        &self,
        task: &'task crate::session::tasks::Task,
    ) -> Result<Option<&'task PlanExecutionRecord>> {
        let crate::session::tasks::WorkflowSnapshot::Implement { execution } = &task.workflow
        else {
            return Ok(None);
        };
        crate::error::ensure!(
            execution.record.session_id == self.info.id,
            "execution belongs to another session"
        );
        Ok(Some(&execution.record))
    }

    /// Capture conformance inputs for a scan that runs outside session state ownership.
    pub(super) fn prepare_execution_conformance(
        &self,
        execution: &PlanExecutionRecord,
        design: crate::session::planning::DeclarationDesign,
    ) -> Result<ExecutionConformanceJob> {
        let initial = self.execution_baseline(execution)?.cloned();
        Ok(ExecutionConformanceJob {
            analysis: self.observer.plan_file.analysis.clone(),
            design,
            initial,
            workspace: PathBuf::from(&self.info.workspace),
            data_root: self.observer.data_root.clone(),
            objects: self.store.objects.clone(),
        })
    }

    /// Capture the accepted design and task permit for a periodic progress scan.
    pub(super) fn prepare_execution_scan(&self, execution_id: &str) -> Result<ExecutionScanJob> {
        let task = self
            .tasks
            .current()?
            .context("execution is missing")?;
        let execution = self
            .execution_record(&task)?
            .filter(|record| record.id == execution_id)
            .context("execution is missing")?;
        let document = self.observer.plan_file.read_submitted_document(
            &self.info.id,
            &execution.plan_id,
            execution.revision,
        )?;
        let design = document
            .design
            .context("execution requires a semantic design")?;
        Ok(ExecutionScanJob {
            permit: task.permit(),
            execution_id: execution.id.clone(),
            design,
            workspace: PathBuf::from(&self.info.workspace),
        })
    }

    /// Commit a completed scan only if its captured task permit is still current.
    pub(super) fn commit_execution_scan(
        &mut self,
        scope: &crate::session::provider::InvocationScope,
        result: ExecutionScanResult,
        hold: Option<ScanDiscard>,
    ) -> Result<Option<super::updates::PlanProgressUpdate>> {
        let ExecutionScanResult {
            permit,
            execution_id,
            progress,
        } = result;
        let current = self.tasks.current()?;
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
        let record = self
            .execution_record(&current)?
            .context("execution scan requires an execution task")?;
        crate::error::ensure!(
            record.id == execution_id,
            "scan does not belong to current execution"
        );
        // A periodic scan owns only progress, not the other fields captured before it ran.
        let mut execution = record.clone();
        execution.progress = progress?;
        if execution.baseline_checkpoint.is_none() {
            execution.progress.warning.push(CHECKPOINT_WARNING.into());
        }
        let update = super::updates::PlanProgressUpdate {
            execution_id,
            revision: execution.revision,
            progress: execution.progress.clone(),
        };
        if let Err(error) = self.tasks.apply(
            &mut self.store,
            &permit,
            crate::session::tasks::TaskEvent::ExecutionUpdated(Box::new(execution)),
            self.clock.now_ms(),
        ) {
            if !matches!(error.kind(), crate::error::HarnessError::StaleTaskError(_)) {
                return Err(error);
            }
            return Ok(None);
        }
        Ok(Some(update))
    }

    /// Capture the control authority and all inputs needed by its unlocked evidence job.
    pub(super) fn prepare_execution_control(
        &self,
        execution_id: &str,
        generation: u64,
        task_permit: &crate::session::tasks::TaskPermit,
        operation: ExecutionOperation,
        interaction: &Exchange,
        scope: &crate::session::provider::InvocationScope,
    ) -> Result<ExecutionControlJob> {
        let runtime = self.observer.session_cache.runtime()?;
        let (execution, plan) =
            self.validate_execution_plan(&runtime, execution_id, task_permit)?;
        crate::error::ensure!(
            execution.generation == generation && execution.state == PlanExecutionState::Active,
            "execution state changed: {}",
            serde_json::to_string(&execution.status_response())?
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
            let document = self.observer.plan_file.read_submitted_document(
                &self.info.id,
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
            Some(self.prepare_execution_conformance(execution, design)?)
        } else {
            None
        };
        Ok(ExecutionControlJob {
            execution_id: execution_id.to_owned(),
            generation,
            permit: task_permit.clone(),
            operation: Box::new(operation),
            exchange: ExecutionControlExchange::capture(interaction, scope),
            execution_digest: control_fence_digest(execution)?,
            plan_digest: forge_plan::digest_serialized(plan)?,
            evidence,
        })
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
        let runtime = self.observer.session_cache.runtime()?;
        let (current, current_plan) =
            self.validate_execution_plan(&runtime, execution_id, task_permit)?;
        crate::error::ensure!(
            control_fence_digest(current)? == execution_digest
                && forge_plan::digest_serialized(current_plan)? == plan_digest,
            "execution or accepted plan changed during control validation"
        );
        crate::error::ensure!(
            current.generation == generation && current.state == PlanExecutionState::Active,
            "execution state changed: {}",
            serde_json::to_string(&current.status_response())?
        );
        crate::error::ensure!(
            !self.turn_cancellation.is_requested(),
            "execution interrupted"
        );
        let now_ms = self.clock.now_ms();
        let mut proposal = ExecutionControlProposal {
            request_id: uuid::Uuid::new_v4().to_string(),
            execution_id: execution_id.to_owned(),
            permit,
            exchange,
            execution_digest,
            plan_digest,
            execution: current.clone(),
            loaded_progress: current.progress.clone(),
            plan: current_plan.clone(),
            nodes: Vec::new(),
            title: match &*operation {
                ExecutionOperation::Submit { .. } => "Plan revision awaiting review",
                ExecutionOperation::Complete { .. } => "Plan complete",
            }.into(),
            files: FileVersions::default(),
            baseline,
            now_ms,
        };
        drop(runtime);
        let execution = &mut proposal.execution;
        let plan = &mut proposal.plan;
        plan.updated_at_ms = now_ms;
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
                let previous = self.observer.plan_file.read_submitted_document(
                    &self.info.id,
                    &plan.id,
                    execution.revision,
                )?;
                crate::error::ensure!(
                    *baseline == previous,
                    "amendment base differs from the accepted revision. Preserve the draft and reconcile it before submitting"
                );
                let current = self
                    .observer.plan_file
                    .read_working_document(&self.info.id, &plan.id)?;
                plan.model_revision += 1;
                let deadline =
                    crate::session::planning::resolution_deadline::ResolutionDeadline::new(
                        resolution_remaining,
                    );
                let (document, _, digest) = deadline.scope(|| {
                    self.observer.plan_file.submit_execution_revision_if_unchanged(
                        &self.info.id,
                        &plan.id,
                        plan.model_revision,
                        &current,
                        *document,
                    )
                })?;
                plan.review_digest = Some(digest);
                plan.document_version = document.version;
                plan.submitted_version = Some(document.version);
                let delta = crate::session::planning::revision::DeclarationDelta::between(
                    Some(&previous),
                    document
                        .design
                        .as_ref()
                        .context("accepted execution plan has no declaration design")?,
                )?;
                let artifact = crate::session::ArtifactChange {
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
                };
                plan.state = PlanState::AwaitingReview;
                execution.pending_revision_reason = Some(reason);
                execution.resume_after_review = true;
                execution.state = PlanExecutionState::Active;
                execution.generation += 1;
                let amendment = self.commit_execution_amendment(
                    proposal, current_interaction, artifact, document,
                )?;
                Ok(ExecutionControlStage::Amendment(Box::new(amendment)))
            }
            ExecutionOperation::Complete { markdown } => {
                crate::error::ensure!(!markdown.trim().is_empty(), "implementation.md is empty");
                let evidence = comparison.context("missing completion evidence")?;
                proposal.files = evidence.files;
                let comparison = evidence.comparison;
                let progress = comparison.progress;
                if !progress.unverified.is_empty() {
                    let detail = progress.unverified.join("\n");
                    execution.findings = progress.unverified.clone();
                    execution.progress = progress;
                    self.tasks.apply(
                        &mut self.store,
                        &proposal.permit,
                        crate::session::tasks::TaskEvent::ExecutionUpdated(Box::new(proposal.execution)),
                        now_ms,
                    )?;
                    crate::error::bail!("Comparison unavailable. {detail}");
                }
                let report = ImplementationReportResult {
                    report: ImplementationReport::new(
                        execution,
                        markdown,
                        comparison.differences,
                        comparison.workspace_wide,
                    ),
                    digests: comparison.digests,
                };
                execution.progress = progress;
                execution.findings.clear();
                execution.completed_at_ms = Some(now_ms);
                execution.state = PlanExecutionState::Complete;
                execution.generation += 1;
                Ok(ExecutionControlStage::FinishRequested(Box::new(
                    PendingExecutionPhase { proposal: Box::new(proposal), report },
                )))
            }
        }
    }

    /// Check the requested result and prepare its report without changing task state.
    pub(super) fn validate_phase_report(
        &self,
        pending: &PendingExecutionPhase,
        interaction: &Exchange,
    ) -> Result<(
        crate::session::tasks::PreparedPhaseClose,
        crate::session::checks::CheckReservation,
    )> {
        let proposal = &pending.proposal;
        let workspace = Path::new(&self.info.workspace);
        let reservation = crate::session::checks::CheckReservation::acquire(
            &self.observer.data_root,
            workspace,
            crate::session::checks::CheckPurpose::Verify,
        )?;
        let current =
            FileVersions::read(proposal.baseline.as_deref(), workspace, &self.observer.data_root)?;
        if proposal.files != current {
            return Err(PlanVerificationError(proposal.files.changed_since(&current)).into());
        }
        let runtime = self.observer.session_cache.runtime()?;
        let (current, plan) =
            self.validate_execution_plan(&runtime, &proposal.execution_id, &proposal.permit)?;
        let invalid =
            || PlanVerificationError("The implementation changed before exchange close.".into());
        if plan.accepted_revision != Some(current.revision)
            || control_fence_digest(current)? != proposal.execution_digest
            || forge_plan::digest_serialized(plan)? != proposal.plan_digest
            || self.turn_cancellation.is_requested()
            || !interaction.turn.iter().any(|turn| {
                turn.provider().scope == proposal.exchange.scope
                    && crate::session::tasks::turn_completed_normally(turn)
            })
        {
            return Err(invalid().into());
        }
        let document =
            self.observer.plan_file
                .read_submitted_document(&self.info.id, &plan.id, current.revision)?;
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
                report,
            },
            reservation,
        ))
    }

    /// Commit the amendment and its review row under the captured execution permit.
    fn commit_execution_amendment(
        &mut self,
        proposal: ExecutionControlProposal,
        current_interaction: &mut Exchange,
        artifact: crate::session::ArtifactChange,
        document: crate::session::planning::PlanDocument,
    ) -> Result<ExecutionControlReply> {
        let ExecutionControlProposal {
            execution_id,
            permit,
            exchange,
            execution_digest,
            plan_digest,
            mut execution,
            loaded_progress,
            plan,
            now_ms,
            ..
        } = proposal;
        let runtime = self.observer.session_cache.runtime()?;
        let (current, current_plan) =
            self.validate_execution_plan(&runtime, &execution_id, &permit)?;
        crate::error::ensure!(
            exchange.still_current(current_interaction)
                && control_fence_digest(current)? == execution_digest
                && forge_plan::digest_serialized(current_plan)? == plan_digest,
            "execution control changed before commit"
        );
        // A scan that committed after this amendment was proposed owns the newer progress.
        if execution.progress == loaded_progress {
            execution.progress = current.progress.clone();
        }
        crate::error::ensure!(
            !self.turn_cancellation.is_requested(),
            "execution interrupted during validation"
        );
        crate::error::ensure!(
            current.state == PlanExecutionState::Active,
            "execution authority changed during control validation"
        );
        drop(runtime);
        let submitted_revision = plan.model_revision;
        let plan_state = plan.state;
        let manual_changes = plan.manual_changes.iter().map(ToString::to_string).collect();
        let (execution, approved_for_close) = current_interaction.commit_amendment(artifact, |record, change| {
            self.tasks.submit_execution_amendment(
                &mut self.store,
                &permit,
                crate::session::tasks::ExecutionAmendment {
                    record: execution,
                    plan,
                    exchange: record,
                    scope: &exchange.scope,
                    artifact: change,
                },
                now_ms,
            )
        })?;
        let review = execution.lifecycle.last().expect("committed amendment review");
        let (_, event) = crate::session::timeline::execution_event(&execution_id, review.clone())
            .expect("the amendment was anchored to the active exchange");
        current_interaction.append_plan_event(Arc::new(event));
        Ok(ExecutionControlReply::Reviewed {
            status: execution.status_response(),
            submitted_revision,
            plan_state,
            manual_changes,
            approval_comments: execution.approval_comments,
            document: Box::new(document),
            approved_for_close,
        })
    }

    /// Validate execution and accepted plan ownership against one published task revision.
    fn validate_execution_plan<'snapshot>(
        &self,
        runtime: &'snapshot crate::history::session_cache::RuntimeSnapshot,
        execution_id: &str,
        permit: &crate::session::tasks::TaskPermit,
    ) -> Result<(
        &'snapshot PlanExecutionRecord,
        &'snapshot crate::session::planning::PlanRecord,
    )> {
        permit.validate(runtime.active_task.as_ref())?;
        let task = runtime
            .active_task
            .as_ref()
            .context("execution has no active task")?;
        let execution = self
            .execution_record(task)?
            .context("the active task does not own an execution")?;
        crate::error::ensure!(
            execution.id == execution_id,
            "control belongs to another execution"
        );
        let plan = runtime
            .active_plan()
            .filter(|plan| plan.id == execution.plan_id)
            .context("execution plan is missing")?;
        Ok((execution, plan))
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
                .execution_checks(&self.info.id, execution.created_at_ms)?;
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

    /// Build the active execution's phase instructions and accepted design for the task section.
    pub(super) fn amendment_scope(
        &self,
        execution: &PlanExecutionRecord,
    ) -> Result<crate::session::planning::PlanAuthoringScope> {
        let baseline = self
            .execution_baseline(execution)?
            .map(|checkpoint| (checkpoint.as_ref().clone(), self.store.objects.clone()));
        crate::session::planning::PlanAuthoringScope::amendment(
            self.observer.plan_file.clone(),
            &self.info.id,
            &execution.plan_id,
            execution.revision,
            &execution.id,
            baseline,
            self.info.access.write_access,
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
                self.task_checkpoint
                    .as_ref()
                    .filter(|checkpoint| checkpoint.id == *id)
                    .context("implementation baseline is unavailable")
            })
            .transpose()
    }

    /// Build the standing task from the accepted revision.
    pub(super) fn execution_task_instructions(
        &self,
        runtime: &crate::history::session_cache::RuntimeSnapshot,
    ) -> Result<Option<crate::session::provider::TaskInstructions>> {
        let Some(crate::session::tasks::WorkflowSnapshot::Implement { execution }) =
            runtime.active_task.as_ref().map(|task| &task.workflow)
        else {
            return Ok(None);
        };
        let execution = &execution.record;
        let plan = runtime
            .active_plan()
            .filter(|plan| plan.id == execution.plan_id)
            .context("accepted plan record is missing")?;
        let accepted_revision = plan
            .accepted_revision
            .context("accepted plan revision is missing")?;
        let accepted = self.observer.plan_file.read_submitted_document(
            &self.info.id,
            &plan.id,
            accepted_revision,
        )?;
        if self.previous_workspace.is_some() {
            accepted
                .design
                .as_ref()
                .context("execution requires a semantic design")?
                .check_workspace(std::path::Path::new(&self.info.workspace))?;
        }
        Ok(Some(crate::session::provider::TaskInstructions::Execute(
            forge_provider_api::forge::ExecuteTask {
                execution_id: execution.id.clone(),
                plan_id: execution.plan_id.clone(),
                directory: self
                    .observer.plan_file
                    .authoring_directory(
                        &format!("{}/amendments/{}", self.info.id, accepted_revision),
                        &plan.id,
                    )
                    .display()
                    .to_string(),
                revision: execution.revision.into(),
                instructions: format!(
                    "{}\nWrite the editable Markdown execution report to {}. Describe what changed, important decisions, manual verification and limitations. Harness adds recorded checks and the plan deviations. End with a brief completion notice.",
                    execution.instructions(),
                    self.observer.plan_file
                        .report_directory(&self.info.id, &execution.id)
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
