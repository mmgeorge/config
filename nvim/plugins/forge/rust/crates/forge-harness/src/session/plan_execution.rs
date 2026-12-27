mod callbacks;
mod turn_plan;
pub(crate) use callbacks::PlanToolOperation;
pub(crate) use callbacks::PlanToolReply;
pub(crate) use callbacks::PlanToolRequest;
pub(crate) use callbacks::PlanToolSender;
pub(in crate::session) use turn_plan::{PromptTask, TurnPlan};

use super::Session;
use crate::error::{Context, Result};
use crate::plan::comparison::ExecutionComparison;
use crate::plan::implementation_report::{ImplementationReport, ReportStore};
use crate::plan::{PlanExecutionRecord, PlanExecutionState, PlanState, WorkspaceDesign};
use crate::session::checkpoints::GitCheckpoint;
use crate::session::{Exchange, ExchangeNode};

use std::{
    collections::BTreeMap,
    path::{Path, PathBuf},
    sync::Arc,
};

/// Validate that the invocation still owns the exchange and can change the plan.
#[derive(PartialEq)]
struct PlanToolScope {
    scope: crate::session::provider::InvocationScope,
    phase: crate::session::ExchangePhase,
    finalization_error: Option<String>,
}

impl PlanToolScope {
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

/// Immutable authority and workspace evidence for one plan tool request.
pub(crate) struct PlanToolJob {
    permit: crate::task::TaskPermit,
    operation: Box<PlanToolOperation>,
    exchange: PlanToolScope,
    execution_digest: String,
    plan_digest: String,
    evidence: Option<ExecutionConformanceJob>,
}

/// Carry the tool result and the inputs needed to validate it.
pub(crate) struct PlanToolEvidence {
    job: PlanToolJob,
    comparison: Option<ImplementationReview>,
    baseline: Option<Arc<crate::session::checkpoints::CheckpointRecord>>,
}

/// A proposed amendment or completion bound to the current execution.
pub(super) struct PlanToolProposal {
    permit: crate::task::TaskPermit,
    exchange: PlanToolScope,
    execution_digest: String,
    plan_digest: String,
    execution: PlanExecutionRecord,
    plan: crate::plan::PlanRecord,
    files: FileVersions,
    baseline: Option<Arc<crate::session::checkpoints::CheckpointRecord>>,
    now_ms: i64,
}

/// Apply a reviewed amendment now or finish the requested phase at exchange close.
pub(crate) enum PlanToolStage {
    Amendment(PlanToolReply),
    FinishRequested(Box<PendingExecutionPhase>),
}

/// Retain a validated phase transition until its native invocation has settled.
pub(crate) struct PendingExecutionPhase {
    proposal: Box<PlanToolProposal>,
    report: ImplementationReportResult,
}

/// Reject a completion whose captured inputs no longer describe the workspace.
#[derive(Debug, thiserror::Error)]
#[error("{0}")]
pub(crate) struct PlanVerificationError(pub(super) String);

impl PendingExecutionPhase {
    /// Get the task revision that requested implementation completion.
    pub(super) fn permit(&self) -> &crate::task::TaskPermit {
        &self.proposal.permit
    }

    /// Acknowledge intent without exposing the proposed successor phase.
    pub(super) fn acknowledgement(&self) -> PlanToolReply {
        PlanToolReply::Requested {
            revision: self.proposal.execution.revision,
        }
    }
}

/// Record versions of candidate files without storing their contents.
#[derive(Default, PartialEq)]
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

impl PlanToolJob {
    /// Collect phase evidence without holding a session state guard.
    pub(super) async fn run(mut self) -> Result<PlanToolEvidence> {
        let baseline = self.evidence.as_ref().and_then(|job| job.initial.clone());
        let comparison = match self.evidence.take() {
            Some(job) => Some(job.run().await?),
            None => None,
        };
        Ok(PlanToolEvidence {
            job: self,
            comparison,
            baseline,
        })
    }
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
            crate::workspace_lock::RepositoryAccess::Read,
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
    analysis: Arc<crate::plan::analysis::PlanAnalysisCache>,
    design: crate::plan::DeclarationDesign,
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
pub(super) struct ImplementationReportResult {
    report: ImplementationReport,
    digests: BTreeMap<String, String>,
}

/// Recheck every compared source and export dependency once at the commit boundary.
fn verify_sources(workspace: &Path, expected: &BTreeMap<String, String>) -> Result<()> {
    for (path, digest) in expected {
        let source = crate::plan::workspace_source(workspace, path)?;
        if crate::plan::comparison::digest(source.as_deref()) != *digest {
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
                    |path| crate::plan::workspace_source(&workspace, path),
                )?;
                Ok(ImplementationReview { files, comparison })
            })
        })
        .await?
    }
}

/// Capture the resources and timestamp needed by an unlocked workspace scan.
pub(super) fn prepare_workspace_capture(session: &Session) -> WorkspaceCaptureJob {
    WorkspaceCaptureJob {
        workspace: PathBuf::from(&session.info.workspace),
        data_root: session.view.data_root.clone(),
        objects: session.store.objects.clone(),
        repositories: session.runtime.repositories.clone(),
        session_id: session.info.id.clone(),
        captured_at_ms: session.clock.now_ms(),
    }
}

/// Borrow the execution record from this session's task.
pub(super) fn execution_record<'task>(
    session: &Session,
    task: &'task crate::task::Task,
) -> Result<Option<&'task PlanExecutionRecord>> {
    let crate::task::WorkflowSnapshot::Implement { execution } = &task.workflow else {
        return Ok(None);
    };
    crate::error::ensure!(
        execution.record.session_id == session.info.id,
        "execution belongs to another session"
    );
    Ok(Some(&execution.record))
}

/// Capture conformance inputs for a scan that runs outside session state ownership.
fn prepare_execution_conformance(
    session: &Session,
    execution: &PlanExecutionRecord,
    design: crate::plan::DeclarationDesign,
) -> Result<ExecutionConformanceJob> {
    let initial = execution_baseline(session, execution)?.cloned();
    Ok(ExecutionConformanceJob {
        analysis: session.view.plan_file.analysis.clone(),
        design,
        initial,
        workspace: PathBuf::from(&session.info.workspace),
        data_root: session.view.data_root.clone(),
        objects: session.store.objects.clone(),
    })
}

/// Capture the inputs for a plan tool before releasing the session lock.
pub(super) fn plan_tool_job(
    session: &Session,
    task_permit: &crate::task::TaskPermit,
    operation: PlanToolOperation,
    interaction: &Exchange,
    scope: &crate::session::provider::InvocationScope,
) -> Result<PlanToolJob> {
    let runtime = session.view.session_cache.runtime()?;
    let (execution, plan) = validate_execution_plan(session, &runtime, task_permit)?;
    crate::error::ensure!(
        !session.turn_cancellation.is_requested(),
        "execution interrupted"
    );
    let evidence = if matches!(&operation, PlanToolOperation::Complete { .. }) {
        execution.require_completion(plan.state)?;
        let document = session.view.plan_file.read_submitted_document(
            &session.info.id,
            &plan.id,
            execution.revision,
        )?;
        crate::error::ensure!(
            plan.matches_accepted(execution.revision, &document)?,
            "accepted plan revision changed outside the revision workflow"
        );
        let design = document.design;
        Some(prepare_execution_conformance(session, execution, design)?)
    } else {
        None
    };
    Ok(PlanToolJob {
        permit: task_permit.clone(),
        operation: Box::new(operation),
        exchange: PlanToolScope::capture(interaction, scope),
        execution_digest: forge_plan::digest_serialized(execution)?,
        plan_digest: forge_plan::digest_serialized(plan)?,
        evidence,
    })
}

pub(super) fn apply_plan_tool(
    session: &mut Session,
    evidence: PlanToolEvidence,
    current_interaction: &mut Exchange,
) -> Result<PlanToolStage> {
    let PlanToolEvidence {
        job,
        comparison,
        baseline,
    } = evidence;
    let PlanToolJob {
        permit,
        operation,
        exchange,
        execution_digest,
        plan_digest,
        ..
    } = job;
    crate::error::ensure!(
        exchange.still_current(current_interaction),
        "exchange changed while the plan tool was running"
    );
    let runtime = session.view.session_cache.runtime()?;
    let (current, current_plan) = validate_execution_plan(session, &runtime, &permit)?;
    crate::error::ensure!(
        forge_plan::digest_serialized(current)? == execution_digest
            && forge_plan::digest_serialized(current_plan)? == plan_digest,
        "execution or accepted plan changed while validating the plan tool request"
    );
    crate::error::ensure!(
        !session.turn_cancellation.is_requested(),
        "execution interrupted"
    );
    let now_ms = session.clock.now_ms();
    let mut proposal = PlanToolProposal {
        permit,
        exchange,
        execution_digest,
        plan_digest,
        execution: current.clone(),
        plan: current_plan.clone(),
        files: FileVersions::default(),
        baseline,
        now_ms,
    };
    drop(runtime);
    let execution = &mut proposal.execution;
    let plan = &mut proposal.plan;
    plan.updated_at_ms = now_ms;
    match *operation {
        PlanToolOperation::Submit {
            baseline,
            document,
            reason,
            resolution_remaining,
        } => {
            let previous = session.view.plan_file.read_submitted_document(
                &session.info.id,
                &plan.id,
                execution.revision,
            )?;
            execution.validate_amendment(plan.state, &reason, &baseline, &previous)?;
            let current = session
                .view
                .plan_file
                .read_working_document(&session.info.id, &plan.id)?;
            let revision = plan.model_revision + 1;
            let deadline =
                crate::plan::resolution_deadline::ResolutionDeadline::new(resolution_remaining);
            let mut submitted = deadline.scope(|| {
                session.view.plan_file.submit_execution_revision(
                    &session.info.id,
                    revision,
                    &current,
                    *document,
                )
            })?;
            let approval = super::plan_entry::replace_reviewed_revision(session,
                plan,
                &mut submitted,
                revision,
                &proposal.exchange.scope,
            )?;
            let delta = crate::plan::revision::DeclarationDelta::between(
                Some(&previous),
                &submitted.document.design,
            )?;
            let artifact = crate::session::ArtifactChange {
                id: format!(
                    "{}:artifact:{}",
                    current_interaction.id, plan.model_revision
                ),
                path: plan.working_path.clone(),
                diff_text: delta.files,
                declaration: crate::session::DeclarationRevision {
                    reason: Some(reason.clone()),
                    plan_id: plan.id.clone(),
                    revision: plan.model_revision,
                    document_diff: delta.document,
                    baseline_paths: delta.baseline_paths,
                },
                created_at_ms: now_ms,
                revision_request: true,
            };
            plan.state = PlanState::AwaitingReview;
            execution.submit_amendment(reason);
            let amendment = commit_execution_amendment(session,
                proposal,
                current_interaction,
                artifact,
                submitted.files,
                approval,
            )?;
            Ok(PlanToolStage::Amendment(amendment))
        }
        PlanToolOperation::Complete { markdown } => {
            crate::error::ensure!(!markdown.trim().is_empty(), "implementation.md is empty");
            let evidence = comparison.context("missing completion evidence")?;
            proposal.files = evidence.files;
            let comparison = evidence.comparison;
            if let Err(error) = execution.stage_completion(comparison.progress, now_ms) {
                session.tasks.apply(
                    &mut session.store,
                    &proposal.permit,
                    crate::task::TaskEvent::ExecutionUpdated(Box::new(proposal.execution)),
                    now_ms,
                )?;
                return Err(error.into());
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
            Ok(PlanToolStage::FinishRequested(Box::new(
                PendingExecutionPhase {
                    proposal: Box::new(proposal),
                    report,
                },
            )))
        }
    }
}

/// Check the requested result and prepare its report without changing task state.
pub(super) fn validate_phase_report(
    session: &Session,
    pending: &PendingExecutionPhase,
    interaction: &Exchange,
) -> Result<(
    crate::session::tasks::PreparedPhaseClose,
    crate::session::checks::CheckReservation,
)> {
    let proposal = &pending.proposal;
    let workspace = Path::new(&session.info.workspace);
    let reservation = crate::session::checks::CheckReservation::acquire(
        &session.view.data_root,
        workspace,
        crate::workspace_lock::RepositoryAccess::Read,
    )?;
    let current = FileVersions::read(
        proposal.baseline.as_deref(),
        workspace,
        &session.view.data_root,
    )?;
    if proposal.files != current {
        return Err(PlanVerificationError(proposal.files.changed_since(&current)).into());
    }
    let runtime = session.view.session_cache.runtime()?;
    let (current, plan) = validate_execution_plan(session, &runtime, &proposal.permit)?;
    let invalid =
        || PlanVerificationError("The implementation changed before exchange close.".into());
    if plan.accepted_revision != Some(current.revision)
        || forge_plan::digest_serialized(current)? != proposal.execution_digest
        || forge_plan::digest_serialized(plan)? != proposal.plan_digest
        || session.turn_cancellation.is_requested()
        || !interaction.turn.iter().any(|turn| {
            turn.provider().scope == proposal.exchange.scope
                && crate::session::tasks::turn_completed_normally(turn)
        })
    {
        return Err(invalid().into());
    }
    let document = session.view.plan_file.read_submitted_document(
        &session.info.id,
        &plan.id,
        current.revision,
    )?;
    if !plan.matches_accepted(current.revision, &document)? {
        return Err(invalid().into());
    }
    let ImplementationReportResult { report, digests } = &pending.report;
    verify_sources(workspace, digests)?;
    let mut execution = proposal.execution.clone();
    let report = prepare_implementation_report_node(session,
        &mut execution,
        &interaction.id,
        report.clone(),
    )?;
    Ok((
        crate::session::tasks::PreparedPhaseClose {
            permit: proposal.permit.clone(),
            scope: proposal.exchange.scope.clone(),
            execution,
            title: plan.title.clone(),
            report,
        },
        reservation,
    ))
}

/// Commit the amendment and its review row under the captured execution permit.
fn commit_execution_amendment(
    session: &mut Session,
    proposal: PlanToolProposal,
    current_interaction: &mut Exchange,
    artifact: crate::session::ArtifactChange,
    plan_files: crate::plan::PlanFileWrite,
    approval: Option<crate::task::SubmittedApproval>,
) -> Result<PlanToolReply> {
    let PlanToolProposal {
        permit,
        exchange,
        execution,
        plan,
        now_ms,
        ..
    } = proposal;
    // A Stop can arrive while the revision is validated.
    crate::error::ensure!(
        !session.turn_cancellation.is_requested(),
        "execution interrupted during validation"
    );
    let revision = plan.model_revision;
    let (execution, approved_for_close) =
        current_interaction.commit_amendment(artifact, |record, change| {
            session.tasks.submit_execution_amendment(
                &mut session.store,
                &permit,
                crate::session::tasks::ExecutionAmendment {
                    record: execution,
                    plan,
                    plan_files,
                    exchange: record,
                    scope: &exchange.scope,
                    artifact: change,
                    approval,
                },
                now_ms,
            )
        })?;
    let review = execution
        .lifecycle
        .last()
        .expect("committed amendment review");
    let (_, event) = crate::session::timeline::execution_event(&execution.id, review.clone())
        .expect("the amendment was anchored to the active exchange");
    current_interaction.append_plan_event(Arc::new(event));
    Ok(PlanToolReply::Submitted {
        revision,
        approved_for_close,
    })
}

/// Validate execution and accepted plan ownership against one published task revision.
fn validate_execution_plan<'snapshot>(
    session: &Session,
    runtime: &'snapshot crate::history::session_cache::RuntimeSnapshot,
    permit: &crate::task::TaskPermit,
) -> Result<(
    &'snapshot PlanExecutionRecord,
    &'snapshot crate::plan::PlanRecord,
)> {
    permit.validate(runtime.active_task.as_ref())?;
    let task = runtime
        .active_task
        .as_ref()
        .context("execution has no active task")?;
    let execution = execution_record(session, task)?
        .context("the active task does not own an execution")?;
    let plan = runtime
        .active_plan()
        .filter(|plan| plan.id == execution.plan_id)
        .context("execution plan is missing")?;
    Ok((execution, plan))
}

/// Validate and store captured content before staging its exchange reference.
fn prepare_implementation_report_node(
    session: &Session,
    execution: &mut PlanExecutionRecord,
    exchange_id: &str,
    mut report: ImplementationReport,
) -> Result<ExchangeNode> {
    crate::error::ensure!(
        execution.state != PlanExecutionState::Complete
            || !session.turn_cancellation.is_requested(),
        "execution interrupted while capturing implementation report"
    );
    let runs = crate::history::check::for_execution(&session.store, &session.info.id, execution.created_at_ms)?;
    for run in runs {
        for command in &run.commands {
            let label = command.context.label();
            report.review.checks.push(format!(
                "- `{label}` · {:?} (run `{}`)",
                command.state, run.id
            ));
        }
    }
    let reference = report.save(
        &session.store.objects,
        execution.state != PlanExecutionState::Complete,
    )?;
    execution.implementation_report = Some(reference.clone());
    Ok(ExchangeNode::ImplementationReport {
        id: format!("{exchange_id}:implementation-report"),
        reference,
        report: Some(std::sync::Arc::new(report)),
    })
}

/// Restrict plan edits to the amendment directory for the accepted revision.
pub(super) fn amendment_scope(
    session: &Session,
    execution: &PlanExecutionRecord,
) -> Result<crate::plan::PlanAuthoringScope> {
    let baseline = execution_baseline(session, execution)?
        .map(|checkpoint| (checkpoint.as_ref().clone(), session.store.objects.clone()));
    crate::plan::PlanAuthoringScope::amendment(
        session.view.plan_file.clone(),
        &session.info.id,
        &execution.plan_id,
        execution.revision,
        &execution.id,
        baseline,
        session.info.access.write_access,
    )
}

pub(super) fn execution_baseline<'session>(
    session: &'session Session,
    execution: &PlanExecutionRecord,
) -> Result<Option<&'session Arc<crate::session::checkpoints::CheckpointRecord>>> {
    execution
        .baseline_checkpoint
        .as_ref()
        .map(|id| {
            session.task_checkpoint
                .as_ref()
                .filter(|checkpoint| checkpoint.id == *id)
                .context("implementation baseline is unavailable")
        })
        .transpose()
}

/// Build the standing task from the accepted revision.
pub(super) fn execution_task(
    session: &Session,
    runtime: &crate::history::session_cache::RuntimeSnapshot,
) -> Result<Option<forge_provider_api::forge::ExecuteTask>> {
    let Some(crate::task::WorkflowSnapshot::Implement { execution }) =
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
    let accepted = session.view.plan_file.read_submitted_document(
        &session.info.id,
        &plan.id,
        accepted_revision,
    )?;
    if session.previous_workspace.is_some() {
        accepted
            .design
            .check_workspace(std::path::Path::new(&session.info.workspace))?;
    }
    Ok(Some(forge_provider_api::forge::ExecuteTask {
        execution_id: execution.id.clone(),
        plan_id: execution.plan_id.clone(),
        directory: session
            .view
            .plan_file
            .authoring_directory(
                &format!("{}/amendments/{}", session.info.id, accepted_revision),
                &plan.id,
            )
            .display()
            .to_string(),
        revision: execution.revision.into(),
        instructions: format!(
            "{}\nWrite the editable Markdown execution report to {}. Describe what changed, important decisions, manual verification and limitations. Harness adds recorded checks and the plan deviations. End with a brief completion notice.",
            execution.instructions(),
            session.view
                .plan_file
                .report_directory(&session.info.id, &execution.id)
                .join("implementation.md")
                .display()
        ),
        findings: execution.findings.clone(),
        approval_comments: execution.approval_comments.clone(),
        design: accepted.execution_json()?,
    }))
}
