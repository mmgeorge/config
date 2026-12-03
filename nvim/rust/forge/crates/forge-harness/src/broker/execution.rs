use super::HarnessBroker;
use crate::checkpoint::GitCheckpoint;
use crate::exchange::{Exchange, ExchangeNode};
use crate::goal::{GoalRecord, GoalState};
use crate::plan::execution::SemanticProgress;
use crate::plan::{PlanExecutionPromptKind, PlanExecutionRecord, PlanExecutionState, PlanState};
use anyhow::{Context, Result};
use serde_json::{Value, json};
use std::path::{Path, PathBuf};

/// Explain the reduced progress evidence when no repository baseline exists.
pub(super) const CHECKPOINT_WARNING: &str =
    "Workspace-wide deviation detection is unavailable without a repository checkpoint.";

/// Retain an exact completed tool owner alongside its inspectable verification projection.
#[derive(serde::Serialize)]
pub(super) struct VerificationToolEvidence {
    pub(super) id: String,
    /// Provider tool that produced this evidence. Harness check commands have no
    /// provider tool, so their results are cited by check command ID alone.
    #[serde(skip_serializing_if = "Option::is_none")]
    address: Option<crate::turn::ToolAddress>,
    title: String,
    state: &'static str,
    output_preview: String,
}

pub(super) struct ExecutionCapture {
    pub(super) permit: crate::task::TaskPermit,
    pub(super) record: PlanExecutionRecord,
}

/// Fence control against ownership/finalization changes, not streamed presentation updates.
#[derive(Clone, PartialEq, serde::Deserialize, serde::Serialize)]
struct ExecutionControlExchange {
    id: crate::provider::ExchangeId,
    phase: crate::exchange::ExchangePhase,
    turn: Option<(String, crate::provider::TurnAddress)>,
    finalization_error: Option<String>,
}

impl ExecutionControlExchange {
    fn capture(exchange: &Exchange) -> Self {
        Self {
            id: exchange.id.as_str().into(),
            phase: exchange.phase.clone(),
            turn: exchange
                .turn
                .last()
                .map(|turn| (turn.id().to_owned(), turn.provider().clone())),
            finalization_error: exchange.finalization_error.clone(),
        }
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
    capture: Option<WorkspaceCaptureJob>,
    evidence: Option<(
        super::checks::ExecutionCheckEvidenceJob,
        ExecutionConformanceJob,
    )>,
}

/// Completed control evidence awaiting revision-checked broker application.
pub(crate) struct ExecutionControlEvidence {
    job: ExecutionControlJob,
    checks_current: bool,
    progress: SemanticProgress,
    checkpoint: Option<crate::checkpoint::CheckpointRecord>,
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
    revised_manual: Vec<String>,
    title: String,
    phase_completion: bool,
    checkpoint: Option<crate::checkpoint::CheckpointRecord>,
    checks_current: bool,
    now_ms: i64,
}

/// The synchronous phase either completes or yields an owned report capture.
pub(super) enum ExecutionControlStage {
    Complete(Value),
    Pending(Box<PendingExecutionPhase>),
    Report(Box<ExecutionControlReportJob>),
}

/// Retain a validated phase transition until its native invocation has settled.
#[derive(Clone, serde::Deserialize, serde::Serialize)]
pub(super) struct PendingExecutionPhase {
    proposal: Box<ExecutionControlProposal>,
    report: Option<ImplementationReportResult>,
}

impl PendingExecutionPhase {
    pub(super) fn task_id(&self) -> &crate::task::TaskId {
        self.proposal.permit.task_id()
    }

    pub(super) fn request_id(&self) -> &str {
        &self.proposal.request_id
    }

    /// Acknowledge intent without exposing the proposed successor phase.
    pub(super) fn acknowledgement(&self) -> Value {
        json!({"result":"requested"})
    }
}

/// Capture the report independently while retaining its uncommitted proposal.
pub(crate) struct ExecutionControlReportJob {
    proposal: Box<ExecutionControlProposal>,
    report: ImplementationReportJob,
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
        let (checks_current, progress) = match self.evidence.take() {
            Some((checks, conformance)) => (checks.run().await?, conformance.run().await?),
            None => (false, SemanticProgress::default()),
        };
        let checkpoint = match self.capture.take() {
            Some(capture) => Some(capture.run().await?),
            None => None,
        };
        Ok(ExecutionControlEvidence {
            job: self,
            checks_current,
            progress,
            checkpoint,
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
    phase: crate::plan::PlanPhase,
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
    RevisionReview,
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
    design: crate::plan::DeclarationDesign,
    initial: Option<crate::checkpoint::CheckpointRecord>,
    capture: WorkspaceCaptureJob,
}

/// Own the immutable inputs needed to capture an implementation report.
pub(super) struct ImplementationReportJob {
    original: crate::plan::DeclarationDesign,
    initial: Option<crate::checkpoint::CheckpointRecord>,
    capture: WorkspaceCaptureJob,
    report: crate::plan::implementation_report::ImplementationReport,
}

/// Retain a captured report and the source digests needed at commit.
#[derive(Clone, serde::Deserialize, serde::Serialize)]
pub(super) struct ImplementationReportResult {
    report: crate::plan::implementation_report::ImplementationReport,
    digests: std::collections::BTreeMap<String, String>,
}

impl ImplementationReportJob {
    /// Capture the report and source identities without borrowing broker state.
    pub(super) async fn run(self) -> Result<ImplementationReportResult> {
        let Self {
            original,
            initial,
            capture,
            report,
        } = self;
        let workspace = capture.workspace.clone();
        let objects = capture.objects.clone();
        let current = if initial.is_some() {
            Some(capture.run().await?)
        } else {
            None
        };
        let (report, digests) = tokio::task::spawn_blocking(move || {
            report.capture(
                &original,
                initial.as_ref(),
                current.as_ref(),
                &objects,
                &workspace,
            )
        })
        .await??;
        Ok(ImplementationReportResult { report, digests })
    }
}

impl ExecutionConformanceJob {
    /// Compare the accepted design and captured workspace without borrowing broker state.
    pub(super) async fn run(self) -> Result<SemanticProgress> {
        let Self {
            design,
            initial,
            capture,
        } = self;
        let workspace = capture.workspace.clone();
        let objects = capture.objects.clone();
        let accepted_paths = design
            .baseline
            .keys()
            .chain(design.proposed_source.keys())
            .cloned()
            .collect::<std::collections::BTreeSet<_>>();
        let inspected_workspace = workspace.clone();
        let mut progress = tokio::task::spawn_blocking(move || {
            SemanticProgress::scan(&design, &inspected_workspace)
        })
        .await??;
        if let Some(initial) = initial {
            let current = capture.run().await?;
            for path in initial.changed_paths(&current)? {
                let path = path.as_str();
                if !forge_diff::syntax::DeclarationOverview::supports(path)
                    || accepted_paths.contains(path)
                {
                    continue;
                }
                let expected = initial.read(&objects, path)?;
                let source = crate::plan::workspace_source(&workspace, path)?;
                progress.source_digest.insert(
                    path.to_owned(),
                    source.as_deref().map_or_else(
                        || "absent".into(),
                        |text| crate::plan::digest(text.as_bytes()),
                    ),
                );
                let expected = expected.map(String::from_utf8).transpose()?;
                match (expected, source) {
                    (Some(expected), Some(source)) => {
                        let overview =
                            forge_diff::syntax::DeclarationOverview::extract(path, &expected)
                                .map_err(|error| anyhow::anyhow!("{error:?}"))?;
                        match crate::plan::conformance::inspect_in_workspace(
                            &workspace, path, &overview, &source,
                        ) {
                            Ok((differences, changes)) => {
                                progress.different.extend(
                                    differences
                                        .into_iter()
                                        .map(|item| format!("{path}: {item}")),
                                );
                                progress.declaration_changes.extend(changes);
                            }
                            Err(error) => progress.unverified.push(format!("{path}: {error:#}")),
                        }
                    }
                    (None, Some(source))
                        if forge_diff::syntax::ConfigurationFormat::for_path(path).is_none() =>
                    {
                        match crate::plan::conformance::inspect_in_workspace(
                            &workspace, path, "", &source,
                        ) {
                            Ok((differences, changes)) => {
                                progress.different.extend(
                                    differences
                                        .into_iter()
                                        .map(|item| format!("{path}: {item}")),
                                );
                                progress.declaration_changes.extend(changes);
                            }
                            Err(error) => progress.unverified.push(format!("{path}: {error:#}")),
                        }
                    }
                    (Some(_), None) => progress
                        .different
                        .push(format!("{path}: unplanned deletion")),
                    _ => progress
                        .warning
                        .push(format!("{path}: additional configuration artifact")),
                }
            }
        }
        Ok(progress)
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
        let progress = if execution.phase == crate::plan::PlanPhase::Verify {
            tokio::task::spawn_blocking(move || SemanticProgress::scan(&design, &workspace))
                .await
                .context("execution scan worker failed")
                .and_then(|result| result)
        } else {
            Ok(SemanticProgress::default())
        };
        ExecutionScanResult {
            permit,
            execution_id: execution.id,
            phase: execution.phase,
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
    let mut fenced = serde_json::to_value(execution)?;
    if let Some(record) = fenced.as_object_mut() {
        record.remove("progress");
    }
    Ok(crate::plan::digest(&serde_json::to_vec(&fenced)?))
}

impl HarnessBroker {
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
        let crate::task::WorkflowSnapshot::Execute { execution } = &task.workflow else {
            anyhow::bail!("execution admission requires Execute");
        };
        if execution.record.baseline_checkpoint.is_some() {
            return Ok(());
        }
        let baseline = self.prepare_workspace_capture().run().await?;
        self.store.save_checkpoint(&baseline)?;
        self.task_controller.apply(
            &mut self.store,
            &task.permit(),
            crate::task::TaskEvent::ExecutionBaselineCaptured(baseline.id),
            self.clock.now_ms(),
        )
    }

    /// Capture the execution record and its update permit from the same selected task revision.
    pub(super) fn capture_execution(&self) -> Result<Option<ExecutionCapture>> {
        let Some(task) = self.task_controller.current()? else {
            return Ok(None);
        };
        let permit = task.permit();
        let crate::task::WorkflowSnapshot::Execute { execution } = task.workflow.clone() else {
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
        design: &crate::plan::DeclarationDesign,
    ) -> Result<ExecutionConformanceJob> {
        let initial = execution
            .baseline_checkpoint
            .as_ref()
            .map(|id| {
                self.store
                    .load_checkpoint(id)?
                    .context("original execution checkpoint is missing")
            })
            .transpose()?;
        Ok(ExecutionConformanceJob {
            design: design.clone(),
            initial,
            capture: self.prepare_workspace_capture(),
        })
    }

    pub(super) fn verification_evidence(
        &self,
        execution_id: &str,
        interaction: &Exchange,
    ) -> Result<Vec<VerificationToolEvidence>> {
        let exchanges = self.store.list_exchange(&self.session.id)?;
        let execution = self
            .current_execution()?
            .filter(|execution| execution.id == execution_id)
            .context("execution evidence owner changed")?;
        let mut evidence = Vec::new();
        for exchange in exchanges
            .iter()
            .filter(|exchange| {
                exchange.id != interaction.id && exchange.created_at_ms >= execution.created_at_ms
            })
            .chain(std::iter::once(interaction))
        {
            for entry in &exchange.entry {
                let crate::exchange::ExchangeEntry::Commentary { commentary } = entry else {
                    continue;
                };
                for tools in &commentary.tool {
                    for tool in tools.store.iter().filter(|tool| {
                        matches!(
                            tool.state(),
                            crate::turn::ToolState::Completed | crate::turn::ToolState::Failed
                        )
                    }) {
                        let execution = tools
                            .store
                            .execution(&tool.id)
                            .context("verification tool has no original execution owner")?;
                        let address = crate::turn::ToolAddress {
                            turn: execution.address.clone(),
                            item_id: execution.item_id.clone(),
                        };
                        evidence.push(VerificationToolEvidence {
                            id: serde_json::to_string(&address)?,
                            address: Some(address),
                            title: tool.title.chars().take(240).collect(),
                            state: if tool.state() == crate::turn::ToolState::Failed {
                                "failed"
                            } else {
                                "completed"
                            },
                            output_preview: tool.output.chars().take(512).collect(),
                        });
                    }
                }
            }
        }
        // Verify tells the model to cite automated checks Harness already passed rather
        // than rerun them, so the passing run for this revision must be citable.
        for command in execution.passed_check_commands() {
            evidence.push(VerificationToolEvidence {
                id: command.id.clone(),
                address: None,
                title: format!("Harness check · {}", command.command),
                state: "completed",
                output_preview: "passed".into(),
            });
        }
        Ok(evidence)
    }

    pub(super) fn execution_status(
        status: &mut crate::session::state_machine::SessionPhase,
        execution: &PlanExecutionRecord,
    ) {
        crate::session::state_machine::ExecutionStatusSnapshot::from(execution).apply(status);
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
    ) -> Result<Option<Value>> {
        let ExecutionScanResult {
            permit,
            execution_id,
            phase,
            progress,
        } = result;
        let current = self.task_controller.current()?;
        let scan_ok = progress.is_ok();
        let discarded = |broker: &Self, cause: ScanDiscard, current: Option<&crate::task::Task>| {
            broker.trace.record_info(&broker.session.id, "execution.scan.discarded", &json!({
                "disposition": cause, "exchange_id":scope.exchange_id, "turn_id":scope.turn_id,
                "execution_id":execution_id, "task_id":permit.task_id(),
                "previous_revision":permit.revision(), "current_revision":current.map(|task| &task.revision),
                "previous_phase":phase, "current_phase":current.and_then(|task| match &task.workflow {
                    crate::task::WorkflowSnapshot::Execute { execution } => Some(execution.record.phase),
                    _ => None,
                }),
                "current_task_id":current.map(|task| &task.id), "success":scan_ok,
            }));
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
        let crate::task::WorkflowSnapshot::Execute { execution } = &current.workflow else {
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
        Ok(Some(
            json!({"execution_id":execution.id,"phase":execution.phase,"revision":execution.revision,"progress":execution.progress}),
        ))
    }

    /// Capture the control authority and all inputs needed by its unlocked evidence job.
    pub(super) fn prepare_execution_control(
        &self,
        execution_id: &str,
        generation: u64,
        task_permit: &crate::task::TaskPermit,
        operation: crate::plan::execution::ExecutionOperation,
        interaction: &Exchange,
    ) -> Result<ExecutionControlJob> {
        use crate::plan::execution::ExecutionOperation;
        task_permit.validate(self.task_controller.current()?.as_ref())?;
        let execution = self
            .store
            .load_plan_execution(execution_id)?
            .context("execution is missing")?;
        anyhow::ensure!(
            execution.generation == generation && execution.state == PlanExecutionState::Active,
            "execution state changed: {}",
            execution.response()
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
        let plan = self
            .store
            .load_plan(&execution.plan_id)?
            .context("execution plan is missing")?;
        let evidence = if matches!(&operation, ExecutionOperation::Phase(_))
            && matches!(
                execution.phase,
                crate::plan::PlanPhase::Verify | crate::plan::PlanPhase::Resolve
            ) {
            let document = self.plan_file.read_submitted_document(
                &self.session.id,
                &plan.id,
                execution.revision,
            )?;
            anyhow::ensure!(
                plan.accepted_revision == Some(execution.revision)
                    && plan.accepted_digest.as_deref()
                        == Some(crate::plan::digest(&serde_json::to_vec(&document)?).as_str()),
                "accepted plan revision changed outside the revision workflow"
            );
            let design = document
                .design
                .context("execution requires a semantic design")?;
            Some((
                self.prepare_execution_check_evidence(&execution, &design)?,
                self.prepare_execution_conformance(&execution, &design)?,
            ))
        } else {
            None
        };
        Ok(ExecutionControlJob {
            execution_id: execution_id.to_owned(),
            generation,
            permit: task_permit.clone(),
            capture: matches!(&operation, ExecutionOperation::Phase(_))
                .then(|| self.prepare_workspace_capture()),
            operation: Box::new(operation),
            exchange: ExecutionControlExchange::capture(interaction),
            execution_digest: control_fence_digest(&execution)?,
            plan_digest: crate::plan::digest(&serde_json::to_vec(&plan)?),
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
    ) -> Result<Value> {
        let evidence = self
            .prepare_execution_control(
                execution_id,
                generation,
                task_permit,
                operation,
                current_interaction,
            )?
            .run()
            .await?;
        match self.apply_execution_control(evidence, current_interaction)? {
            ExecutionControlStage::Complete(value) => Ok(value),
            ExecutionControlStage::Pending(pending) => {
                self.store.record_terminal_request(
                    &self.session.id,
                    pending.request_id(),
                    &pending,
                )?;
                let workspace = self.prepare_workspace_capture().run_reserved().await?;
                self.commit_execution_control(
                    *pending.proposal,
                    pending.report,
                    current_interaction,
                    Some(&workspace),
                )
            }
            ExecutionControlStage::Report(job) => {
                let captured = job.run().await?;
                if captured.proposal.phase_completion {
                    self.store.record_terminal_request(
                        &self.session.id,
                        &captured.proposal.request_id,
                        &captured.proposal,
                    )?;
                }
                let workspace = self.prepare_workspace_capture().run_reserved().await?;
                self.commit_execution_control(
                    *captured.proposal,
                    Some(captured.report),
                    current_interaction,
                    Some(&workspace),
                )
            }
        }
    }

    pub(super) fn apply_execution_control(
        &mut self,
        evidence: ExecutionControlEvidence,
        current_interaction: &mut Exchange,
    ) -> Result<ExecutionControlStage> {
        let ExecutionControlEvidence {
            job,
            checks_current,
            progress,
            checkpoint,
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
            ExecutionControlExchange::capture(current_interaction) == exchange,
            "exchange changed during execution control"
        );
        let captured_execution = self
            .store
            .load_plan_execution(execution_id)?
            .context("execution is missing")?;
        let captured_plan = self
            .store
            .load_plan(&captured_execution.plan_id)?
            .context("execution plan is missing")?;
        anyhow::ensure!(
            control_fence_digest(&captured_execution)? == execution_digest
                && crate::plan::digest(&serde_json::to_vec(&captured_plan)?) == plan_digest,
            "execution or accepted plan changed during control validation"
        );
        use crate::plan::execution::{ExecutionOperation, SemanticProgress};
        task_permit.validate(self.task_controller.current()?.as_ref())?;
        let mut proposed_interaction = current_interaction.clone();
        let interaction = &mut proposed_interaction;
        let mut execution = self
            .store
            .load_plan_execution(execution_id)?
            .context("execution is missing")?;
        let loaded_progress = execution.progress.clone();
        let mut revised_manual = Vec::new();
        let mut goal = self.active_goal()?;
        let mut plan = self
            .store
            .load_plan(&execution.plan_id)?
            .context("execution plan is missing")?;
        anyhow::ensure!(
            execution.generation == generation
                && execution.state == crate::plan::PlanExecutionState::Active
                && goal.state == GoalState::Active,
            "execution state changed: {}",
            execution.response()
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
        if matches!(
            operation.as_ref(),
            ExecutionOperation::Draft(_) | ExecutionOperation::Submit { .. }
        ) {
            anyhow::ensure!(
                execution.phase == crate::plan::PlanPhase::Resolve,
                "plan revisions are only allowed in Resolve"
            );
        }
        let now_ms = self.clock.now_ms();
        let title;
        let phase_completion = matches!(operation.as_ref(), ExecutionOperation::Phase(_));
        match *operation {
            ExecutionOperation::Inspect => {
                let mut response = execution.response();
                let evidence = self.verification_evidence(execution_id, interaction)?;
                response["verification_evidence"] =
                    serde_json::to_value(evidence.into_iter().rev().take(32).collect::<Vec<_>>())?;
                response["progress"] = serde_json::to_value(&execution.progress)?;
                response["verification_draft"] =
                    serde_json::to_value(&execution.verification_draft)?;
                return Ok(ExecutionControlStage::Complete(response));
            }
            ExecutionOperation::VerificationDraft(draft) => {
                anyhow::ensure!(
                    execution.phase == crate::plan::PlanPhase::Verify,
                    "plan:verification.md is editable only in Verify"
                );
                execution.verification_draft = Some(draft);
                // The active task owns the running execution record, and every read loads it
                // from there, so the draft commits through the task like any other execution
                // update. Writing only the execution table left the draft shadowed by the
                // task's copy: plan_edit reported it saved while plan_read, plan_status, and
                // plan_phase_done kept seeing the template.
                self.task_controller.apply(
                    &mut self.store,
                    task_permit,
                    crate::task::TaskEvent::ExecutionUpdated(Box::new(execution.clone())),
                    now_ms,
                )?;
                let mut response = execution.response();
                response["verification_draft"] =
                    serde_json::to_value(&execution.verification_draft)?;
                return Ok(ExecutionControlStage::Complete(response));
            }
            ExecutionOperation::Draft(mut document) => {
                let original = self
                    .plan_file
                    .read_working_document(&self.session.id, &plan.id)?;
                anyhow::ensure!(
                    original.version == plan.document_version,
                    "working plan changed before revision draft"
                );
                anyhow::ensure!(
                    document.plan_id == plan.id && document.version == plan.document_version + 1,
                    "execution revision draft is stale"
                );
                anyhow::ensure!(
                    matches!(plan.state, PlanState::Accepted | PlanState::Revising),
                    "revision is awaiting review"
                );
                if let Some(checkpoint_id) = &execution.baseline_checkpoint {
                    let checkpoint = self
                        .store
                        .load_checkpoint(checkpoint_id)?
                        .context("original execution checkpoint is missing")?;
                    let accepted = self.plan_file.read_submitted_document(
                        &self.session.id,
                        &plan.id,
                        execution.revision,
                    )?;
                    let accepted = accepted.design.context("accepted design is missing")?;
                    let design = document
                        .design
                        .as_mut()
                        .context("execution revision requires a semantic design")?;
                    let newly_captured = design
                        .baseline
                        .keys()
                        .filter(|path| !accepted.baseline.contains_key(*path))
                        .cloned()
                        .collect::<Vec<_>>();
                    for path in newly_captured {
                        if let Some(source) = checkpoint.read(&self.store.objects, &path)? {
                            let source = String::from_utf8(source)?;
                            let (file, calls) = design.capture_baseline(&path, &source)?;
                            design.baseline.insert(path.clone(), file);
                            if calls.is_empty() {
                                design.baseline_calls.remove(&path);
                            } else {
                                design.baseline_calls.insert(path, calls);
                            }
                        } else {
                            design.baseline.remove(&path);
                            design.baseline_calls.remove(&path);
                        }
                    }
                }
                self.plan_file.write_working_document_if_unchanged(
                    &self.session.id,
                    &plan.id,
                    &original,
                    &document,
                )?;
                plan.state = PlanState::Revising;
                plan.document_version = document.version;
                plan.updated_at_ms = now_ms;
                self.task_controller.apply_with_effects(
                    &mut self.store,
                    task_permit,
                    crate::task::TaskEvent::ExecutionUpdated(Box::new(execution.clone())),
                    crate::storage::TaskEffects {
                        plan: vec![plan.clone()],
                        ..Default::default()
                    },
                    now_ms,
                )?;
                return Ok(ExecutionControlStage::Complete(
                    json!({"result":"draft_saved","version":document.version,"document":document,"execution":execution.response()}),
                ));
            }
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
                    plan.state == PlanState::Revising && document.version == plan.document_version,
                    "revision submission is stale"
                );
                let previous = self.plan_file.read_submitted_document(
                    &self.session.id,
                    &plan.id,
                    execution.revision,
                )?;
                plan.model_revision += 1;
                let deadline =
                    crate::plan::resolution_deadline::ResolutionDeadline::new(resolution_remaining);
                let (document, _, digest) = deadline.scope(|| {
                    self.plan_file.submit_execution_revision_if_unchanged(
                        &self.session.id,
                        &plan.id,
                        plan.model_revision,
                        &baseline,
                        *document,
                    )
                })?;
                plan.review_digest = Some(digest.clone());
                plan.document_version = document.version;
                plan.submitted_version = Some(document.version);
                revised_manual = document
                    .design
                    .as_ref()
                    .context("execution revision design is missing")?
                    .document
                    .manual_checks
                    .clone();
                let delta = crate::plan::revision::DeclarationDelta::between(
                    Some(&previous),
                    document
                        .design
                        .as_ref()
                        .context("accepted execution plan has no declaration design")?,
                )?;
                interaction.node_list.push(ExchangeNode::ArtifactChange {
                    change: crate::exchange::ArtifactChange {
                        id: format!("{}:artifact:{}", interaction.id, plan.model_revision),
                        path: plan.working_path.clone(),
                        diff_text: delta.files,
                        declaration: Some(crate::exchange::DeclarationRevision {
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
            ExecutionOperation::Phase(mut request) => {
                execution.validate_phase_request(&request)?;
                anyhow::ensure!(
                    self.agent_coordinator.active_count() == 0,
                    "child execution must settle before completing a plan phase. Wait for or interrupt active children first"
                );
                anyhow::ensure!(
                    plan.state == PlanState::Accepted,
                    "submit and accept the draft revision before completing a phase"
                );
                let document = self.plan_file.read_submitted_document(
                    &self.session.id,
                    &plan.id,
                    execution.revision,
                )?;
                anyhow::ensure!(
                    plan.accepted_revision == Some(execution.revision)
                        && plan.accepted_digest.as_deref()
                            == Some(crate::plan::digest(&serde_json::to_vec(&document)?).as_str()),
                    "accepted plan revision changed outside the revision workflow"
                );
                let design = document
                    .design
                    .context("execution requires a semantic design")?;
                if execution.phase == crate::plan::PlanPhase::Verify {
                    let draft = execution.verification_draft.as_ref().context(
                        "Verify requires a report: fill in plan:verification.md with plan_edit before calling plan_phase_done",
                    )?;
                    let tools = self.verification_evidence(execution_id, interaction)?;
                    let report = crate::plan::verification_artifact::parse(
                        draft,
                        &design.document.manual_checks,
                        &tools
                            .iter()
                            .map(|tool| tool.id.as_str())
                            .collect::<Vec<_>>(),
                        Path::new(&self.session.workspace),
                    )?;
                    report.validate_checks(&design.document.manual_checks)?;
                    request.verification = Some(report);
                }
                let verifying = execution.phase == crate::plan::PlanPhase::Verify;
                let resolving = execution.phase == crate::plan::PlanPhase::Resolve;
                let mut progress = if verifying || resolving {
                    progress
                } else {
                    SemanticProgress::default()
                };
                for (path, digest) in &progress.source_digest {
                    let current =
                        crate::plan::workspace_source(Path::new(&self.session.workspace), path)?;
                    let current_digest = current.as_ref().map_or_else(
                        || "absent".into(),
                        |source| crate::plan::digest(source.as_bytes()),
                    );
                    anyhow::ensure!(
                        current_digest == *digest,
                        "{path}: workspace changed during validation. Retry phase completion."
                    );
                }
                let mut evidence_sources = std::collections::BTreeMap::new();
                if let Some(report) = &request.verification {
                    let tools = self.verification_evidence(execution_id, interaction)?;
                    for reference in report.cited() {
                        anyhow::ensure!(
                            tools.iter().any(|tool| tool.id == *reference),
                            "verification evidence {reference} is not a completed tool result or passed Harness check in this execution. Read plan:verification.md with plan_read and cite an ID from its Evidence section."
                        );
                        let tool = tools
                            .iter()
                            .find(|tool| tool.id == *reference)
                            .context("validated verification evidence disappeared")?;
                        if let Some(address) = &tool.address {
                            evidence_sources.insert(reference.clone(), address.clone());
                        }
                    }
                    let reused = execution.verification.iter().any(|earlier| {
                        earlier
                            .report
                            .cited()
                            .any(|reference| report.cited().any(|cited| cited == reference))
                    });
                    anyhow::ensure!(
                        !reused
                            || report
                                .reuse_reason
                                .as_ref()
                                .is_some_and(|reason| !reason.trim().is_empty()),
                        "explain why reused verification evidence remains applicable"
                    );
                }
                anyhow::ensure!(
                    !self.turn_cancellation.is_requested(),
                    "execution interrupted during validation"
                );
                if execution.baseline_checkpoint.is_none() {
                    progress.warning.push(CHECKPOINT_WARNING.into());
                }
                execution.progress = progress.clone();
                let summary = request.summary.clone();
                let verification = request.verification.clone();
                let declaration_findings = progress.findings();
                let declaration_changes = progress.declaration_changes.clone();
                let verifying = execution.phase == crate::plan::PlanPhase::Verify;
                if verifying && !checks_current {
                    execution.phase = crate::plan::PlanPhase::Resolve;
                    execution.findings = vec!["Automated check evidence no longer covers the current workspace, configuration, or execution contract. Resolve the changed inputs and run Check again before completing verification.".into()];
                    execution.findings.extend(progress.findings());
                    execution.progress = progress;
                    execution.verification_draft = None;
                    execution.generation += 1;
                } else {
                    let conforms = progress.conforms();
                    execution.finish_phase(request, progress, now_ms)?;
                    if resolving && checks_current && conforms {
                        execution.findings.clear();
                        if design.document.manual_checks.is_empty() {
                            execution.state = PlanExecutionState::Complete;
                            execution.completed_at_ms = Some(now_ms);
                        } else {
                            execution.phase = crate::plan::PlanPhase::Verify;
                        }
                    }
                }
                if verifying {
                    use crate::plan::execution::VerificationStatus;
                    let outcome = match (execution.state, execution.phase) {
                        (PlanExecutionState::Blocked, _) => VerificationStatus::Blocked,
                        (_, crate::plan::PlanPhase::Resolve) => VerificationStatus::Failed,
                        _ => VerificationStatus::Passed,
                    };
                    interaction
                        .node_list
                        .push(ExchangeNode::VerificationResult {
                            id: format!("{}:verification:{}", interaction.id, execution.generation),
                            result: Box::new(crate::exchange::VerificationResult {
                                status: outcome,
                                phase_summary: Some(summary),
                                findings: execution.findings.clone(),
                                report: verification,
                                declaration_findings,
                                declaration_changes,
                                evidence_sources,
                            }),
                        });
                }
                goal.state = match execution.state {
                    PlanExecutionState::Complete => GoalState::Complete,
                    PlanExecutionState::Blocked => GoalState::Blocked,
                    _ => GoalState::Active,
                };
                title = match (execution.state, execution.phase) {
                    (PlanExecutionState::Complete, _) => "Plan complete",
                    (PlanExecutionState::Blocked, _) => "Plan verification blocked",
                    (_, crate::plan::PlanPhase::Verify) => "Plan verification ready",
                    (_, crate::plan::PlanPhase::Resolve) => "Plan resolution ready",
                    _ => "Plan implementation",
                };
            }
        }
        plan.updated_at_ms = now_ms;
        let report = if phase_completion
            && matches!(
                execution.state,
                PlanExecutionState::Complete | PlanExecutionState::Blocked
            ) {
            Some(self.prepare_implementation_report(&execution)?)
        } else {
            None
        };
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
            nodes: proposed_interaction
                .node_list
                .into_iter()
                .skip(current_interaction.node_list.len())
                .collect(),
            revised_manual,
            title: title.into(),
            phase_completion,
            checkpoint,
            checks_current,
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
            None => Ok(ExecutionControlStage::Complete(
                self.commit_execution_control(proposal, None, current_interaction, None)?,
            )),
        }
    }

    /// Retain a report-backed phase request without publishing its proposed outcome.
    pub(super) fn defer_execution_control_report(
        &self,
        captured: ExecutionControlReport,
    ) -> PendingExecutionPhase {
        PendingExecutionPhase {
            proposal: captured.proposal,
            report: Some(captured.report),
        }
    }

    /// Commit a pending request only across the matching normal native completion boundary.
    pub(super) fn settle_execution_phase(
        &mut self,
        mut pending: PendingExecutionPhase,
        workspace: &ReservedWorkspace,
        interaction: &mut Exchange,
    ) -> Result<Value> {
        if let Some(crate::storage::TerminalDisposition::Committed { result }) = self
            .store
            .terminal_disposition(&self.session.id, pending.request_id())?
        {
            self.reconcile_phase_continuation(&pending, interaction)?;
            return Ok(result);
        }
        anyhow::ensure!(
            crate::task::latest_turn_completed_normally(interaction)
                && !self.requires_explicit_continuation(interaction)?,
            "phase request cannot advance a stopped or non-normal turn"
        );
        anyhow::ensure!(
            pending.proposal.exchange.id.as_str() == interaction.id
                && pending.proposal.exchange.turn
                    == ExecutionControlExchange::capture(interaction).turn,
            "phase request belongs to another exchange"
        );
        let checkpoint = pending
            .proposal
            .checkpoint
            .as_ref()
            .context("phase request has no workspace evidence")?;
        if !checkpoint.changed_paths(workspace.checkpoint())?.is_empty() {
            let reason = "workspace changed after phase completion was requested; request a fresh validation";
            self.store
                .reject_terminal_request(&self.session.id, pending.request_id(), reason)?;
            anyhow::bail!(reason);
        }
        // Collection changes the exchange phase, but not the captured task and
        // accepted-plan fences checked by commit_execution_control.
        pending.proposal.exchange = ExecutionControlExchange::capture(interaction);
        pending.proposal.now_ms = self.clock.now_ms();
        let result = self.commit_execution_control(
            (*pending.proposal).clone(),
            pending.report.clone(),
            interaction,
            Some(workspace),
        )?;
        self.reconcile_phase_continuation(&pending, interaction)?;
        Ok(result)
    }

    /// A committed transition may have lost its reservation acknowledgement. The turn journal
    /// makes this repair idempotent and the task identity keeps it off replacement tasks.
    fn reconcile_phase_continuation(
        &mut self,
        pending: &PendingExecutionPhase,
        interaction: &Exchange,
    ) -> Result<()> {
        if self
            .task_controller
            .current()?
            .is_some_and(|task| task.id == *pending.proposal.permit.task_id())
        {
            self.reserve_execution_continuation(crate::task::TaskTurnId {
                exchange_ordinal: interaction.ordinal,
                turn_ordinal: interaction.turn.len(),
            })?;
        }
        Ok(())
    }

    /// Commit a completed report only if the captured control authority is still current.
    pub(super) fn commit_execution_control_report(
        &mut self,
        captured: ExecutionControlReport,
        current_interaction: &mut Exchange,
    ) -> Result<Value> {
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
        workspace: Option<&ReservedWorkspace>,
    ) -> Result<Value> {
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
            revised_manual,
            title,
            phase_completion,
            checkpoint,
            checks_current,
            now_ms,
        } = proposal;
        permit.validate(self.task_controller.current()?.as_ref())?;
        let current = self
            .store
            .load_plan_execution(&execution_id)?
            .context("execution is missing")?;
        let current_plan = self
            .store
            .load_plan(&current.plan_id)?
            .context("execution plan is missing")?;
        anyhow::ensure!(
            ExecutionControlExchange::capture(current_interaction) == exchange
                && control_fence_digest(&current)? == execution_digest
                && crate::plan::digest(&serde_json::to_vec(&current_plan)?) == plan_digest,
            "execution control changed before commit"
        );
        // A scan that committed after this control was proposed owns the newer progress unless
        // the control computed progress of its own.
        if execution.progress == loaded_progress {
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
            let workspace =
                workspace.context("phase completion requires reserved workspace evidence")?;
            let checkpoint = checkpoint
                .as_ref()
                .context("phase completion has no workspace evidence")?;
            anyhow::ensure!(
                checkpoint.changed_paths(workspace.checkpoint())?.is_empty(),
                "workspace changed after phase validation; request a fresh validation"
            );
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
                        == Some(crate::plan::digest(&serde_json::to_vec(&document)?).as_str()),
                "accepted plan revision changed during control validation"
            );
            if checks_current {
                let design = document
                    .design
                    .as_ref()
                    .context("execution requires a semantic design")?;
                anyhow::ensure!(
                    !matches!(
                        self.prepare_execution_check_evidence(&current, design)?,
                        super::checks::ExecutionCheckEvidenceJob::Invalid
                    ),
                    "check configuration changed during control validation"
                );
            }
            for (path, expected) in &execution.progress.source_digest {
                let source =
                    crate::plan::workspace_source(Path::new(&self.session.workspace), path)?;
                let actual = source.as_ref().map_or_else(
                    || "absent".into(),
                    |text| crate::plan::digest(text.as_bytes()),
                );
                anyhow::ensure!(
                    actual == *expected,
                    "{path}: workspace changed during validation. Retry phase completion."
                );
            }
        }
        // Apply only this control's additions to the latest exchange; stream events
        // observed while evidence was collected remain owned by the foreground.
        let mut interaction = current_interaction.clone();
        interaction.node_list.extend(nodes);
        if let Some(report) = report {
            self.commit_implementation_report(&mut execution, &mut interaction, report)?;
        }
        let settled = self.task_controller.settle_execution(
            &mut self.store,
            &permit,
            crate::task::ExecutionSettlement {
                record: execution,
                plan,
                exchange: interaction,
                kind: if phase_completion {
                    crate::task::ExecutionSettlementKind::PhaseFinished
                } else {
                    crate::task::ExecutionSettlementKind::RevisionSubmitted {
                        manual_verification: revised_manual,
                    }
                },
                title,
                terminal_request: phase_completion.then(|| request_id.clone()),
            },
            now_ms,
        )?;
        execution = settled.record;
        let interaction = settled.exchange;
        *current_interaction = interaction;
        if phase_completion {
            let task = self.task_controller.current()?;
            self.trace.record_info(&self.session.id, "execution.phase_committed", &json!({
                "operation":"plan_phase_done", "request_id":request_id, "task_id":permit.task_id(),
                "exchange_id":current_interaction.id, "execution_id":execution.id,
                "previous_revision":permit.revision(), "current_revision":task.as_ref().map(|t| &t.revision),
                "previous_phase":current.phase, "current_phase":execution.phase, "state":execution.state,
                "generation":execution.generation,
            }));
        }
        if !phase_completion && execution.state == crate::plan::PlanExecutionState::Active {
            return self.revision_review_response(&execution_id);
        }
        let mut response = execution.response();
        response["result"] = json!("transitioned");
        response["instructions"] = if phase_completion {
            json!(
                "End this turn now, without starting the next phase. Forge starts the next phase in a separate exchange with its own instructions."
            )
        } else {
            json!(execution.instructions())
        };
        Ok(response)
    }

    /// Capture immutable report inputs without retaining an execution borrow.
    pub(super) fn prepare_implementation_report(
        &self,
        execution: &PlanExecutionRecord,
    ) -> Result<ImplementationReportJob> {
        let original = self
            .plan_file
            .read_submitted_document(
                &self.session.id,
                &execution.plan_id,
                execution.original_revision,
            )?
            .design
            .context("original accepted design is missing")?;
        let initial = execution
            .baseline_checkpoint
            .as_ref()
            .map(|id| self.store.load_checkpoint(id))
            .transpose()?
            .flatten();
        Ok(ImplementationReportJob {
            original,
            initial,
            capture: self.prepare_workspace_capture(),
            report: crate::plan::implementation_report::ImplementationReport::new(execution),
        })
    }

    /// Validate a captured report against current sources before committing its reference.
    pub(super) fn commit_implementation_report(
        &mut self,
        execution: &mut PlanExecutionRecord,
        interaction: &mut Exchange,
        captured: ImplementationReportResult,
    ) -> Result<()> {
        let ImplementationReportResult { report, digests } = captured;
        for (path, digest) in &digests {
            let source = crate::plan::workspace_source(Path::new(&self.session.workspace), path)?;
            let actual = source.as_deref().map_or_else(
                || "absent".into(),
                |source| crate::plan::digest(source.as_bytes()),
            );
            anyhow::ensure!(
                &actual == digest,
                "{path}: workspace changed while capturing implementation report; retry phase completion"
            );
            if execution.state == PlanExecutionState::Complete
                && let Some(verified) = execution.progress.source_digest.get(path)
            {
                anyhow::ensure!(
                    verified == digest,
                    "{path}: implementation report differs from verification source; retry phase completion"
                );
            }
        }
        anyhow::ensure!(
            execution.state != PlanExecutionState::Complete
                || !self.turn_cancellation.is_requested(),
            "execution interrupted while capturing implementation report"
        );
        let reference = report.save(
            &self.store.objects,
            execution.state != PlanExecutionState::Complete,
        )?;
        execution.implementation_report = Some(reference.clone());
        let id = format!("{}:implementation-report", interaction.id);
        interaction.node_list.retain(|node| node.id() != id);
        interaction
            .node_list
            .push(ExchangeNode::ImplementationReport {
                id,
                reference,
                report: Some(std::sync::Arc::new(report)),
            });
        Ok(())
    }

    pub(super) fn revision_review_response(&self, execution_id: &str) -> Result<Value> {
        let execution = self
            .store
            .load_plan_execution(execution_id)?
            .context("review execution is missing")?;
        let plan = self
            .store
            .load_plan(&execution.plan_id)?
            .context("review plan is missing")?;
        let mut response = execution.response();
        response["result"] = json!("reviewed");
        response["plan_state"] = serde_json::to_value(plan.state)?;
        response["manual_changes"] = serde_json::to_value(
            plan.manual_changes
                .iter()
                .map(ToString::to_string)
                .collect::<Vec<_>>(),
        )?;
        response["approval_comments"] = serde_json::to_value(&execution.approval_comments)?;
        response["document"] = serde_json::to_value(
            self.plan_file
                .read_working_document(&self.session.id, &plan.id)?,
        )?;
        Ok(response)
    }

    /// Build the input that starts, continues, or resumes the active execution.
    ///
    /// The phase instructions and accepted design travel in the `<task>` section, and review
    /// edits are reported only on the review decision turn, so the step names only its kind.
    pub(super) fn plan_goal_prompt(
        &self,
        _goal: &GoalRecord,
        kind: PlanExecutionPromptKind,
    ) -> Result<Option<forge_provider_api::forge::TurnInput>> {
        if self.current_execution()?.is_none() {
            return Ok(None);
        }
        Ok(Some(super::PlanPrompt::execution(kind)))
    }

    /// Build the active execution's phase instructions and accepted design for the task section.
    pub(super) fn execution_task_instructions(
        &self,
    ) -> Result<Option<crate::provider::TaskInstructions>> {
        let Some(execution) = self.current_execution()? else {
            return Ok(None);
        };
        let plan = self
            .store
            .load_plan(&execution.plan_id)?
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
                phase: format!("{:?}", execution.phase).to_lowercase(),
                revision: execution.revision.into(),
                phase_instructions: execution.instructions(),
                findings: execution.findings.clone(),
                approval_comments: execution.approval_comments.clone(),
                design: accepted.execution_json(execution.phase)?,
            },
        )))
    }
}
