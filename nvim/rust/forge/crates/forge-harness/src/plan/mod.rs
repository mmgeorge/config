use anyhow::{Context, Result};
pub use forge_plan::audit::{
    PlanAudit, PlanAuditPathDifference, PlanAuditTask, build_plan_audit, render_plan_audit,
};
pub use forge_plan::calls::{CallKind, FunctionBehavior, FunctionBody};
pub use forge_plan::design::{CapturedSourceChanged, PlanSourceDrift};
pub use forge_plan::design::{
    DeclarationDesign, DeclarationFile, DesignPatchRequest, ParsedDeclarations,
};
pub use forge_plan::design_artifact::{PlanArtifact, authored_text as design_artifact_text};
pub use forge_plan::design_document::DesignWalkthroughComment;
pub use forge_plan::design_document::PlanTestScope;
pub use forge_plan::design_tests::DesignTestChange;
pub use forge_plan::design_tests::DesignTestFile;
pub use forge_plan::design_tests::DesignTestSelection;
pub use forge_plan::design_tests::validate as validate_design_tests;
pub use forge_plan::deviation::{
    EffectivePlan, PlanDeviation, PlanDeviationDisposition, PlanDeviationKind,
    PlanDeviationRequest, build_effective_plan,
};
pub use forge_plan::document::*;
pub use forge_plan::edit::{
    PatchField, PlanEditRequest, PlanEditResult, PlanFieldPatch, PlanMutation, PlanMutationError,
    PlanResourceDelete, PlanResourceRename, PlanResourceSet, PlanSemanticRename, apply_plan_edit,
    apply_plan_mutation,
};
pub use forge_plan::graph::{PlanGraph, ResolvedPlanEntity};
pub use forge_plan::resolution::{
    PlanResolutionEvidence, PlanResolutionKind, PlanResolutionRecord, PlanTaskSummary,
    PlanTestSummary, build_plan_resolution,
};
pub use forge_plan::scheduler::{
    PlanScheduler, PlanTaskExecution, PlanTaskOutcome, PlanTaskReport, PlanTaskState,
    PlanTestResult, PlanTestStatus,
};
pub use forge_plan::validation::{
    PlanValidationError, PlanValidationPhase, PlanViolation, validate_plan_edit,
    validate_plan_render, validate_plan_submission,
};
pub use forge_plan::{
    DeclarationMismatch, ElicitationPurpose, ExchangeAnchor, ExchangeBoundary, ExchangePlanEvent,
    ExecutionRevision, ManualCheckResult, PlanAnnotation, PlanAnnotationInput,
    PlanAnnotationSubject, PlanEventContent, PlanLifecycleKind, PlanLifecycleRecord,
    PlanNavigationAnchor, PlanQuestion, PlanQuestionAnswer, PlanQuestionLedger, PlanQuestionOption,
    PlanQuestionResolution, PlanQuestionResolutionKind, PlanQuestionResponse, PlanQuestionSet,
    PlanQuestionWithdrawal, PlanReviewReferenceKind, PlanReviewTarget, PlanSection,
    ReviewDiffExcerpt, SubmissionWarnings, VerificationReport, VerificationStatus, calls,
    conformance, design, design_artifact, design_tests, digest, document, edit, references,
    resolution_deadline,
};
use serde::{Deserialize, Serialize};
pub(crate) use workspace_design::PlanWorkspace;
pub use workspace_design::{validate_workspace_references, workspace_source};

use forge_plan_review::review_annotation::AnnotationSession;
pub(crate) use forge_plan_review::{
    design_review, edit_trace, review_cache, review_files, revision,
};
pub(crate) use workspace_design::WorkspaceDesign;
mod workspace_design;
use std::fs;
use std::path::{Path, PathBuf};

use self::edit_trace::{PlanEditTrace, measure};
use crate::session::{ApprovalMode, continuation::ContinuationBudget};

pub(crate) mod analysis;
mod artifact_recovery;
mod authoring;
pub(crate) mod capture_store;
#[cfg(test)]
pub(crate) use authoring::capture_fixture_source;
pub(crate) use authoring::{PlanAuthoringScope, authoring_edit_label};
pub(crate) mod comparison;
pub(crate) mod implementation_report;
use crate::codec;
pub use forge_plan_review::{DefinitionLocation, WorkspaceDefinition};
use implementation_report::ReportStore;
mod entry;
mod question_answer;
pub(crate) mod submission_trace;
pub(crate) use question_answer::{
    PlanQuestionAnswerCommit, PlanQuestionAnswerError, PlanQuestionAnswerRequest, PlanQuestionOwner,
};
pub(crate) mod event;
mod prompt;
mod review_annotation;
pub(crate) mod review_delivery;
pub(crate) use review_cache::PlanReviewRevision;
mod review_feedback;
pub(crate) use review_annotation::resolve_annotations;
pub use review_annotation::{ReviewAnnotation, ReviewAnnotationAnchor};
pub(crate) use review_feedback::render as render_review_feedback;
pub(crate) use review_feedback::{
    prepare_annotations as prepare_review_annotations, prepare_body as prepare_review_body,
};
pub(crate) mod execution;
pub(crate) mod review_document;
pub(crate) mod review_source;
pub use execution::{
    PlanExecutionLifecycleEvent, PlanExecutionLifecycleRecord, PlanExecutionRecord,
    PlanExecutionState,
};
pub mod state_machine;
pub use forge_plan_review::{
    PlanNavigationIndex, RenderedPlan, render_plan, render_plan_at, render_plan_delta,
};
pub use prompt::{PlanExecutionPromptKind, PlanPrompt};
pub(crate) use prompt::{
    check_edits, removed_test_edits, resolved_questions, step as task_step, test_scope_edits,
    with_unplaced_comments,
};

pub use forge_plan::PlanState;
/// Represents one durable plan and the exact digest under review.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct PlanRecord {
    pub id: String,
    pub session_id: String,
    pub request: String,
    #[serde(default)]
    pub title: String,
    pub state: PlanState,
    pub working_path: String,
    #[serde(default)]
    pub document_version: u64,
    pub model_revision: u32,
    #[serde(default)]
    pub submitted_version: Option<u64>,
    #[serde(default)]
    pub accepted_revision: Option<u32>,
    pub user_revision: u32,
    #[serde(default)]
    /// Retains ordered edits the user applied with the review tools to the current model
    /// revision. Every prompt to the planner while they are pending reports them, and a later
    /// model revision retires the ones a prompt delivered.
    pub manual_changes: Vec<forge_provider_api::forge::PlanEdit>,
    /// Saved review comments that no prompt delivered and whose lines a later model revision no
    /// longer has. They stay pending, without a line, until a prompt to the planner carries them.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub unplaced_review_comments: Vec<String>,
    pub review_digest: Option<String>,
    pub accepted_digest: Option<String>,
    #[serde(default)]
    pub elicitation: Option<PlanElicitation>,
    /// Retain revision-scoped review evidence without creating a separate approval lifecycle.
    #[serde(default, alias = "acceptance")]
    pub review: Option<PlanReview>,
    #[serde(default)]
    pub question_ledger: PlanQuestionLedger,
    #[serde(default)]
    pub generation: PlanGeneration,
    #[serde(default)]
    pub validation_warning: Vec<PlanViolation>,
    pub created_at_ms: i64,
    pub updated_at_ms: i64,
}

/// Append review edits to a plan's manual change list, keeping check selections as the net
/// difference from the submitted revision.
///
/// Review tools send only the choices that change the visible selection, and both check
/// selection and test coverage scope are binary, so an earlier entry for the same id records the
/// submitted value's opposite. A later entry for that id with a different value therefore
/// restores the submitted choice, and both entries leave the list.
pub(crate) fn record_manual_changes(
    changes: &mut Vec<forge_provider_api::forge::PlanEdit>,
    edits: impl IntoIterator<Item = forge_provider_api::forge::PlanEdit>,
) {
    use forge_provider_api::forge::PlanEdit;
    for edit in edits {
        let earlier = changes.iter().position(|change| match (change, &edit) {
            (PlanEdit::SetCheck { id: earlier, .. }, PlanEdit::SetCheck { id, .. })
            | (PlanEdit::SetTestScope { id: earlier, .. }, PlanEdit::SetTestScope { id, .. }) => {
                earlier == id
            }
            _ => false,
        });
        match earlier {
            Some(index) if changes[index] == edit => {}
            Some(index) => {
                changes.remove(index);
            }
            None => changes.push(edit),
        }
    }
}

impl PlanRecord {
    /// Get retained user-review questions only while this plan is awaiting review.
    /// Answered questions remain available for reopening and an explicit execute/continue action.
    pub fn review_questions(&self) -> Option<&PlanElicitation> {
        if self.state != PlanState::AwaitingReview {
            return None;
        }
        self.review
            .as_ref()
            .map(|review| &review.elicitation)
            .filter(|questions| !questions.question_set.questions.is_empty())
    }
}

/// Tracks broker-owned planning retries and canonical document progress.
#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
pub struct PlanGeneration {
    #[serde(flatten)]
    pub budget: ContinuationBudget,
    pub canonical_revision: u32,
}

impl PlanGeneration {
    /// Count one completed response and allow continuation while its progress budget remains.
    pub fn observe(&mut self, canonical_progress: bool) -> bool {
        self.budget.observe(canonical_progress)
    }

    /// Reset the bounded continuation budget while retaining plan and question state.
    pub fn reset(&mut self) {
        self.budget.reset();
    }

    /// Start a new progress interval after the user resolves pending input.
    pub fn reset_no_progress(&mut self) {
        self.budget.reset_no_progress();
    }
}

pub use forge_plan::PlanElicitation;

/// Retain revision-scoped reviewer evidence and questions; presence is not a lifecycle state.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(from = "StoredPlanReview")]
pub struct PlanReview {
    pub review_digest: String,
    /// Identify the approval question without interpreting opaque set or question identities.
    approval_question_id: String,
    /// Inline feedback captured with the approved source snapshot.
    #[serde(default)]
    pub annotations: Vec<PlanAnnotationInput>,
    #[serde(default)]
    /// Retains the reviewer's optional acceptance note without changing the reviewed design.
    pub overall_comment: Option<String>,
    #[serde(default)]
    pub saved_source_digest: Option<String>,
    pub approval_mode_list: Vec<ApprovalMode>,
    /// Preserve execution configuration selected before review questions are answered.
    #[serde(default)]
    pub(crate) execution_request: Option<crate::task::command::ExecuteSelection>,
    pub elicitation: PlanElicitation,
}

impl PlanReview {
    /// Create review questions from the normalized execution approval modes.
    pub fn new(review_digest: String, approval_mode_list: &[ApprovalMode]) -> Result<Self> {
        anyhow::ensure!(
            !approval_mode_list.is_empty(),
            "the active provider exposes no execution mode"
        );
        let mut question_list = Vec::new();
        let identity = uuid::Uuid::new_v4();
        let approval_question_id = format!("review-execution-mode:{identity}");
        if !approval_mode_list.is_empty() {
            question_list.push(PlanQuestion {
                id: approval_question_id.clone(),
                header: "Tool approval".into(),
                question: "How should execution handle tool approval?".into(),
                options: approval_mode_list
                    .iter()
                    .copied()
                    .map(|mode| PlanQuestionOption {
                        recommended: false,
                        label: approval_mode_option_label(mode).into(),
                        description: approval_mode_option_description(mode).into(),
                    })
                    .collect(),
                allow_freeform: false,
            });
        }
        let question_set = PlanQuestionSet {
            id: format!("plan-review:{identity}"),
            questions: question_list,
        }
        .normalize_for(ElicitationPurpose::PlanReview)?;
        let mut elicitation = PlanElicitation::new(question_set);
        elicitation.require_review_confirmation();
        Ok(Self {
            review_digest,
            approval_question_id,
            annotations: Vec::new(),
            overall_comment: None,
            saved_source_digest: None,
            approval_mode_list: approval_mode_list.to_vec(),
            execution_request: None,
            elicitation,
        })
    }

    /// Resolve execution approval from the committed answers to this review question set.
    pub fn approval_mode(&self) -> Result<ApprovalMode> {
        if self.approval_mode_list.len() == 1 {
            return Ok(self.approval_mode_list[0]);
        }
        match selected_option(&self.elicitation, &self.approval_question_id)? {
            "ask" => Ok(ApprovalMode::Ask),
            "deny" => Ok(ApprovalMode::Deny),
            "allow" => Ok(ApprovalMode::Allow),
            option => anyhow::bail!("unsupported execution access choice {option:?}"),
        }
    }
}

/// Decode legacy review evidence while preserving its question identities and committed answers.
#[derive(Deserialize)]
struct StoredPlanReview {
    review_digest: String,
    #[serde(default = "legacy_approval_question_id")]
    approval_question_id: String,
    #[serde(default)]
    annotations: Vec<PlanAnnotationInput>,
    #[serde(default)]
    overall_comment: Option<String>,
    #[serde(default)]
    saved_source_digest: Option<String>,
    approval_mode_list: Vec<ApprovalMode>,
    #[serde(default)]
    execution_request: Option<crate::task::command::ExecuteSelection>,
    elicitation: PlanElicitation,
}

impl From<StoredPlanReview> for PlanReview {
    /// Normalize legacy approval data into review evidence without granting execution authority.
    fn from(stored: StoredPlanReview) -> Self {
        let StoredPlanReview {
            review_digest,
            approval_question_id,
            annotations,
            overall_comment,
            saved_source_digest,
            approval_mode_list,
            execution_request,
            mut elicitation,
        } = stored;
        elicitation.require_review_confirmation();
        Self {
            review_digest,
            approval_question_id,
            annotations,
            overall_comment,
            saved_source_digest,
            approval_mode_list,
            execution_request,
            elicitation,
        }
    }
}

/// Preserve the approval question identity used by existing stored review data.
fn legacy_approval_question_id() -> String {
    "acceptance-execution-mode".into()
}

fn selected_option<'a>(elicitation: &'a PlanElicitation, question_id: &str) -> Result<&'a str> {
    let answer = elicitation
        .answer
        .iter()
        .find(|answer| answer.question_id == question_id)
        .with_context(|| format!("review question {question_id:?} has no answer"))?;
    anyhow::ensure!(
        answer.source == crate::session::ResolutionSource::User,
        "review approval requires an explicit user decision"
    );
    match &answer.response {
        PlanQuestionResponse::Selected { option, .. } => Ok(option),
        PlanQuestionResponse::Other { .. } | PlanQuestionResponse::Skipped => {
            anyhow::bail!("review question {question_id:?} requires a selected option")
        }
    }
}

const fn approval_mode_option_label(mode: ApprovalMode) -> &'static str {
    match mode {
        ApprovalMode::Ask => "ask",
        ApprovalMode::Deny => "deny",
        ApprovalMode::Allow => "allow",
    }
}

const fn approval_mode_option_description(mode: ApprovalMode) -> &'static str {
    match mode {
        ApprovalMode::Ask => "Apply saved rules and ask for remaining requests.",
        ApprovalMode::Deny => "Reject requests that require approval.",
        ApprovalMode::Allow => "Approve remaining requests once, preserving explicit denies.",
    }
}

/// Describes one plan artifact for the Harness picker and winbar.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct ArtifactSummary {
    pub id: String,
    pub title: String,
    pub state: PlanState,
    pub working_path: String,
    pub created_at_ms: i64,
    pub updated_at_ms: i64,
}

impl From<&PlanRecord> for ArtifactSummary {
    fn from(plan: &PlanRecord) -> Self {
        Self {
            id: plan.id.clone(),
            title: plan.title.clone(),
            state: plan.state,
            working_path: plan.working_path.clone(),
            created_at_ms: plan.created_at_ms,
            updated_at_ms: plan.updated_at_ms,
        }
    }
}

/// Selects enabled checks and removed test declarations in one plan edit.
pub(crate) struct PlanCheckSelection<'selection> {
    pub invocations: Option<&'selection [forge_protocol::checks::Invocation]>,
    pub enabled: &'selection std::collections::BTreeMap<String, bool>,
    pub test_scopes: &'selection std::collections::BTreeMap<String, PlanTestScope>,
    pub removed_tests: &'selection [DesignTestSelection],
}

/// The working plan changed after it was captured for an update.
pub(crate) struct WorkingDocumentChanged;

impl std::fmt::Display for WorkingDocumentChanged {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter.write_str("plan document changed before write")
    }
}

impl std::fmt::Debug for WorkingDocumentChanged {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter.write_str("WorkingDocumentChanged")
    }
}

impl std::error::Error for WorkingDocumentChanged {}

/// Owns physical plan files and immutable revision history.
pub struct PlanFileStore {
    pub(crate) analysis: std::sync::Arc<analysis::PlanAnalysisCache>,
    review_cache: review_cache::ReviewCache,
    implementation_report_cache: std::sync::Mutex<
        std::collections::HashMap<
            String,
            std::sync::Arc<implementation_report::ImplementationReport>,
        >,
    >,
    objects: crate::storage::objects::ObjectStore,
    root: PathBuf,
    state_root: PathBuf,
    workspace: PathBuf,
}

/// Select the submission input the broker received from Harness.
pub(crate) enum PlanSubmissionSource {
    /// Load a snapshot sealed by the submission tool after validation.
    AuthoringSnapshot(String),
    /// Prepare a canonical document that did not pass through a sealed snapshot.
    Document(Box<PlanDocument>),
}

/// Retain a validated and rendered plan until its captured baseline can be committed.
pub(crate) struct PreparedPlanSubmission {
    session_id: String,
    plan_id: String,
    revision: u32,
    expected: PlanDocument,
    document: PlanDocument,
    rendered: RenderedPlan,
}

impl PreparedPlanSubmission {
    /// Get declaration warnings from the evidence used to prepare this review.
    pub(crate) fn warnings(&self) -> Vec<PlanViolation> {
        self.document
            .design
            .as_ref()
            .and_then(|design| design.parsed.as_ref())
            .and_then(|parsed| parsed.validation.as_ref())
            .map_or_else(
                Vec::new,
                forge_plan::declaration::DeclarationValidation::warnings,
            )
    }
}

/// Bind a dependent commit to the captured contents of one canonical working document.
pub(crate) struct WorkingDocumentGuard<'store> {
    files: &'store PlanFileStore,
    expected: &'store PlanDocument,
}

/// Permit artifact commits under an already validated working-document lock.
pub(crate) struct WorkingDocumentCommit<'store> {
    files: &'store PlanFileStore,
    session_id: &'store str,
    plan_id: &'store str,
}

impl WorkingDocumentCommit<'_> {
    pub(crate) fn matches(&self, plan: &PlanRecord) -> bool {
        plan.session_id == self.session_id && plan.id == self.plan_id
    }

    pub(crate) fn claim_artifacts(&self, plan: &PlanRecord) -> Result<bool> {
        anyhow::ensure!(
            self.matches(plan),
            "artifact commit changed its held document identity"
        );
        self.files.claim_plan_artifacts_locked(plan)
    }

    pub(crate) fn reconcile(&self, plan: &PlanRecord) -> Result<()> {
        anyhow::ensure!(
            self.matches(plan),
            "artifact commit changed its held document identity"
        );
        self.files.reconcile_artifact_locked(plan)
    }
}

impl WorkingDocumentGuard<'_> {
    /// Validate the complete document and exclude file writers until the dependent commit finishes.
    ///
    /// Task-dependent callers acquire their task mutation gate before entering this method.
    /// Artifact writes use the supplied permit without reentering the held file gate.
    pub(crate) fn commit<Output>(
        self,
        session_id: &str,
        commit: impl FnOnce(&WorkingDocumentCommit<'_>) -> Result<Output>,
    ) -> Result<Output> {
        let gate = self
            .files
            .working_document_gate(session_id, &self.expected.plan_id)?;
        let _guard = gate
            .lock()
            .map_err(|_| anyhow::anyhow!("plan mutation gate poisoned"))?;
        if self
            .files
            .read_working_document(session_id, &self.expected.plan_id)?
            != *self.expected
        {
            return Err(WorkingDocumentChanged.into());
        }
        commit(&WorkingDocumentCommit {
            files: self.files,
            session_id,
            plan_id: &self.expected.plan_id,
        })
    }
}

impl PlanFileStore {
    /// Get the data root that owns the plan's workspace preferences.
    pub(crate) fn settings_root(&self) -> &Path {
        &self.root
    }

    /// Bind a later dependent commit to this store and its captured document.
    pub(crate) fn guard_working_document<'store>(
        &'store self,
        expected: &'store PlanDocument,
    ) -> WorkingDocumentGuard<'store> {
        WorkingDocumentGuard {
            files: self,
            expected,
        }
    }

    /// Share one short mutation gate for every store instance targeting this plan directory.
    fn working_document_gate(
        &self,
        session_id: &str,
        plan_id: &str,
    ) -> Result<std::sync::Arc<std::sync::Mutex<()>>> {
        static GATES: std::sync::OnceLock<
            std::sync::Mutex<
                std::collections::HashMap<PathBuf, std::sync::Weak<std::sync::Mutex<()>>>,
            >,
        > = std::sync::OnceLock::new();
        let directory = self.plan_dir(session_id, plan_id);
        fs::create_dir_all(&directory)?;
        let key = fs::canonicalize(&directory)?;
        let mut gates = GATES
            .get_or_init(Default::default)
            .lock()
            .map_err(|_| anyhow::anyhow!("plan mutation gate registry poisoned"))?;
        if let Some(gate) = gates.get(&key).and_then(std::sync::Weak::upgrade) {
            return Ok(gate);
        }
        gates.retain(|_, gate| gate.strong_count() != 0);
        let gate = std::sync::Arc::new(std::sync::Mutex::new(()));
        gates.insert(key, std::sync::Arc::downgrade(&gate));
        Ok(gate)
    }

    /// Create a plan store that retains the current disposable-state version.
    pub fn new(root: impl Into<PathBuf>, workspace: impl Into<PathBuf>) -> Result<Self> {
        let root = root.into();
        let lease = crate::storage::state::StateLease::open(&root)?;
        let state_root = crate::storage::state::directory(&root);
        Self::with_state(root, workspace.into(), state_root, lease)
    }

    /// Use the disposable directory and lease selected by a validated history store.
    pub(crate) fn with_state(
        root: PathBuf,
        workspace: PathBuf,
        state_root: PathBuf,
        lease: crate::storage::state::StateLease,
    ) -> Result<Self> {
        let root = dunce::canonicalize(root)?;
        Ok(Self {
            analysis: Default::default(),
            objects: crate::storage::objects::ObjectStore::with_lease(lease)?,
            root,
            state_root: dunce::canonicalize(state_root)?,
            workspace,
            implementation_report_cache: Default::default(),
            review_cache: Default::default(),
        })
    }

    /// Share immutable report contents without copying them into durable exchanges.
    pub(crate) fn implementation_report(
        &self,
        reference: &implementation_report::ImplementationReportRef,
    ) -> Result<std::sync::Arc<implementation_report::ImplementationReport>> {
        let mut cache = self
            .implementation_report_cache
            .lock()
            .map_err(|_| anyhow::anyhow!("report cache lock poisoned"))?;
        if let Some(report) = cache.get(&reference.object_id) {
            return Ok(report.clone());
        }
        let report = std::sync::Arc::new(implementation_report::ImplementationReport::load(
            &self.objects,
            reference,
        )?);
        cache.insert(reference.object_id.clone(), report.clone());
        Ok(report)
    }

    /// Preserve incomplete construction until submission validates the whole plan.
    #[cfg(test)]
    pub fn write_working_document(
        &self,
        session_id: &str,
        plan_id: &str,
        document: &PlanDocument,
    ) -> Result<PathBuf> {
        anyhow::ensure!(
            document.plan_id == plan_id,
            "working document plan id mismatch"
        );
        self.review_cache.validate(document, false)?;
        let gate = self.working_document_gate(session_id, plan_id)?;
        let _guard = gate
            .lock()
            .map_err(|_| anyhow::anyhow!("plan mutation gate poisoned"))?;
        self.write_working_document_locked(session_id, plan_id, document)
    }

    /// Create a new working document without replacing an existing plan.
    pub fn create_working_document(
        &self,
        session_id: &str,
        plan_id: &str,
        document: &PlanDocument,
    ) -> Result<PathBuf> {
        anyhow::ensure!(
            document.plan_id == plan_id,
            "working document plan id mismatch"
        );
        self.review_cache.validate(document, false)?;
        let gate = self.working_document_gate(session_id, plan_id)?;
        let _guard = gate
            .lock()
            .map_err(|_| anyhow::anyhow!("plan mutation gate poisoned"))?;
        anyhow::ensure!(
            !self
                .plan_dir(session_id, plan_id)
                .join("working.json")
                .exists(),
            "working plan already exists"
        );
        self.write_working_document_locked(session_id, plan_id, document)
    }

    /// Publish only if the canonical working document still equals the captured version.
    pub(crate) fn write_working_document_if_unchanged(
        &self,
        session_id: &str,
        plan_id: &str,
        expected: &PlanDocument,
        document: &PlanDocument,
    ) -> Result<PathBuf> {
        anyhow::ensure!(
            expected.plan_id == plan_id && document.plan_id == plan_id,
            "working document plan id mismatch"
        );
        self.review_cache.validate(document, false)?;
        let gate = self.working_document_gate(session_id, plan_id)?;
        let _guard = gate
            .lock()
            .map_err(|_| anyhow::anyhow!("plan mutation gate poisoned"))?;
        let current = self.read_working_document(session_id, plan_id)?;
        if &current != expected {
            return Err(WorkingDocumentChanged.into());
        }
        self.write_working_document_locked(session_id, plan_id, document)
    }

    fn write_working_document_locked(
        &self,
        session_id: &str,
        plan_id: &str,
        document: &PlanDocument,
    ) -> Result<PathBuf> {
        self.require_reconciled_artifacts(session_id, plan_id)?;
        let directory = self.plan_dir(session_id, plan_id);
        fs::create_dir_all(directory.join("revisions"))
            .with_context(|| format!("create plan directory {}", directory.display()))?;
        write_json_atomically(&directory.join("working.json"), document)?;
        Ok(directory.join("working.md"))
    }

    /// Read and validate the canonical working document.
    pub fn read_working_document(&self, session_id: &str, plan_id: &str) -> Result<PlanDocument> {
        let path = self.plan_dir(session_id, plan_id).join("working.json");
        let content = fs::read_to_string(&path)
            .with_context(|| format!("read working plan document {}", path.display()))?;
        let document = codec::from_str::<PlanDocument>(&content)
            .with_context(|| format!("decode working plan document {}", path.display()))?;
        self.review_cache.validate(&document, false)?;
        Ok(document)
    }

    /// Apply one atomic semantic edit to the structurally valid working draft.
    pub fn edit_working_document(
        &self,
        session_id: &str,
        request: PlanEditRequest,
    ) -> Result<PlanEditResult> {
        let document = self.read_working_document(session_id, &request.plan_id)?;
        let result = apply_plan_edit(&document, request)?;
        self.write_working_document_if_unchanged(
            session_id,
            &result.plan_id,
            &document,
            &result.document,
        )?;
        Ok(result)
    }

    /// Rename from the exact canonical document captured by the owner command.
    pub(crate) fn rename_symbol_from_document(
        &self,
        session_id: &str,
        document: &PlanDocument,
        identity: &str,
        name: &str,
        trace: Option<&PlanEditTrace>,
    ) -> Result<(String, PlanDocument, RenderedPlan, String)> {
        let plan_id = &document.plan_id;
        let index = measure(trace, "rename.reference_index", || {
            references::PlanReferenceIndex::planned(document, &self.workspace)
        })?;
        let (_, definition) = index.rename_definition(document, identity)?;
        let renamed = measure(trace, "rename.semantic_edit", || {
            index.renamed(document, identity, name)
        })?;
        let rendered = measure(trace, "rename.render_changed_plan", || {
            design_review::render(&renamed)
        })?;
        let (document, rendered, digest) = self.persist_review_draft_if_unchanged(
            session_id,
            document,
            PlanReviewRevision::new(plan_id, renamed, rendered)?,
            trace,
        )?;
        Ok((definition.name, document, rendered, digest))
    }

    /// Rename an introduced entity while guarding the owner's captured canonical document.
    pub(crate) fn rename_added_entity_from_document(
        &self,
        session_id: &str,
        document: &PlanDocument,
        entity_name: &str,
        new_name: String,
    ) -> Result<PlanEditResult> {
        let plan_id = &document.plan_id;
        let result = edit::rename_added_entity(document, entity_name, new_name)?;
        let rendered = self.render_review(&result.document)?;
        self.persist_review_draft_if_unchanged(
            session_id,
            document,
            PlanReviewRevision::new(plan_id, result.document.clone(), rendered)?,
            None,
        )?;
        Ok(result)
    }

    /// Freeze one submitted JSON revision together with its exact rendered projection.
    pub fn submit_document_revision(
        &self,
        session_id: &str,
        plan_id: &str,
        revision: u32,
        expected_version: u64,
    ) -> Result<(PlanDocument, RenderedPlan, String)> {
        let document = self.read_working_document(session_id, plan_id)?;
        self.submit_validated_document_revision_if_unchanged(
            session_id,
            plan_id,
            revision,
            expected_version,
            &document,
            document.clone(),
        )
    }

    /// Freeze one externally validated document without re-reading stale derived state.
    #[cfg(test)]
    pub fn submit_validated_document_revision(
        &self,
        session_id: &str,
        plan_id: &str,
        revision: u32,
        expected_version: u64,
        document: PlanDocument,
    ) -> Result<(PlanDocument, RenderedPlan, String)> {
        let current = self.read_working_document(session_id, plan_id)?;
        self.submit_validated_document_revision_if_unchanged(
            session_id,
            plan_id,
            revision,
            expected_version,
            &current,
            document,
        )
    }

    /// Commit a separately validated plan against the document that was validated.
    pub(crate) fn submit_validated_document_revision_if_unchanged(
        &self,
        session_id: &str,
        plan_id: &str,
        revision: u32,
        expected_version: u64,
        current: &PlanDocument,
        document: PlanDocument,
    ) -> Result<(PlanDocument, RenderedPlan, String)> {
        let prepared = self.prepare_submission(
            session_id,
            plan_id,
            revision,
            expected_version,
            current,
            PlanSubmissionSource::Document(Box::new(document)),
        )?;
        self.commit_prepared_submission(prepared)
    }

    /// Prepare a review outside the mutation gates, reusing validation from sealed snapshots.
    pub(crate) fn prepare_submission(
        &self,
        session_id: &str,
        plan_id: &str,
        revision: u32,
        expected_version: u64,
        current: &PlanDocument,
        source: PlanSubmissionSource,
    ) -> Result<PreparedPlanSubmission> {
        anyhow::ensure!(
            current.version == expected_version,
            "plan version changed before validated submission"
        );
        let sealed = matches!(&source, PlanSubmissionSource::AuthoringSnapshot(_));
        use submission_trace::measure;
        let mut document = match source {
            PlanSubmissionSource::AuthoringSnapshot(snapshot) => {
                measure("broker.read_snapshot", None, || {
                    self.authoring_snapshot_read(session_id, plan_id, &snapshot)
                })?
            }
            PlanSubmissionSource::Document(document) => *document,
        };
        anyhow::ensure!(
            document.plan_id == plan_id
                && (document.version == expected_version
                    || (document
                        .design
                        .as_ref()
                        .is_some_and(|design| design.authoring_fingerprint.is_some())
                        && expected_version.checked_add(1) == Some(document.version))),
            "validated document identity changed before submission"
        );

        // Confirm that the sealed evidence still describes the current workspace inputs.
        if sealed {
            let design = document
                .design
                .as_ref()
                .filter(|design| design.authoring_fingerprint.is_some())
                .context("submission snapshot has no captured authoring inputs")?;
            measure("broker.check_workspace", None, || {
                design.check_workspace(&self.workspace)
            })?;
            let configuration = crate::checks::load_effective(&self.workspace, &self.root)?;
            anyhow::ensure!(
                design.check_configuration.as_ref() == Some(&configuration),
                "configured checks changed during planning submission; submit the current draft again"
            );
            let report = design
                .parsed()?
                .validation
                .as_ref()
                .context("submission snapshot has no declaration validation report")?;
            anyhow::ensure!(
                report.fingerprint == forge_plan::declaration::fingerprint(design)?,
                "submission snapshot validation does not match its declarations"
            );
            report.ensure_valid()?;
        } else {
            self.validate_submission_document(&mut document)?;
        }

        // Use the accepted document to build the review before acquiring mutation authority.
        let rendered = measure("broker.render_review", None, || {
            if sealed {
                self.render_validated_review(&document)
            } else {
                self.render_review(&document)
            }
        })?;
        Ok(PreparedPlanSubmission {
            session_id: session_id.into(),
            plan_id: plan_id.into(),
            revision,
            expected: current.clone(),
            document,
            rendered,
        })
    }

    /// Validate a document submitted without an authenticated authoring snapshot.
    fn validate_submission_document(&self, document: &mut PlanDocument) -> Result<()> {
        if let Some(design) = &document.design {
            design.validate()?;
            design.check_workspace(&self.workspace)?;
            forge_plan::declaration::DeclarationValidationError::ensure_empty(
                design.authored_diagnostics(&self.workspace)?,
            )?;
        }
        document.validate_for_submission()?;
        if let Some(design) = &mut document.design {
            let configuration = crate::checks::load_effective(&self.workspace, &self.root)?;
            anyhow::ensure!(
                design.authoring_fingerprint.is_none()
                    || design
                        .check_configuration
                        .as_ref()
                        .is_none_or(|captured| captured == &configuration),
                "configured checks changed during planning submission; submit the current draft again"
            );
            design.check_configuration = Some(configuration);
            let fingerprint = forge_plan::declaration::fingerprint(design)?;
            let report = match design.parsed_mut()?.validation.take() {
                Some(report) if report.fingerprint == fingerprint => report,
                _ => forge_plan::declaration::DeclarationResolver::planned(
                    &self.workspace,
                    design,
                    false,
                )?
                .validate(design)?,
            };
            report.ensure_valid()?;
            design.parsed_mut()?.validation = Some(report);
        }
        Ok(())
    }

    /// Commit a prepared submission against the exact canonical baseline it validated.
    pub(crate) fn commit_prepared_submission(
        &self,
        prepared: PreparedPlanSubmission,
    ) -> Result<(PlanDocument, RenderedPlan, String)> {
        let PreparedPlanSubmission {
            session_id,
            plan_id,
            revision,
            expected,
            document,
            rendered,
        } = prepared;
        self.authoring_require_current(&session_id, &document)?;
        self.persist_rendered_revision(
            &session_id,
            &plan_id,
            revision,
            PlanReviewRevision::new(&plan_id, document, rendered)?,
            Some(&expected),
            None,
        )
    }

    /// Submit a validated execution derivative against its captured canonical baseline.
    pub(crate) fn submit_execution_revision_if_unchanged(
        &self,
        session_id: &str,
        plan_id: &str,
        revision: u32,
        current: &PlanDocument,
        document: PlanDocument,
    ) -> Result<(PlanDocument, RenderedPlan, String)> {
        anyhow::ensure!(
            document.plan_id == plan_id && current.plan_id == plan_id,
            "execution revision changed before submission"
        );
        let design = document
            .design
            .as_ref()
            .context("execution revision requires semantic design")?;
        design.validate()?;
        forge_plan::declaration::DeclarationValidationError::ensure_empty(
            design.authored_diagnostics(&self.workspace)?,
        )?;
        design
            .parsed()?
            .validation
            .as_ref()
            .context("execution revision has no validation evidence")?
            .ensure_valid()?;
        document.validate_for_submission()?;
        resolution_deadline::ResolutionDeadline::check()?;
        self.persist_revision(session_id, plan_id, revision, document, Some(current), None)
    }

    fn persist_revision(
        &self,
        session_id: &str,
        plan_id: &str,
        revision: u32,
        document: PlanDocument,
        expected: Option<&PlanDocument>,
        trace: Option<&PlanEditTrace>,
    ) -> Result<(PlanDocument, RenderedPlan, String)> {
        let rendered = measure(trace, "persist.render_plan", || {
            self.render_review(&document)
        })?;
        resolution_deadline::ResolutionDeadline::check()?;
        self.persist_rendered_revision(
            session_id,
            plan_id,
            revision,
            PlanReviewRevision::new(plan_id, document, rendered)?,
            expected,
            trace,
        )
    }

    /// Render a validated review document while reusing unchanged analysis.
    pub(crate) fn render_review(&self, document: &PlanDocument) -> Result<RenderedPlan> {
        self.review_cache.validate(document, true)?;
        self.render_validated_review(document)
    }

    /// Render and cache a document that already passed submission validation.
    fn render_validated_review(&self, document: &PlanDocument) -> Result<RenderedPlan> {
        if let Some(rendered) = self.review_cache.rendered(document)? {
            return Ok(rendered);
        }
        let rendered = if document.design.is_some() {
            design_review::render(document)?
        } else {
            render_plan_at(document, &self.workspace)?
        };
        self.review_cache.remember(&PlanReviewRevision::new(
            &document.plan_id,
            document.clone(),
            rendered.clone(),
        )?)?;
        Ok(rendered)
    }

    fn persist_rendered_revision(
        &self,
        session_id: &str,
        plan_id: &str,
        revision: u32,
        review: PlanReviewRevision,
        expected: Option<&PlanDocument>,
        trace: Option<&PlanEditTrace>,
    ) -> Result<(PlanDocument, RenderedPlan, String)> {
        let gate = self.working_document_gate(session_id, plan_id)?;
        let _guard = gate
            .lock()
            .map_err(|_| anyhow::anyhow!("plan mutation gate poisoned"))?;
        if let Some(expected) = expected
            && self.read_working_document(session_id, plan_id)? != *expected
        {
            return Err(WorkingDocumentChanged.into());
        }
        if crate::storage::state::database(&self.root).exists()
            && let Some(prior) =
                crate::storage::HistoryReader::current(&self.root)?.load_plan(plan_id)?
        {
            self.require_reconciled_artifacts(session_id, plan_id)?;
            self.journal_revision_locked(
                &prior,
                Some(revision),
                &review.document,
                &review.rendered,
            )?;
            return Ok(review.into_parts());
        }
        let (document, rendered, checksum) =
            self.persist_review_draft_locked(session_id, review, trace)?;
        let revision_directory = self.plan_dir(session_id, plan_id).join("revisions");
        measure(trace, "persist.revision_directory", || {
            Ok(fs::create_dir_all(&revision_directory)?)
        })?;
        let stem = format!("submitted-{revision:04}");
        measure(trace, "persist.submitted_json", || {
            write_json_atomically(&revision_directory.join(format!("{stem}.json")), &document)
        })?;
        measure(trace, "persist.submitted_markdown", || {
            write_text_atomically(
                &revision_directory.join(format!("{stem}.md")),
                &rendered.markdown,
            )
        })?;
        measure(trace, "persist.submitted_navigation", || {
            write_json_atomically(
                &revision_directory.join(format!("{stem}.index.json")),
                &rendered.navigation,
            )
        })?;
        Ok((document, rendered, checksum))
    }

    /// Commit a prepared review only if its original canonical document is still current.
    pub(crate) fn persist_review_draft_if_unchanged(
        &self,
        session_id: &str,
        expected: &PlanDocument,
        revision: PlanReviewRevision,
        trace: Option<&PlanEditTrace>,
    ) -> Result<(PlanDocument, RenderedPlan, String)> {
        anyhow::ensure!(
            expected.plan_id == revision.document.plan_id,
            "review plan identity changed"
        );
        let gate = self.working_document_gate(session_id, &revision.document.plan_id)?;
        let _guard = gate
            .lock()
            .map_err(|_| anyhow::anyhow!("plan mutation gate poisoned"))?;
        if self.read_working_document(session_id, &expected.plan_id)? != *expected {
            return Err(WorkingDocumentChanged.into());
        }
        self.persist_review_draft_locked(session_id, revision, trace)
    }

    fn persist_review_draft_locked(
        &self,
        session_id: &str,
        mut revision: PlanReviewRevision,
        trace: Option<&PlanEditTrace>,
    ) -> Result<(PlanDocument, RenderedPlan, String)> {
        if revision
            .document
            .design
            .as_ref()
            .is_some_and(|design| design.authoring_fingerprint.is_some())
        {
            let (mut document, rendered, _) = revision.into_parts();
            self.authoring_review_prepare(session_id, &mut document)?;
            revision = PlanReviewRevision::new(&document.plan_id.clone(), document, rendered)?;
        }
        self.require_reconciled_artifacts(session_id, &revision.document.plan_id)?;
        if crate::storage::state::database(&self.root).exists()
            && let Some(prior) = crate::storage::HistoryReader::current(&self.root)?
                .load_plan(&revision.document.plan_id)?
        {
            measure(trace, "persist.journal_revision", || {
                self.journal_revision_locked(&prior, None, &revision.document, &revision.rendered)
            })?;
            return Ok(revision.into_parts());
        }
        let plan_directory = self.plan_dir(session_id, &revision.document.plan_id);
        for image in self.authoring_review_images(session_id, &revision.document)? {
            let (path, _, target) = image.into_parts();
            write_bytes_atomically(
                &authoring::checked_destination(
                    &self.authoring_directory(session_id, &revision.document.plan_id),
                    &path,
                )?,
                &target,
            )?;
        }
        let document = &revision.document;
        let rendered = &revision.rendered;
        measure(trace, "persist.working_directory", || {
            Ok(fs::create_dir_all(&plan_directory)?)
        })?;
        measure(trace, "persist.working_json", || {
            write_json_atomically(&plan_directory.join("working.json"), &document)
        })?;
        measure(trace, "persist.working_markdown", || {
            write_text_atomically(&plan_directory.join("working.md"), &rendered.markdown)
        })?;
        measure(trace, "persist.working_navigation", || {
            write_json_atomically(
                &plan_directory.join("working.index.json"),
                &rendered.navigation,
            )
        })?;
        self.review_cache.remember(&revision)?;
        Ok(revision.into_parts())
    }

    /// Publish a reviewed test-inventory edit without changing declarations or project files.
    ///
    /// Planned tests feed the check preview, so deletion is the check-selection edit with only
    /// tests removed: it recomputes the preview and persists the full render of the result.
    pub(crate) async fn remove_tests(
        &self,
        session_id: &str,
        plan_id: &str,
        expected_version: u64,
        expected_digest: &str,
        selected: &[DesignTestSelection],
        trace: Option<&PlanEditTrace>,
    ) -> Result<(PlanDocument, RenderedPlan, String)> {
        self.update_checks(
            session_id,
            plan_id,
            expected_version,
            expected_digest,
            PlanCheckSelection {
                invocations: None,
                enabled: &std::collections::BTreeMap::new(),
                test_scopes: &std::collections::BTreeMap::new(),
                removed_tests: selected,
            },
            trace,
        )
        .await
    }

    /// Updates check selection without changing repository defaults or discarding review annotations.
    pub(crate) async fn update_checks(
        &self,
        session_id: &str,
        plan_id: &str,
        expected_version: u64,
        expected_digest: &str,
        selection: PlanCheckSelection<'_>,
        trace: Option<&PlanEditTrace>,
    ) -> Result<(PlanDocument, RenderedPlan, String)> {
        let PlanCheckSelection {
            invocations,
            enabled: changes,
            test_scopes,
            removed_tests: tests,
        } = selection;
        let mut document = self.read_working_document(session_id, plan_id)?;
        anyhow::ensure!(
            document.version == expected_version,
            "plan version changed before check selection"
        );
        anyhow::ensure!(
            digest(&crate::plan::codec::to_vec(&document)?) == expected_digest,
            "plan changed before check selection"
        );
        let original = document.clone();
        let before = self.render_review(&document)?;
        let path = self.plan_dir(session_id, plan_id).join("working.json");
        let annotation =
            review_annotation::ReviewAnnotationStore::open(path.clone(), digest(&fs::read(path)?))?
                .annotation()
                .to_vec();
        let design = document
            .design
            .as_mut()
            .context("check selection requires a declaration design")?;
        if let Some(requests) = invocations {
            let definitions = design
                .check_configuration
                .as_ref()
                .and_then(|snapshot| snapshot.explicit.as_deref())
                .context("explicit check definitions are required")?;
            let mut names = Vec::new();
            for request in requests {
                let definition = definitions
                    .iter()
                    .find(|definition| definition.name() == request.check)
                    .with_context(|| format!("unknown check: {}", request.check))?;
                anyhow::ensure!(
                    request.operation != forge_protocol::checks::Operation::Fix,
                    "fix is not a verification operation"
                );
                definition.validate_invocation(request)?;
                if !names.contains(&request.check) {
                    names.push(request.check.clone());
                }
            }
            design.document.checks = names;
            design.document.check_invocations = requests.to_vec();
            design_artifact::revert_authored(PlanArtifact::Checks, design);
        }
        if !changes.is_empty() || !test_scopes.is_empty() {
            let snapshot = design
                .check_configuration
                .as_ref()
                .context("plan has no configured checks")?;
            anyhow::ensure!(
                snapshot.explicit.is_none(),
                "Edit the ordered invocations in docs/checks.md to change check coverage"
            );
            design
                .document
                .set_checks(&snapshot.config, changes, test_scopes)?;
            design_artifact::revert_authored(PlanArtifact::Checks, design);
        }
        if !tests.is_empty() {
            design_tests::remove(&mut design.document.tests, tests)?;
            design_artifact::revert_authored(PlanArtifact::Tests, design);
        }
        design.check_preview = crate::checks::preview_plan(&self.workspace, design).await?;
        design.check_preview_source = design.check_preview_fingerprint()?;
        document.version = document
            .version
            .checked_add(1)
            .context("plan version exhausted")?;
        let rendered = design_review::render(&document)?;
        self.persist_annotated_edit(
            session_id,
            &original,
            PlanReviewRevision::new(plan_id, document, rendered)?,
            &before,
            annotation,
            trace,
        )
    }

    fn persist_annotated_edit(
        &self,
        session_id: &str,
        expected: &PlanDocument,
        revision: PlanReviewRevision,
        before: &RenderedPlan,
        annotation: Vec<ReviewAnnotation>,
        trace: Option<&PlanEditTrace>,
    ) -> Result<(PlanDocument, RenderedPlan, String)> {
        let gate = self.working_document_gate(session_id, &expected.plan_id)?;
        let _guard = gate
            .lock()
            .map_err(|_| anyhow::anyhow!("plan mutation gate poisoned"))?;
        if self.read_working_document(session_id, &expected.plan_id)? != *expected {
            return Err(WorkingDocumentChanged.into());
        }
        let path = self
            .plan_dir(session_id, &revision.document.plan_id)
            .join("working.json");
        let (document, rendered, checksum) =
            self.persist_review_draft_locked(session_id, revision, trace)?;
        let reanchor = trace.map(|trace| trace.stage("delete.reanchor_annotations"));
        let (retained, _) = review_annotation::relocate_annotations(before, &rendered, annotation);
        if !retained.is_empty() {
            review_annotation::ReviewAnnotationStore::open(path.clone(), digest(&fs::read(path)?))?
                .replace(retained)?;
        }
        if let Some(stage) = reanchor {
            stage.complete(serde_json::json!({}));
        }
        Ok((document, rendered, checksum))
    }

    /// Read one submitted canonical revision for acceptance or timeline expansion.
    pub fn read_submitted_document(
        &self,
        session_id: &str,
        plan_id: &str,
        revision: u32,
    ) -> Result<PlanDocument> {
        let path = self.submitted_document_path(session_id, plan_id, revision);
        let content = fs::read_to_string(&path)
            .with_context(|| format!("read submitted plan document {}", path.display()))?;
        let document: PlanDocument = codec::from_str(&content)
            .with_context(|| format!("decode submitted plan document {}", path.display()))?;
        document.validate()?;
        Ok(document)
    }

    /// Get the path to one immutable submitted plan revision.
    pub(crate) fn submitted_document_path(
        &self,
        session_id: &str,
        plan_id: &str,
        revision: u32,
    ) -> PathBuf {
        self.plan_dir(session_id, plan_id)
            .join("revisions")
            .join(format!("submitted-{revision:04}.json"))
    }

    /// Delete one physical plan artifact after its control state retracts.
    pub fn delete_plan(&self, session_id: &str, plan_id: &str) -> Result<()> {
        let directory = self.plan_dir(session_id, plan_id);
        if directory.exists() {
            fs::remove_dir_all(&directory)
                .with_context(|| format!("delete plan directory {}", directory.display()))?;
        }
        let directory = self.authoring_directory(session_id, plan_id);
        if directory.exists() {
            fs::remove_dir_all(&directory)
                .with_context(|| format!("delete planning directory {}", directory.display()))?;
        }
        Ok(())
    }

    /// Delete physical plan files for one removed Harness session.
    pub fn delete_session(&self, session_id: &str) -> Result<()> {
        let session_path = PathBuf::from(session_id);
        let mut component = session_path.components();
        anyhow::ensure!(
            matches!(component.next(), Some(std::path::Component::Normal(_)))
                && component.next().is_none(),
            "invalid Harness session identifier"
        );
        let directory = self.state_root.join("plans").join(session_id);
        if directory.exists() {
            fs::remove_dir_all(&directory).with_context(|| {
                format!("delete session plan directory {}", directory.display())
            })?;
        }
        let directory = self
            .state_root
            .join(authoring::AUTHORING_ROOT)
            .join(session_id);
        if directory.exists() {
            fs::remove_dir_all(&directory).with_context(|| {
                format!("delete session planning directory {}", directory.display())
            })?;
        }
        Ok(())
    }

    /// Resolve the physical editable path for Neovim PlanReview.
    pub fn working_path(&self, session_id: &str, plan_id: &str) -> PathBuf {
        self.plan_dir(session_id, plan_id).join("working.md")
    }

    /// Copy one complete plan artifact into a forked Harness session.
    pub fn copy_plan(
        &self,
        source_session_id: &str,
        source_plan_id: &str,
        target_session_id: &str,
        target_plan_id: &str,
    ) -> Result<PathBuf> {
        let source = self.plan_dir(source_session_id, source_plan_id);
        let target = self.plan_dir(target_session_id, target_plan_id);
        fs::create_dir_all(target.join("revisions"))?;
        let mut working = self.read_working_document(source_session_id, source_plan_id)?;
        working.plan_id = target_plan_id.to_owned();
        self.create_working_document(target_session_id, target_plan_id, &working)?;
        self.authoring_copy(
            source_session_id,
            source_plan_id,
            target_session_id,
            &working,
        )?;
        let source_revision = source.join("revisions");
        if source_revision.exists() {
            for entry in fs::read_dir(&source_revision)? {
                let entry = entry?;
                let path = entry.path();
                let name = entry.file_name().to_string_lossy().into_owned();
                if !entry.file_type()?.is_file()
                    || path.extension().and_then(|extension| extension.to_str()) != Some("json")
                    || name.ends_with(".index.json")
                {
                    continue;
                }
                let mut document = codec::from_slice::<PlanDocument>(&fs::read(&path)?)?;
                document.plan_id = target_plan_id.to_owned();
                let rendered = render_plan_at(&document, &self.workspace)?;
                let stem = name.trim_end_matches(".json");
                let target_revision = target.join("revisions");
                write_json_atomically(&target_revision.join(format!("{stem}.json")), &document)?;
                write_text_atomically(
                    &target_revision.join(format!("{stem}.md")),
                    &rendered.markdown,
                )?;
                write_json_atomically(
                    &target_revision.join(format!("{stem}.index.json")),
                    &rendered.navigation,
                )?;
            }
        }
        Ok(target.join("working.md"))
    }

    fn plan_dir(&self, session_id: &str, plan_id: &str) -> PathBuf {
        self.state_root.join("plans").join(session_id).join(plan_id)
    }
}

fn read_optional_review_file(path: &Path) -> Result<Option<Vec<u8>>> {
    match fs::symlink_metadata(path) {
        Ok(metadata) => {
            anyhow::ensure!(
                metadata.is_file(),
                "plan review path is not a regular file: {}",
                path.display()
            );
            Ok(Some(fs::read(path).with_context(|| {
                format!("read plan review file {}", path.display())
            })?))
        }
        Err(error) if error.kind() == std::io::ErrorKind::NotFound => Ok(None),
        Err(error) => {
            Err(error).with_context(|| format!("inspect plan review file {}", path.display()))
        }
    }
}

fn write_json_atomically(path: &Path, value: &impl Serialize) -> Result<()> {
    let content = crate::plan::codec::to_vec_pretty(value)?;
    write_bytes_atomically(path, &content)
}

fn write_text_atomically(path: &Path, value: &str) -> Result<()> {
    write_bytes_atomically(path, value.as_bytes())
}

fn write_bytes_atomically(path: &Path, value: &[u8]) -> Result<()> {
    let temporary = path.with_extension(format!(
        "{}.tmp-{}",
        path.extension()
            .and_then(|extension| extension.to_str())
            .unwrap_or("data"),
        uuid::Uuid::new_v4()
    ));
    let result = (|| {
        use std::io::Write;
        let mut file = fs::OpenOptions::new()
            .write(true)
            .create_new(true)
            .open(&temporary)
            .with_context(|| format!("create temporary plan artifact {}", temporary.display()))?;
        file.write_all(value)?;
        file.sync_all()?;
        drop(file);
        fs::rename(&temporary, path)
            .with_context(|| format!("replace plan artifact {}", path.display()))
    })();
    if result.is_err() {
        let _ = fs::remove_file(&temporary);
    }
    result
}

#[cfg(test)]
mod test {
    /// Selecting a check and then clearing it, or changing a coverage scope and changing it back,
    /// leaves no check entry, while renames and deletions stay in order.
    #[test]
    fn manual_changes_keep_the_net_check_selection() {
        use forge_provider_api::forge::{PlanEdit, PlanTestScope};
        let mut changes = Vec::new();
        super::record_manual_changes(
            &mut changes,
            [
                PlanEdit::Rename {
                    from: "Old".into(),
                    to: "New".into(),
                },
                PlanEdit::SetCheck {
                    id: "lint".into(),
                    enabled: true,
                },
                PlanEdit::SetTestScope {
                    id: "test".into(),
                    scope: PlanTestScope::WholeSuite,
                },
                PlanEdit::SetCheck {
                    id: "format".into(),
                    enabled: false,
                },
            ],
        );
        super::record_manual_changes(
            &mut changes,
            [
                PlanEdit::SetCheck {
                    id: "lint".into(),
                    enabled: false,
                },
                PlanEdit::SetTestScope {
                    id: "test".into(),
                    scope: PlanTestScope::Planned,
                },
                PlanEdit::RemoveTest {
                    file: "tests.rs".into(),
                    name: "case".into(),
                },
            ],
        );
        assert_eq!(
            changes,
            vec![
                PlanEdit::Rename {
                    from: "Old".into(),
                    to: "New".into(),
                },
                PlanEdit::SetCheck {
                    id: "format".into(),
                    enabled: false,
                },
                PlanEdit::RemoveTest {
                    file: "tests.rs".into(),
                    name: "case".into(),
                },
            ]
        );
    }

    #[test]
    fn input_timeout_preserves_confirmed_answers_and_marks_automatic_fallbacks() {
        use crate::session::ResolutionSource;
        let questions: PlanQuestionSet = serde_json::from_value(serde_json::json!({"id":"choices","questions":[
            {"id":"confirmed","header":"Confirmed","question":"Which format?","options":[{"label":"A","description":"A"},{"label":"B","description":"B"}]},
            {"id":"default","header":"Default","question":"Which option?","options":[{"label":"First","description":"First"},{"label":"Second (Recommended)","description":"Second"}]},
            {"id":"freeform","header":"Freeform","question":"What name?","options":[]}
        ]})).unwrap();
        let mut elicitation = PlanElicitation::new(questions.normalize().unwrap());
        elicitation
            .answer(
                "confirmed",
                PlanQuestionResponse::Selected {
                    option: "B".into(),
                    feedback: Some("keep note".into()),
                },
            )
            .unwrap();
        elicitation.expire().unwrap();
        assert_eq!(elicitation.answer[0].source, ResolutionSource::User);
        assert!(
            matches!(&elicitation.answer[0].response, PlanQuestionResponse::Selected {feedback:Some(note),..} if note == "keep note")
        );
        assert!(
            matches!(&elicitation.answer[1].response, PlanQuestionResponse::Selected {option,..} if option == "Second (Recommended)")
        );
        assert_eq!(elicitation.answer[1].source, ResolutionSource::Timeout);
        assert_eq!(
            elicitation.answer[2].response,
            PlanQuestionResponse::Skipped
        );
        assert!(elicitation.current_question().is_none());
        assert!(elicitation.feedback().contains("not user answers"));
        assert!(elicitation.feedback().contains("[automatic timeout]"));
        let mut fallback = PlanElicitation::new(elicitation.question_set.clone());
        fallback.question_set.questions[1].options[1].recommended = false;
        fallback.expire().unwrap();
        assert!(
            matches!(&fallback.answer[1].response, PlanQuestionResponse::Selected {option,..} if option == "First")
        );
        let mut acceptance =
            PlanReview::new("digest".into(), &[ApprovalMode::Ask, ApprovalMode::Ask]).unwrap();
        assert_eq!(acceptance.overall_comment, None);
        acceptance
            .elicitation
            .start_timeout(Default::default(), 0)
            .unwrap();
        assert!(acceptance.elicitation.deadline.is_none());
        assert!(acceptance.elicitation.expire().is_err());
    }

    use super::*;

    #[test]
    fn concurrent_plan_writers_cannot_both_commit_the_same_baseline() -> Result<()> {
        let temporary = tempfile::tempdir()?;
        let root = temporary.path().join("data");
        let workspace = temporary.path().to_path_buf();
        let initial_store = PlanFileStore::new(&root, &workspace).unwrap();
        let original = document::test_fixture("race-plan", "original");
        initial_store.write_working_document("session", "race-plan", &original)?;
        let barrier = std::sync::Arc::new(std::sync::Barrier::new(2));
        let workers: Vec<_> = ["first", "second"]
            .into_iter()
            .map(|name| {
                let root = root.clone();
                let workspace = workspace.clone();
                let original = original.clone();
                let barrier = barrier.clone();
                std::thread::spawn(move || {
                    let store = PlanFileStore::new(root, workspace).unwrap();
                    let mut updated = original.clone();
                    updated.overview = name.into();
                    barrier.wait();
                    store.write_working_document_if_unchanged(
                        "session",
                        "race-plan",
                        &original,
                        &updated,
                    )
                })
            })
            .collect();
        let results = workers
            .into_iter()
            .map(|worker| worker.join().unwrap())
            .collect::<Vec<_>>();
        assert_eq!(results.iter().filter(|result| result.is_ok()).count(), 1);
        assert!(
            results
                .iter()
                .filter_map(|result| result.as_ref().err())
                .all(|error| error.downcast_ref::<WorkingDocumentChanged>().is_some())
        );
        Ok(())
    }
}

struct PlanDiagnostics(std::sync::Arc<forge_trace::TraceStore>);

/// Forward planning events to the session trace without exposing its writer or lifetime.
pub(crate) fn diagnostics(
    trace: std::sync::Arc<forge_trace::TraceStore>,
) -> std::sync::Arc<dyn forge_plan::diagnostics::PlanTrace> {
    std::sync::Arc::new(PlanDiagnostics(trace))
}

impl forge_plan::diagnostics::PlanTrace for PlanDiagnostics {
    fn is_enabled(&self) -> bool {
        self.0.is_enabled()
    }
    fn record_ref(&self, session: &str, event: &str, payload: &serde_json::Value) {
        self.0.record_ref(session, event, payload)
    }
}

#[cfg(test)]
mod deadline_tests {
    use super::resolution_deadline::*;
    use anyhow::Result;
    use std::time::Duration;
    use tokio::time::Instant;
    /// Expiry at the owner uses the unused portion of the original allowance and gives the
    /// agent a Harness diagnostic without the authored-plan retry instruction.
    #[tokio::test(start_paused = true)]
    async fn resolution_timeout_uses_the_remaining_budget_and_requests_a_bug_report() -> Result<()>
    {
        let tool = ResolutionDeadline::new(LIMIT);
        tokio::time::advance(Duration::from_secs(57)).await;
        let remaining = tool.remaining()?;
        tokio::time::advance(Duration::from_secs(20)).await;
        let owner = ResolutionDeadline::new(remaining);
        let start = Instant::now();
        let error = owner
            .wait(std::future::pending::<Result<()>>())
            .await
            .unwrap_err();
        assert_eq!(start.elapsed(), Duration::from_secs(3));
        let text =
            crate::tools::control_tool_failure_text("plan_submit", error.as_ref(), None, None);
        assert_eq!(
            text,
            format!("plan_submit: error[harness_plan_resolution_timeout]: {ResolutionTimeout}")
        );
        Ok(())
    }
}
