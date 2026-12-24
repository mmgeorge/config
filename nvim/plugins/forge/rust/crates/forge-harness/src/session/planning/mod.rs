use crate::error::{Context, Result};
pub use forge_plan::audit::{PlanAudit, PlanAuditPathDifference, PlanAuditTask, PlanTaskState};
pub use forge_plan::calls::{CallKind, FunctionBehavior, FunctionBody};
pub use forge_plan::design::{SourceChangedError, PlanSourceDrift};
pub use forge_plan::design::{DeclarationDesign, DeclarationFile, ParsedDeclarations};
pub use forge_plan::design_artifact::{PlanArtifact, authored_text as design_artifact_text};
pub use forge_plan::design_document::DesignWalkthroughComment;
pub use forge_plan::design_document::PlanTestScope;
pub use forge_plan::deviation::{PlanDeviation, PlanDeviationDisposition, PlanDeviationKind};
pub use forge_plan::document::*;
pub use forge_plan::graph::{PlanGraph, ResolvedPlanEntity};
pub use forge_plan::resolution::{
    PlanResolutionKind, PlanResolutionRecord, PlanTaskSummary, PlanTestSummary,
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
    ReviewDiffExcerpt, SubmissionWarnings, VerificationReport, VerificationStatus,
    conformance, design, design_artifact, digest, document, references, resolution_deadline,
    test_selection,
};
pub use forge_plan::{PlanTestChange, PlanTestFile, PlanTestSelection, validate_plan_tests};
use serde::Serialize;
pub use workspace_design::{validate_workspace_references, workspace_source};

use forge_plan_review::review_annotation::AnnotationSession;
pub(crate) use forge_plan_review::{design_review, review_cache, revision};
pub(crate) use workspace_design::WorkspaceDesign;
mod workspace_design;
use std::fs;
use std::path::{Path, PathBuf};

pub(crate) mod analysis;
pub use analysis::PlanCacheCounts;
mod artifact_recovery;
pub(crate) use artifact_recovery::remove_unreachable_submitted_revision;
mod authoring;
pub(crate) mod capture_store;
pub(crate) use authoring::PlanAuthoringScope;
pub(crate) mod comparison;
pub(crate) mod implementation_report;
use crate::codec;
pub use forge_plan_review::{DefinitionLocation, WorkspaceDefinition};
use implementation_report::ReportStore;
mod entry;
pub(crate) mod question_answer;
pub(crate) use question_answer::{
    SavedPlanAnswer, PlanQuestionAnswerError, PlanQuestionAnswerRequest, PlanQuestionSource,
};
mod prompt;
mod review_annotation;
pub(crate) mod review_comments;
pub(crate) use review_cache::PlanReviewRevision;
mod review_feedback;
pub(crate) use review_annotation::resolve_annotations;
pub use review_annotation::{ReviewAnnotation, ReviewAnnotationAnchor};
pub(crate) use review_feedback::{
    prepare_annotations as prepare_review_annotations, prepare_body as prepare_review_body,
};
pub(crate) mod review_document;
pub(crate) mod review_source;
pub use forge_plan::{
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
pub use forge_plan::PlanElicitation;
mod record;
pub use record::{ArtifactSummary, PlanGeneration, PlanRecord, PlanReview};
pub(crate) use record::record_manual_changes;
#[cfg(test)]
pub(crate) use record::fixture_plan;

/// Selects enabled checks and removed test declarations in one plan edit.
pub(crate) struct PlanCheckSelection<'selection> {
    pub invocations: Option<&'selection [forge_protocol::checks::Invocation]>,
    pub enabled: &'selection std::collections::BTreeMap<String, bool>,
    pub test_scopes: &'selection std::collections::BTreeMap<String, PlanTestScope>,
    pub removed_tests: &'selection [PlanTestSelection],
}

/// The working plan changed after it was captured for an update.
pub struct WorkingDocumentChangedError;

impl std::fmt::Display for WorkingDocumentChangedError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter.write_str("plan document changed before write")
    }
}

impl std::fmt::Debug for WorkingDocumentChangedError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter.write_str("WorkingDocumentChangedError")
    }
}

impl std::error::Error for WorkingDocumentChangedError {}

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
    objects: crate::history::objects::ObjectStore,
    root: PathBuf,
    state_root: PathBuf,
    workspace: PathBuf,
}

/// Select the submission input the session state received from Harness.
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
        crate::error::ensure!(
            self.matches(plan),
            "artifact commit changed its held document identity"
        );
        self.files.claim_plan_artifacts_locked(plan)
    }

    pub(crate) fn reconcile(&self, plan: &PlanRecord) -> Result<()> {
        crate::error::ensure!(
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
            .map_err(|_| crate::error::HarnessError::Poisoned("plan mutation gate poisoned"))?;
        if self
            .files
            .read_working_document(session_id, &self.expected.plan_id)?
            != *self.expected
        {
            return Err(WorkingDocumentChangedError.into());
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
        let mut gates = GATES.get_or_init(Default::default).lock().map_err(|_| {
            crate::error::HarnessError::Poisoned("plan mutation gate registry poisoned")
        })?;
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
        let lease = crate::history::state::StateLease::open(&root)?;
        let state_root = crate::history::state::directory(&root);
        Self::with_state(root, workspace.into(), state_root, lease)
    }

    /// Use the disposable directory and lease selected by a validated history store.
    pub(crate) fn with_state(
        root: PathBuf,
        workspace: PathBuf,
        state_root: PathBuf,
        lease: crate::history::state::StateLease,
    ) -> Result<Self> {
        let root = dunce::canonicalize(root)?;
        Ok(Self {
            analysis: Default::default(),
            objects: crate::history::objects::ObjectStore::with_lease(lease)?,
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
            .map_err(|_| crate::error::HarnessError::Poisoned("report cache lock poisoned"))?;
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
        crate::error::ensure!(
            document.plan_id == plan_id,
            "working document plan id mismatch"
        );
        self.review_cache.validate(document, false)?;
        let gate = self.working_document_gate(session_id, plan_id)?;
        let _guard = gate
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("plan mutation gate poisoned"))?;
        self.write_working_document_locked(session_id, plan_id, document)
    }

    /// Create a new working document without replacing an existing plan.
    pub fn create_working_document(
        &self,
        session_id: &str,
        plan_id: &str,
        document: &PlanDocument,
    ) -> Result<PathBuf> {
        crate::error::ensure!(
            document.plan_id == plan_id,
            "working document plan id mismatch"
        );
        self.review_cache.validate(document, false)?;
        let gate = self.working_document_gate(session_id, plan_id)?;
        let _guard = gate
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("plan mutation gate poisoned"))?;
        crate::error::ensure!(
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
        crate::error::ensure!(
            expected.plan_id == plan_id && document.plan_id == plan_id,
            "working document plan id mismatch"
        );
        self.review_cache.validate(document, false)?;
        let gate = self.working_document_gate(session_id, plan_id)?;
        let _guard = gate
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("plan mutation gate poisoned"))?;
        let current = self.read_working_document(session_id, plan_id)?;
        if &current != expected {
            return Err(WorkingDocumentChangedError.into());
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

    /// Rename from the exact canonical document captured by the owner command.
    pub(crate) fn rename_symbol_from_document(
        &self,
        session_id: &str,
        document: &PlanDocument,
        identity: &str,
        name: &str,
    ) -> Result<(String, PlanDocument, RenderedPlan, String)> {
        let plan_id = &document.plan_id;
        let index = references::PlanReferenceIndex::planned(document, &self.workspace)?;
        let (_, definition) = index.rename_definition(document, identity)?;
        let renamed = index.renamed(document, identity, name)?;
        let rendered = design_review::render(&renamed)?;
        let (document, rendered, digest) = self.persist_review_draft_if_unchanged(
            session_id,
            document,
            PlanReviewRevision::new(plan_id, renamed, rendered)?,
        )?;
        Ok((definition.name, document, rendered, digest))
    }

    /// Rename an introduced entity while guarding the owner's captured canonical document.
    pub(crate) fn rename_added_entity_from_document(
        &self,
        session_id: &str,
        document: &PlanDocument,
        entity_name: &str,
        new_name: &str,
    ) -> Result<(PlanDocument, RenderedPlan, String)> {
        let plan_id = &document.plan_id;
        let renamed = forge_plan::edit::rename_added_entity(document, entity_name, new_name)?;
        let rendered = self.render_review(&renamed)?;
        self.persist_review_draft_if_unchanged(
            session_id,
            document,
            PlanReviewRevision::new(plan_id, renamed, rendered)?,
        )
    }

    /// Freeze one submitted JSON revision with its rendered Markdown and navigation.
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
        self.save_submission(prepared)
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
        crate::error::ensure!(
            current.version == expected_version,
            "plan version changed before validated submission"
        );
        let sealed = matches!(&source, PlanSubmissionSource::AuthoringSnapshot(_));
        let mut document = match source {
            PlanSubmissionSource::AuthoringSnapshot(snapshot) => {
                self.authoring_snapshot_read(session_id, plan_id, &snapshot)?
            }
            PlanSubmissionSource::Document(document) => *document,
        };
        crate::error::ensure!(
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
            design.check_workspace(&self.workspace)?;
            let configuration =
                crate::session::checks::load_effective(&self.workspace, &self.root)?;
            crate::error::ensure!(
                design.check_configuration.as_ref() == Some(&configuration),
                crate::HarnessError::PlanChecksChanged
            );
            let report = design
                .parsed()?
                .validation
                .as_ref()
                .context("submission snapshot has no declaration validation report")?;
            crate::error::ensure!(
                report.fingerprint == forge_plan::declaration::fingerprint(design)?,
                "submission snapshot validation does not match its declarations"
            );
            report.ensure_valid()?;
        } else {
            self.validate_submission_document(&mut document)?;
        }

        // Use the accepted document to build the review before acquiring mutation authority.
        let rendered = if sealed {
            self.render_validated_review(&document)?
        } else {
            self.render_review(&document)?
        };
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
            let configuration =
                crate::session::checks::load_effective(&self.workspace, &self.root)?;
            crate::error::ensure!(
                design.authoring_fingerprint.is_none()
                    || design
                        .check_configuration
                        .as_ref()
                        .is_none_or(|captured| captured == &configuration),
                crate::HarnessError::PlanChecksChanged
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

    /// Save a submission only if the validated plan revision is still current.
    pub(crate) fn save_submission(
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
        crate::error::ensure!(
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
        self.persist_revision(session_id, plan_id, revision, document, Some(current))
    }

    fn persist_revision(
        &self,
        session_id: &str,
        plan_id: &str,
        revision: u32,
        document: PlanDocument,
        expected: Option<&PlanDocument>,
    ) -> Result<(PlanDocument, RenderedPlan, String)> {
        let rendered = self.render_review(&document)?;
        resolution_deadline::ResolutionDeadline::check()?;
        self.persist_rendered_revision(
            session_id,
            plan_id,
            revision,
            PlanReviewRevision::new(plan_id, document, rendered)?,
            expected,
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
    ) -> Result<(PlanDocument, RenderedPlan, String)> {
        let gate = self.working_document_gate(session_id, plan_id)?;
        let _guard = gate
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("plan mutation gate poisoned"))?;
        if let Some(expected) = expected
            && self.read_working_document(session_id, plan_id)? != *expected
        {
            return Err(WorkingDocumentChangedError.into());
        }
        if crate::history::state::database(&self.root).exists()
            && let Some(prior) =
                crate::history::ReadStore::current(&self.root)?.load_plan(plan_id)?
        {
            self.require_reconciled_artifacts(session_id, plan_id)?;
            self.replace_revision_with_recovery(
                &prior,
                Some(revision),
                &review.document,
                &review.rendered,
            )?;
            return Ok(review.into_parts());
        }
        let (document, rendered, checksum) =
            self.persist_review_draft_locked(session_id, review)?;
        let revision_directory = self.plan_dir(session_id, plan_id).join("revisions");
        fs::create_dir_all(&revision_directory)?;
        let stem = format!("submitted-{revision:04}");
        write_json_atomically(&revision_directory.join(format!("{stem}.json")), &document)?;
        write_text_atomically(
            &revision_directory.join(format!("{stem}.md")),
            &rendered.markdown,
        )?;
        write_json_atomically(
            &revision_directory.join(format!("{stem}.index.json")),
            &rendered.navigation,
        )?;
        Ok((document, rendered, checksum))
    }

    /// Commit a prepared review only if its original canonical document is still current.
    pub(crate) fn persist_review_draft_if_unchanged(
        &self,
        session_id: &str,
        expected: &PlanDocument,
        revision: PlanReviewRevision,
    ) -> Result<(PlanDocument, RenderedPlan, String)> {
        crate::error::ensure!(
            expected.plan_id == revision.document.plan_id,
            "review plan identity changed"
        );
        let gate = self.working_document_gate(session_id, &revision.document.plan_id)?;
        let _guard = gate
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("plan mutation gate poisoned"))?;
        if self.read_working_document(session_id, &expected.plan_id)? != *expected {
            return Err(WorkingDocumentChangedError.into());
        }
        self.persist_review_draft_locked(session_id, revision)
    }

    fn persist_review_draft_locked(
        &self,
        session_id: &str,
        mut revision: PlanReviewRevision,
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
        if crate::history::state::database(&self.root).exists()
            && let Some(prior) = crate::history::ReadStore::current(&self.root)?
                .load_plan(&revision.document.plan_id)?
        {
            self.replace_revision_with_recovery(
                &prior,
                None,
                &revision.document,
                &revision.rendered,
            )?;
            return Ok(revision.into_parts());
        }
        let plan_directory = self.plan_dir(session_id, &revision.document.plan_id);
        for image in self.authoring_review_images(session_id, &revision.document)? {
            write_bytes_atomically(
                &authoring::checked_destination(
                    &self.authoring_directory(session_id, &revision.document.plan_id),
                    &image.path,
                )?,
                &image.target,
            )?;
        }
        let document = &revision.document;
        let rendered = &revision.rendered;
        fs::create_dir_all(&plan_directory)?;
        write_json_atomically(&plan_directory.join("working.json"), &document)?;
        write_text_atomically(&plan_directory.join("working.md"), &rendered.markdown)?;
        write_json_atomically(
            &plan_directory.join("working.index.json"),
            &rendered.navigation,
        )?;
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
        selected: &[PlanTestSelection],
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
    ) -> Result<(PlanDocument, RenderedPlan, String)> {
        let PlanCheckSelection {
            invocations,
            enabled: changes,
            test_scopes,
            removed_tests: tests,
        } = selection;
        let mut document = self.read_working_document(session_id, plan_id)?;
        crate::error::ensure!(
            document.version == expected_version,
            "plan version changed before check selection"
        );
        crate::error::ensure!(
            forge_plan::digest_serialized(&document)? == expected_digest,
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
                crate::error::ensure!(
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
            crate::error::ensure!(
                snapshot.explicit.is_none(),
                "Edit the ordered invocations in docs/checks.md to change check coverage"
            );
            design
                .document
                .set_checks(&snapshot.config, changes, test_scopes)?;
            design_artifact::revert_authored(PlanArtifact::Checks, design);
        }
        if !tests.is_empty() {
            test_selection::remove(&mut design.document.tests, tests)?;
            design_artifact::revert_authored(PlanArtifact::Tests, design);
        }
        design.check_preview =
            crate::session::checks::preview_plan(design).await?;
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
        )
    }

    fn persist_annotated_edit(
        &self,
        session_id: &str,
        expected: &PlanDocument,
        revision: PlanReviewRevision,
        before: &RenderedPlan,
        annotation: Vec<ReviewAnnotation>,
    ) -> Result<(PlanDocument, RenderedPlan, String)> {
        let gate = self.working_document_gate(session_id, &expected.plan_id)?;
        let _guard = gate
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("plan mutation gate poisoned"))?;
        if self.read_working_document(session_id, &expected.plan_id)? != *expected {
            return Err(WorkingDocumentChangedError.into());
        }
        let path = self
            .plan_dir(session_id, &revision.document.plan_id)
            .join("working.json");
        let (document, rendered, checksum) =
            self.persist_review_draft_locked(session_id, revision)?;
        let (retained, _) = review_annotation::relocate_annotations(before, &rendered, annotation);
        if !retained.is_empty() {
            review_annotation::ReviewAnnotationStore::open(path.clone(), digest(&fs::read(path)?))?
                .replace(retained)?;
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

    /// Resolve the physical editable path for plan review.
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

/// Remove the plan files of a session proven unreachable by the history sweep.
pub(crate) fn remove_session_plan_files(state_root: &Path, session_id: &str) -> Result<()> {
    let mut component = Path::new(session_id).components();
    crate::error::ensure!(
        !session_id.contains(['/', '\\', ':'])
            && !session_id.ends_with(['.', ' '])
            && matches!(component.next(), Some(std::path::Component::Normal(_)))
            && component.next().is_none(),
        "invalid Harness session identifier"
    );
    for name in ["plans", authoring::AUTHORING_ROOT] {
        let parent = state_root.join(name);
        let directory = parent.join(session_id);
        for path in [&parent, &directory] {
            match path.symlink_metadata() {
                Ok(metadata) => crate::error::ensure!(
                    metadata.is_dir() && !crate::history::layout::is_link(path)?,
                    "session plan path is not a plain directory: {}",
                    path.display()
                ),
                Err(error) if error.kind() == std::io::ErrorKind::NotFound => break,
                Err(error) => {
                    return Err(error).with_context(|| format!("inspect {}", path.display()));
                }
            }
            if path == &directory {
                fs::remove_dir_all(path)
                    .with_context(|| format!("delete session plan directory {}", path.display()))?;
            }
        }
    }
    Ok(())
}

fn read_optional_review_file(path: &Path) -> Result<Option<Vec<u8>>> {
    match fs::symlink_metadata(path) {
        Ok(metadata) => {
            crate::error::ensure!(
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
    let content = crate::session::planning::codec::to_vec_pretty(value)?;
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
