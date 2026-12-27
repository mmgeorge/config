use super::*;
use crate::codec;
use crate::error::{Context, Result};
use implementation_report::ReportStore;
use capture_store::CaptureStore;
use review_comments::{ReviewCommentHistory, ReviewCommentSnapshot};
use review_source::{PlanReviewSource, ReviewAccess, SavedReview, read_rendered, read_source};
use forge_plan::SemanticProgress;
use serde::Serialize;
use std::fs;
use std::path::{Path, PathBuf};

pub mod analysis;
pub use analysis::PlanCacheCounts;
mod authoring;
pub(crate) use authoring::PlanAuthoringScope;
pub(crate) mod capture_store;
pub(crate) mod comparison;
pub(crate) struct PreparedPlan {
    pub(crate) record: PlanRecord,
    pub(crate) instruction: forge_provider_api::forge::TurnInput,
}
mod file_write;
pub(crate) use file_write::{PlanFileWrite, PlanRevisionWrite};
pub(crate) mod implementation_report;
mod review_annotation;
pub use review_annotation::ReviewAnnotation;
pub(crate) use review_annotation::resolve_annotations;
pub(crate) mod review_comments;
pub(crate) mod review_source;
mod workspace_design;
pub(crate) use workspace_design::WorkspaceDesign;
pub(crate) use workspace_design::workspace_source;

/// Replace a plan's checks and remove planned tests in one edit.
pub(crate) struct PlanCheckSelection<'selection> {
    pub(crate) invocations: Option<&'selection [forge_protocol::checks::Invocation]>,
    pub(crate) removed_tests: &'selection [PlanTestSelection],
}

use crate::error::WorkingDocumentChangedError;
use file_write::FileReplacement;

/// The canonical document, its rendered review, and the review's navigation index.
const PLAN_FILE_EXTENSIONS: [&str; 3] = ["json", "md", "index.json"];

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
    objects: forge_checkpoint::ObjectStore,
    root: PathBuf,
    state_root: PathBuf,
    workspace: PathBuf,
}

/// A validated and rendered submission, with the working document it replaces.
pub(crate) struct PreparedPlanSubmission {
    session_id: String,
    revision: u32,
    expected: PlanDocument,
    document: PlanDocument,
    rendered: RenderedPlan,
}

impl PlanFileStore {
    /// Get the data root that owns the plan's workspace preferences.
    pub(crate) fn settings_root(&self) -> &Path {
        &self.root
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
        let lease = forge_history::state::StateLease::open(&root)?;
        let state_root = forge_history::state::directory(&root);
        Self::with_state(root, workspace.into(), state_root, lease)
    }

    /// Use the disposable directory and lease selected by a validated history store.
    pub(crate) fn with_state(
        root: PathBuf,
        workspace: PathBuf,
        state_root: PathBuf,
        lease: forge_history::state::StateLease,
    ) -> Result<Self> {
        let root = dunce::canonicalize(root)?;
        Ok(Self {
            analysis: Default::default(),
            objects: forge_checkpoint::ObjectStore::with_lease(lease)?,
            root,
            state_root: dunce::canonicalize(state_root)?,
            workspace,
            implementation_report_cache: Default::default(),
            review_cache: Default::default(),
        })
    }

    /// Share immutable report contents without copying them into durable exchanges.
    pub fn implementation_report(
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
    pub(crate) fn write_working_document(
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

    fn write_working_document_locked(
        &self,
        session_id: &str,
        plan_id: &str,
        document: &PlanDocument,
    ) -> Result<PathBuf> {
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

    /// Rename a symbol in `document` and get its previous name with the edited files.
    pub(crate) fn rename_symbol(
        &self,
        session_id: &str,
        document: &PlanDocument,
        identity: &str,
        name: &str,
    ) -> Result<(String, PlanRevisionWrite)> {
        let index =
            references::PlanReferenceIndex::from_design(&document.design, &self.workspace, false)?;
        let (_, definition) = index.rename_definition(document, identity)?;
        let renamed = index.renamed(document, identity, name)?;
        let edit = self.prepare_review_edit(session_id, document, renamed)?;
        Ok((definition.name, edit))
    }

    /// Render a validated draft for review, outside the mutation gates.
    pub(crate) fn prepare_submission(
        &self,
        session_id: &str,
        revision: u32,
        expected: PlanDocument,
        document: PlanDocument,
    ) -> Result<PreparedPlanSubmission> {
        document.require_draft(&expected)?;

        // The workspace and its checks can change after the tool validated the draft.
        let design = &document.design;
        design.check_workspace(&self.workspace)?;
        let configuration = crate::settings::checks::load_effective(&self.workspace, &self.root)?;
        crate::error::ensure!(
            design.check_configuration.as_ref() == Some(&configuration),
            crate::HarnessError::PlanChecksChanged
        );
        let rendered = self.render_validated_review(&document)?;
        Ok(PreparedPlanSubmission {
            session_id: session_id.into(),
            revision,
            expected,
            document,
            rendered,
        })
    }

    /// Get the files of a submission while its draft and working document are still current.
    pub(crate) fn save_submission(
        &self,
        prepared: PreparedPlanSubmission,
    ) -> Result<PlanRevisionWrite> {
        let PreparedPlanSubmission {
            session_id,
            revision,
            expected,
            document,
            rendered,
        } = prepared;
        self.prepare_revision(
            &session_id,
            &expected,
            PlanReviewRevision::new(&expected.plan_id, document, rendered)?,
            Some(revision),
        )
    }

    /// Get the files of a validated amendment while the working document is still `current`.
    pub(crate) fn submit_execution_revision(
        &self,
        session_id: &str,
        revision: u32,
        current: &PlanDocument,
        document: PlanDocument,
    ) -> Result<PlanRevisionWrite> {
        document.validate_amendment(&self.workspace)?;
        resolution_deadline::ResolutionDeadline::check()?;
        let rendered = self.render_review(&document)?;
        resolution_deadline::ResolutionDeadline::check()?;
        self.prepare_revision(
            session_id,
            current,
            PlanReviewRevision::new(&current.plan_id, document, rendered)?,
            Some(revision),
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
        let rendered = design_review::render(document)?;
        self.review_cache.remember(&PlanReviewRevision::new(
            &document.plan_id,
            document.clone(),
            rendered.clone(),
        )?)?;
        Ok(rendered)
    }

    /// Get the files of a review edit, with the comments moved to the rows it leaves.
    fn prepare_review_edit(
        &self,
        session_id: &str,
        expected: &PlanDocument,
        mut document: PlanDocument,
    ) -> Result<PlanRevisionWrite> {
        let rendered = design_review::render(&document)?;
        authoring::prepare_review(self, session_id, &mut document)?;
        let comments = self.review_comment_snapshot(session_id, &expected.plan_id)?;
        let mut edit = self.prepare_revision(
            session_id,
            expected,
            PlanReviewRevision::new(&expected.plan_id, document, rendered)?,
            None,
        )?;
        comments.carry_into_edit(&mut edit)?;
        Ok(edit)
    }

    /// Get the files that publish `review` while the working document is still `expected`.
    ///
    /// `submitted` also freezes the revision under that number.
    fn prepare_revision(
        &self,
        session_id: &str,
        expected: &PlanDocument,
        review: PlanReviewRevision,
        submitted: Option<u32>,
    ) -> Result<PlanRevisionWrite> {
        let gate = self.working_document_gate(session_id, &expected.plan_id)?;
        let _guard = gate
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("plan mutation gate poisoned"))?;
        if self.read_working_document(session_id, &expected.plan_id)? != *expected {
            return Err(WorkingDocumentChangedError.into());
        }
        // A submission was imported from the current draft. An edit rewrites the draft that the
        // reviewed document was imported from.
        let draft = if submitted.is_some() {
            &review.document
        } else {
            expected
        };
        let files = self.revision_files(
            session_id,
            draft,
            &review.document,
            &review.rendered,
            submitted,
        )?;
        Ok(PlanRevisionWrite {
            files: PlanFileWrite::new(gate.clone(), files),
            document: review.document,
            rendered: review.rendered,
            digest: review.saved_digest,
        })
    }

    /// Get the accepted revision's files, replacing the rejected amendment in `reviewed`.
    pub(crate) fn restore_revision(
        &self,
        session_id: &str,
        revision: u32,
        reviewed: &review_source::PlanReviewSource,
    ) -> Result<PlanFileWrite> {
        let plan_id = &reviewed.document.plan_id;
        let gate = self.working_document_gate(session_id, plan_id)?;
        let _guard = gate
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("plan mutation gate poisoned"))?;
        self.require_reviewed(session_id, reviewed)?;
        let accepted = self.submitted_document_path(session_id, plan_id, revision);
        let working = self.working_path(session_id, plan_id);
        let files = PLAN_FILE_EXTENSIONS
            .into_iter()
            .map(|extension| {
                FileReplacement::read(
                    working.with_extension(extension),
                    fs::read(accepted.with_extension(extension))?,
                )
            })
            .collect::<Result<_>>()?;
        Ok(PlanFileWrite::new(gate.clone(), files))
    }

    /// Get the files that freeze an edited review as a submitted revision.
    pub(crate) fn submit_reviewed_revision(
        &self,
        session_id: &str,
        revision: u32,
        reviewed: &review_source::PlanReviewSource,
    ) -> Result<PlanFileWrite> {
        let gate = self.working_document_gate(session_id, &reviewed.document.plan_id)?;
        let _guard = gate
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("plan mutation gate poisoned"))?;
        self.require_reviewed(session_id, reviewed)?;
        let files = self.revision_files(
            session_id,
            &reviewed.document,
            &reviewed.document,
            &reviewed.rendered,
            Some(revision),
        )?;
        Ok(PlanFileWrite::new(gate.clone(), files))
    }

    /// Require that the working files still hold the review the user decided on.
    fn require_reviewed(
        &self,
        session_id: &str,
        reviewed: &review_source::PlanReviewSource,
    ) -> Result<()> {
        let document = &reviewed.document;
        let checksum = forge_plan::digest_serialized(document)?;
        let current = self.capture_review_source(session_id, &document.plan_id, None, &checksum)?;
        crate::error::ensure!(
            current.rendered == self.render_review(&current.document)?
                && current.document == *document
                && current.saved_digest == reviewed.saved_digest,
            "working plan changed before the review decision"
        );
        Ok(())
    }

    /// Pair the current contents of each plan file with the contents of a new revision.
    fn revision_files(
        &self,
        session_id: &str,
        draft: &PlanDocument,
        document: &PlanDocument,
        rendered: &RenderedPlan,
        submitted: Option<u32>,
    ) -> Result<Vec<FileReplacement>> {
        let working = self.working_path(session_id, &document.plan_id);
        let submitted = submitted
            .map(|revision| self.submitted_document_path(session_id, &document.plan_id, revision));
        let mut files = authoring::draft_replacements(self, session_id, draft, document)?;
        for (extension, target) in PLAN_FILE_EXTENSIONS.into_iter().zip([
            codec::to_vec_pretty(document)?,
            rendered.markdown.as_bytes().to_vec(),
            codec::to_vec_pretty(&rendered.navigation)?,
        ]) {
            if let Some(submitted) = &submitted {
                files.push(FileReplacement::read(
                    submitted.with_extension(extension),
                    target.clone(),
                )?);
            }
            files.push(FileReplacement::read(
                working.with_extension(extension),
                target,
            )?);
        }
        Ok(files)
    }

    fn committed_plan(&self, plan_id: &str) -> Result<Option<PlanRecord>> {
        if !forge_history::state::database(&self.root).exists() {
            return Ok(None);
        }
        crate::history::ReadStore::current(&self.root)?.load_plan(plan_id)
    }

    /// Get the files that remove planned tests, without changing declarations or project files.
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
    ) -> Result<PlanRevisionWrite> {
        self.update_checks(
            session_id,
            plan_id,
            expected_version,
            expected_digest,
            PlanCheckSelection {
                invocations: None,
                removed_tests: selected,
            },
        )
        .await
    }

    /// Get the files that change the check selection and remove tests, keeping review comments.
    pub(crate) async fn update_checks(
        &self,
        session_id: &str,
        plan_id: &str,
        expected_version: u64,
        expected_digest: &str,
        selection: PlanCheckSelection<'_>,
    ) -> Result<PlanRevisionWrite> {
        let PlanCheckSelection {
            invocations,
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
        let design = &mut document.design;
        if let Some(requests) = invocations {
            let configuration = design
                .check_configuration
                .as_ref()
                .context("plan has no configured checks")?;
            let mut names = Vec::new();
            for request in requests {
                let definition = configuration
                    .definition(&request.check)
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
        if !tests.is_empty() {
            test_selection::remove(&mut design.document.tests, tests)?;
            design_artifact::revert_authored(PlanArtifact::Tests, design);
        }
        design.check_preview = super::checks::preview_plan(design)?;
        design.check_preview_source = design.check_preview_fingerprint()?;
        document.version = document
            .version
            .checked_add(1)
            .context("plan version exhausted")?;
        self.prepare_review_edit(session_id, &original, document)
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

    /// Resolve the physical editable path for plan review.
    pub fn working_path(&self, session_id: &str, plan_id: &str) -> PathBuf {
        self.plan_dir(session_id, plan_id).join("working.md")
    }

    pub(crate) fn plan_dir(&self, session_id: &str, plan_id: &str) -> PathBuf {
        self.state_root.join("plans").join(session_id).join(plan_id)
    }

    pub(crate) fn prepare_entry(
        &self,
        session_id: &str,
        request: String,
        document: Option<PlanDocument>,
        now_ms: i64,
    ) -> Result<PreparedPlan> {
        crate::error::ensure!(!request.trim().is_empty(), "task objective is required");
        let checks_ready = forge_checks::ConfigSnapshot::load(&self.workspace).is_ok();
        let seeded = document.is_some();
        let mut document = match document {
            Some(document) => document,
            None => PlanDocument {
                schema_version: PLAN_SCHEMA_VERSION,
                version: 1,
                plan_id: uuid::Uuid::new_v4().to_string(),
                title: PROVISIONAL_PLAN_TITLE.into(),
                prompt: request.clone(),
                design: DeclarationDesign::open_draft(&self.workspace)?,
            },
        };
        // Capture fresh evidence for an explicitly forked or replanned document.
        if seeded {
            let design = &mut document.design;
            let previous_source = design.source_fingerprint()?;
            let paths = design
                .baseline
                .keys()
                .chain(design.proposed_source.keys())
                .cloned()
                .collect::<std::collections::BTreeSet<_>>();
            let mut baseline = std::collections::BTreeMap::new();
            for path in paths {
                if let Some(source) = workspace_source(&self.workspace, &path)? {
                    let file = design.capture_baseline(&path, &source)?;
                    baseline.insert(path, file);
                }
            }
            design.baseline = baseline;
            design.check_configuration = None;
            design.check_preview.clear();
            design.check_preview_source.clear();
            design.authoring_fingerprint = None;
            if design.source_fingerprint()? != previous_source {
                design.parsed = None;
            }
        }
        // The task section names the plan and its directory, so the first planning input is the
        // user's request alone.
        let instruction = if checks_ready {
            PlanPrompt::draft(&request)
        } else {
            PlanPrompt::checks_setup(&request)
        };
        let working_path =
            self.create_working_document(session_id, &document.plan_id, &document)?;
        if checks_ready {
            self.authoring_create(session_id, &document)?;
        }
        Ok(PreparedPlan {
            record: PlanRecord {
                id: document.plan_id,
                session_id: session_id.into(),
                request,
                title: document.title,
                state: if checks_ready {
                    PlanState::Generating
                } else {
                    PlanState::ConfiguringChecks
                },
                working_path: working_path.to_string_lossy().into_owned(),
                document_version: document.version,
                model_revision: 0,
                submitted_version: None,
                accepted_revision: None,
                user_revision: 0,
                manual_changes: Vec::new(),
                unplaced_review_comments: Vec::new(),
                review_digest: None,
                accepted_digest: None,
                review: None,
                generation: Default::default(),
                created_at_ms: now_ms,
                updated_at_ms: now_ms,
            },
            instruction,
        })
    }

    /// Locate the writable report draft for a single execution across its amendments.
    pub(crate) fn report_directory(&self, session_id: &str, execution_id: &str) -> PathBuf {
        self.authoring_directory(session_id, "executions")
            .join(execution_id)
    }

    /// Get the authoring root, which contains no host-owned metadata or snapshots.
    pub(crate) fn authoring_directory(&self, session_id: &str, plan_id: &str) -> PathBuf {
        self.state_root
            .join(authoring::AUTHORING_ROOT)
            .join(session_id)
            .join(plan_id)
    }

    /// Detect saved design content beyond the files generated for a new plan.
    pub(crate) fn authoring_has_draft(&self, session_id: &str, plan_id: &str) -> Result<bool> {
        let directory = self.authoring_directory(session_id, plan_id);
        if !directory.try_exists()? {
            return Ok(false);
        }
        let contents = authoring::read_directory(&directory, Some(&self.analysis))?;
        for artifact in [
            PlanArtifact::Overview,
            PlanArtifact::Flows,
            PlanArtifact::Tests,
            PlanArtifact::Walkthrough,
        ] {
            let path = authoring::artifact_file(artifact);
            if contents.get(&path).is_some_and(|text| {
                let text = text.trim();
                !text.is_empty() && (artifact != PlanArtifact::Walkthrough || text != "[]")
            }) {
                return Ok(true);
            }
        }
        let baseline = self
            .captures(session_id, plan_id)
            .baseline(Some(&self.analysis))?;
        let changed_proposal = contents.iter().any(|(path, text)| {
            path.strip_prefix("files/")
                .is_some_and(|path| baseline.get(path).is_none_or(|file| file.text != *text))
        });
        let planned_deletion = baseline
            .keys()
            .any(|path| !contents.contains_key(&format!("files/{path}")));
        Ok(changed_proposal || planned_deletion)
    }

    /// Create the initial editable tree without replacing an existing draft.
    pub(crate) fn authoring_create(&self, session_id: &str, document: &PlanDocument) -> Result<()> {
        let design = &document.design;
        let destination = self.authoring_directory(session_id, &document.plan_id);
        crate::error::ensure!(
            !destination.exists(),
            "planning directory already exists: {}",
            destination.display()
        );
        let parent = destination
            .parent()
            .context("planning directory has no parent")?;
        fs::create_dir_all(parent)?;
        let temporary = tempfile::Builder::new()
            .prefix("creating-")
            .tempdir_in(parent)?;
        let directory = temporary.path();
        fs::create_dir_all(directory.join("docs"))?;
        fs::create_dir_all(directory.join("files"))?;
        for artifact in PlanArtifact::AUTHORED {
            write_text_atomically(
                &directory.join(authoring::artifact_file(artifact)),
                &design_artifact_text(artifact, design)?,
            )?;
        }
        for (path, text) in &design.proposed_source {
            let destination = authoring::checked_destination(&directory.join("files"), path)?;
            fs::create_dir_all(destination.parent().context("proposal has no parent")?)?;
            write_text_atomically(&destination, text)?;
        }
        self.captures(session_id, &document.plan_id)
            .seed(&design.baseline)?;
        fs::rename(directory, destination)?;
        self.authoring_progress(session_id, document)?;
        Ok(())
    }

    /// Observe ordinary file progress once and determine whether review needs resubmission.
    pub(crate) fn authoring_progress(
        &self,
        session_id: &str,
        document: &PlanDocument,
    ) -> Result<(bool, bool)> {
        let directory = self.authoring_directory(session_id, &document.plan_id);
        if !directory.try_exists()? {
            crate::error::ensure!(
                document.design.authoring_fingerprint.is_none(),
                "submitted planning directory is missing"
            );
            return Ok((false, false));
        }
        let fingerprint = authoring::observe_draft(self, session_id, &document.plan_id, Some(&self.analysis))?
            .fingerprint()?;
        let path = self
            .plan_dir(session_id, &document.plan_id)
            .join("draft-observation.json");
        let previous: Option<String> = match fs::read(&path) {
            Ok(bytes) => Some(codec::from_slice(&bytes)?),
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => None,
            Err(error) => return Err(error).context("read planning progress"),
        };
        let changed = previous.as_ref() != Some(&fingerprint);
        if changed {
            write_json_atomically(&path, &fingerprint)?;
        }
        let dirty = document.design.authoring_fingerprint.as_ref() != Some(&fingerprint);
        Ok((changed, dirty))
    }

    /// Read every editable input and bind its raw bytes to a deterministic fingerprint.
    pub(crate) fn authoring_import(
        &self,
        session_id: &str,
        original: &PlanDocument,
    ) -> Result<PlanDocument> {
        authoring::import_draft(self, session_id, original, None)
    }

    /// Reject acceptance or publication when editable bytes no longer match their snapshot.
    pub(crate) fn authoring_require_current(
        &self,
        session_id: &str,
        document: &PlanDocument,
    ) -> Result<()> {
        if document.design.authoring_fingerprint.is_none() {
            return Ok(());
        }
        authoring::observe_draft(self, session_id, &document.plan_id, None)?
            .require_matches(document)
    }

    fn captures(&self, session: &str, plan: &str) -> CaptureStore<'_> {
        CaptureStore {
            directory: self.plan_dir(session, plan),
            objects: &self.objects,
        }
    }

    /// Compare the workspace now with the revision an unfinished execution implements.
    pub(crate) fn compare_execution(
        &self,
        execution: &PlanExecutionRecord,
    ) -> Result<SemanticProgress> {
        let design = self
            .read_submitted_document(
                &execution.session_id,
                &execution.plan_id,
                execution.revision,
            )?
            .design;
        let mut progress = self
            .analysis
            .clone()
            .run(|| comparison::scan_progress(&design, &self.workspace))?;
        if execution.baseline_checkpoint.is_none() {
            progress.warning.push(comparison::CHECKPOINT_WARNING.into());
        }
        Ok(progress)
    }

    /// Read which comments and edits prompts carried for the current model revision.
    pub(crate) fn review_comment_history(&self, plan: &PlanRecord) -> Result<ReviewCommentHistory> {
        let history = review_comments::read_history(&self.plan_dir(&plan.session_id, &plan.id))?;
        Ok(if history.model_revision == plan.model_revision {
            history
        } else {
            ReviewCommentHistory::default()
        })
    }

    /// Record that a prompt to the planner carried every review comment and edit now pending.
    pub(crate) fn record_sent_review(&self, plan: &PlanRecord) -> Result<()> {
        let mut history = self.review_comment_history(plan)?;
        history.record_prompt(
            plan,
            self.review_comment_snapshot(&plan.session_id, &plan.id)?
                .annotation
                .into_iter()
                .map(|annotation| annotation.id),
        );
        let directory = self.plan_dir(&plan.session_id, &plan.id);
        write_json_atomically(&directory.join(review_comments::HISTORY_FILE), &history)
    }

    /// Read the saved review annotations of the current working document and the rendered rows
    /// they name, before a submission replaces that document.
    pub(crate) fn review_comment_snapshot(
        &self,
        session_id: &str,
        plan_id: &str,
    ) -> Result<ReviewCommentSnapshot> {
        let directory = self.plan_dir(session_id, plan_id);
        review_comments::read_snapshot(&directory)
    }

    /// Recreate a review only from the session's committed report, never the live checkout.
    pub(crate) fn capture_report(
        &self,
        report: &implementation_report::ImplementationReport,
        session: &str,
        id: &str,
    ) -> Result<PlanReviewSource> {
        let document = report.review_document(id)?;
        let bytes = codec::to_vec(&document)?;
        let checksum = digest(&bytes);
        let directory = self
            .state_root
            .join("execution-reviews")
            .join(session)
            .join(&checksum);
        let path = directory.join("working.md");
        let rendered = if path.with_extension("index.json").try_exists()? {
            read_rendered(&path, &path.with_extension("index.json"))?
        } else {
            let rendered = self
                .analysis
                .clone()
                .run(|| design_review::render(&document))?;
            std::fs::create_dir_all(&directory)?;
            // Annotation saves verify the source digest against this read-only report.
            write_bytes_atomically(&path.with_extension("json"), &bytes)?;
            write_text_atomically(&path, &rendered.markdown)?;
            // Saved comments name rows of this rendering. Later opens reuse it once the index exists.
            write_json_atomically(&path.with_extension("index.json"), &rendered.navigation)?;
            rendered
        };
        Ok(PlanReviewSource::new(
            ReviewAccess::Report,
            std::sync::Arc::new(SavedReview),
            self.analysis.declarations.clone(),
            path,
            self.workspace.clone(),
            PlanReviewRevision::from_saved(document, rendered, checksum)?,
        ))
    }

    /// Capture a submitted revision independently of the mutable working document.
    pub(crate) fn capture_revision_source(
        &self,
        session_id: &str,
        plan_id: &str,
        revision: u32,
    ) -> Result<PlanReviewSource> {
        crate::error::ensure!(revision > 0, "plan revision must be positive");
        let path = self
            .plan_dir(session_id, plan_id)
            .join("revisions")
            .join(format!("submitted-{revision:04}.json"));
        let submitted = read_source(&path)?;
        let document: PlanDocument = codec::from_slice(&submitted)?;
        crate::error::ensure!(
            document.plan_id == plan_id,
            "submitted plan identity changed"
        );
        let saved = read_rendered(
            &path.with_extension("md"),
            &path.with_extension("index.json"),
        )?;
        Ok(PlanReviewSource::new(
            ReviewAccess::Historical,
            std::sync::Arc::new(SavedReview),
            self.analysis.declarations.clone(),
            path.with_extension("md"),
            self.workspace.clone(),
            PlanReviewRevision::from_saved(document, saved, digest(&submitted))?,
        ))
    }

    /// Capture the checked working review, using a submitted baseline or the current draft when absent.
    pub(crate) fn capture_review_source(
        &self,
        session_id: &str,
        plan_id: &str,
        revision: Option<u32>,
        expected_digest: &str,
    ) -> Result<PlanReviewSource> {
        let directory = self.plan_dir(session_id, plan_id);
        let working = read_source(&directory.join("working.json"))?;
        let document: PlanDocument = codec::from_slice(&working)?;
        crate::error::ensure!(
            document.plan_id == plan_id,
            "reviewed plan identity changed"
        );
        crate::error::ensure!(
            forge_plan::digest_serialized(&document)? == expected_digest,
            "the saved plan files do not match the plan record; submit the plan again to replace them"
        );
        let physical = directory.join("working.md");
        let navigation_path = if let Some(revision) = revision {
            let submitted_path = directory
                .join("revisions")
                .join(format!("submitted-{revision:04}.json"));
            let submitted = read_source(&submitted_path)?;
            if submitted != working {
                let submitted: PlanDocument = codec::from_slice(&submitted)?;
                crate::error::ensure!(
                    forge_plan::digest_serialized(&submitted)? == expected_digest,
                    "submitted plan bytes changed after review"
                );
            }
            crate::error::ensure!(
                read_source(&physical)? == read_source(&submitted_path.with_extension("md"))?,
                "physical plan review changed after the submitted revision"
            );
            submitted_path.with_extension("index.json")
        } else {
            directory.join("working.index.json")
        };
        let rendered = read_rendered(&physical, &navigation_path)?;
        Ok(PlanReviewSource::new(
            ReviewAccess::Working,
            std::sync::Arc::new(SavedReview),
            self.analysis.declarations.clone(),
            physical,
            self.workspace.clone(),
            PlanReviewRevision::from_saved(document, rendered, digest(&working))?,
        ))
    }

    #[cfg(any(test, feature = "test-fixtures"))]
    /// Freeze the working document as a submitted revision, supplying the check configuration
    /// and declaration evidence that `plan_submit` seals into a real submission.
    pub fn submit_document_revision(
        &self,
        session_id: &str,
        plan_id: &str,
        revision: u32,
        expected_version: u64,
    ) -> Result<(PlanDocument, RenderedPlan, String)> {
        let revision = self.document_revision(session_id, plan_id, revision, expected_version)?;
        revision.files.write()?;
        Ok((revision.document, revision.rendered, revision.digest))
    }

    #[cfg(any(test, feature = "test-fixtures"))]
    /// Prepare the submission that [`Self::submit_document_revision`] writes.
    pub(crate) fn document_revision(
        &self,
        session_id: &str,
        plan_id: &str,
        revision: u32,
        expected_version: u64,
    ) -> Result<PlanRevisionWrite> {
        let original = self.read_working_document(session_id, plan_id)?;
        crate::error::ensure!(
            original.version == expected_version,
            "fixture plan version changed"
        );
        let mut document = original.clone();
        let design = &mut document.design;
        design.check_configuration = Some(crate::settings::checks::load_effective(
            &self.workspace,
            &self.root,
        )?);
        let report =
            forge_plan::declaration::DeclarationResolver::planned(&self.workspace, design, false)?
                .validate(design)?;
        report.ensure_valid()?;
        design.parsed_mut()?.validation = Some(report);
        let rendered = self.render_review(&document)?;
        let review = PlanReviewRevision::new(plan_id, document, rendered)?;
        self.prepare_revision(session_id, &original, review, Some(revision))
    }
}

/// Remove a submitted revision proven unreachable by an owned history snapshot.
pub(crate) fn remove_unreachable_submitted_revision(
    state_root: &Path,
    session_id: &str,
    plan_id: &str,
    revision: u32,
) -> Result<()> {
    for identity in [session_id, plan_id] {
        let path = Path::new(identity);
        crate::error::ensure!(
            !identity.contains(['/', '\\', ':'])
                && !identity.ends_with(['.', ' '])
                && matches!(
                    path.components().next(),
                    Some(std::path::Component::Normal(_))
                ),
            "invalid submitted revision owner"
        );
    }
    let mut directory = state_root.to_path_buf();
    for component in ["plans", session_id, plan_id, "revisions"] {
        directory.push(component);
        match fs::symlink_metadata(&directory) {
            Ok(metadata) => crate::error::ensure!(
                metadata.is_dir() && !forge_history::layout::is_link(&directory)?,
                "submitted revision directory is not a plain directory: {}",
                directory.display()
            ),
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => return Ok(()),
            Err(error) => {
                return Err(error).with_context(|| format!("inspect {}", directory.display()));
            }
        }
    }
    for extension in PLAN_FILE_EXTENSIONS {
        let path = directory.join(format!("submitted-{revision:04}.{extension}"));
        match fs::symlink_metadata(&path) {
            Ok(metadata) => crate::error::ensure!(
                metadata.is_file() && !forge_history::layout::is_link(&path)?,
                "submitted revision artifact is not a regular file: {}",
                path.display()
            ),
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => continue,
            Err(error) => {
                return Err(error).with_context(|| format!("inspect {}", path.display()));
            }
        }
        fs::remove_file(&path)
            .with_context(|| format!("reclaim submitted revision {}", path.display()))?;
    }
    Ok(())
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
                    metadata.is_dir() && !forge_history::layout::is_link(path)?,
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
    let content = codec::to_vec_pretty(value)?;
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
