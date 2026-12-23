use super::PlanNavigationAnchor;
use super::review_annotation::{AnnotationSession, ReviewAnnotation};
use super::review_source::PlanReviewSource;
use crate::error::{Context, Result, ensure};
use forge_buffer::admission::{DocumentAdmission, DocumentAdmissionStore};
use forge_buffer::block::{BlockAnchor, TextPosition};
use forge_buffer::document::BufferDocument;
use forge_buffer::identity::{BlockId, DocumentId, InputSequence, TargetId, ViewId};
use forge_buffer::input::DocumentInput;
use forge_buffer::patch::BufferSnapshot;
use forge_buffer::view::DocumentViews;
use forge_buffer::width::WidthProfile;
use forge_diff::DiffVisibility;
use forge_diff_view::view::{DiffCapabilities, DiffPresentation, DiffViewOptions};
use std::collections::HashMap;
use std::sync::{Arc, Mutex};

/// An owned editor response that can leave the review lock before encoding.
#[derive(serde::Serialize)]
#[serde(transparent)]
pub struct ReviewDelivery(Delivery);

#[derive(serde::Serialize)]
#[serde(untagged)]
enum Delivery {
    OpenedReview(Box<OpenedReview>),
    ReviewUpdate(Box<ReviewUpdate>),
    ReviewPatch(Box<ReviewPatch>),
    File(Box<FileDelivery>),
    FilterUpdate(Box<FilterUpdate>),
    ReferenceJump(Box<ReferenceJump>),
    ReviewAction(Box<ReviewAction>),
    DefinitionResult(Box<DefinitionResult>),
    ReferenceList(Box<ReferenceList>),
    EntityDescription(Box<EntityDescription>),
}

impl WalkthroughDelivery {
    pub fn jump(&self) -> Option<&BlockAnchor> {
        self.navigation.as_ref().map(|nav| &nav.jump)
    }
}

impl OpenedReview {
    pub fn saved_source_digest(&self) -> &str {
        &self.state.saved_source_digest
    }
}

impl ReviewDelivery {
    pub fn opened(&self) -> Option<&OpenedReview> {
        if let Delivery::OpenedReview(open) = &self.0 {
            Some(open)
        } else {
            None
        }
    }
    pub fn into_opened(self) -> Option<OpenedReview> {
        if let Delivery::OpenedReview(open) = self.0 {
            Some(*open)
        } else {
            None
        }
    }
    fn change(&self) -> Option<&ReviewPatch> {
        match &self.0 {
            Delivery::ReviewUpdate(update) => Some(&update.change),
            Delivery::ReviewPatch(change) => Some(change),
            Delivery::File(file) => file.change.as_ref(),
            Delivery::FilterUpdate(update) => Some(&update.change),
            Delivery::ReferenceJump(reference) => Some(&reference.change),
            _ => None,
        }
    }
    pub fn patch(&self) -> Option<&forge_buffer::patch::BufferPatch> {
        self.change()?.patch.as_ref()
    }
    pub fn jump(&self) -> Option<&BlockAnchor> {
        match &self.0 {
            Delivery::ReviewAction(action) => match action.as_ref() {
                ReviewAction::Jump(anchor) => Some(anchor),
                _ => None,
            },
            Delivery::EntityDescription(entity) => entity.jump.as_ref(),
            _ => self.change()?.jump.as_ref(),
        }
    }
    pub fn annotation(&self) -> Option<&[ReviewAnnotation]> {
        if let Some(open) = self.opened() {
            return Some(&open.annotation);
        }
        Some(&self.change()?.annotation)
    }
    pub fn saved_source_digest(&self) -> Option<&str> {
        match &self.0 {
            Delivery::OpenedReview(open) => Some(open.saved_source_digest()),
            Delivery::ReviewUpdate(update) => Some(&update.state.saved_source_digest),
            _ => None,
        }
    }

    pub fn preview_count(&self) -> usize {
        if let Delivery::ReviewAction(action) = &self.0
            && let ReviewAction::Rename { preview, .. } = action.as_ref()
        {
            return preview.len();
        }
        0
    }
}

#[derive(serde::Serialize)]
struct ReviewState {
    saved_source_digest: String,
    version: u64,
    public_only: bool,
    show_tests: bool,
    show_imports: bool,
    walkthrough: WalkthroughProgress,
    checks: Vec<forge_plan::design::CheckOption>,
    submission_warnings: Option<forge_plan::SubmissionWarnings>,
    submission_warning_status: (),
}

#[derive(serde::Serialize)]
pub struct OpenedReview {
    pub snapshot: BufferSnapshot,
    plan_id: String,
    path: std::path::PathBuf,
    diff_view: DiffViewOptions,
    diff_capabilities: DiffCapabilities,
    pub annotation: Vec<ReviewAnnotation>,
    pub source_edit: SourceChanges,
    #[serde(flatten)]
    state: ReviewState,
}

#[derive(serde::Serialize)]
struct ReviewPatch {
    patch: Option<forge_buffer::patch::BufferPatch>,
    source_edit: SourceChanges,
    annotation: Vec<ReviewAnnotation>,
    #[serde(skip_serializing_if = "Option::is_none")]
    jump: Option<BlockAnchor>,
}

/// A deferred file load may finish after the active cursor has moved. Keep the committed
/// patch independent of any walkthrough jump and release the document lock before delivery.
#[derive(Default, serde::Serialize)]
struct FileDelivery {
    #[serde(flatten)]
    change: Option<ReviewPatch>,
}

#[derive(serde::Serialize)]
struct ReviewUpdate {
    #[serde(flatten)]
    change: ReviewPatch,
    #[serde(flatten)]
    state: ReviewState,
}

#[derive(serde::Serialize)]
struct FilterUpdate {
    #[serde(flatten)]
    change: ReviewPatch,
    public_only: bool,
    show_tests: bool,
    show_imports: bool,
    diff_view: DiffViewOptions,
    diff_capabilities: DiffCapabilities,
}

#[derive(serde::Serialize)]
struct ReferenceJump {
    #[serde(flatten)]
    change: ReviewPatch,
    demand_file: Option<String>,
}

#[derive(serde::Serialize)]
pub struct ReviewSubmission {
    pub plan_id: String,
    pub digest: String,
    pub saved_source_digest: String,
    pub annotations: Vec<forge_plan::PlanAnnotationInput>,
}

#[derive(serde::Serialize)]
pub struct WalkthroughDelivery {
    #[serde(flatten)]
    body: FileDelivery,
    #[serde(flatten)]
    navigation: Option<WalkthroughJump>,
}

#[derive(serde::Serialize)]
struct WalkthroughJump {
    jump: BlockAnchor,
    reveal: BlockAnchor,
    walkthrough: WalkthroughProgress,
}

#[derive(serde::Serialize, serde::Deserialize)]
struct WalkthroughProgress {
    step: usize,
    total: usize,
}

#[derive(serde::Serialize)]
struct RenameOccurrence {
    block: BlockId,
    #[serde(skip_serializing_if = "Option::is_none")]
    row: Option<usize>,
    column: usize,
    length: usize,
}

#[derive(serde::Serialize)]
struct SymbolChoice {
    index: usize,
    label: String,
}

#[derive(serde::Serialize)]
#[serde(rename_all = "snake_case")]
enum ReviewAction {
    Message(String),
    Jump(BlockAnchor),
    Schema(BufferSnapshot),
    Source {
        path: std::path::PathBuf,
        line: u32,
        column: u32,
    },
    WorkspaceDefinition(super::WorkspaceDefinition),
    MarkdownLink(String),
    SymbolChoices(Vec<SymbolChoice>),
    WorkspaceSymbol {
        name: String,
        workspace: std::path::PathBuf,
        excluded: Vec<std::path::PathBuf>,
    },
    Rename {
        symbol: String,
        name: String,
        existing_names: std::collections::BTreeSet<String>,
        expected_version: u64,
        preview: Vec<RenameOccurrence>,
    },
}

#[derive(serde::Serialize)]
struct DefinitionResult {
    source: super::DefinitionLocation,
}

#[derive(serde::Serialize)]
struct ReferenceList {
    references: Vec<super::reference_context::ReferenceEntry>,
    revision: forge_buffer::identity::DocumentRevision,
}

#[derive(serde::Serialize)]
struct EntitySource {
    path: std::path::PathBuf,
    line: usize,
    column: usize,
}

#[derive(serde::Serialize)]
struct EntityDescription {
    anchor: PlanNavigationAnchor,
    source: Option<EntitySource>,
    jump: Option<BlockAnchor>,
    info: Option<BufferSnapshot>,
    entity_name: Option<String>,
    rename_allowed: bool,
    version: u64,
    rustdoc_selection: &'static str,
}

#[derive(Clone, Eq, PartialEq, serde::Serialize)]
pub struct WalkthroughNote {
    heading: String,
    pub body: String,
}

#[derive(Clone, Eq, PartialEq, serde::Serialize)]
pub struct SourceRow {
    id: String,
    source_line: u32,
    test: Option<super::PlanTestSelection>,
    check: Option<String>,
    test_change: Option<super::PlanTestChange>,
    test_file: Option<String>,
    test_summary: Option<TestChangeCounts>,
    #[serde(skip_serializing_if = "Option::is_none")]
    walkthrough_file: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    file_path: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub walkthrough_note: Option<WalkthroughNote>,
}

#[derive(serde::Serialize)]
pub struct SourceChanges {
    pub upsert: Vec<SourceRow>,
    remove: Vec<String>,
}

impl ReadOnlyPlanReview {
    fn review_state(&self) -> Result<ReviewState> {
        let design = self.source.document.design.as_ref();
        Ok(ReviewState {
            saved_source_digest: self.saved_digest().to_owned(),
            version: self.source.document.version,
            public_only: self.source.filter.public_only,
            show_tests: self.source.filter.show_tests,
            show_imports: self.source.filter.show_imports,
            walkthrough: self.walkthrough_progress(),
            checks: design
                .map(|design| design.check_options())
                .transpose()?
                .unwrap_or_default(),
            submission_warnings: design.and_then(|design| design.submission_warnings.clone()),
            submission_warning_status: (),
        })
    }
}

#[derive(Default)]
pub struct PlanReviewStore {
    admission: Arc<DocumentAdmissionStore>,
    document: Mutex<HashMap<DocumentId, (ReadOnlyPlanReview, DocumentAdmission)>>,
    recent_symbols: Mutex<Option<(String, super::review_files::ReviewSymbolCache)>>,
}

#[derive(Clone, Copy, Default, Eq, PartialEq, serde::Serialize)]
struct TestChangeCounts {
    new: usize,
    modified: usize,
    removed: usize,
    reused: usize,
}

impl TestChangeCounts {
    fn add(&mut self, change: super::PlanTestChange) {
        let count = match change {
            super::PlanTestChange::New => &mut self.new,
            super::PlanTestChange::Modified => &mut self.modified,
            super::PlanTestChange::Removed => &mut self.removed,
            super::PlanTestChange::Reused => &mut self.reused,
        };
        *count += 1;
    }
}

impl PlanReviewStore {
    /// Step in authored order and load the destination file before publishing its jump.
    pub async fn walkthrough(
        &self,
        input: &DocumentInput,
        syntax: &Arc<forge_syntax::syntax::SourceAnalysis>,
    ) -> Result<WalkthroughDelivery> {
        let (index, file, digest, deferred) = {
            let mut store = self.document.lock().map_err(|_| {
                crate::error::PlanReviewError::Poisoned("plan review store lock poisoned")
            })?;
            let (review, admission) = store
                .get_mut(&input.document)
                .context("plan review document is closed")?;
            admission.check()?;
            review.validate_input(input)?;
            let total = review.walkthrough.len();
            if total == 0 {
                return Ok(WalkthroughDelivery {
                    body: FileDelivery::default(),
                    navigation: None,
                });
            }
            let cursor = review
                .walkthrough_index(&input.block)
                .or(review.active_step);
            let index = match (input.action.as_str(), cursor) {
                ("walkthrough_next", Some(index)) => (index + 1).min(total - 1),
                ("walkthrough_next", None) => 0,
                ("walkthrough_previous", Some(index)) => index.saturating_sub(1),
                ("walkthrough_previous", None) => total - 1,
                _ => crate::error::bail!("unknown walkthrough action"),
            };
            let file = &review.walkthrough[index].file;
            let deferred = review
                .source
                .files
                .as_ref()
                .is_some_and(|files| !files.loaded.contains(file));
            (
                index,
                file.clone(),
                review.saved_digest().to_owned(),
                deferred,
            )
        };
        let result = if deferred {
            self.load_file(&input.document, &digest, &file, syntax)
                .await?
        } else {
            FileDelivery::default()
        };
        let mut store = self.document.lock().map_err(|_| {
            crate::error::PlanReviewError::Poisoned("plan review store lock poisoned")
        })?;
        let (review, admission) = store
            .get_mut(&input.document)
            .context("plan review document is closed")?;
        admission.check()?;
        // Deliver a committed body patch even when a newer input supersedes the cursor effect.
        if review.saved_digest() == digest && review.view.get(&input.view) == Some(&input.sequence)
        {
            return review.walkthrough_jump(index, result);
        }
        Ok(WalkthroughDelivery {
            body: result,
            navigation: None,
        })
    }

    /// An unfold names the saved revision and file, independently of its current section.
    /// Release the store during syntax analysis and publish against the latest file location.
    pub async fn load_body(
        &self,
        id: &DocumentId,
        digest: &str,
        file: &str,
        syntax: &Arc<forge_syntax::syntax::SourceAnalysis>,
    ) -> Result<ReviewDelivery> {
        Ok(ReviewDelivery(Delivery::File(Box::new(
            self.load_file(id, digest, file, syntax).await?,
        ))))
    }

    async fn load_file(
        &self,
        id: &DocumentId,
        digest: &str,
        file: &str,
        syntax: &Arc<forge_syntax::syntax::SourceAnalysis>,
    ) -> Result<FileDelivery> {
        let sides = {
            let store = self.document.lock().map_err(|_| {
                crate::error::PlanReviewError::Poisoned("plan review store lock poisoned")
            })?;
            let (document, admission) = store.get(id).context("plan review document is closed")?;
            admission.check()?;
            ensure!(
                document.saved_digest() == digest,
                "plan file revision changed"
            );
            let inventory = document
                .source
                .files
                .as_ref()
                .context("plan has no file inventory")?;
            if inventory.loaded.contains(file) {
                return Ok(FileDelivery::default());
            }
            let heading = inventory.files.iter().find(|heading| heading.id == file);
            let paths = heading
                .map(|heading| (&heading.before, &heading.after))
                .or_else(|| {
                    document.source.revealed.iter().find_map(|(path, _, _)| {
                        (file == format!("plan:design:file:{}", super::digest(path.as_bytes())))
                            .then_some((path, path))
                    })
                });
            let design = document
                .source
                .document
                .design
                .as_ref()
                .context("plan has no design")?;
            let parsed = design.parsed()?;
            let mut sides = Vec::new();
            if let Some((before, after)) = paths {
                for (side, path, text, calls) in [
                    (
                        "baseline",
                        before,
                        design.baseline.get(before).map(|file| &file.text),
                        &design.baseline_calls,
                    ),
                    (
                        "proposed",
                        after,
                        parsed.proposed.get(after),
                        &parsed.proposed_calls,
                    ),
                ] {
                    if let Some(text) = text {
                        let presentation = document.source.analysis.clone().run(|| {
                            super::calls::present(
                                path,
                                text,
                                calls.get(path).map(Vec::as_slice).unwrap_or_default(),
                            )
                        })?;
                        sides.push((side, path.clone(), presentation));
                    }
                }
            } else {
                ensure!(
                    design.document.tests.iter().any(|test| file
                        == format!("plan:tests:file:{}", super::digest(test.file.as_bytes()))),
                    "plan file is missing"
                );
            }
            sides
        };
        let mut handles = Vec::new();
        for (side, path, presentation) in sides {
            if let Some(handle) =
                crate::review_source::analyze_review_side(&path, &presentation, syntax, || Ok(()))
                    .await?
            {
                handles.push(((path, side.to_owned()), handle));
            }
        }
        let mut store = self.document.lock().map_err(|_| {
            crate::error::PlanReviewError::Poisoned("plan review store lock poisoned")
        })?;
        let (document, admission) = store
            .get_mut(id)
            .context("plan review document is closed")?;
        admission.check()?;
        ensure!(
            document.saved_digest() == digest,
            "plan file revision changed"
        );
        if document
            .document
            .block_index(&BlockId(file.to_owned()))
            .is_none()
        {
            // A visibility toggle can dismiss an unchanged contextual destination during analysis.
            return Ok(FileDelivery::default());
        }
        document.source.syntax.declaration.extend(handles);
        let result = document.materialize_file(file)?;
        Ok(result)
    }

    /// Reuse the visible prose index for an unchanged revision.
    pub fn reuse_symbols(&self, source: &mut PlanReviewSource) -> Result<()> {
        let digest = source.saved_digest.clone();
        if let Some(files) = source.files.as_mut() {
            let mut recent = self.recent_symbols.lock().map_err(|_| {
                crate::error::PlanReviewError::Poisoned("plan symbol cache lock poisoned")
            })?;
            match recent.as_ref() {
                Some((previous, symbols)) if previous == &digest => files.symbols = symbols.clone(),
                _ => *recent = Some((digest, files.symbols.clone())),
            }
        }
        Ok(())
    }

    pub fn save_annotations(
        &self,
        id: &DocumentId,
        digest: &str,
        annotation: Vec<ReviewAnnotation>,
    ) -> Result<()> {
        let mut store = self.document.lock().map_err(|_| {
            crate::error::PlanReviewError::Poisoned("plan review store lock poisoned")
        })?;
        let (document, admission) = store
            .get_mut(id)
            .context("plan review document is closed")?;
        admission.check()?;
        document.save_annotations(digest, annotation)
    }

    pub fn submission(&self, input: DocumentInput) -> Result<ReviewSubmission> {
        let mut store = self.document.lock().map_err(|_| {
            crate::error::PlanReviewError::Poisoned("plan review store lock poisoned")
        })?;
        let (document, admission) = store
            .get_mut(&input.document)
            .context("plan review document is closed")?;
        admission.check()?;
        document.editable()?.submission(input)
    }

    pub fn admit(&self, id: DocumentId) -> Result<DocumentAdmission> {
        Ok(self.admission.admit(id)?)
    }

    pub fn insert(
        &self,
        mut document: ReadOnlyPlanReview,
        admission: DocumentAdmission,
    ) -> Result<ReviewDelivery> {
        let mut store = self.document.lock().map_err(|_| {
            crate::error::PlanReviewError::Poisoned("plan review store lock poisoned")
        })?;
        admission.check()?;
        let source_edit = document.source_edit();
        let opened = ReviewDelivery(Delivery::OpenedReview(Box::new(OpenedReview {
            snapshot: document.snapshot(),
            plan_id: document.source.document.plan_id.clone(),
            path: document.source.path.clone(),
            diff_view: document.diff_view(),
            diff_capabilities: DiffCapabilities::SemanticOnly,
            annotation: document.annotation.annotation().to_vec(),
            source_edit,
            state: document.review_state()?,
        })));

        store.insert(document.id.clone(), (document, admission));
        Ok(opened)
    }

    /// Reuse analysis for unchanged file sides before preparing a newer plan revision.
    pub fn prepare_update(
        &self,
        id: &DocumentId,
        source: &mut super::review_source::EditableReviewSource,
    ) -> Result<u64> {
        let mut store = self.document.lock().map_err(|_| {
            crate::error::PlanReviewError::Poisoned("plan review store lock poisoned")
        })?;
        let (document, admission) = store
            .get_mut(id)
            .context("plan review document is closed")?;
        admission.check()?;
        document.editable()?.prepare_update(source)
    }

    /// Publish a prepared revision while retaining the document identity and current view choices.
    pub fn update(
        &self,
        id: &DocumentId,
        source: super::review_source::EditableReviewSource,
        expected_version: u64,
    ) -> Result<ReviewDelivery> {
        let mut store = self.document.lock().map_err(|_| {
            crate::error::PlanReviewError::Poisoned("plan review store lock poisoned")
        })?;
        let (document, admission) = store
            .get_mut(id)
            .context("plan review document is closed")?;
        admission.check()?;
        ensure!(
            document.source.document.version == expected_version,
            "plan changed while preparing its projection"
        );
        document.editable()?.update(source)
    }

    /// Prepare only the saved proposal and baseline declaration indexes.
    pub async fn prepare_declaration_jump(&self, input: &DocumentInput) -> Result<()> {
        let store = self.document.lock().map_err(|_| {
            crate::error::PlanReviewError::Poisoned("plan review store lock poisoned")
        })?;
        let (document, admission) = store
            .get(&input.document)
            .context("plan review document is closed")?;
        admission.check()?;
        if document
            .check_input(input)?
            .and_then(|id| document.target.get(&id))
            .is_some_and(|anchor| {
                matches!(
                    anchor.target,
                    super::PlanReviewTarget::File { .. }
                        | super::PlanReviewTarget::InlineSymbol { .. }
                        | super::PlanReviewTarget::MarkdownLink { .. }
                )
            })
        {
            return Ok(());
        }
        let Some(design) = &document.source.document.design else {
            return Ok(());
        };
        if document.source.resolver.get().is_none() {
            let proposed = document.source.analysis.clone().run(|| {
                crate::declaration::DeclarationResolver::planned(
                    &document.source.workspace,
                    design,
                    false,
                )
            })?;
            let baseline = document.source.analysis.clone().run(|| {
                crate::declaration::DeclarationResolver::planned(
                    &document.source.workspace,
                    design,
                    true,
                )
            })?;
            document
                .source
                .resolver
                .set(Mutex::new((proposed, baseline)))
                .map_err(|_| {
                    crate::error::rejected!("declaration resolver was already initialized")
                })?;
        }
        Ok(())
    }

    /// Accept a definition only while its original action and source remain current.
    pub fn definition(
        &self,
        input: &DocumentInput,
        source: &super::WorkspaceDefinition,
        target: &super::DefinitionLocation,
    ) -> Result<ReviewDelivery> {
        let mut store = self.document.lock().map_err(|_| {
            crate::error::PlanReviewError::Poisoned("plan review store lock poisoned")
        })?;
        let (document, admission) = store
            .get_mut(&input.document)
            .context("plan review document is closed")?;
        admission.check()?;
        ensure!(
            matches!(input.action.as_str(), "jump_entity" | "open")
                && document.view.get(&input.view) == Some(&input.sequence),
            "definition action was superseded"
        );
        let identity = document
            .input_target(input)?
            .context("definition action has no target")?;
        let anchor = document
            .target
            .get(&identity)
            .context("definition target is unavailable")?
            .clone();
        let row = document
            .document
            .block(&input.block)
            .and_then(|block| block.text.row(input.position.row))
            .context("definition row is unavailable")?;
        let design = document
            .source
            .document
            .design
            .as_ref()
            .context("definition source has no semantic design")?;
        ensure!(
            document
                .workspace_definition(&anchor, row, input.position.column)?
                .as_ref()
                == Some(source),
            "definition source changed"
        );
        ensure!(
            target.line > 0 && std::path::Path::new(&target.path).is_absolute(),
            "invalid definition location"
        );
        let side = match &anchor.target {
            super::PlanReviewTarget::Call { side, .. }
            | super::PlanReviewTarget::Declaration { side, .. } => side.as_str(),
            _ => crate::error::bail!("definition target is unavailable"),
        };
        let (absolute, workspace) = document.source.storage.definition_paths(
            std::path::Path::new(&target.path),
            &document.source.workspace,
        )?;
        if !target.modified
            && let Ok(relative) = absolute.strip_prefix(&workspace)
        {
            let relative = relative.to_string_lossy().replace('\\', "/");
            if let Some(baseline) = design.baseline.get(&relative)
                && let Some(real) = document
                    .source
                    .storage
                    .workspace_source(&workspace, &relative)?
                && super::digest(real.as_bytes()) == baseline.source_digest
            {
                let saved_path = if side == "baseline" {
                    &relative
                } else {
                    design.moved.get(&relative).unwrap_or(&relative)
                };
                let saved = if side == "baseline" {
                    Some(&baseline.text)
                } else {
                    design.parsed()?.proposed.get(saved_path)
                };
                if let Some(saved) = saved
                    && let Some(position) = super::workspace_definition::map_position(
                        &relative,
                        &real,
                        saved,
                        forge_syntax::syntax::DeclarationPosition {
                            line: target.line,
                            column: target.column,
                        },
                    )?
                {
                    let name = saved
                        .lines()
                        .nth(position.line.saturating_sub(1) as usize)
                        .and_then(|line| line.get(position.column as usize..))
                        .unwrap_or("")
                        .chars()
                        .take_while(|character| {
                            character.is_alphanumeric() || *character == '_' || *character == '$'
                        })
                        .collect();
                    return document.declaration_destination(
                        side,
                        crate::declaration::DeclarationDestination {
                            path: document
                                .source
                                .workspace
                                .join(saved_path)
                                .to_string_lossy()
                                .into_owned(),
                            line: position.line,
                            column: position.column,
                            name,
                            proposed: true,
                            module_file: false,
                        },
                    );
                }
            }
        }
        Ok(ReviewDelivery(Delivery::DefinitionResult(Box::new(
            DefinitionResult {
                source: target.clone(),
            },
        ))))
    }

    pub fn action(
        &self,
        input: DocumentInput,
        selected_blocks: Option<&[BlockId]>,
    ) -> Result<ReviewDelivery> {
        let mut store = self.document.lock().map_err(|_| {
            crate::error::PlanReviewError::Poisoned("plan review store lock poisoned")
        })?;
        let (document, admission) = store
            .get_mut(&input.document)
            .context("plan review document is closed")?;
        admission.check()?;
        let action = input.action.as_str();
        if matches!(action, "viewed" | "unviewed") {
            document.validate_input(&input)?;
            let mut files = document.source.read_viewed_files()?;
            let previous = files.clone();
            files.apply_blocks(
                &document.document,
                selected_blocks.unwrap_or_else(|| std::slice::from_ref(&input.block)),
                selected_blocks.is_some(),
                action == "viewed",
                "plan:section:changes:viewed",
            )?;
            if previous != files {
                document.source.save_viewed_files(&files)?;
            }
            let result = if files == document.source.viewed_files {
                ReviewDelivery(Delivery::File(Box::default()))
            } else {
                document.group_review_files(&files)?
            };
            document.source.viewed_files = files;
            return Ok(result);
        }
        if action == "references" || action == "rename_entity" {
            let column = input.position.column;
            let row = document
                .document
                .block(&input.block)
                .and_then(|block| block.text.row(input.position.row))
                .unwrap_or("")
                .to_owned();
            let anchor = document.action(&input)?;
            return if action == "rename_entity" {
                document
                    .editable()?
                    .rename(ProposedReviewTarget::try_from(&anchor)?, &row, column)
            } else {
                document.references(&anchor, &row, column)
            };
        }
        if let Some(id) = action.strip_prefix("reveal_reference:") {
            document.validate_input(&input)?;
            return document.reveal_reference(id);
        }
        if action == "schema" {
            document.validate_input(&input)?;
            let text = forge_protocol::codec::to_string_pretty(&document.source.document)?;
            let text = forge_buffer::text::BufferText::from_rows(text.lines())?;
            let snapshot = BufferDocument::new(
                DocumentId(format!("plan:schema:{}", uuid::Uuid::new_v4())),
                vec![forge_buffer::block::BufferBlock {
                    id: forge_buffer::identity::BlockId("schema".into()),
                    text,
                    metadata: Default::default(),
                }],
            )?
            .snapshot();
            return Ok(ReviewDelivery(Delivery::ReviewAction(Box::new(
                ReviewAction::Schema(snapshot),
            ))));
        }
        let filter_toggle = match action {
            "toggle_visibility" => Some(FilterToggle::Public),
            "toggle_tests" => Some(FilterToggle::Tests),
            "toggle_imports" => Some(FilterToggle::Imports),
            _ => None,
        };
        if let Some(toggle) = filter_toggle {
            document.validate_input(&input)?;
            return document.toggle_visibility(toggle);
        }
        if action.starts_with("source_gap:") {
            document.validate_input(&input)?;
            return document.expand_gap(&input);
        }
        if action == "toggle_declaration" {
            document.validate_input(&input)?;
            return document.toggle_declaration(&input.block);
        }
        let column = input.position.column;
        let row = document
            .document
            .block(&input.block)
            .and_then(|block| block.text.row(input.position.row))
            .unwrap_or("")
            .to_owned();
        let anchor = document.action(&input)?;
        document.describe(anchor, action, &row, column)
    }

    pub fn view(
        &self,
        id: &DocumentId,
        view: ViewId,
        width: Option<WidthProfile>,
    ) -> Result<ReviewDelivery> {
        let mut store = self.document.lock().map_err(|_| {
            crate::error::PlanReviewError::Poisoned("plan review store lock poisoned")
        })?;
        let (document, admission) = store
            .get_mut(id)
            .context("plan review document is closed")?;
        admission.check()?;
        document.update_view(view, width)
    }

    pub async fn close(&self, id: &DocumentId) -> Result<()> {
        self.admission.cancel(id);
        self.document
            .lock()
            .map_err(|_| {
                crate::error::PlanReviewError::Poisoned("plan review store lock poisoned")
            })?
            .remove(id);
        self.admission.wait_closed(id).await;
        Ok(())
    }

    pub fn close_all(&self) -> Result<()> {
        self.admission.cancel_all();
        self.document
            .lock()
            .map_err(|_| {
                crate::error::PlanReviewError::Poisoned("plan review store lock poisoned")
            })?
            .clear();
        Ok(())
    }
}

enum FilterToggle {
    Public,
    Tests,
    Imports,
}

#[derive(PartialEq, Eq)]
struct WalkthroughStep {
    file: String,
    block: BlockId,
}

impl WalkthroughStep {
    /// Index the tour by authored step, using the baseline identity for moved files.
    fn index(source: &PlanReviewSource) -> Vec<Self> {
        let Some(design) = &source.document.design else {
            return Vec::new();
        };
        let baseline: HashMap<_, _> = design
            .moved
            .iter()
            .map(|(before, after)| (after, before))
            .collect();
        design
            .document
            .walkthrough
            .iter()
            .enumerate()
            .map(|(index, step)| {
                let identity = baseline.get(&step.path).copied().unwrap_or(&step.path);
                Self {
                    file: format!("plan:design:file:{}", super::digest(identity.as_bytes())),
                    block: super::design_review::walkthrough_block(index),
                }
            })
            .collect()
    }
}

pub struct ReadOnlyPlanReview {
    reference: Mutex<HashMap<bool, super::references::PlanReferenceIndex>>,
    reference_context: Mutex<HashMap<bool, super::reference_context::ReferenceContext>>,
    focused_annotation: Option<String>,
    annotation_revision: HashMap<
        String,
        (
            forge_buffer::identity::RegionRevision,
            forge_buffer::identity::EditSequence,
        ),
    >,
    annotation: Box<dyn AnnotationSession>,
    width: WidthProfile,
    view_width: DocumentViews,
    id: DocumentId,
    source: PlanReviewSource,
    document: BufferDocument,
    source_anchor: HashMap<String, SourceRow>,
    target: HashMap<TargetId, PlanNavigationAnchor>,
    view: HashMap<ViewId, InputSequence>,
    walkthrough: Vec<WalkthroughStep>,
    active_step: Option<usize>,
}

struct EditablePlanReview<'document>(&'document mut ReadOnlyPlanReview);

struct ProposedReviewTarget<'target>(&'target PlanNavigationAnchor);

impl<'target> TryFrom<&'target PlanNavigationAnchor> for ProposedReviewTarget<'target> {
    type Error = crate::PlanReviewError;
    fn try_from(anchor: &'target PlanNavigationAnchor) -> Result<Self> {
        match &anchor.target {
            super::PlanReviewTarget::Declaration { side, .. }
            | super::PlanReviewTarget::Call { side, .. }
            | super::PlanReviewTarget::Behavior { side, .. }
                if side == "proposed" =>
            {
                Ok(Self(anchor))
            }
            _ => crate::error::bail!("rename requires a proposed declaration target"),
        }
    }
}

impl ReadOnlyPlanReview {
    /// Working plans and frozen execution reports own feedback independently of source edits.
    fn save_annotations(&mut self, digest: &str, annotation: Vec<ReviewAnnotation>) -> Result<()> {
        ensure!(
            !self.source.is_historical(),
            "historical plan revisions are read-only"
        );
        ensure!(
            digest == self.source.saved_digest,
            "saved plan source changed"
        );
        let mut captured = annotation;
        for annotation in &mut captured {
            let start = self
                .source
                .rendered
                .navigation
                .resolve_line(annotation.source.start_line)
                .context("annotation start has no saved target")?;
            let end = self
                .source
                .rendered
                .navigation
                .resolve_line(annotation.source.end_line)
                .context("annotation end has no saved target")?;
            annotation.anchor = self.source.document.design.as_ref().map(|_| {
                super::review_annotation::ReviewAnnotationAnchor {
                    start: start.target.clone(),
                    end: end.target.clone(),
                }
            });
        }
        self.annotation.replace(captured)?;
        if let Some(files) = &mut self.source.files {
            files.pin(self.annotation.annotation());
        }
        Ok(())
    }
}

impl EditablePlanReview<'_> {
    fn submission(self, input: DocumentInput) -> Result<ReviewSubmission> {
        let document = self.0;
        document.validate_input(&input)?;
        Ok(ReviewSubmission {
            plan_id: document.source.document.plan_id.to_string(),
            digest: forge_plan::digest_serialized(&document.source.document)?,
            saved_source_digest: document.source.saved_digest.to_string(),
            annotations: document
                .annotation
                .annotation()
                .iter()
                .filter(|annotation| {
                    !annotation.source.body.trim().is_empty() || !annotation.attachments.is_empty()
                })
                .map(|annotation| document.annotation.feedback_input(annotation))
                .collect::<Result<Vec<_>>>()?,
        })
    }

    fn prepare_update(
        self,
        source: &mut super::review_source::EditableReviewSource,
    ) -> Result<u64> {
        let document = self.0;
        let source: &mut super::review_source::ReviewSourceData = source;
        if let (Some(files), Some(design)) = (&document.source.files, &source.document.design) {
            source.files = Some(source.analysis.clone().run(|| {
                super::review_files::ReviewFiles::new(design, &source.rendered, &files.loaded)
            })?);
        }
        ensure!(
            source.document.plan_id == document.source.document.plan_id
                && source.document.version > document.source.document.version,
            "plan revision is stale"
        );
        if let (Some(previous), Some(current)) = (
            &document.source.document.design,
            &source.revision.document.design,
        ) {
            let previous_parsed = previous.parsed()?;
            let current_parsed = current.parsed()?;
            for ((path, side), handle) in &document.source.syntax.declaration {
                let (before, after) = if side == "baseline" {
                    (
                        previous.baseline.get(path).map(|file| &file.text),
                        current.baseline.get(path).map(|file| &file.text),
                    )
                } else {
                    (
                        previous_parsed.proposed.get(path),
                        current_parsed.proposed.get(path),
                    )
                };
                let (before_calls, after_calls) = if side == "baseline" {
                    (
                        previous.baseline_calls.get(path),
                        current.baseline_calls.get(path),
                    )
                } else {
                    (
                        previous_parsed.proposed_calls.get(path),
                        current_parsed.proposed_calls.get(path),
                    )
                };
                if before.is_some() && before == after && before_calls == after_calls {
                    source
                        .syntax
                        .declaration
                        .insert((path.clone(), side.clone()), handle.clone());
                }
            }
            if previous_parsed.proposed == current_parsed.proposed
                && previous.baseline == current.baseline
                && previous_parsed.proposed_calls == current_parsed.proposed_calls
                && previous.baseline_calls == current.baseline_calls
            {
                source.resolver = Arc::clone(&document.source.resolver);
            }
        }
        Ok(document.source.document.version)
    }

    fn update(self, source: super::review_source::EditableReviewSource) -> Result<ReviewDelivery> {
        let document = self.0;
        let mut source = source.into_source();
        source.viewed_files = source.read_viewed_files()?;
        ensure!(
            source.document.plan_id == document.source.document.plan_id
                && source.document.version > document.source.document.version,
            "plan revision is stale"
        );
        source.filter = document.source.filter;
        source.revealed = document
            .source
            .revealed
            .iter()
            .filter(|(path, side, _)| {
                let (Some(previous), Some(current)) =
                    (&document.source.document.design, &source.document.design)
                else {
                    return false;
                };
                if side == "baseline" {
                    previous.baseline.get(path) == current.baseline.get(path)
                        && previous.baseline_calls.get(path) == current.baseline_calls.get(path)
                } else {
                    match (&previous.parsed, &current.parsed) {
                        (Some(previous), Some(current)) => {
                            previous.proposed.get(path) == current.proposed.get(path)
                                && previous.proposed_calls.get(path)
                                    == current.proposed_calls.get(path)
                        }
                        _ => false,
                    }
                }
            })
            .cloned()
            .collect();
        source.collapse = document.source.collapse.clone();
        let mut annotation = source.storage.annotations(
            source.path.with_extension("json"),
            source.saved_digest.clone(),
        )?;
        if source.document.design.is_some() {
            annotation.reanchor(&source.rendered.navigation)?;
            if let Some(files) = &mut source.files {
                files.pin(annotation.annotation());
            }
        }
        document.retain_annotation_revision();
        let mut expected = document.source.document.clone();
        expected.version = source.document.version;
        let tests_only = match (&mut expected.design, &source.document.design) {
            (Some(previous), Some(current)) => {
                previous.document.tests.clone_from(&current.document.tests);
                expected == source.document
            }
            _ => false,
        };
        let (mut block, mut target) = if tests_only
            && source.filter.show_tests
            && document
                .source
                .viewed_files
                .partial_files()
                .next()
                .is_none()
        {
            super::review_projection::update_tests(
                &source,
                &document.source.rendered,
                document.document.snapshot().block,
                document.target.clone(),
            )?
        } else {
            super::review_projection::project(
                &source,
                &document.width,
                &[],
                &document.annotation_revision,
                document.focused_annotation.as_deref(),
            )?
        };
        let previous = document.document.snapshot();
        // A comment keeps its row inside its section, as a review edit's own re-anchoring does;
        // the first row with the same target would be the section heading.
        let remap = |line| {
            if let Some(current) = super::review_annotation::relocate_row(
                &document.source.rendered,
                &source.rendered,
                line,
            ) {
                return Some(current.clone());
            }
            for previous_block in &previous.block {
                for previous_range in &previous_block.metadata.target {
                    if document
                        .target
                        .get(&previous_range.id)
                        .is_none_or(|candidate| candidate.line != line)
                    {
                        continue;
                    }
                    let current_block = block
                        .iter()
                        .find(|current| current.id == previous_block.id)?;
                    let current_range = current_block.metadata.target.iter().find(|current| {
                        current.range.start.row == previous_range.range.start.row
                    })?;
                    return target.get(&current_range.id).cloned();
                }
            }
            None
        };
        let mut retained = annotation.annotation().to_vec();
        for original in document.annotation.annotation() {
            if retained.iter().any(|saved| saved.id == original.id) {
                continue;
            }
            let (Some(start), Some(end)) = (
                remap(original.source.start_line),
                remap(original.source.end_line),
            ) else {
                continue;
            };
            if original
                .parent_id
                .as_ref()
                .is_some_and(|parent| !retained.iter().any(|saved| &saved.id == parent))
            {
                continue;
            }
            let mut saved = original.clone();
            saved.source.start_line = start.line.min(end.line);
            saved.source.end_line = start.line.max(end.line);
            saved.anchor = Some(super::ReviewAnnotationAnchor {
                start: start.target,
                end: end.target,
            });
            retained.push(saved);
        }
        if retained.len() != annotation.annotation().len() {
            if let Some(files) = &mut source.files
                && files.pin(&retained)
            {
                (block, target) = super::review_projection::project(
                    &source,
                    &document.width,
                    &[],
                    &document.annotation_revision,
                    document.focused_annotation.as_deref(),
                )?;
            }
            annotation.replace(retained)?;
        }
        let patch = document
            .document
            .splice(0..document.document.block_count(), block)?;
        document.source = source;
        let walkthrough = WalkthroughStep::index(&document.source);
        if walkthrough != document.walkthrough {
            document.walkthrough = walkthrough;
            document.active_step = None;
        }
        if !tests_only {
            document.reference = Default::default();
            document.reference_context = Default::default();
        }
        document.target = target;
        document.annotation = annotation;
        let source_edit = document.source_edit();
        let result = ReviewDelivery(Delivery::ReviewUpdate(Box::new(ReviewUpdate {
            change: ReviewPatch {
                patch,
                source_edit,
                annotation: document.annotation.annotation().to_vec(),
                jump: None,
            },
            state: document.review_state()?,
        })));

        Ok(result)
    }

    fn rename(
        self,
        anchor: ProposedReviewTarget<'_>,
        row: &str,
        column: usize,
    ) -> Result<ReviewDelivery> {
        let document = self.0;
        let anchor = anchor.0;
        let design = document
            .source
            .document
            .design
            .as_ref()
            .context("rename requires a declaration plan")?;
        let index = super::references::PlanReferenceIndex::planned(
            &document.source.document,
            &document.source.workspace,
        )?;
        let mut selected_anchor = anchor.clone();
        let saved_column = if let super::PlanReviewTarget::Declaration {
            path,
            line,
            column: saved,
            ..
        } = &anchor.target
        {
            let position = forge_syntax::syntax::DeclarationOverview::token_position(
                path,
                &design.parsed()?.proposed[path],
                forge_syntax::syntax::DeclarationPosition {
                    line: *line,
                    column: saved.unwrap_or(0),
                },
                row,
                column,
            )?;
            if let super::PlanReviewTarget::Declaration { line, .. } = &mut selected_anchor.target {
                *line = position.line;
            }
            position.column
        } else {
            column as u32
        };
        let identity = index
            .selected_algorithm(anchor, row, column)
            .or_else(|| index.selected(&selected_anchor, saved_column))
            .context("select a resolved symbol defined in the plan")?;
        let (definition_path, symbol) =
            index.rename_definition(&document.source.document, identity)?;
        let mut preview = Vec::new();
        // Narrative rows, test descriptions, and flows carry the inline-code mentions the rename
        // rewrites; declaration rows, doc comments included, change only through their tokens.
        let narrative =
            super::review_symbols::NarrativeSymbols::new(design, std::path::Path::new(""))?;
        let snapshot = document.document.snapshot();
        for section in design.document.sections() {
            if section.path == "flows" {
                continue;
            }
            let source = section.text.lines().collect::<Vec<_>>().join("\n");
            let offsets = super::references::narrative_mentions(
                &source,
                &narrative,
                &definition_path,
                &symbol,
                super::references::NarrativeText::Prose,
                &mut false,
            );
            if offsets.is_empty() {
                continue;
            }
            let prefix = format!("plan:metadata:{}:", section.path);
            for block in snapshot
                .block
                .iter()
                .filter(|block| block.id.0.starts_with(&prefix))
            {
                for segment in &block.metadata.markdown_segment {
                    let visible = &segment.display;
                    if visible.start.row != visible.end.row
                        || visible.end.column - visible.start.column != segment.source.len()
                    {
                        continue;
                    }
                    for &offset in &offsets {
                        if offset >= segment.source.start
                            && offset + symbol.name.len() <= segment.source.end
                        {
                            let column = visible.start.column + offset - segment.source.start;
                            preview.push(RenameOccurrence {
                                block: block.id.clone(),
                                row: Some(visible.start.row),
                                column,
                                length: symbol.name.len(),
                            });
                        }
                    }
                }
            }
        }
        // Flow diagrams and test descriptions still carry their authored syntax.
        let mut fence = false;
        for block in &snapshot.block {
            let kind = if block.id.0.contains(":description:") {
                super::references::NarrativeText::TestDescription
            } else if block.id.0.starts_with("plan:metadata:flows:") {
                super::references::NarrativeText::Prose
            } else {
                fence = false;
                continue;
            };
            let Some(row) = block.text.row(0) else {
                continue;
            };
            let mut description_fence = false;
            let fence = if kind == super::references::NarrativeText::TestDescription {
                &mut description_fence
            } else {
                &mut fence
            };
            for column in super::references::narrative_mentions(
                row,
                &narrative,
                &definition_path,
                &symbol,
                kind,
                fence,
            ) {
                preview.push(RenameOccurrence {
                    block: block.id.clone(),
                    row: None,
                    column,
                    length: symbol.name.len(),
                });
            }
        }
        let mut resolver = document.source.analysis.clone().run(|| {
            crate::declaration::DeclarationResolver::planned(
                &document.source.workspace,
                design,
                false,
            )
        })?;
        for block in snapshot.block {
            for target in &block.metadata.target {
                let Some(anchor) = document.target.get(&target.id) else {
                    continue;
                };
                let Some(row) = block.text.row(0) else {
                    continue;
                };
                for (column, _) in row.match_indices(&symbol.name) {
                    let mut selected = anchor.clone();
                    let saved_column = match &anchor.target {
                        super::PlanReviewTarget::Declaration {
                            path,
                            side,
                            line,
                            column: saved,
                        } if side == "proposed" => {
                            let position =
                                forge_syntax::syntax::DeclarationOverview::token_position(
                                    path,
                                    &design.parsed()?.proposed[path],
                                    forge_syntax::syntax::DeclarationPosition {
                                        line: *line,
                                        column: saved.unwrap_or(0),
                                    },
                                    row,
                                    column,
                                )?;
                            if let super::PlanReviewTarget::Declaration { line, .. } =
                                &mut selected.target
                            {
                                *line = position.line;
                            }
                            position.column
                        }
                        super::PlanReviewTarget::Call {
                            path,
                            side,
                            owner,
                            name,
                            kind: _,
                        } if side == "proposed" => {
                            let separator = if path.ends_with(".rs") { "::" } else { "." };
                            let normalized = if separator == "." {
                                name.replace(':', ".")
                            } else {
                                name.clone()
                            };
                            let parts = normalized
                                .split(separator)
                                .map(str::to_owned)
                                .collect::<Vec<_>>();
                            let start = row.find(name).context("Calls row has no target text")?;
                            let mut offset = start;
                            for (position, part) in parts.iter().enumerate() {
                                if offset == column && *part == symbol.name {
                                    let selected = if position + 1 == parts.len() {
                                        index.selected(anchor, column as u32) == Some(identity)
                                    } else {
                                        matches!(resolver.type_target(path, &owner.split(separator).map(str::to_owned).collect::<Vec<_>>(), &parts[..=position]), crate::declaration::DeclarationResolution::Resolved {destination} if format!("{}:{}:{}",destination.path.replace('\\', "/"),destination.line,destination.column) == identity)
                                    };
                                    if selected {
                                        preview.push(RenameOccurrence {
                                            block: block.id.clone(),
                                            row: None,
                                            column,
                                            length: symbol.name.len(),
                                        });
                                    }
                                }
                                offset += part.len() + separator.len();
                            }
                            continue;
                        }
                        super::PlanReviewTarget::Behavior { side, .. } if side == "proposed" => {
                            if index.selected_algorithm(anchor, row, column) == Some(identity) {
                                preview.push(RenameOccurrence {
                                    block: block.id.clone(),
                                    row: None,
                                    column,
                                    length: symbol.name.len(),
                                });
                            }
                            continue;
                        }
                        _ => continue,
                    };
                    if index.selected(&selected, saved_column) == Some(identity) {
                        preview.push(RenameOccurrence {
                            block: block.id.clone(),
                            row: None,
                            column,
                            length: symbol.name.len(),
                        });
                    }
                }
            }
        }
        // The editor refuses a name in this list as soon as it is entered, before it asks for
        // confirmation; the rename itself refuses the same names through the same function.
        let existing_names = super::references::names_in_scope(
            &definition_path,
            &design.parsed()?.proposed[&definition_path],
            &symbol,
        )?;
        Ok(ReviewDelivery(Delivery::ReviewAction(Box::new(
            ReviewAction::Rename {
                symbol: identity.to_owned(),
                name: symbol.name.clone(),
                existing_names,
                expected_version: document.source.document.version,
                preview,
            },
        ))))
    }
}

impl ReadOnlyPlanReview {
    fn editable(&mut self) -> Result<EditablePlanReview<'_>> {
        ensure!(
            matches!(self.source, PlanReviewSource::Working(_)),
            "historical plan revisions and execution reports are read-only"
        );
        Ok(EditablePlanReview(self))
    }

    fn references(
        &mut self,
        anchor: &PlanNavigationAnchor,
        row: &str,
        column: usize,
    ) -> Result<ReviewDelivery> {
        let baseline = matches!(&anchor.target, super::PlanReviewTarget::Declaration { side, .. } | super::PlanReviewTarget::Call { side, .. } if side == "baseline");
        let mut reference = self.reference.lock().map_err(|_| {
            crate::error::PlanReviewError::Poisoned("plan reference cache lock poisoned")
        })?;
        let index = match reference.entry(baseline) {
            std::collections::hash_map::Entry::Occupied(entry) => entry.into_mut(),
            std::collections::hash_map::Entry::Vacant(entry) => {
                entry.insert(super::reference_index::build(
                    &self.source.document,
                    &self.source.workspace,
                    baseline,
                )?)
            }
        };
        let mut selected_anchor = anchor.clone();
        let saved_column = if let super::PlanReviewTarget::Declaration {
            path,
            side,
            line,
            column: saved,
        } = &anchor.target
        {
            let design = self
                .source
                .document
                .design
                .as_ref()
                .context("declaration design is unavailable")?;
            let text = if side == "baseline" {
                design.baseline.get(path).map(|file| &file.text)
            } else {
                design.parsed()?.proposed.get(path)
            }
            .context("declaration file is unavailable")?;
            let position = forge_syntax::syntax::DeclarationOverview::token_position(
                path,
                text,
                forge_syntax::syntax::DeclarationPosition {
                    line: *line,
                    column: saved.unwrap_or(0),
                },
                row,
                column,
            )?;
            if let super::PlanReviewTarget::Declaration { line, .. } = &mut selected_anchor.target {
                *line = position.line;
            }
            position.column
        } else {
            column as u32
        };
        let Some(symbol) = index.selected(&selected_anchor, saved_column) else {
            return Ok(ReviewDelivery(Delivery::ReviewAction(Box::new(
                ReviewAction::Message("The selected symbol has no resolved plan identity.".into()),
            ))));
        };
        let occurrences = index
            .occurrence
            .iter()
            .filter(|reference| {
                reference.symbol == symbol
                    && !(reference.kind == "import" && reference.path.ends_with(".rs"))
            })
            .collect::<Vec<_>>();
        if occurrences.is_empty() {
            return Ok(ReviewDelivery(Delivery::ReviewAction(Box::new(
                ReviewAction::Message("No references in this plan snapshot.".into()),
            ))));
        }
        let mut context = self.reference_context.lock().map_err(|_| {
            crate::error::PlanReviewError::Poisoned("plan reference context cache lock poisoned")
        })?;
        let context = match context.entry(baseline) {
            std::collections::hash_map::Entry::Occupied(entry) => entry.into_mut(),
            std::collections::hash_map::Entry::Vacant(entry) => entry.insert(
                super::reference_context::ReferenceContext::build(&self.source, baseline)?,
            ),
        };
        let entries = occurrences
            .into_iter()
            .map(|reference| context.entry(reference))
            .collect::<Result<Vec<_>>>()?;
        Ok(ReviewDelivery(Delivery::ReferenceList(Box::new(
            ReferenceList {
                references: entries,
                revision: self.document.revision(),
            },
        ))))
    }

    fn reveal_reference(&mut self, id: &str) -> Result<ReviewDelivery> {
        let reference = self
            .reference
            .lock()
            .map_err(|_| {
                crate::error::PlanReviewError::Poisoned("plan reference cache lock poisoned")
            })?
            .values()
            .flat_map(|index| &index.occurrence)
            .find(|reference| reference.id == id)
            .context("plan reference selection is unavailable")?
            .clone();
        let locate = |blocks: &[forge_buffer::block::BufferBlock],
                      targets: &HashMap<TargetId, PlanNavigationAnchor>| {
            blocks.iter().enumerate().find_map(|(index, block)| {
                block.metadata.target.iter().find_map(|range| {
                    let anchor = targets.get(&range.id)?;
                    let selected = match &anchor.target {
                        super::PlanReviewTarget::Call {
                            path,
                            side,
                            owner,
                            name,
                            kind,
                        } => {
                            reference.kind == kind.label()
                                && path == &reference.path
                                && side == &reference.side
                                && owner == &reference.owner
                                && name == &reference.name
                        }
                        super::PlanReviewTarget::Declaration {
                            path, side, line, ..
                        } => {
                            !matches!(
                                reference.kind.as_str(),
                                "call" | "property" | "callback" | "value" | "construct"
                            ) && path == &reference.path
                                && side == &reference.side
                                && *line == reference.line
                        }
                        _ => reference
                            .anchor
                            .as_ref()
                            .is_some_and(|saved| saved.json_path == anchor.json_path),
                    };
                    selected.then(|| {
                        (
                            index,
                            forge_buffer::block::BlockAnchor {
                                block: block.id.clone(),
                                position: TextPosition {
                                    row: range.range.start.row,
                                    column: if matches!(
                                        reference.kind.as_str(),
                                        "call" | "property" | "callback" | "value" | "construct"
                                    ) {
                                        block
                                            .text
                                            .row(range.range.start.row)
                                            .unwrap_or("")
                                            .find(&reference.name)
                                            .unwrap_or(0)
                                    } else {
                                        reference.column as usize
                                    },
                                },
                            },
                        )
                    })
                })
            })
        };
        if let Some((_, jump)) = locate(&self.document.snapshot().block, &self.target) {
            return Ok(ReviewDelivery(Delivery::ReviewAction(Box::new(
                ReviewAction::Jump(jump),
            ))));
        }
        let design = self
            .source
            .document
            .design
            .as_ref()
            .context("reference has no declaration design")?;
        let (text, calls) = if reference.side == "baseline" {
            (
                design
                    .baseline
                    .get(&reference.path)
                    .map(|file| file.text.as_str()),
                design.baseline_calls.get(&reference.path),
            )
        } else {
            (
                design
                    .parsed()?
                    .proposed
                    .get(&reference.path)
                    .map(String::as_str),
                design.parsed()?.proposed_calls.get(&reference.path),
            )
        };
        let text = text.context("reference file is missing")?;
        let presentation = self.source.analysis.clone().run(|| {
            super::calls::present(
                &reference.path,
                text,
                calls.map(Vec::as_slice).unwrap_or_default(),
            )
        })?;
        let selected_row = presentation
            .declaration
            .source
            .iter()
            .position(|position| position.is_some_and(|position| position.line == reference.line))
            .context("reference has no declaration row")?;
        self.reveal_target(&reference.path, &reference.side, selected_row, locate)
    }

    fn reveal_target(
        &mut self,
        path: &str,
        side: &str,
        selected_row: usize,
        locate: impl Fn(
            &[forge_buffer::block::BufferBlock],
            &HashMap<TargetId, PlanNavigationAnchor>,
        ) -> Option<(usize, forge_buffer::block::BlockAnchor)>,
    ) -> Result<ReviewDelivery> {
        self.retain_annotation_revision();
        let previous_revealed = self.source.revealed.clone();
        let previous_collapse = self.source.collapse.clone();
        self.source
            .revealed
            .retain(|(revealed_path, _, _)| revealed_path != path);
        self.source
            .revealed
            .insert((path.to_owned(), side.to_owned(), selected_row as u32));
        let projection = (|| -> Result<_> {
            let (mut blocks, mut targets) = self.source.analysis.clone().run(|| {
                super::design_review::project(
                    &self.source.document,
                    &self.width,
                    crate::design_review::ReviewAnnotationView {
                        annotation: &[],
                        revision: &self.annotation_revision,
                        focused: None,
                    },
                    &self.source.syntax,
                    self.source.files.as_ref(),
                    super::design_review::ReviewSelection {
                        filter: self.source.filter,
                        revealed: &self.source.revealed,
                        body: None,
                    },
                )
            })?;
            let (selected, jump) = locate(&blocks, &targets)
                .context("reference no longer has a display occurrence")?;
            let endpoint: HashMap<_, _> = blocks
                .iter()
                .enumerate()
                .map(|(index, block)| (block.id.clone(), index))
                .collect();
            for (index, block) in blocks.iter_mut().enumerate() {
                for fold in &mut block.metadata.fold {
                    let end = endpoint[&fold.end.block] + usize::from(fold.end.position.row > 0);
                    if index <= selected && selected < end {
                        self.source.collapse.insert(fold.id.clone(), false);
                        fold.closed = false;
                    }
                }
            }
            let mut blocks = forge_buffer::collapse::project(blocks, &self.source.collapse)?;
            super::review_projection::group_changes(
                &mut blocks,
                &targets,
                &self.source.viewed_files,
            )?;
            let visible: std::collections::HashSet<_> = blocks
                .iter()
                .flat_map(|block| &block.metadata.target)
                .map(|range| range.id.clone())
                .collect();
            targets.retain(|id, _| visible.contains(id));
            ensure!(
                blocks.iter().any(|block| block.id == jump.block),
                "reference destination remains collapsed"
            );
            let patch = self
                .document
                .splice(0..self.document.block_count(), blocks)?;
            Ok((patch, targets, jump))
        })();
        if projection.is_err() {
            self.source.revealed = previous_revealed;
            self.source.collapse = previous_collapse;
        }
        let (patch, targets, jump) = projection?;
        self.target = targets;
        self.focused_annotation = None;
        let source_edit = self.source_edit();
        let demand_file = super::review_projection::change_file(&jump.block)
            .filter(|file| {
                self.source
                    .files
                    .as_ref()
                    .is_some_and(|inventory| !inventory.loaded.contains(*file))
            })
            .map(str::to_owned);
        Ok(ReviewDelivery(Delivery::ReferenceJump(Box::new(
            ReferenceJump {
                change: ReviewPatch {
                    patch,
                    source_edit,
                    annotation: self.annotation.annotation().to_vec(),
                    jump: Some(jump),
                },
                demand_file,
            },
        ))))
    }

    fn describe(
        &mut self,
        anchor: PlanNavigationAnchor,
        action: &str,
        row: &str,
        column: usize,
    ) -> Result<ReviewDelivery> {
        use super::PlanReviewTarget;
        if let PlanReviewTarget::MarkdownLink { destination } = &anchor.target {
            return Ok(ReviewDelivery(Delivery::ReviewAction(Box::new(
                ReviewAction::MarkdownLink(destination.to_owned()),
            ))));
        }
        if let PlanReviewTarget::InlineSymbol { name } = &anchor.target {
            let design = self
                .source
                .document
                .design
                .as_ref()
                .context("declaration design is unavailable")?;
            let symbols =
                super::review_symbols::NarrativeSymbols::new(design, &self.source.workspace)?;
            let matching = symbols.matching(name);
            if action == "jump_entity" || action == "open" || action.starts_with("jump_symbol:") {
                if matching.len() == 1 {
                    return self
                        .declaration_destination("proposed", matching[0].destination.clone());
                }
                if let Some(index) = action.strip_prefix("jump_symbol:") {
                    let index = index.parse::<usize>().context("invalid symbol selection")?;
                    let symbol = matching
                        .get(index)
                        .context("symbol selection is no longer available")?;
                    return self.declaration_destination("proposed", symbol.destination.clone());
                }
                if !matching.is_empty() {
                    let choices = matching
                        .iter()
                        .enumerate()
                        .map(|(index, symbol)| SymbolChoice {
                            index,
                            label: format!(
                                "{}:{} — {}",
                                symbol.destination.path,
                                symbol.destination.line,
                                symbol.destination.name
                            ),
                        })
                        .collect();

                    return Ok(ReviewDelivery(Delivery::ReviewAction(Box::new(
                        ReviewAction::SymbolChoices(choices),
                    ))));
                }
                if symbols.removed(name) {
                    return Ok(ReviewDelivery(Delivery::ReviewAction(Box::new(
                        ReviewAction::Message(format!("{name} is removed by this plan")),
                    ))));
                }
                let excluded = design
                    .baseline
                    .keys()
                    .chain(design.parsed()?.proposed.keys())
                    .map(|path| self.source.workspace.join(path))
                    .collect::<Vec<_>>();
                return Ok(ReviewDelivery(Delivery::ReviewAction(Box::new(
                    ReviewAction::WorkspaceSymbol {
                        name: name.to_owned(),
                        workspace: self.source.workspace.clone(),
                        excluded,
                    },
                ))));
            }
            return Ok(ReviewDelivery(Delivery::ReviewAction(Box::new(
                ReviewAction::Message("Use go to definition on this inline reference".into()),
            ))));
        }
        if let Some(design) = &self.source.document.design {
            ensure!(
                matches!(action, "jump_entity" | "open"),
                "this design action is unavailable"
            );
            if let PlanReviewTarget::File { path } = &anchor.target {
                let source = self.source.workspace.join(path);
                if design.baseline.contains_key(path) && !source.is_file() {
                    return Ok(ReviewDelivery(Delivery::ReviewAction(Box::new(
                        ReviewAction::Message(format!(
                            "Workspace file is no longer available: {path}"
                        )),
                    ))));
                }
                return Ok(ReviewDelivery(Delivery::ReviewAction(Box::new(
                    ReviewAction::Source {
                        path: source.to_path_buf(),
                        line: 1,
                        column: 0,
                    },
                ))));
            }
            return self.jump_declaration(&anchor, row, column);
        }
        let callable = match &anchor.target {
            PlanReviewTarget::FlowEdge {
                callable_name: Some(name),
                ..
            } if row
                .match_indices(name)
                .any(|(start, _)| start <= column && column < start + name.len()) =>
            {
                Some(name.as_str())
            }
            _ => None,
        };
        let cursor_entity = (action == "jump_entity")
            .then(|| {
                self.source
                    .document
                    .entity_changes
                    .iter()
                    .filter(|entity| {
                        !entity.name.is_empty()
                            && row.match_indices(&entity.name).any(|(start, name)| {
                                let end = start + name.len();
                                let identifier = |character: char| {
                                    character.is_alphanumeric() || character == '_'
                                };
                                start <= column
                                    && column < end
                                    && !row[..start].chars().next_back().is_some_and(identifier)
                                    && !row[end..].chars().next().is_some_and(identifier)
                            })
                    })
                    .max_by_key(|entity| entity.name.len())
            })
            .flatten();
        let entity_name =
            cursor_entity
                .map(|entity| entity.name.as_str())
                .or_else(|| match &anchor.target {
                    PlanReviewTarget::Entity { name }
                    | PlanReviewTarget::FileTreeEntity { name, .. } => Some(name.as_str()),
                    PlanReviewTarget::EntityMember { entity, .. }
                    | PlanReviewTarget::EnumVariant { entity, .. }
                    | PlanReviewTarget::EnumVariantField { entity, .. }
                        if action != "jump_entity" =>
                    {
                        Some(entity.as_str())
                    }
                    PlanReviewTarget::FlowStep { target_name, .. }
                    | PlanReviewTarget::FlowEdge { target_name, .. } => Some(target_name.as_str()),
                    _ => None,
                });
        let entity = entity_name.and_then(|name| {
            self.source
                .document
                .entity_changes
                .iter()
                .find(|entity| entity.name == name)
        });
        let source_path = match &anchor.target {
            PlanReviewTarget::FlowStep {
                workspace_path: Some(path),
                workspace_line,
                ..
            }
            | PlanReviewTarget::FlowEdge {
                workspace_path: Some(path),
                workspace_line,
                ..
            } => Some((path.as_str(), workspace_line.unwrap_or(1))),
            _ => anchor.path.as_deref().map(|path| (path, 1)),
        }
        .map(|(path, line)| EntitySource {
            path: self.source.workspace.join(path),
            line,
            column: 1,
        });
        let entity_anchor = entity.and_then(|entity| self.source.rendered.navigation.anchor.iter().find(|candidate| {
            if let Some(callable) = callable.filter(|_| cursor_entity.is_none()) {
                matches!(&candidate.target, PlanReviewTarget::EntityMember { entity: name, member } if name == &entity.name && member == callable)
            } else { matches!(&candidate.target, PlanReviewTarget::Entity { name } if name == &entity.name) }
        }));
        let mut jump = None;
        if let Some(entity_anchor) = entity_anchor {
            for block in self.document.snapshot().block {
                if let Some(target) = block.metadata.target.iter().find(|target| {
                    self.target
                        .get(&target.id)
                        .is_some_and(|candidate| candidate.json_path == entity_anchor.json_path)
                }) {
                    let mut position = target.range.start;
                    if let Some(name) = entity_name
                        && let Some(column) = block.text.row(position.row).and_then(|row| {
                            row.find(callable.filter(|_| cursor_entity.is_none()).unwrap_or(name))
                        })
                    {
                        position.column = column;
                    }
                    jump = Some(forge_buffer::block::BlockAnchor {
                        block: block.id,
                        position,
                    });
                    break;
                }
            }
        }
        let info = if let Some(entity) = entity.filter(|_| action == "entity_info") {
            let description = format!(
                "# {}\n\n{}\n\n```json\n{}\n```",
                entity.name,
                entity.description,
                forge_protocol::codec::to_string_pretty(entity)?
            );
            let id = format!("plan:info:{}", uuid::Uuid::new_v4());
            let rendered = forge_markdown::markdown::MarkdownRenderer::render(
                forge_buffer::identity::BlockId("info".into()),
                &description,
                &self.width,
            )?;
            Some(BufferDocument::new(DocumentId(id), vec![rendered.block])?.snapshot())
        } else {
            None
        };
        Ok(ReviewDelivery(Delivery::EntityDescription(Box::new(
            EntityDescription {
                anchor: anchor.clone(),
                source: source_path,
                jump,
                info,
                entity_name: entity.map(|entity| entity.name.clone()),
                rename_allowed: entity
                    .is_some_and(|entity| entity.action == super::EntityChangeAction::Add),
                version: self.source.document.version,
                rustdoc_selection: if callable.is_some() {
                    "callable"
                } else {
                    "receiver"
                },
            },
        ))))
    }

    fn resolve_declaration(
        &self,
        anchor: &PlanNavigationAnchor,
        row: &str,
        column: usize,
    ) -> Result<crate::declaration::DeclarationResolution> {
        if let super::PlanReviewTarget::Call {
            path,
            side,
            owner,
            name,
            kind,
        } = &anchor.target
        {
            let baseline = side == "baseline";
            let mut reference = self.reference.lock().map_err(|_| {
                crate::error::PlanReviewError::Poisoned("plan reference cache lock poisoned")
            })?;
            let index = match reference.entry(baseline) {
                std::collections::hash_map::Entry::Occupied(entry) => entry.into_mut(),
                std::collections::hash_map::Entry::Vacant(entry) => {
                    entry.insert(super::reference_index::build(
                        &self.source.document,
                        &self.source.workspace,
                        baseline,
                    )?)
                }
            };
            if let Some(identity) = index.selected(anchor, column as u32)
                && let Some(destination) = index.destination(
                    &self.source.document,
                    &self.source.workspace,
                    identity,
                    side == "baseline",
                )?
            {
                return Ok(crate::declaration::DeclarationResolution::Resolved { destination });
            }
            let resolver = self
                .source
                .resolver
                .get()
                .context("declaration resolver is unavailable")?;
            let mut resolver = resolver.lock().map_err(|_| {
                crate::error::PlanReviewError::Poisoned("declaration resolver lock poisoned")
            })?;
            let resolver = if side == "baseline" {
                &mut resolver.1
            } else {
                &mut resolver.0
            };
            return Ok(match kind {
                super::CallKind::Call | super::CallKind::Callback => {
                    resolver.callable(path, owner, name)
                }
                super::CallKind::Property => resolver.property(path, owner, name),
                super::CallKind::Value => resolver.value(path, owner, name),
                super::CallKind::Construct => resolver.construct(path, owner, name),
            });
        }
        let super::PlanReviewTarget::Declaration {
            path,
            side,
            line,
            column: saved_column,
        } = &anchor.target
        else {
            crate::error::bail!("select a declaration type or import");
        };
        let design = self
            .source
            .document
            .design
            .as_ref()
            .context("declaration design is unavailable")?;
        let text = if side == "baseline" {
            design.baseline.get(path).map(|file| &file.text)
        } else {
            design.parsed()?.proposed.get(path)
        }
        .context("declaration snapshot is unavailable")?;
        let position = forge_syntax::syntax::DeclarationOverview::token_position(
            path,
            text,
            forge_syntax::syntax::DeclarationPosition {
                line: *line,
                column: saved_column.unwrap_or(0),
            },
            row,
            column,
        )?;
        let resolver = self
            .source
            .resolver
            .get()
            .context("declaration resolver is unavailable")?;
        let mut resolver = resolver.lock().map_err(|_| {
            crate::error::PlanReviewError::Poisoned("declaration resolver lock poisoned")
        })?;
        Ok(if side == "baseline" {
            resolver.1.at(path, position.line, position.column)
        } else {
            resolver.0.at(path, position.line, position.column)
        })
    }

    fn workspace_definition(
        &self,
        anchor: &PlanNavigationAnchor,
        row: &str,
        column: usize,
    ) -> Result<Option<super::WorkspaceDefinition>> {
        use forge_syntax::syntax::{DeclarationOverview, DeclarationPosition};
        let Some(design) = &self.source.document.design else {
            return Ok(None);
        };
        let (path, side) = match &anchor.target {
            super::PlanReviewTarget::Call { path, side, .. }
            | super::PlanReviewTarget::Declaration { path, side, .. } => (path, side),
            _ => return Ok(None),
        };
        let source_path = if side == "baseline" {
            path
        } else {
            design
                .moved
                .iter()
                .find(|(_, destination)| *destination == path)
                .map(|(original, _)| original)
                .unwrap_or(path)
        };
        let Some(baseline) = design.baseline.get(source_path) else {
            return Ok(None);
        };
        let Some(source) = self
            .source
            .storage
            .workspace_source(&self.source.workspace, source_path)?
        else {
            return Ok(None);
        };
        if super::digest(source.as_bytes()) != baseline.source_digest {
            return Ok(None);
        }
        let position = match &anchor.target {
            super::PlanReviewTarget::Declaration {
                line,
                column: saved_column,
                ..
            } => {
                let saved = if side == "baseline" {
                    &baseline.text
                } else {
                    let Some(saved) = design.parsed()?.proposed.get(path) else {
                        return Ok(None);
                    };
                    saved
                };
                let position = DeclarationOverview::token_position(
                    path,
                    saved,
                    DeclarationPosition {
                        line: *line,
                        column: saved_column.unwrap_or(0),
                    },
                    row,
                    column,
                )?;
                if super::workspace_definition::map_position(path, saved, &baseline.text, position)?
                    .is_none()
                {
                    return Ok(None);
                }
                super::workspace_definition::map_position(path, saved, &source, position)?
            }
            _ => None,
        };
        Ok(position.map(|position| super::WorkspaceDefinition {
            path: self
                .source
                .workspace
                .join(source_path)
                .to_string_lossy()
                .into_owned(),
            digest: baseline.source_digest.clone(),
            line: position.line,
            column: position.column,
            language: DeclarationOverview::language_id(path).into(),
        }))
    }

    fn jump_declaration(
        &mut self,
        anchor: &PlanNavigationAnchor,
        row: &str,
        column: usize,
    ) -> Result<ReviewDelivery> {
        let mut selected = anchor.clone();
        let algorithm = matches!(anchor.target, super::PlanReviewTarget::Behavior { .. });
        if let super::PlanReviewTarget::Behavior {
            path,
            side,
            owner,
            offset,
        } = &anchor.target
        {
            let design = self
                .source
                .document
                .design
                .as_ref()
                .context("declaration design is unavailable")?;
            let (declarations, bodies) = if side == "baseline" {
                (
                    design.baseline.get(path).map(|file| file.text.as_str()),
                    &design.baseline_calls,
                )
            } else {
                (
                    design.parsed()?.proposed.get(path).map(String::as_str),
                    &design.parsed()?.proposed_calls,
                )
            };
            let body = bodies
                .get(path)
                .into_iter()
                .flatten()
                .find(|body| body.owner == *owner)
                .context("Behavior callable is unavailable")?;
            let reference = match super::calls::algorithm_reference(
                path,
                declarations.context("Behavior declarations are unavailable")?,
                body,
                *offset,
                row,
                column,
            ) {
                Ok(Some(reference)) => reference,
                Ok(None) => {
                    return Ok(ReviewDelivery(Delivery::ReviewAction(Box::new(
                        ReviewAction::Message(
                            "Select a parsed identifier in the behavior block.".into(),
                        ),
                    ))));
                }
                Err(error) => {
                    return Ok(ReviewDelivery(Delivery::ReviewAction(Box::new(
                        ReviewAction::Message(error.to_string()),
                    ))));
                }
            };
            match reference {
                super::calls::AlgorithmTarget::Binding { name, position } => {
                    return self.declaration_destination(
                        side,
                        crate::declaration::DeclarationDestination {
                            path: self
                                .source
                                .workspace
                                .join(path)
                                .to_string_lossy()
                                .into_owned(),
                            line: position.line,
                            column: position.column,
                            proposed: true,
                            name,
                            module_file: false,
                        },
                    );
                }
                super::calls::AlgorithmTarget::Reference { name, kind } => {
                    selected.target = super::PlanReviewTarget::Call {
                        path: path.clone(),
                        side: side.clone(),
                        owner: owner.clone(),
                        name,
                        kind,
                    };
                }
            }
        }
        let anchor = &selected;
        if !algorithm && let Some(source) = self.workspace_definition(anchor, row, column)? {
            return Ok(ReviewDelivery(Delivery::ReviewAction(Box::new(
                ReviewAction::WorkspaceDefinition(source),
            ))));
        }
        use crate::declaration::DeclarationResolution;
        let result = self.resolve_declaration(anchor, row, column)?;
        let side = match &anchor.target {
            super::PlanReviewTarget::Declaration { side, .. }
            | super::PlanReviewTarget::Call { side, .. } => side,
            _ => crate::error::bail!("select a declaration type, import, or call"),
        };
        let destination = match result {
            DeclarationResolution::Resolved { destination } => destination,
            DeclarationResolution::Intrinsic => {
                return Ok(ReviewDelivery(Delivery::ReviewAction(Box::new(
                    ReviewAction::Message(
                        "This is a language intrinsic with no source declaration.".into(),
                    ),
                ))));
            }
            DeclarationResolution::Invalid { reason }
            | DeclarationResolution::Ambiguous { reason }
            | DeclarationResolution::Unverified { reason } => {
                return Ok(ReviewDelivery(Delivery::ReviewAction(Box::new(
                    ReviewAction::Message(reason),
                ))));
            }
        };
        self.declaration_destination(side, destination)
    }

    fn declaration_destination(
        &mut self,
        side: &str,
        destination: crate::declaration::DeclarationDestination,
    ) -> Result<ReviewDelivery> {
        let design = self
            .source
            .document
            .design
            .as_ref()
            .context("declaration design is unavailable")?;
        if destination.module_file {
            let relative = std::path::Path::new(&destination.path)
                .strip_prefix(&self.source.workspace)
                .ok()
                .map(|path| path.to_string_lossy().replace('\\', "/"));
            if let Some(relative) = &relative {
                for block in self
                    .document
                    .blocks(self.document.revision(), 0..self.document.block_count())?
                {
                    if block.metadata.target.iter().any(|target| self.target.get(&target.id).is_some_and(|anchor| matches!(&anchor.target, super::PlanReviewTarget::File { path } if path == relative))) {
                        return Ok(ReviewDelivery(Delivery::ReviewAction(Box::new(ReviewAction::Jump(BlockAnchor{block:block.id.clone(),position:TextPosition{row:0,column:0}})))));
                    }
                }
                let captured = if side == "baseline" {
                    design.baseline.contains_key(relative)
                } else {
                    design.parsed()?.proposed.contains_key(relative)
                };
                if captured {
                    return self.reveal_target(relative, side, 0, |blocks, targets| {
                        blocks.iter().enumerate().find_map(|(index, block)| {
                            block.metadata.target.iter().any(|range| targets.get(&range.id).is_some_and(|anchor|
                                matches!(&anchor.target, super::PlanReviewTarget::File { path } if path == relative)))
                                .then(|| (index, forge_buffer::block::BlockAnchor {
                                    block: block.id.clone(), position: TextPosition { row: 0, column: 0 },
                                }))
                        })
                    });
                }
            }
            return Ok(ReviewDelivery(Delivery::ReviewAction(Box::new(
                ReviewAction::Source {
                    path: std::path::PathBuf::from(&destination.path),
                    line: 1,
                    column: 0,
                },
            ))));
        }
        if !destination.proposed && side != "baseline" {
            return Ok(ReviewDelivery(Delivery::ReviewAction(Box::new(
                ReviewAction::Source {
                    path: std::path::PathBuf::from(&destination.path),
                    line: destination.line,
                    column: destination.column,
                },
            ))));
        }
        let relative = std::path::Path::new(&destination.path)
            .strip_prefix(&self.source.workspace)
            .ok()
            .map(|path| path.to_string_lossy().replace('\\', "/"));
        if let Some(relative) = relative {
            let text = if side == "baseline" {
                design.baseline.get(&relative).map(|file| &file.text)
            } else {
                design.parsed()?.proposed.get(&relative)
            };
            let Some(text) = text else {
                crate::error::ensure!(
                    !destination.proposed,
                    "resolved declaration snapshot is unavailable"
                );
                return Ok(ReviewDelivery(Delivery::ReviewAction(Box::new(
                    ReviewAction::Source {
                        path: std::path::PathBuf::from(&destination.path),
                        line: destination.line,
                        column: destination.column,
                    },
                ))));
            };
            let presentation = forge_syntax::syntax::DeclarationOverview::present(&relative, text)?;
            let display_position = forge_syntax::syntax::DeclarationOverview::display_position(
                &relative,
                text,
                forge_syntax::syntax::DeclarationPosition {
                    line: destination.line,
                    column: destination.column,
                },
            )?;
            let row_anchor = presentation.source[(display_position.line - 1) as usize];
            for block in self
                .document
                .blocks(self.document.revision(), 0..self.document.block_count())?
            {
                for target in &block.metadata.target {
                    let Some(anchor) = self.target.get(&target.id) else {
                        continue;
                    };
                    if matches!(&anchor.target, super::PlanReviewTarget::Declaration { path, side: target_side, line, column } if path == &relative && target_side == side && row_anchor.is_some_and(|position| position.line == *line && Some(position.column) == *column))
                        && let Some(column) = block
                            .text
                            .row(0)
                            .filter(|row| {
                                row.get(display_position.column as usize..)
                                    .is_some_and(|rest| rest.starts_with(&destination.name))
                            })
                            .map(|_| display_position.column)
                    {
                        return Ok(ReviewDelivery(Delivery::ReviewAction(Box::new(
                            ReviewAction::Jump(BlockAnchor {
                                block: block.id.clone(),
                                position: TextPosition {
                                    row: 0,
                                    column: column as usize,
                                },
                            }),
                        ))));
                    }
                }
            }
            let calls = if side == "baseline" {
                &design.baseline_calls
            } else {
                &design.parsed()?.proposed_calls
            };
            let combined = self.source.analysis.clone().run(|| {
                super::calls::present(
                    &relative,
                    text,
                    calls.get(&relative).map(Vec::as_slice).unwrap_or_default(),
                )
            })?;
            let selected_row = *combined
                .declaration_row
                .get(&(display_position.line as usize - 1))
                .context("definition has no captured display row")?;
            let column = display_position.column as usize;
            return self.reveal_target(&relative, side, selected_row, |blocks, targets| {
                blocks.iter().enumerate().find_map(|(index, block)| {
                    block.metadata.target.iter().find_map(|range| {
                        let anchor = targets.get(&range.id)?;
                        let selected = matches!(&anchor.target,
                            super::PlanReviewTarget::Declaration { path, side: target_side, line, column: saved_column }
                                if path == &relative && target_side == side
                                && row_anchor.is_some_and(|position| position.line == *line && Some(position.column) == *saved_column));
                        (selected && block.text.row(0).and_then(|row| row.get(column..)).is_some_and(|rest| rest.starts_with(&destination.name)))
                            .then(|| (index, forge_buffer::block::BlockAnchor {
                                block: block.id.clone(), position: TextPosition { row: 0, column },
                            }))
                    })
                })
            });
        }
        Ok(ReviewDelivery(Delivery::ReviewAction(Box::new(
            ReviewAction::Source {
                path: std::path::PathBuf::from(&destination.path),
                line: destination.line,
                column: destination.column,
            },
        ))))
    }

    /// Retain edit counters while compact comments have no editable regions.
    fn retain_annotation_revision(&mut self) {
        for block in &self.document.snapshot().block {
            for region in &block.metadata.editable_region {
                self.annotation_revision
                    .insert(region.id.0.clone(), (region.revision, region.sequence));
            }
        }
    }

    pub fn new(
        id: DocumentId,
        view: ViewId,
        mut source: PlanReviewSource,
        width: WidthProfile,
        focused_annotation: Option<String>,
    ) -> Result<Self> {
        view.validate()?;
        if source.files.is_none()
            && let Some(design) = &source.document.design
        {
            let mut files = super::review_files::ReviewFiles::new(
                design,
                &source.rendered,
                &std::collections::BTreeSet::new(),
            )?;
            files
                .loaded
                .extend(files.files.iter().map(|file| file.id.clone()));
            files.loaded.extend(
                design
                    .document
                    .tests
                    .iter()
                    .map(|test| format!("plan:tests:file:{}", super::digest(test.file.as_bytes()))),
            );
            source.files = Some(files);
        }
        source.viewed_files = source.read_viewed_files()?;
        let partial: Vec<_> = source.viewed_files.partial_files().cloned().collect();
        if let Some(inventory) = &mut source.files {
            inventory.loaded.extend(partial);
        }
        let annotation_path = source.plan_directory()?.join("working.json");
        let mut annotation = source
            .storage
            .annotations(annotation_path, source.saved_digest.clone())?;
        if source.document.design.is_some() {
            annotation.reanchor(&source.rendered.navigation)?;
            if let Some(files) = &mut source.files {
                files.pin(annotation.annotation());
            }
        }
        let (block, target) = super::review_projection::project(
            &source,
            &width,
            &[],
            &HashMap::new(),
            focused_annotation.as_deref(),
        )?;
        let document = BufferDocument::new(id.clone(), block)?;
        let mut view_width = DocumentViews::default();
        view_width.open(view.clone(), width.clone())?;
        let walkthrough = WalkthroughStep::index(&source);
        Ok(Self {
            reference: Default::default(),
            reference_context: Default::default(),
            focused_annotation,
            annotation_revision: HashMap::new(),
            id,
            source,
            document,
            source_anchor: HashMap::new(),
            target,
            annotation,
            width,
            view_width,
            view: HashMap::from([(view, InputSequence(0))]),
            walkthrough,
            active_step: None,
        })
    }

    fn walkthrough_index(&self, block: &BlockId) -> Option<usize> {
        let index = block
            .0
            .strip_prefix("plan:walkthrough:")?
            .parse::<usize>()
            .ok()?
            .checked_sub(1)?;
        self.walkthrough
            .get(index)
            .filter(|step| step.block == *block)
            .map(|_| index)
    }

    fn change_file<'a>(&'a self, block: &'a BlockId) -> Option<&'a str> {
        super::review_projection::change_file(block).or_else(|| {
            self.walkthrough_index(block)
                .map(|index| self.walkthrough[index].file.as_str())
        })
    }

    fn walkthrough_progress(&self) -> WalkthroughProgress {
        WalkthroughProgress {
            step: self.active_step.map_or(0, |index| index + 1),
            total: self.walkthrough.len(),
        }
    }

    /// Find the declaration or report file heading that owns the walkthrough.
    fn walkthrough_declaration(&self, card: &BlockId) -> Result<BlockAnchor> {
        let start = self
            .document
            .block_index(card)
            .context("walkthrough step has no visible block")?;
        for index in (0..start).rev() {
            let row = self
                .document
                .blocks(self.document.revision(), index..index + 1)?
                .next()
                .context("walkthrough source row is missing")?;
            if self.walkthrough_index(&row.id).is_some() {
                continue;
            }
            ensure!(
                self.change_file(&row.id) == self.change_file(card)
                    && (row.id.0.contains(":row:")
                        || (matches!(self.source, PlanReviewSource::Report(_))
                            && self.change_file(card) == Some(row.id.0.as_str()))),
                "walkthrough card does not follow its declaration"
            );
            return Ok(BlockAnchor {
                block: row.id.clone(),
                position: TextPosition { row: 0, column: 0 },
            });
        }
        crate::error::bail!("walkthrough declaration is missing")
    }

    /// Publish the card and its preceding declaration so the view can open enclosing folds.
    fn walkthrough_jump(
        &mut self,
        index: usize,
        body: FileDelivery,
    ) -> Result<WalkthroughDelivery> {
        let step = &self.walkthrough[index];
        let reveal = self.walkthrough_declaration(&step.block)?;
        let jump = BlockAnchor {
            block: step.block.clone(),
            position: TextPosition { row: 0, column: 0 },
        };
        self.active_step = Some(index);
        Ok(WalkthroughDelivery {
            body,
            navigation: Some(WalkthroughJump {
                jump,
                reveal,
                walkthrough: self.walkthrough_progress(),
            }),
        })
    }

    fn source_edit(&mut self) -> SourceChanges {
        let mut row = Vec::new();
        let mut current = HashMap::new();
        let mut row_count = 0;
        let tests = self
            .source
            .document
            .design
            .iter()
            .flat_map(|design| &design.document.tests)
            .flat_map(|file| {
                file.cases
                    .iter()
                    .map(move |case| ((file.file.as_str(), case.name.as_str()), case.change))
            })
            .collect::<HashMap<_, _>>();
        let mut test_summary = TestChangeCounts::default();
        let mut file_summary = HashMap::<_, TestChangeCounts>::new();
        for ((path, _), change) in &tests {
            let file = file_summary.entry(*path).or_default();
            for summary in [&mut test_summary, file] {
                summary.add(*change);
            }
        }
        let walkthrough_lines = self
            .source
            .rendered
            .navigation
            .anchor
            .iter()
            .rev()
            .take_while(|anchor| {
                matches!(anchor.target, super::PlanReviewTarget::Walkthrough { .. })
            })
            .filter_map(|anchor| match anchor.target {
                super::PlanReviewTarget::Walkthrough { index, .. } => Some((index, anchor.line)),
                _ => None,
            })
            .collect::<HashMap<_, _>>();
        for block in &self.document {
            let walkthrough = self.walkthrough_index(&block.id);
            let walkthrough_file = walkthrough.map(|index| &self.walkthrough[index].file);
            let walkthrough_step = walkthrough.and_then(|index| {
                self.source
                    .document
                    .design
                    .as_ref()?
                    .document
                    .walkthrough
                    .get(index)
            });
            let walkthrough_note = walkthrough.and_then(|index| {
                let step = walkthrough_step?;
                let title = step
                    .title
                    .as_deref()
                    .filter(|title| !title.trim().is_empty())
                    .unwrap_or("Walkthrough")
                    .split_whitespace()
                    .collect::<Vec<_>>()
                    .join(" ");
                Some(WalkthroughNote {
                    heading: format!("{}/{} {title}", index + 1, self.walkthrough.len()),
                    body: step.comment.clone(),
                })
            });
            let walkthrough_line =
                walkthrough.and_then(|index| walkthrough_lines.get(&index).copied());
            for position in 0..block.text.row_count() {
                let target = block.metadata.target.iter().find(|target| {
                    target.range.start.row <= position && position < target.range.end.row
                });
                let line = walkthrough_line
                    .or_else(|| {
                        target
                            .and_then(|target| self.target.get(&target.id))
                            .map(|anchor| anchor.line)
                    })
                    .unwrap_or_else(|| {
                        if self.source.document.design.is_some() {
                            0
                        } else {
                            row_count + 1
                        }
                    });
                let test = target
                    .and_then(|target| self.target.get(&target.id))
                    .and_then(|anchor| match &anchor.target {
                        super::PlanReviewTarget::TestCase { path, name } => {
                            Some(super::PlanTestSelection {
                                file: path.clone(),
                                name: name.clone(),
                            })
                        }
                        _ => None,
                    });
                let check = target
                    .and_then(|target| self.target.get(&target.id))
                    .and_then(|anchor| {
                        if let super::PlanReviewTarget::Check { id } = &anchor.target {
                            Some(id)
                        } else {
                            None
                        }
                    });
                let test_change = test
                    .as_ref()
                    .and_then(|test| tests.get(&(test.file.as_str(), test.name.as_str())))
                    .copied();
                let test_file = target
                    .and_then(|target| self.target.get(&target.id))
                    .and_then(|anchor| {
                        matches!(
                            anchor.target,
                            super::PlanReviewTarget::Section {
                                section: super::PlanSection::Tests
                            }
                        )
                        .then_some(anchor.path.as_ref())
                        .flatten()
                    });
                let file_path = walkthrough_step.map(|step| &step.path).or_else(|| {
                    target
                        .and_then(|target| self.target.get(&target.id))
                        .and_then(|anchor| match &anchor.target {
                            super::PlanReviewTarget::File { path } => Some(path),
                            _ => None,
                        })
                });
                let id = format!("{}:{}", block.id.0, position);
                let anchor = SourceRow {
                    id: id.clone(),
                    source_line: line,
                    test,
                    check: check.cloned(),
                    test_change,
                    test_file: test_file.cloned(),
                    test_summary: (block.id.0 == "plan:section:tests")
                        .then_some(&test_summary)
                        .or_else(|| test_file.and_then(|path| file_summary.get(path.as_str())))
                        .copied(),
                    walkthrough_file: walkthrough_file.cloned(),
                    file_path: file_path.cloned(),
                    walkthrough_note: walkthrough_note.clone(),
                };

                if self.source_anchor.get(&id) != Some(&anchor) {
                    row.push(anchor.clone());
                }
                current.insert(id, anchor);
                row_count += 1;
            }
        }
        let mut removed = self
            .source_anchor
            .keys()
            .filter(|id| !current.contains_key(*id))
            .cloned()
            .collect::<Vec<_>>();
        removed.sort();
        self.source_anchor = current;
        SourceChanges {
            upsert: row,
            remove: removed,
        }
    }

    pub fn snapshot(&self) -> BufferSnapshot {
        self.document.snapshot()
    }

    pub fn saved_digest(&self) -> &str {
        &self.source.saved_digest
    }

    fn action(&mut self, input: &DocumentInput) -> Result<PlanNavigationAnchor> {
        let target = self
            .validate_input(input)?
            .context("plan review input has no source target")?;
        Ok(self
            .target
            .get(&target)
            .context("plan review source target is missing")?
            .clone())
    }

    fn check_input(&self, input: &DocumentInput) -> Result<Option<TargetId>> {
        let sequence = self
            .view
            .get(&input.view)
            .context("plan review view is closed")?;
        ensure!(
            input.sequence.0 > sequence.0,
            "plan review input was superseded"
        );
        self.input_target(input)
    }

    fn input_target(&self, input: &DocumentInput) -> Result<Option<TargetId>> {
        input.validate()?;
        ensure!(
            input.document == self.id && input.revision == self.document.revision(),
            "plan review input revision changed"
        );
        let block = self
            .document
            .block(&input.block)
            .context("plan review input block is missing")?;
        let line = block
            .text
            .row(input.position.row)
            .context("plan review input row is missing")?;
        ensure!(
            line.is_char_boundary(input.position.column),
            "plan review input column is invalid"
        );
        let target = block
            .metadata
            .target
            .iter()
            .find(|target| {
                target.range.start <= input.position && input.position < target.range.end
            })
            .map(|target| target.id.clone());
        ensure!(input.target == target, "plan review input target changed");
        Ok(target)
    }

    fn validate_input(&mut self, input: &DocumentInput) -> Result<Option<TargetId>> {
        let target = self.check_input(input)?;
        *self
            .view
            .get_mut(&input.view)
            .context("plan review view is closed")? = input.sequence;
        Ok(target)
    }

    fn diff_view(&self) -> DiffViewOptions {
        DiffViewOptions {
            filters: None,
            compact_context: false,
            tree_sitter_diff: false,
            hide_rename_references: true,
            hide_delimiter_changes: false,
            disable_extractions: false,
            presentation: DiffPresentation::Semantic,
            visibility: if self.source.filter.public_only {
                DiffVisibility::Public
            } else {
                DiffVisibility::All
            },
        }
    }

    fn toggle_visibility(&mut self, toggle: FilterToggle) -> Result<ReviewDelivery> {
        ensure!(
            self.source.document.design.is_some(),
            "visibility filters require a declaration design"
        );
        self.retain_annotation_revision();
        let previous_filter = self.source.filter;
        let enabled = match toggle {
            FilterToggle::Public => &mut self.source.filter.public_only,
            FilterToggle::Tests => &mut self.source.filter.show_tests,
            FilterToggle::Imports => &mut self.source.filter.show_imports,
        };
        *enabled = !*enabled;
        // Explicit visibility changes supersede per-navigation reveals.
        let previous_revealed = std::mem::take(&mut self.source.revealed);
        let projection = super::review_projection::project(
            &self.source,
            &self.width,
            &[],
            &self.annotation_revision,
            None,
        )
        .and_then(|(block, target)| {
            let patch = self
                .document
                .splice(0..self.document.block_count(), block)?;
            Ok((patch, target))
        });
        if projection.is_err() {
            self.source.revealed = previous_revealed;
            self.source.filter = previous_filter;
        }
        let (patch, target) = projection?;
        self.focused_annotation = None;
        self.target = target;
        let source_edit = self.source_edit();
        Ok(ReviewDelivery(Delivery::FilterUpdate(Box::new(
            FilterUpdate {
                change: ReviewPatch {
                    patch,
                    source_edit,
                    annotation: self.annotation.annotation().to_vec(),
                    jump: None,
                },
                public_only: self.source.filter.public_only,
                show_tests: self.source.filter.show_tests,
                show_imports: self.source.filter.show_imports,
                diff_view: self.diff_view(),
                diff_capabilities: DiffCapabilities::SemanticOnly,
            },
        ))))
    }

    /// Splice the requested body while preserving every other cached subtree.
    fn materialize_file(&mut self, file: &str) -> Result<FileDelivery> {
        let inventory = self
            .source
            .files
            .as_ref()
            .context("plan has no deferred files")?;
        if inventory.loaded.contains(file) {
            return Ok(FileDelivery::default());
        }
        let heading = self
            .document
            .block(&BlockId(file.to_owned()))
            .context("plan file heading is missing")?;
        let anchor = heading
            .metadata
            .target
            .iter()
            .find_map(|range| self.target.get(&range.id))
            .context("plan file anchor is missing")?;
        let path = anchor
            .path
            .as_deref()
            .context("plan file path is missing")?;
        let (body, targets) = self.source.analysis.clone().run(|| {
            super::design_review::project(
                &self.source.document,
                &self.width,
                super::design_review::ReviewAnnotationView {
                    annotation: &[],
                    revision: &self.annotation_revision,
                    focused: None,
                },
                &self.source.syntax,
                self.source.files.as_ref(),
                super::design_review::ReviewSelection {
                    filter: self.source.filter,
                    revealed: &self.source.revealed,
                    body: Some(super::design_review::FileBody {
                        id: file,
                        path,
                        first_line: anchor.line,
                    }),
                },
            )
        })?;
        let mut body = forge_buffer::collapse::project(body, &self.source.collapse)?;
        if file.starts_with("plan:design:file:") {
            for block in &mut body {
                block.metadata.change_scope.get_or_insert_with(|| {
                    forge_buffer::change::ChangeScope {
                        file: file.to_owned(),
                        target: forge_buffer::change::ChangeTarget::Context,
                    }
                });
            }
        }
        ensure!(!body.is_empty(), "expanded plan file is missing");
        let start = self
            .document
            .block_index(&BlockId(file.to_owned()))
            .context("plan file heading is missing")?;
        let mut removed = Vec::new();
        let mut end = start;
        for block in self
            .document
            .blocks(self.document.revision(), start..self.document.block_count())?
            .take_while(|block| {
                block.id.0 == file
                    || self.change_file(&block.id) == Some(file)
                    || block
                        .id
                        .0
                        .strip_prefix(file)
                        .is_some_and(|suffix| suffix.starts_with(':'))
            })
        {
            removed.extend(block.metadata.target.iter().map(|range| range.id.clone()));
            end += 1;
        }
        let mut added = Vec::new();
        for range in body.iter().flat_map(|block| &block.metadata.target) {
            if let Some(anchor) = targets.get(&range.id) {
                added.push((range.id.clone(), anchor.clone()));
            }
        }
        // BufferDocument rebases enclosing section folds when their endpoint is replaced.
        let patch = self.document.splice(start..end, body)?;
        for id in removed {
            self.target.remove(&id);
        }
        self.target.extend(added);
        self.source
            .files
            .as_mut()
            .unwrap()
            .loaded
            .insert(file.to_owned());
        Ok(FileDelivery {
            change: Some(ReviewPatch {
                patch,
                source_edit: self.source_edit(),
                annotation: self.annotation.annotation().to_vec(),
                jump: None,
            }),
        })
    }

    /// Regroup cached files or rebuild both occurrences of a partially reviewed file.
    fn group_review_files(
        &mut self,
        viewed: &forge_diff_view::presentation::file_review::ReviewProgress,
    ) -> Result<ReviewDelivery> {
        let (blocks, targets) = if viewed.partial_files().next().is_some()
            || self.source.viewed_files.partial_files().next().is_some()
        {
            if let Some(inventory) = &mut self.source.files {
                inventory.loaded.extend(viewed.partial_files().cloned());
            }
            let previous = std::mem::replace(&mut self.source.viewed_files, viewed.clone());
            let projected = super::review_projection::project(
                &self.source,
                &self.width,
                &[],
                &self.annotation_revision,
                self.focused_annotation.as_deref(),
            );
            self.source.viewed_files = previous;
            let (blocks, targets) = projected?;
            (blocks, Some(targets))
        } else {
            let mut blocks = self.document.snapshot().block;
            super::review_projection::group_changes(&mut blocks, &self.target, viewed)?;
            (blocks, None)
        };
        let patch = self
            .document
            .splice(0..self.document.block_count(), blocks)?;
        if let Some(targets) = targets {
            self.target = targets;
        }
        Ok(ReviewDelivery(Delivery::ReviewPatch(Box::new(
            ReviewPatch {
                patch,
                source_edit: self.source_edit(),
                annotation: self.annotation.annotation().to_vec(),
                jump: None,
            },
        ))))
    }

    fn expand_gap(&mut self, input: &DocumentInput) -> Result<ReviewDelivery> {
        let block = self
            .document
            .block(&input.block)
            .context("missing plan gap")?;
        let request = forge_diff_view::view::action::gap_request(input, block)?;
        let gap = &block.metadata.gaps[0];
        let files = self
            .source
            .files
            .as_mut()
            .context("plan source is unavailable")?;
        let previous = files.gaps.get(&request.id).copied();
        let mut extent = previous.unwrap_or_default();
        extent.expand(gap, &request)?;
        files.gaps.insert(request.id.clone(), extent);
        self.retain_annotation_revision();
        let projection = super::review_projection::project(
            &self.source,
            &self.width,
            &[],
            &self.annotation_revision,
            None,
        )
        .and_then(|(blocks, targets)| {
            let patch = self
                .document
                .splice(0..self.document.block_count(), blocks)?;
            Ok((patch, targets))
        });
        if projection.is_err() {
            let gaps = &mut self.source.files.as_mut().expect("plan source").gaps;
            if let Some(previous) = previous {
                gaps.insert(request.id, previous);
            } else {
                gaps.remove(&request.id);
            }
        }
        let (patch, targets) = projection?;
        self.target = targets;
        self.focused_annotation = None;
        Ok(ReviewDelivery(Delivery::ReviewPatch(Box::new(
            ReviewPatch {
                patch,
                source_edit: self.source_edit(),
                annotation: self.annotation.annotation().to_vec(),
                jump: None,
            },
        ))))
    }

    fn toggle_declaration(
        &mut self,
        owner: &forge_buffer::identity::BlockId,
    ) -> Result<ReviewDelivery> {
        let collapse = self
            .document
            .block(owner)
            .and_then(|block| block.metadata.collapse.first())
            .cloned()
            .context("cursor is not inside a collapsible declaration")?;
        let jump = if self.walkthrough_index(&collapse.opening.block).is_some() {
            self.walkthrough_declaration(&collapse.opening.block)?
        } else {
            collapse.opening.clone()
        };
        self.retain_annotation_revision();
        let previous = self
            .source
            .collapse
            .insert(collapse.id.clone(), !collapse.closed);
        let projection = super::review_projection::project(
            &self.source,
            &self.width,
            &[],
            &self.annotation_revision,
            None,
        )
        .and_then(|(block, target)| {
            let patch = self
                .document
                .splice(0..self.document.block_count(), block)?;
            Ok((patch, target))
        });
        if projection.is_err() {
            if let Some(previous) = previous {
                self.source.collapse.insert(collapse.id.clone(), previous);
            } else {
                self.source.collapse.remove(&collapse.id);
            }
        }
        let (patch, target) = projection?;
        self.target = target;
        self.focused_annotation = None;
        let source_edit = self.source_edit();
        Ok(ReviewDelivery(Delivery::ReviewPatch(Box::new(
            ReviewPatch {
                patch,
                source_edit,
                annotation: self.annotation.annotation().to_vec(),
                jump: Some(jump),
            },
        ))))
    }

    fn update_view(&mut self, view: ViewId, width: Option<WidthProfile>) -> Result<ReviewDelivery> {
        let opening = width.is_some();
        let change = match width {
            Some(width) => self.view_width.prepare_open(view.clone(), width)?,
            None => self.view_width.prepare_close(&view),
        };
        let projection = if let Some(profile) = self
            .view_width
            .profile_after(&change)
            .filter(|profile| *profile != &self.width)
        {
            let revision = self
                .document
                .blocks(self.document.revision(), 0..self.document.block_count())?
                .flat_map(|block| &block.metadata.editable_region)
                .map(|region| (region.id.0.clone(), (region.revision, region.sequence)))
                .collect();
            let (block, target) = super::review_projection::project(
                &self.source,
                profile,
                &[],
                &revision,
                self.focused_annotation.as_deref(),
            )?;
            let patch = self
                .document
                .splice(0..self.document.block_count(), block)?;
            Some((profile.clone(), patch, target))
        } else {
            None
        };
        self.view_width.apply(change)?;
        let patch = projection.map(|(profile, patch, target)| {
            self.width = profile;
            self.target = target;
            patch
        });
        if opening {
            self.view.entry(view).or_insert(InputSequence(0));
        } else {
            self.view.remove(&view);
        }
        let source_edit = self.source_edit();
        Ok(ReviewDelivery(Delivery::ReviewPatch(Box::new(
            ReviewPatch {
                patch: patch.flatten(),
                source_edit,
                annotation: self.annotation.annotation().to_vec(),
                jump: None,
            },
        ))))
    }
}

#[cfg(test)]
mod tests {
    use crate::review_input::FileComparison;
    use forge_buffer::change::ChangeLine;
    use forge_diff_view::presentation::file_review::ReviewProgress;
    use forge_syntax::source::SourceSide;
    use std::collections::BTreeSet;
    use std::path::{Path, PathBuf};

    use super::*;

    // The saved view can stay stable even when the review compares a different pair.
    const CATALOG_PATH: &str = "catalog.rs";

    #[test]
    fn review_compares_split_payloads_in_one_file() -> Result<()> {
        let plan = catalog_behavior(
            "...\n- total ← subtotal(items)\n+ total ← estimate(items)\n  # keep the rounding rule\n\n  return total\n... # omitted tail",
        )?;
        let design = plan.design.as_ref().unwrap();
        let comparison = catalog_comparison(design)?;
        let old = compared_text(&comparison, SourceSide::Old);
        let new = compared_text(&comparison, SourceSide::New);
        assert!(old.contains("total ← subtotal(items)"));
        assert!(!old.contains("total ← estimate(items)"));
        assert!(new.contains("total ← estimate(items)"));
        assert!(!new.contains("total ← subtotal(items)"));
        assert!(old.contains("pub fn limit() -> u32;"));
        assert!(new.contains("pub fn limit() -> u64;"));
        assert_eq!(comparison.handle.hunks().len(), 2);
        for input in [old, new] {
            assert_eq!(input.matches("# keep the rounding rule").count(), 1);
            assert!(input.contains("... # omitted tail"));
        }
        let mut review = catalog_review(plan)?;
        let initial = review.snapshot();
        let signature = initial
            .block
            .iter()
            .find(|block| {
                block
                    .text
                    .row(0)
                    .is_some_and(|row| row.contains("fn tally("))
                    && block.metadata.conceal.is_empty()
            })
            .unwrap();
        assert_eq!(signature.metadata.collapse.len(), 1);
        refresh_catalog(&mut review)?;
        assert!(review_text(&review).contains("# keep the rounding rule"));
        Ok(())
    }

    #[test]
    fn change_hunks_pair_only_inside_authored_boundaries() -> Result<()> {
        let plan = catalog_behavior(
            "- total ← subtotal()\n+ total ← estimate()\n...\n- count ← estimate()\n+ count ← subtotal()",
        )?;
        let review = catalog_review(plan)?;
        let text = review_text(&review);
        assert_eq!(text.matches("total ← subtotal()").count(), 1);
        assert_eq!(text.matches("count ← subtotal()").count(), 1);
        let snapshot = review.snapshot();
        let omission = snapshot
            .block
            .iter()
            .find(|block| block.text.row(0).is_some_and(|row| row.trim() == "..."))
            .unwrap();
        assert!(omission.metadata.gaps.is_empty());
        let comparison = catalog_comparison(review.source.document.design.as_ref().unwrap())?;
        let old: Vec<_> = compared_text(&comparison, SourceSide::Old)
            .lines()
            .collect();
        let new: Vec<_> = compared_text(&comparison, SourceSide::New)
            .lines()
            .collect();
        for hunk in comparison.handle.hunks().iter().take(2) {
            assert_eq!(hunk.old_lines.len(), 1);
            assert_eq!(hunk.new_lines.len(), 1);
            let before = old[hunk.old_lines.start]
                .trim()
                .split_once(" ← ")
                .unwrap()
                .0;
            let after = new[hunk.new_lines.start]
                .trim()
                .split_once(" ← ")
                .unwrap()
                .0;
            assert_eq!(before, after);
        }
        Ok(())
    }

    #[test]
    fn progress_translates_exact_authored_rows() -> Result<()> {
        let plan = catalog_behavior("- total ← subtotal()\n+ total ← estimate()\n  return total")?;
        let comparison = catalog_comparison(plan.design.as_ref().unwrap())?;
        let [body, signature] = comparison.handle.hunks() else {
            panic!("expected one behavior edit and one signature edit")
        };
        let before = ChangeLine::Before(body.old_lines.start);
        let after = ChangeLine::After(body.new_lines.start);
        let (ChangeLine::After(saved_before), ChangeLine::After(saved_after)) = (
            comparison.saved_change(before),
            comparison.saved_change(after),
        ) else {
            panic!("both statements come from proposed behavior")
        };
        assert_eq!(saved_before + 1, saved_after);
        assert_eq!(
            comparison.current_change(ChangeLine::After(saved_before)),
            Some(before)
        );
        assert_eq!(
            comparison.current_change(ChangeLine::After(saved_after)),
            Some(after)
        );
        assert_eq!(
            comparison.current_change(ChangeLine::After(saved_before - 1)),
            None
        );
        assert_eq!(
            comparison.current_change(ChangeLine::After(saved_after + 1)),
            None
        );
        let later = ChangeLine::After(signature.new_lines.start);
        assert_eq!(
            comparison.current_change(comparison.saved_change(later)),
            Some(later)
        );
        Ok(())
    }

    #[test]
    fn review_preserves_unsplit_declarations() -> Result<()> {
        let mut plan = catalog_behavior("- total ← subtotal()\n+ total ← estimate()")?;
        let saved = crate::render_plan(&plan)?.markdown;
        let design = plan.design.as_mut().unwrap();
        let authored = FileComparison::authored(design, CATALOG_PATH, CATALOG_PATH)?;
        assert!(compared_text(&authored, SourceSide::New).contains("- total ← subtotal()"));
        assert!(saved.contains("- total ← subtotal()"));
        design.baseline_calls.insert(
            CATALOG_PATH.into(),
            vec![catalog_body(forge_plan::FunctionBehavior::Algorithm(
                "return stored()".into(),
            ))],
        );
        design.parsed_mut()?.source_fingerprint = design.source_fingerprint()?;
        let captured = catalog_comparison(design)?;
        assert!(compared_text(&captured, SourceSide::Old).contains("return stored()"));
        assert!(compared_text(&captured, SourceSide::New).contains("- total ← subtotal()"));
        design.baseline.clear();
        design.baseline_calls.clear();
        design.parsed_mut()?.source_fingerprint = design.source_fingerprint()?;
        let added = catalog_comparison(design)?;
        assert!(added.sides.before.is_none());
        assert!(compared_text(&added, SourceSide::New).contains("- total ← subtotal()"));
        design.parsed_insert(
            CATALOG_PATH,
            "pub fn tally() -> u32;\n".into(),
            vec![catalog_body(forge_plan::FunctionBehavior::Algorithm(
                "return computed()".into(),
            ))],
        )?;
        let algorithm = catalog_comparison(design)?;
        assert!(algorithm.sides.before.is_none());
        assert!(compared_text(&algorithm, SourceSide::New).contains("return computed()"));
        Ok(())
    }

    #[test]
    fn distant_edits_reveal_local_context_and_enclosing_declarations() -> Result<()> {
        let fields = catalog_fields();
        let before = format!("export class Shelf {{\n{fields}}}\n");
        let after = before
            .replace("slot_09: number", "slot_09: string")
            .replace("slot_31: number", "slot_31: string");
        let review = catalog_review(catalog_plan("catalog.ts", &before, &after)?)?;
        let text = review_text(&review);
        assert_eq!(text.matches("class Shelf").count(), 1);
        for index in [6, 7, 8, 9, 10, 11, 12, 28, 29, 30, 31, 32, 33, 34] {
            assert!(
                text.contains(&format!("slot_{index:02}")),
                "missing neighboring field {index}"
            );
        }
        assert!(!text.contains("slot_20"));
        assert!(!text.contains("slot_03"));
        Ok(())
    }

    #[test]
    fn context_expansion_stops_at_scope_boundaries() -> Result<()> {
        let fields = catalog_fields();
        let before =
            format!("export class Shelf {{\n{fields}}}\n\nexport class Rack {{\n{fields}}}\n");
        let after = before.replacen("slot_14: number", "slot_14: string", 1);
        let mut review = catalog_review(catalog_plan("catalog.ts", &before, &after)?)?;
        for sequence in 1..=20 {
            let snapshot = review.snapshot();
            let Some((block, gap)) = snapshot.block.iter().find_map(|block| {
                block
                    .metadata
                    .gaps
                    .iter()
                    .find(|gap| gap.up || gap.down)
                    .map(|gap| (block, gap))
            }) else {
                assert!(!review_text(&review).contains("class Rack"));
                assert!(review_text(&review).contains("slot_14: string"));
                assert!(sequence > 1, "expected an expandable gap");
                return Ok(());
            };
            let direction = if gap.up { "up" } else { "down" };
            review.expand_gap(&DocumentInput {
                document: DocumentId("catalog".into()),
                view: ViewId("view".into()),
                revision: snapshot.revision,
                sequence: InputSequence(sequence),
                action: format!("source_gap:{direction}:{}:{}", gap.remaining, gap.id),
                block: block.id.clone(),
                position: TextPosition { row: 0, column: 0 },
                target: None,
            })?;
        }
        panic!("expansion must exhaust the captured scope");
    }

    #[test]
    fn saved_comment_ranges_follow_successful_replacements() -> Result<()> {
        let mut review = catalog_review(comment_catalog()?)?;
        review.annotation = Box::<CatalogThread>::default();
        let digest = review.saved_digest().to_owned();
        let first = catalog_comment(&review, "slot_17");
        let second = catalog_comment(&review, "slot_19");
        assert!(!review_text(&review).contains("slot_17"));
        review.save_annotations(&digest, vec![first])?;
        refresh_catalog(&mut review)?;
        assert!(review_text(&review).contains("slot_17"));
        review.save_annotations(&digest, vec![second])?;
        assert!(review.save_annotations("different digest", vec![]).is_err());
        refresh_catalog(&mut review)?;
        assert!(!review_text(&review).contains("slot_17"));
        assert!(review_text(&review).contains("slot_19"));
        review.save_annotations(&digest, vec![])?;
        refresh_catalog(&mut review)?;
        assert!(!review_text(&review).contains("slot_19"));
        Ok(())
    }

    #[test]
    fn revision_layout_includes_recovered_comments() -> Result<()> {
        let mut review = catalog_review(comment_catalog()?)?;
        review.annotation = Box::<CatalogThread>::default();
        let comment = catalog_comment(&review, "slot_17");
        let digest = review.saved_digest().to_owned();
        review.save_annotations(&digest, vec![comment])?;

        let mut plan = comment_catalog()?;
        plan.version = review.source.document.version + 1;
        let mut source = crate::fixture::source(plan)?;
        source.filter = review.source.filter;
        source.storage = Arc::new(CatalogStorage(Arc::clone(&source.storage)));
        let mut next = super::super::review_source::EditableReviewSource::try_from(source)?;
        review.editable()?.prepare_update(&mut next)?;
        review.editable()?.update(next)?;
        assert_eq!(review_text(&review).matches("slot_17").count(), 1);
        let saved = review.annotation.annotation()[0].source.start_line;
        assert!(
            review
                .target
                .values()
                .any(|anchor| anchor.line == saved && anchor.label.contains("slot_17"))
        );
        Ok(())
    }

    fn catalog_behavior(change: &str) -> Result<forge_plan::PlanDocument> {
        let before = "pub fn tally() -> u32;\npub fn limit() -> u32;\n";
        let after = "pub fn tally() -> u32;\npub fn limit() -> u64;\n";
        let mut plan = catalog_plan(CATALOG_PATH, before, after)?;
        plan.design.as_mut().unwrap().parsed_insert(
            CATALOG_PATH,
            after.into(),
            vec![catalog_body(forge_plan::FunctionBehavior::Change(
                change.into(),
            ))],
        )?;
        Ok(plan)
    }

    fn catalog_body(behavior: forge_plan::FunctionBehavior) -> forge_plan::FunctionBody {
        forge_plan::FunctionBody {
            owner: "tally".into(),
            behavior: Some(behavior),
        }
    }

    fn catalog_plan(path: &str, before: &str, after: &str) -> Result<forge_plan::PlanDocument> {
        let mut plan = forge_plan::test_fixture("catalog", "Review the catalog");
        let mut design = forge_plan::DeclarationDesign::scratch(std::collections::BTreeMap::from(
            [(path.into(), after.into())],
        ))?;
        design.baseline.insert(
            path.into(),
            forge_plan::DeclarationFile::new(path, before.into(), "before".into(), &[])?,
        );
        design.parsed_mut()?.source_fingerprint = design.source_fingerprint()?;
        plan.design = Some(design);
        Ok(plan)
    }

    fn comment_catalog() -> Result<forge_plan::PlanDocument> {
        let fields = catalog_fields();
        let before = format!("export class Shelf {{\n{fields}}}\n");
        let after = before
            .replace("slot_03: number", "slot_03: string")
            .replace("slot_36: number", "slot_36: string");
        catalog_plan("catalog.ts", &before, &after)
    }

    fn catalog_fields() -> String {
        (0..42)
            .map(|index| format!("  slot_{index:02}: number;\n"))
            .collect()
    }

    fn catalog_review(plan: forge_plan::PlanDocument) -> Result<ReadOnlyPlanReview> {
        let mut source = crate::fixture::source(plan)?;
        source.filter = forge_syntax::syntax::DeclarationFilter::ALL;
        ReadOnlyPlanReview::new(
            DocumentId("catalog".into()),
            ViewId("view".into()),
            source,
            WidthProfile::default(),
            None,
        )
    }

    fn catalog_comparison(design: &forge_plan::DeclarationDesign) -> Result<FileComparison> {
        FileComparison::review(design, CATALOG_PATH, CATALOG_PATH)
    }

    fn compared_text(comparison: &FileComparison, side: SourceSide) -> &str {
        let input = match side {
            SourceSide::Old => &comparison.sides.before,
            SourceSide::New => &comparison.sides.after,
        };
        &input.as_ref().unwrap().declaration.text
    }

    fn review_text(review: &ReadOnlyPlanReview) -> String {
        review
            .snapshot()
            .block
            .iter()
            .flat_map(|block| block.text.wire_rows())
            .collect::<Vec<_>>()
            .join("\n")
    }

    fn catalog_comment(review: &ReadOnlyPlanReview, name: &str) -> ReviewAnnotation {
        let line = review
            .source
            .rendered
            .navigation
            .anchor
            .iter()
            .find(|anchor| anchor.label.contains(name))
            .unwrap()
            .line;
        ReviewAnnotation {
            id: "catalog-comment".into(),
            parent_id: None,
            source: forge_plan::PlanAnnotationInput {
                start_line: line,
                end_line: line,
                body: "Keep the catalog field visible.".into(),
                attachments: Vec::new(),
                thread_context: None,
                review: None,
                diff: None,
            },
            attachments: Vec::new(),
            anchor: None,
        }
    }

    fn refresh_catalog(review: &mut ReadOnlyPlanReview) -> Result<()> {
        let mut width = review.width.clone();
        width.columns -= 1;
        review.update_view(ViewId("view".into()), Some(width))?;
        Ok(())
    }

    #[derive(Default)]
    struct CatalogThread(Vec<ReviewAnnotation>);

    impl AnnotationSession for CatalogThread {
        fn annotation(&self) -> &[ReviewAnnotation] {
            &self.0
        }

        fn reanchor(&mut self, _: &crate::PlanNavigationIndex) -> Result<()> {
            Ok(())
        }

        fn replace(&mut self, items: Vec<ReviewAnnotation>) -> Result<()> {
            self.0 = items;
            Ok(())
        }

        fn feedback_input(
            &self,
            annotation: &ReviewAnnotation,
        ) -> Result<forge_plan::PlanAnnotationInput> {
            Ok(annotation.source.clone())
        }
    }

    struct CatalogStorage(Arc<dyn crate::review_source::ReviewStorage>);

    impl crate::review_source::ReviewStorage for CatalogStorage {
        fn definition_paths(&self, target: &Path, workspace: &Path) -> Result<(PathBuf, PathBuf)> {
            self.0.definition_paths(target, workspace)
        }

        fn workspace_source(&self, workspace: &Path, path: &str) -> Result<Option<String>> {
            self.0.workspace_source(workspace, path)
        }

        fn annotations(&self, _: PathBuf, _: String) -> Result<Box<dyn AnnotationSession>> {
            Ok(Box::<CatalogThread>::default())
        }

        fn progress(&self, path: &Path) -> Result<ReviewProgress> {
            self.0.progress(path)
        }

        fn save_progress(&self, path: &Path, progress: &ReviewProgress) -> Result<()> {
            self.0.save_progress(path, progress)
        }
    }

    #[test]
    fn plan_gap_reveals_captured_fields_without_renumbering_the_next_declaration() -> Result<()> {
        let mut plan = forge_plan::test_fixture("plan", "Expand a declaration");
        let fields = (0..42)
            .map(|i| format!("    pub field_{i}: usize,\n"))
            .collect::<String>();
        let original = format!("pub struct Record {{\n{fields}}}\n\npub fn save();\n");
        let changed = original
            .replace("field_21:", "renamed:")
            .replace("save()", "write()");
        let path = "record.rs";
        let mut design = forge_plan::DeclarationDesign::scratch(std::collections::BTreeMap::from(
            [(path.into(), changed)],
        ))?;
        design.baseline.insert(
            path.into(),
            forge_plan::DeclarationFile::new(path, original, "before".into(), &[])?,
        );
        design.parsed_mut()?.source_fingerprint = design.source_fingerprint()?;
        plan.design = Some(design);
        let mut source = crate::fixture::source(plan)?;
        source.filter = forge_syntax::syntax::DeclarationFilter::ALL;
        let file = format!("plan:design:file:{}", forge_plan::digest(path.as_bytes()));
        source.files = Some(crate::review_files::ReviewFiles::new(
            source.document.design.as_ref().unwrap(),
            &source.rendered,
            &BTreeSet::from([file]),
        )?);
        let id = DocumentId("gap-plan".into());
        let view = ViewId("view".into());
        let review = ReadOnlyPlanReview::new(
            id.clone(),
            view.clone(),
            source,
            WidthProfile::default(),
            None,
        )?;
        let initial = review.snapshot();
        let bar = initial
            .block
            .iter()
            .find(|block| block.metadata.gaps.first().is_some_and(|gap| gap.up))
            .expect("preceding gap");
        let gap = &bar.metadata.gaps[0];
        let input = DocumentInput {
            document: id.clone(),
            view,
            revision: initial.revision,
            sequence: InputSequence(1),
            action: format!("source_gap:up:{}:{}", gap.remaining, gap.id),
            block: bar.id.clone(),
            position: TextPosition { row: 0, column: 0 },
            target: None,
        };
        let line = |review: &ReadOnlyPlanReview| {
            review
                .target
                .values()
                .find(|anchor| anchor.label.contains("write"))
                .unwrap()
                .line
        };
        let original_line = line(&review);
        let store = PlanReviewStore::default();
        store.insert(review, store.admit(id.clone())?)?;
        store.action(input.clone(), None)?;
        assert!(store.action(input, None).is_err());
        let documents = store.document.lock().unwrap();
        let updated = &documents[&id].0;
        assert_eq!(line(updated), original_line);
        let retained = updated.document.block(&bar.id).unwrap();
        assert_eq!(retained.metadata.gaps[0].remaining + 10, gap.remaining);
        Ok(())
    }

    #[tokio::test]
    async fn walkthrough_loads_private_declarations_and_steps_in_authored_order() -> Result<()> {
        let mut plan = forge_plan::test_fixture("plan", "Walkthrough");
        let worker = concat!(
            "/// Owns pending jobs.\nstruct Worker;\n\n",
            "/// Tracks worker activity.\nenum State {\n    /// Waits for a job.\n    Idle,\n}\n\n",
            "impl Worker {\n    fn start(\n        &self,\n    );\n}\n\nfn configure();\n\nfn publish();\n\nfn private_helper();\n",
        );
        let mut design =
            forge_plan::DeclarationDesign::scratch(std::collections::BTreeMap::from([
                ("worker.rs".into(), worker.into()),
                ("entry.rs".into(), "fn register();\n".into()),
                ("lib.rs".into(), "pub mod helpers;\n".into()),
                ("helpers.rs".into(), "pub fn helper();\n".into()),
            ]))?;
        design.parsed_mut()?.proposed_calls.insert(
            "worker.rs".into(),
            vec![forge_plan::FunctionBody {
                owner: "Worker::start".into(),
                behavior: Some(forge_plan::FunctionBehavior::Algorithm(
                    "acquire_lease()".into(),
                )),
            }],
        );
        let fallback = super::super::review_file_layout::order(&design, &Default::default())?;
        assert_eq!(
            fallback
                .iter()
                .filter(|file| ["lib.rs", "helpers.rs"].contains(&file.proposed.as_str()))
                .map(|file| file.proposed.as_str())
                .collect::<Vec<_>>(),
            ["lib.rs", "helpers.rs"]
        );
        design.document.walkthrough = [
            ("worker.rs", "configure", "Introduce the worker."),
            ("entry.rs", "register", "Register the worker."),
            (
                "worker.rs",
                "Worker::start",
                "Acquire a `lease` before delivering pending jobs.\n\n```text\n  acquire_worker_and_persist_the_lease()\n```",
            ),
            ("worker.rs", "Worker", "Own the worker."),
            ("worker.rs", "State", "Represent the idle phase."),
            ("worker.rs", "publish", "Deliver the job."),
        ]
        .map(
            |(path, symbol, comment)| forge_plan::DesignWalkthroughComment {
                path: path.into(),
                symbol: symbol.into(),
                title: (symbol == "Worker::start").then(|| "Acquire the lease".into()),
                comment: comment.into(),
            },
        )
        .into();
        let order = super::super::review_file_layout::order(&design, &Default::default())?;
        assert_eq!(
            order
                .iter()
                .map(|file| file.proposed.as_str())
                .collect::<Vec<_>>(),
            ["worker.rs", "entry.rs", "lib.rs", "helpers.rs"]
        );
        plan.design = Some(design);
        let mut source = crate::fixture::source(plan)?;
        source.filter.public_only = true;
        source.files = Some(crate::review_files::ReviewFiles::new(
            source.document.design.as_ref().unwrap(),
            &source.rendered,
            &BTreeSet::new(),
        )?);
        let id = DocumentId("review".into());
        let view = ViewId("view".into());
        let review = ReadOnlyPlanReview::new(
            id.clone(),
            view.clone(),
            source,
            WidthProfile::default(),
            None,
        )?;
        let steps: Vec<_> = review
            .walkthrough
            .iter()
            .map(|step| step.block.clone())
            .collect();
        let worker_id = review.walkthrough[0].file.clone();
        let file_block = BlockId(review.walkthrough[1].file.clone());
        let overview = review.snapshot().block[0].id.clone();
        assert!(review.document.block(&steps[0]).is_none());
        assert!(review.document.block(&BlockId(worker_id.clone())).is_some());
        let review_store = PlanReviewStore::default();
        let opened = review_store.insert(review, review_store.admit(id.clone())?)?;
        let Delivery::OpenedReview(opened) = opened.0 else {
            crate::error::bail!("expected opened review")
        };
        let progress = opened.state.walkthrough;
        assert_eq!((progress.step, progress.total), (0, 6));

        let syntax = forge_syntax::syntax::SourceAnalysis::new(std::sync::Arc::new(
            forge_syntax::workers::AnalysisPool::new(forge_syntax::workers::PoolLimits {
                workers: 1,
                jobs: 1,
            }),
        ));
        let action = |sequence, action: &str, block: &BlockId, row| -> Result<_> {
            let reviews = review_store.document.lock().unwrap();
            let document = &reviews[&id].0.document;
            let position = TextPosition { row, column: 0 };
            let target = document
                .block(block)
                .context("missing test input block")?
                .metadata
                .target
                .iter()
                .find(|range| range.range.start <= position && position < range.range.end)
                .map(|range| range.id.clone());
            Ok(DocumentInput {
                document: id.clone(),
                revision: document.revision(),
                view: view.clone(),
                sequence: InputSequence(sequence),
                action: action.into(),
                block: block.clone(),
                position,
                target,
            })
        };
        let next = "walkthrough_next";
        let previous = "walkthrough_previous";
        for (sequence, name, cursor, cursor_row, destination, loads) in [
            (1, next, &overview, 0, 0, true),
            (2, next, &steps[0], 0, 1, true),
            (3, next, &steps[1], 0, 2, false),
            (4, previous, &steps[5], 0, 4, false),
            (5, previous, &overview, 0, 3, false),
            (6, next, &steps[4], 0, 5, false),
            (7, next, &steps[5], 0, 5, false),
        ] {
            let result = review_store
                .walkthrough(&action(sequence, name, cursor, cursor_row)?, &syntax)
                .await
                .with_context(|| {
                    format!(
                        "walkthrough action {sequence} targets step {}",
                        destination + 1
                    )
                })?;
            let navigation = result.navigation.context("missing walkthrough jump")?;
            assert_eq!(navigation.jump.block, steps[destination]);
            assert_eq!(navigation.walkthrough.step, destination + 1);
            assert_eq!(result.body.change.is_some(), loads);
            let reviews = review_store.document.lock().unwrap();
            let reveal = navigation.reveal.block;
            let row = reviews[&id]
                .0
                .document
                .block(&reveal)
                .unwrap()
                .text
                .row(0)
                .unwrap();
            assert!(row.contains(
                [
                    "fn configure",
                    "fn register",
                    ");",
                    "struct Worker;",
                    "}",
                    "fn publish"
                ][destination]
            ));
        }
        let signature = review_store.document.lock().unwrap()[&id]
            .0
            .walkthrough_declaration(&steps[2])?
            .block;
        let collapsed =
            review_store.action(action(8, "toggle_declaration", &signature, 0)?, None)?;
        let Delivery::ReviewPatch(collapsed) = collapsed.0 else {
            crate::error::bail!("expected collapse patch")
        };
        assert_eq!(
            collapsed.jump.context("missing collapse jump")?.block,
            signature
        );
        {
            let reviews = review_store.document.lock().unwrap();
            let document = &reviews[&id].0.document;
            assert!(document.block(&steps[2]).is_some());
            assert!(
                !document
                    .into_iter()
                    .any(|block| block.text.rows().any(|row| row.contains("acquire_lease()")))
            );
        }
        review_store.action(action(9, "toggle_declaration", &signature, 0)?, None)?;
        let viewed = review_store.action(action(10, "viewed", &steps[2], 0)?, None)?;
        assert!(matches!(viewed.0, Delivery::ReviewPatch(change) if change.patch.is_some()));
        let unviewed = review_store.action(action(11, "unviewed", &steps[2], 0)?, None)?;
        assert!(matches!(unviewed.0, Delivery::ReviewPatch(change) if change.patch.is_some()));
        // Reflow keeps each step inside the same file subtree and leaves source anchors intact.
        let width = WidthProfile {
            columns: 30,
            ..Default::default()
        };
        review_store.view(&id, view, Some(width.clone()))?;
        let review = &review_store.document.lock().unwrap()[&id].0;
        let blocks = review.snapshot().block;
        let index = |id: &BlockId| blocks.iter().position(|block| &block.id == id).unwrap();
        let heading = index(&BlockId(worker_id.clone()));
        assert!(heading < index(&steps[0]));
        assert!(index(&file_block) < index(&steps[1]));
        assert!(
            blocks[index(&steps[1]) - 1]
                .text
                .row(0)
                .unwrap()
                .contains("fn register();")
        );
        assert!(blocks[heading].metadata.fold.iter().any(|fold| {
            fold.id.0 == worker_id && fold.closed && index(&fold.end.block) >= index(&steps[5])
        }));
        assert!(index(&steps[2]) < index(&file_block));
        assert!(
            blocks
                .iter()
                .flat_map(|block| block.text.rows())
                .any(|row| row.contains("acquire_lease()"))
        );
        assert!(
            !blocks
                .iter()
                .flat_map(|block| block.text.rows())
                .any(|row| row.contains("private_helper"))
        );
        let authored = |index: usize| {
            review.source_anchor[&format!("{}:0", steps[index].0)]
                .walkthrough_note
                .as_ref()
                .unwrap()
        };
        assert_eq!(authored(0).heading, "1/6 Walkthrough");
        assert_eq!(authored(2).heading, "3/6 Acquire the lease");
        assert!(authored(2).body.contains('`'));
        assert_eq!(
            review.source_anchor[&format!("{}:0", steps[2].0)]
                .file_path
                .as_deref(),
            Some("worker.rs")
        );
        let anchor = &blocks[index(&steps[2])];
        assert_eq!(anchor.text.row_count(), 1);
        assert!(anchor.metadata.editable_region.is_empty());
        assert!(anchor.metadata.fold.is_empty());
        Ok(())
    }

    #[test]
    fn moving_a_file_preserves_proposal_order_without_requesting_navigation() -> Result<()> {
        let mut plan = forge_plan::references::fixtures::scoring_plan();
        let design = plan.design.as_mut().unwrap();
        design.proposed_source.insert(
            "State.rs".into(),
            "/// Tracks a round.\npub struct State;\n".into(),
        );
        design.parsed =
            forge_plan::DeclarationDesign::scratch(design.proposed_source.clone())?.parsed;
        let source = crate::fixture::source(plan)?;
        let mut review = ReadOnlyPlanReview::new(
            DocumentId("review".into()),
            ViewId("view".into()),
            source,
            WidthProfile::default(),
            None,
        )?;
        let original = review.snapshot().block;
        let files: Vec<_> = original
            .iter()
            .filter(|block| {
                super::super::review_projection::change_file(&block.id) == Some(&block.id.0)
            })
            .map(|block| block.id.0.clone())
            .collect();
        assert_eq!(files.len(), 2);
        let viewed = forge_diff_view::presentation::file_review::ReviewProgress::from_files(
            [files[0].clone()].into(),
        );
        let result = review.group_review_files(&viewed)?;
        assert!(matches!(result.0, Delivery::ReviewPatch(change) if change.jump.is_none()));
        let moved = review.snapshot().block;
        let position = |id: &str| moved.iter().position(|block| block.id.0 == id).unwrap();
        let separator = &moved[position("plan:section:changes:viewed") - 1];
        assert_eq!(separator.id.0, "plan:section:changes:unviewed:separator");
        assert_eq!(separator.text.row(0), Some(""));
        assert!(position(&files[1]) < position("plan:section:changes:viewed"));
        assert!(position("plan:section:changes:viewed") < position(&files[0]));
        review.source.viewed_files = viewed;
        review.group_review_files(&Default::default())?;
        assert_eq!(review.snapshot().block, original);
        Ok(())
    }

    #[test]
    fn lazy_files_hide_empty_headings_and_preserve_canonical_comment_lines() -> Result<()> {
        let mut plan = forge_plan::references::fixtures::scoring_plan();
        let design = plan.design.as_mut().unwrap();
        design
            .proposed_source
            .insert("private.rs".into(), "fn private_change();\n".into());
        design.parsed =
            forge_plan::DeclarationDesign::scratch(design.proposed_source.clone())?.parsed;
        let open = |lazy, legacy| -> Result<_> {
            let mut source = crate::fixture::source(plan.clone())?;
            source.filter.public_only = true;
            source.filter.show_tests = true;
            if lazy {
                let mut rendered = source.rendered.clone();
                if legacy {
                    rendered.navigation.file_visibility.clear();
                }
                source.files = Some(crate::review_files::ReviewFiles::new(
                    source.document.design.as_ref().unwrap(),
                    &rendered,
                    &BTreeSet::new(),
                )?);
            }
            ReadOnlyPlanReview::new(
                DocumentId("review".into()),
                ViewId("view".into()),
                source,
                WidthProfile::default(),
                None,
            )
        };
        let mut review = open(true, false)?;
        let full = open(false, false)?;
        assert_eq!(review.snapshot().block, open(true, true)?.snapshot().block);
        let file_id =
            |path: &str| format!("plan:design:file:{}", forge_plan::digest(path.as_bytes()));
        let private = file_id("private.rs");
        let public = file_id("Rounds.rs");
        let tests = format!("plan:tests:file:{}", forge_plan::digest(b"tests.rs"));
        let deferred = |review: &ReadOnlyPlanReview, file: &str| {
            (&review.document)
                .into_iter()
                .any(|row| row.id.0 == format!("{file}:hunk:deferred"))
        };
        assert!(review.document.block(&BlockId(private.clone())).is_none());
        for file in [&public, &tests] {
            assert!(deferred(&review, file));
            let id = BlockId(file.clone());
            assert_eq!(
                review.document.block(&id).unwrap().text,
                full.document.block(&id).unwrap().text
            );
        }
        let heading = format!("{public}:0");
        let source_edit = review.source_edit();
        let row = source_edit
            .upsert
            .iter()
            .find(|row| row.id == heading)
            .context("missing deferred file heading in source delivery")?;
        assert_eq!(row.file_path.as_deref(), Some("Rounds.rs"));
        let mut jumped = open(true, false)?;
        let destination = crate::declaration::DeclarationDestination {
            path: jumped
                .source
                .workspace
                .join("Rounds.rs")
                .to_string_lossy()
                .into_owned(),
            name: "score".into(),
            line: 2,
            column: 7,
            proposed: true,
            module_file: false,
        };
        let result = jumped.declaration_destination("proposed", destination)?;
        let Delivery::ReferenceJump(result) = result.0 else {
            crate::error::bail!("expected reference jump")
        };
        assert_eq!(result.demand_file.as_deref(), Some(public.as_str()));
        jumped.materialize_file(&public)?;
        let destination = result.change.jump.context("missing jump")?.block;
        assert!(jumped.document.block(&destination).is_some());
        assert!(jumped.document.block(&BlockId(private.clone())).is_none());
        assert!(deferred(&jumped, &tests));
        for file in [&tests, &public] {
            review.materialize_file(file)?;
            assert!(!deferred(&review, file));
            for (id, anchor) in &review.target {
                if let Some(expected) = full.target.get(id) {
                    assert_eq!(anchor.line, expected.line, "{id:?}");
                }
            }
            if file != &public {
                assert!(deferred(&review, &public));
            }
            assert!(review.materialize_file(file)?.change.is_none());
        }
        assert_eq!(review.snapshot().block, full.snapshot().block);
        assert!(
            (&review.document)
                .into_iter()
                .all(|row| row.id.0 != private)
        );
        assert!(
            !(&review.document)
                .into_iter()
                .any(|row| row.id.0.starts_with(&format!("{private}:")))
        );
        review.toggle_visibility(super::FilterToggle::Public)?;
        assert!(deferred(&review, &private));
        review.materialize_file(&private)?;
        assert!((&review.document).into_iter().any(|row| {
            row.text
                .wire_rows()
                .iter()
                .any(|text| text.contains("fn private_change"))
        }));
        Ok(())
    }
}
