use super::PlanNavigationAnchor;
use super::review_annotation::{AnnotationSession, ReviewAnnotation};
use super::review_source::PlanReviewSource;
use crate::error::{Context, Result, ensure};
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

mod edit;
mod navigation;
mod source_rows;
mod store;

use source_rows::TestChangeCounts;

pub use store::PlanReviewStore;

/// An owned editor response that can leave the review lock before encoding.
#[derive(serde::Serialize)]
#[serde(untagged)]
pub enum ReviewResponse {
    OpenedReview(Box<OpenedReview>),
    ReviewUpdate(Box<ReviewUpdate>),
    ReviewPatch(Box<ReviewPatch>),
    /// The requested operation had no changes to publish.
    Unchanged {},
    FilterUpdate(Box<FilterUpdate>),
    ReferenceJump(Box<ReferenceJump>),
    ReviewAction(Box<ReviewAction>),
    DefinitionResult(Box<DefinitionResult>),
    ReferenceList(Box<ReferenceList>),
    EntityDescription(Box<EntityDescription>),
}

impl ReviewResponse {
    pub fn opened(&self) -> Option<&OpenedReview> {
        if let ReviewResponse::OpenedReview(open) = self {
            Some(open)
        } else {
            None
        }
    }
    pub fn into_opened(self) -> Option<OpenedReview> {
        if let ReviewResponse::OpenedReview(open) = self {
            Some(*open)
        } else {
            None
        }
    }
    fn change(&self) -> Option<&ReviewPatch> {
        match self {
            ReviewResponse::ReviewUpdate(update) => Some(&update.change),
            ReviewResponse::ReviewPatch(change) => Some(change),
            ReviewResponse::FilterUpdate(update) => Some(&update.change),
            ReviewResponse::ReferenceJump(reference) => Some(&reference.change),
            _ => None,
        }
    }
    pub fn patch(&self) -> Option<&forge_buffer::patch::BufferPatch> {
        self.change()?.patch.as_ref()
    }
    pub fn jump(&self) -> Option<&BlockAnchor> {
        match self {
            ReviewResponse::ReviewAction(action) => match action.as_ref() {
                ReviewAction::Jump(anchor) => Some(anchor),
                _ => None,
            },
            ReviewResponse::EntityDescription(entity) => entity.jump.as_ref(),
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
        match self {
            ReviewResponse::OpenedReview(open) => Some(open.saved_source_digest()),
            ReviewResponse::ReviewUpdate(update) => Some(&update.state.saved_source_digest),
            _ => None,
        }
    }

    pub fn preview_count(&self) -> usize {
        if let ReviewResponse::ReviewAction(action) = self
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

impl OpenedReview {
    pub fn saved_source_digest(&self) -> &str {
        &self.state.saved_source_digest
    }
}

/// Changed review rows, annotations and optional cursor destination.
#[derive(serde::Serialize)]
pub struct ReviewPatch {
    patch: Option<forge_buffer::patch::BufferPatch>,
    source_edit: SourceChanges,
    annotation: Vec<ReviewAnnotation>,
    #[serde(skip_serializing_if = "Option::is_none")]
    jump: Option<BlockAnchor>,
}

/// Review patch and the saved plan state that produced it.
#[derive(serde::Serialize)]
pub struct ReviewUpdate {
    #[serde(flatten)]
    change: ReviewPatch,
    #[serde(flatten)]
    state: ReviewState,
}

/// Review patch and the selected display filters.
#[derive(serde::Serialize)]
pub struct FilterUpdate {
    #[serde(flatten)]
    change: ReviewPatch,
    public_only: bool,
    show_tests: bool,
    show_imports: bool,
    diff_view: DiffViewOptions,
    diff_capabilities: DiffCapabilities,
}

/// Review patch and the deferred file to load for the destination.
#[derive(serde::Serialize)]
pub struct ReferenceJump {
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

/// File patch and cursor movement for the selected walkthrough step.
#[derive(serde::Serialize)]
pub struct WalkthroughResponse {
    #[serde(flatten)]
    change: Option<ReviewPatch>,
    #[serde(flatten)]
    navigation: Option<WalkthroughJump>,
}

impl WalkthroughResponse {
    pub fn jump(&self) -> Option<&BlockAnchor> {
        self.navigation.as_ref().map(|nav| &nav.jump)
    }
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

/// A highlighted occurrence in the rename preview.
#[derive(serde::Serialize)]
pub struct RenameOccurrence {
    block: BlockId,
    #[serde(skip_serializing_if = "Option::is_none")]
    row: Option<usize>,
    column: usize,
    length: usize,
}

/// An indexed symbol alternative to show in the chooser.
#[derive(serde::Serialize)]
pub struct SymbolChoice {
    index: usize,
    label: String,
}

/// An action the editor implements using the supplied data.
#[derive(serde::Serialize)]
#[serde(rename_all = "snake_case")]
pub enum ReviewAction {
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

/// Resolved source location for a definition lookup.
#[derive(serde::Serialize)]
pub struct DefinitionResult {
    source: super::DefinitionLocation,
}

/// Visible references tied to the revision they describe.
#[derive(serde::Serialize)]
pub struct ReferenceList {
    references: Vec<super::reference_context::ReferenceEntry>,
    revision: forge_buffer::identity::DocumentRevision,
}

#[derive(serde::Serialize)]
struct EntitySource {
    path: std::path::PathBuf,
    line: usize,
    column: usize,
}

/// Definition preview and actions for the selected entity.
#[derive(serde::Serialize)]
pub struct EntityDescription {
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
    reference: HashMap<bool, super::references::PlanReferenceIndex>,
    reference_context: HashMap<bool, super::reference_context::ReferenceContext>,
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

impl ReadOnlyPlanReview {
    pub fn new(
        id: DocumentId,
        view: ViewId,
        mut source: PlanReviewSource,
        width: WidthProfile,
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
        let (block, target) = super::review_blocks::render(&source, &width)?;
        let document = BufferDocument::new(id.clone(), block)?;
        let mut view_width = DocumentViews::default();
        view_width.open(view.clone(), width.clone())?;
        let walkthrough = WalkthroughStep::index(&source);
        Ok(Self {
            reference: Default::default(),
            reference_context: Default::default(),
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

    pub fn snapshot(&self) -> BufferSnapshot {
        self.document.snapshot()
    }

    pub fn saved_digest(&self) -> &str {
        &self.source.saved_digest
    }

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
        super::review_blocks::change_file(block).or_else(|| {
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
        change: Option<ReviewPatch>,
    ) -> Result<WalkthroughResponse> {
        let step = &self.walkthrough[index];
        let reveal = self.walkthrough_declaration(&step.block)?;
        let jump = BlockAnchor {
            block: step.block.clone(),
            position: TextPosition { row: 0, column: 0 },
        };
        self.active_step = Some(index);
        Ok(WalkthroughResponse {
            change,
            navigation: Some(WalkthroughJump {
                jump,
                reveal,
                walkthrough: self.walkthrough_progress(),
            }),
        })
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

    fn toggle_visibility(&mut self, toggle: FilterToggle) -> Result<ReviewResponse> {
        ensure!(
            self.source.document.design.is_some(),
            "visibility filters require a declaration design"
        );
        let previous_filter = self.source.filter;
        let enabled = match toggle {
            FilterToggle::Public => &mut self.source.filter.public_only,
            FilterToggle::Tests => &mut self.source.filter.show_tests,
            FilterToggle::Imports => &mut self.source.filter.show_imports,
        };
        *enabled = !*enabled;
        // Explicit visibility changes supersede per-navigation reveals.
        let previous_revealed = std::mem::take(&mut self.source.revealed);
        let patch = self.redraw();
        if patch.is_err() {
            self.source.revealed = previous_revealed;
            self.source.filter = previous_filter;
        }
        let patch = patch?;
        let source_edit = source_rows::changes(self);
        Ok(ReviewResponse::FilterUpdate(Box::new(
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
        )))
    }

    /// Splice the requested body while preserving every other cached subtree.
    fn materialize_file(&mut self, file: &str) -> Result<Option<ReviewPatch>> {
        let inventory = self
            .source
            .files
            .as_ref()
            .context("plan has no deferred files")?;
        if inventory.loaded.contains(file) {
            return Ok(None);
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
            super::design_review::render_blocks(
                &self.source.document,
                &self.width,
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
        let mut body = forge_buffer::collapse::apply(body, &self.source.collapse)?;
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
        Ok(Some(ReviewPatch {
            patch,
            source_edit: source_rows::changes(self),
            annotation: self.annotation.annotation().to_vec(),
            jump: None,
        }))
    }

    /// Regroup cached files or rebuild both occurrences of a partially reviewed file.
    fn group_review_files(
        &mut self,
        viewed: &forge_diff_view::presentation::file_review::ReviewProgress,
    ) -> Result<ReviewResponse> {
        let (blocks, targets) = if viewed.partial_files().next().is_some()
            || self.source.viewed_files.partial_files().next().is_some()
        {
            if let Some(inventory) = &mut self.source.files {
                inventory.loaded.extend(viewed.partial_files().cloned());
            }
            let previous = std::mem::replace(&mut self.source.viewed_files, viewed.clone());
            let rendered = super::review_blocks::render(&self.source, &self.width);
            self.source.viewed_files = previous;
            let (blocks, targets) = rendered?;
            (blocks, Some(targets))
        } else {
            let mut blocks = self.document.snapshot().block;
            super::review_blocks::group_changes(&mut blocks, &self.target, viewed)?;
            (blocks, None)
        };
        let patch = self
            .document
            .splice(0..self.document.block_count(), blocks)?;
        if let Some(targets) = targets {
            self.target = targets;
        }
        Ok(ReviewResponse::ReviewPatch(Box::new(
            ReviewPatch {
                patch,
                source_edit: source_rows::changes(self),
                annotation: self.annotation.annotation().to_vec(),
                jump: None,
            },
        )))
    }

    fn expand_gap(&mut self, input: &DocumentInput) -> Result<ReviewResponse> {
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
        let patch = self.redraw();
        if patch.is_err() {
            let gaps = &mut self.source.files.as_mut().expect("plan source").gaps;
            if let Some(previous) = previous {
                gaps.insert(request.id, previous);
            } else {
                gaps.remove(&request.id);
            }
        }
        let patch = patch?;
        Ok(ReviewResponse::ReviewPatch(Box::new(
            ReviewPatch {
                patch,
                source_edit: source_rows::changes(self),
                annotation: self.annotation.annotation().to_vec(),
                jump: None,
            },
        )))
    }

    fn toggle_declaration(
        &mut self,
        heading: &BlockId,
    ) -> Result<ReviewResponse> {
        let collapse = self
            .document
            .block(heading)
            .and_then(|block| block.metadata.collapse.first())
            .cloned()
            .context("cursor is not inside a collapsible declaration")?;
        let jump = if self.walkthrough_index(&collapse.opening.block).is_some() {
            self.walkthrough_declaration(&collapse.opening.block)?
        } else {
            collapse.opening.clone()
        };
        let previous = self
            .source
            .collapse
            .insert(collapse.id.clone(), !collapse.closed);
        let patch = self.redraw();
        if patch.is_err() {
            if let Some(previous) = previous {
                self.source.collapse.insert(collapse.id.clone(), previous);
            } else {
                self.source.collapse.remove(&collapse.id);
            }
        }
        let patch = patch?;
        let source_edit = source_rows::changes(self);
        Ok(ReviewResponse::ReviewPatch(Box::new(
            ReviewPatch {
                patch,
                source_edit,
                annotation: self.annotation.annotation().to_vec(),
                jump: Some(jump),
            },
        )))
    }

    fn redraw(&mut self) -> Result<Option<forge_buffer::patch::BufferPatch>> {
        let (blocks, targets) = super::review_blocks::render(&self.source, &self.width)?;
        let patch = self
            .document
            .splice(0..self.document.block_count(), blocks)?;
        self.target = targets;
        Ok(patch)
    }

    fn update_view(&mut self, view: ViewId, width: Option<WidthProfile>) -> Result<ReviewResponse> {
        let opening = width.is_some();
        let change = match width {
            Some(width) => self.view_width.prepare_open(view.clone(), width)?,
            None => self.view_width.prepare_close(&view),
        };
        let redraw = if let Some(profile) = self
            .view_width
            .profile_after(&change)
            .filter(|profile| *profile != &self.width)
        {
            let (block, target) = super::review_blocks::render(&self.source, profile)?;
            let patch = self
                .document
                .splice(0..self.document.block_count(), block)?;
            Some((profile.clone(), patch, target))
        } else {
            None
        };
        self.view_width.apply(change)?;
        let patch = redraw.map(|(profile, patch, target)| {
            self.width = profile;
            self.target = target;
            patch
        });
        if opening {
            self.view.entry(view).or_insert(InputSequence(0));
        } else {
            self.view.remove(&view);
        }
        let source_edit = source_rows::changes(self);
        Ok(ReviewResponse::ReviewPatch(Box::new(
            ReviewPatch {
                patch: patch.flatten(),
                source_edit,
                annotation: self.annotation.annotation().to_vec(),
                jump: None,
            },
        )))
    }
}

#[cfg(test)]
mod tests;
