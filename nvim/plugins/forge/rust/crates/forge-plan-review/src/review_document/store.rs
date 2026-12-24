use std::collections::HashMap;
use std::sync::{Arc, Mutex, MutexGuard};

use forge_buffer::admission::{DocumentAdmission, DocumentAdmissionStore};
use forge_buffer::document::BufferDocument;
use forge_buffer::identity::{BlockId, DocumentId, ViewId};
use forge_buffer::input::DocumentInput;
use forge_buffer::width::WidthProfile;
use forge_diff_view::view::DiffCapabilities;
use forge_syntax::source::SourceSide;

use crate::error::{Context, Result, ensure};
use crate::review_annotation::ReviewAnnotation;
use crate::review_source::PlanReviewSource;

use super::edit::EditablePlanReview;
use super::navigation;
use super::{
    DefinitionResult, FilterToggle, OpenedReview, ReadOnlyPlanReview, ReviewAction, ReviewPatch,
    ReviewResponse, ReviewSubmission, WalkthroughResponse,
};

type OpenReviews = HashMap<DocumentId, (ReadOnlyPlanReview, DocumentAdmission)>;

#[derive(Default)]
pub struct PlanReviewStore {
    admission: Arc<DocumentAdmissionStore>,
    document: Mutex<OpenReviews>,
    recent_symbols: Mutex<Option<(String, crate::review_files::ReviewSymbolCache)>>,
}


impl PlanReviewStore {
    /// Step in authored order and load the destination file before publishing its jump.
    pub async fn walkthrough(
        &self,
        input: &DocumentInput,
        syntax: &Arc<forge_syntax::syntax::SourceAnalysis>,
    ) -> Result<WalkthroughResponse> {
        let (index, file, digest, deferred) = {
            let mut store = self.lock_documents()?;
            let (review, admission) = store
                .get_mut(&input.document)
                .context("plan review document is closed")?;
            admission.check()?;
            review.validate_input(input)?;
            let total = review.walkthrough.len();
            if total == 0 {
                return Ok(WalkthroughResponse {
                    change: None,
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
            None
        };
        let mut store = self.lock_documents()?;
        let (review, admission) = store
            .get_mut(&input.document)
            .context("plan review document is closed")?;
        admission.check()?;
        // Publish loaded rows even when newer input supersedes the jump.
        if review.saved_digest() == digest && review.view.get(&input.view) == Some(&input.sequence)
        {
            return review.walkthrough_jump(index, result);
        }
        Ok(WalkthroughResponse {
            change: result,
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
    ) -> Result<ReviewResponse> {
        Ok(match self.load_file(id, digest, file, syntax).await? {
            Some(change) => ReviewResponse::ReviewPatch(Box::new(change)),
            None => ReviewResponse::Unchanged {},
        })
    }

    async fn load_file(
        &self,
        id: &DocumentId,
        digest: &str,
        file: &str,
        syntax: &Arc<forge_syntax::syntax::SourceAnalysis>,
    ) -> Result<Option<ReviewPatch>> {
        let sides = {
            let store = self.lock_documents()?;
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
                return Ok(None);
            }
            let heading = inventory.files.iter().find(|heading| heading.id == file);
            let paths = heading
                .map(|heading| (&heading.before, &heading.after))
                .or_else(|| {
                    document.source.revealed.iter().find_map(|(path, _, _)| {
                        (file == format!("plan:design:file:{}", crate::digest(path.as_bytes())))
                            .then_some((path, path))
                    })
                });
            let design = document
                .source
                .document
                .design
                .as_ref()
                .context("plan has no design")?;
            design.parsed()?;
            let mut sides = Vec::new();
            if let Some((before, after)) = paths {
                for (side, path) in [(SourceSide::Old, before), (SourceSide::New, after)] {
                    let declaration = document.source.analysis.clone().run(|| {
                        design.declaration(path, side)
                    })?;
                    if let Some(declaration) = declaration {
                        sides.push((side, path.clone(), declaration));
                    }
                }
            } else {
                ensure!(
                    design.document.tests.iter().any(|test| file
                        == format!("plan:tests:file:{}", crate::digest(test.file.as_bytes()))),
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
                handles.push((path, side, handle));
            }
        }
        let mut store = self.lock_documents()?;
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
            return Ok(None);
        }
        for (path, side, handle) in handles {
            document.source.syntax.remember(path, side, handle);
        }
        document.materialize_file(file)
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
        let mut store = self.lock_documents()?;
        let (document, admission) = store
            .get_mut(id)
            .context("plan review document is closed")?;
        admission.check()?;
        document.save_annotations(digest, annotation)
    }

    pub fn submission(&self, input: DocumentInput) -> Result<ReviewSubmission> {
        let mut store = self.lock_documents()?;
        let (document, admission) = store
            .get_mut(&input.document)
            .context("plan review document is closed")?;
        admission.check()?;
        EditablePlanReview::new(document)?.submission(input)
    }

    pub fn admit(&self, id: DocumentId) -> Result<DocumentAdmission> {
        self.admission.admit(id).map_err(Into::into)
    }

    pub fn insert(
        &self,
        mut document: ReadOnlyPlanReview,
        admission: DocumentAdmission,
    ) -> Result<ReviewResponse> {
        let mut store = self.lock_documents()?;
        admission.check()?;
        let source_edit = super::source_rows::changes(&mut document);
        let opened = ReviewResponse::OpenedReview(Box::new(OpenedReview {
            snapshot: document.snapshot(),
            plan_id: document.source.document.plan_id.clone(),
            path: document.source.path.clone(),
            diff_view: document.diff_view(),
            diff_capabilities: DiffCapabilities::SemanticOnly,
            annotation: document.annotation.annotation().to_vec(),
            source_edit,
            state: document.review_state()?,
        }));

        store.insert(document.id.clone(), (document, admission));
        Ok(opened)
    }

    /// Reuse analysis for unchanged file sides before preparing a newer plan revision.
    pub fn prepare_update(
        &self,
        id: &DocumentId,
        source: &mut crate::review_source::EditableReviewSource,
    ) -> Result<u64> {
        let mut store = self.lock_documents()?;
        let (document, admission) = store
            .get_mut(id)
            .context("plan review document is closed")?;
        admission.check()?;
        EditablePlanReview::new(document)?.prepare_update(source)
    }

    /// Publish a prepared revision while retaining the document identity and current view choices.
    pub fn update(
        &self,
        id: &DocumentId,
        source: crate::review_source::EditableReviewSource,
        expected_version: u64,
    ) -> Result<ReviewResponse> {
        let mut store = self.lock_documents()?;
        let (document, admission) = store
            .get_mut(id)
            .context("plan review document is closed")?;
        admission.check()?;
        ensure!(
            document.source.document.version == expected_version,
            "plan changed while rendering the review"
        );
        EditablePlanReview::new(document)?.update(source)
    }

    /// Prepare only the saved proposal and baseline declaration indexes.
    pub async fn prepare_declaration_jump(&self, input: &DocumentInput) -> Result<()> {
        let store = self.lock_documents()?;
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
                    crate::PlanReviewTarget::File { .. }
                        | crate::PlanReviewTarget::InlineSymbol { .. }
                        | crate::PlanReviewTarget::MarkdownLink { .. }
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
        source: &crate::WorkspaceDefinition,
        target: &crate::DefinitionLocation,
    ) -> Result<ReviewResponse> {
        let mut store = self.lock_documents()?;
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
            navigation::workspace_definition(document, &anchor, row, input.position.column)?
                .as_ref()
                == Some(source),
            "definition source changed"
        );
        ensure!(
            target.line > 0 && std::path::Path::new(&target.path).is_absolute(),
            "invalid definition location"
        );
        let side = match &anchor.target {
            crate::PlanReviewTarget::Call { side, .. }
            | crate::PlanReviewTarget::Declaration { side, .. } => side.as_str(),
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
                && crate::digest(real.as_bytes()) == baseline.source_digest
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
                    && let Some(position) = crate::workspace_definition::map_position(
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
                    let destination = crate::declaration::DeclarationDestination {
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
                    };
                    return navigation::declaration_destination(document, side, destination);
                }
            }
        }
        Ok(ReviewResponse::DefinitionResult(Box::new(
            DefinitionResult {
                source: target.clone(),
            },
        )))
    }

    pub fn action(
        &self,
        input: DocumentInput,
        selected_blocks: Option<&[BlockId]>,
    ) -> Result<ReviewResponse> {
        let mut store = self.lock_documents()?;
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
                ReviewResponse::Unchanged {}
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
                EditablePlanReview::new(document)?.rename(&anchor, &row, column)
            } else {
                navigation::references(document, &anchor, &row, column)
            };
        }
        if let Some(id) = action.strip_prefix("reveal_reference:") {
            document.validate_input(&input)?;
            return navigation::reveal_reference(document, id);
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
            return Ok(ReviewResponse::ReviewAction(Box::new(
                ReviewAction::Schema(snapshot),
            )));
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
        navigation::describe(document, anchor, action, &row, column)
    }

    pub fn view(
        &self,
        id: &DocumentId,
        view: ViewId,
        width: Option<WidthProfile>,
    ) -> Result<ReviewResponse> {
        let mut store = self.lock_documents()?;
        let (document, admission) = store
            .get_mut(id)
            .context("plan review document is closed")?;
        admission.check()?;
        document.update_view(view, width)
    }

    pub async fn close(&self, id: &DocumentId) -> Result<()> {
        self.admission.cancel(id);
        self.lock_documents()?
            .remove(id);
        self.admission.wait_closed(id).await;
        Ok(())
    }

    pub fn close_all(&self) -> Result<()> {
        self.admission.cancel_all();
        self.lock_documents()?
            .clear();
        Ok(())
    }

    fn lock_documents(&self) -> Result<MutexGuard<'_, OpenReviews>> {
        self.document.lock().map_err(|_| {
            crate::error::PlanReviewError::Poisoned("plan review store lock poisoned")
        })
    }
}

#[cfg(test)]
mod tests;
