use {
  super::{
    DefinitionResult, FilterToggle, OpenedReview, ReadOnlyPlanReview, ReviewAction, ReviewPatch,
    ReviewResponse, ReviewSubmission, WalkthroughResponse, edit, navigation,
  },
  crate::{
    error::{Context, PlanReviewError, Result, ensure},
    review_annotation::ReviewAnnotation,
    review_source::PlanReviewSource,
  },
  forge_buffer::{
    admission::{DocumentAdmission, DocumentAdmissionStore},
    document::BufferDocument,
    identity::{BlockId, DocumentId, ViewId},
    input::DocumentInput,
    width::WidthProfile,
  },
  forge_syntax::source::SourceSide,
  std::{
    collections::{BTreeSet, HashMap},
    future::Future,
    sync::{Arc, Mutex, MutexGuard},
  },
};

type OpenReviews = HashMap<DocumentId, (ReadOnlyPlanReview, Arc<DocumentAdmission>)>;

/// The review document and display state requested by the editor.
pub struct ReviewOpen<'request> {
  /// New document identity.
  pub id: DocumentId,
  /// Initial view identity.
  pub view: ViewId,
  /// Width of the initial view.
  pub width: WidthProfile,
  /// Bodies already expanded in the editor.
  pub expanded_files: &'request BTreeSet<String>,
  /// Saved source digest required when recovering annotations.
  pub saved_source_digest: Option<&'request str>,
}

/// Own active plan review documents and their admission.
#[derive(Default)]
pub struct PlanReviewStore {
  admission: Arc<DocumentAdmissionStore>,
  document: Mutex<OpenReviews>,
}

impl PlanReviewStore {
  /// Admit a document before loading its source and keep it admitted until it closes.
  pub async fn open<E: From<PlanReviewError>>(
    &self,
    request: ReviewOpen<'_>,
    syntax: &Arc<forge_syntax::syntax::SourceAnalysis>,
    capture: impl Future<Output = Result<PlanReviewSource, E>>,
  ) -> Result<Box<OpenedReview>, E> {
    let ReviewOpen {
      id,
      view,
      width,
      expanded_files,
      saved_source_digest,
    } = request;
    let admission = self.admission.admit(id.clone()).map_err(PlanReviewError::from)?;
    let mut source = capture.await?;
    admission.check().map_err(PlanReviewError::from)?;
    if saved_source_digest.is_some_and(|expected| expected != source.saved_digest.as_str()) {
      return Err(PlanReviewError::Rejected(
        "saved plan source changed before recovering annotations".into(),
      )
      .into());
    }
    source.open_files(expanded_files)?;
    source.analyze(syntax, || Ok(admission.check()?)).await?;
    admission.check().map_err(PlanReviewError::from)?;
    let review = ReadOnlyPlanReview::new(id, view, source, width)?;
    self.insert(review, admission).map_err(E::from)
  }

  /// Analyze a replacement without holding the review lock, then publish it
  /// only while both the source selection and the displayed version are current.
  pub async fn refresh(
    &self,
    id: &DocumentId,
    mut source: PlanReviewSource,
    syntax: &Arc<forge_syntax::syntax::SourceAnalysis>,
    validate: impl Fn() -> Result<()> + Send + Sync,
  ) -> Result<ReviewResponse> {
    let (expected_version, expected_admission) = {
      let store = self.lock_documents()?;
      let (document, admission) = store.get(id).context("plan review document is closed")?;
      admission.check()?;
      (
        edit::prepare_update(document, &mut source)?,
        Arc::downgrade(admission),
      )
    };
    source.analyze(syntax, &validate).await?;
    validate()?;
    let mut store = self.lock_documents()?;
    let (document, admission) = store.get_mut(id).context("plan review document is closed")?;
    admission.check()?;
    // A reopened document can reuse the same version and ID.
    ensure!(
      std::ptr::eq(expected_admission.as_ptr(), Arc::as_ptr(admission))
        && document.source.document.version == expected_version,
      "plan changed while rendering the review"
    );
    edit::update(document, source)
  }

  /// Apply the selected review action or navigate the authored walkthrough.
  pub async fn action(
    &self,
    input: DocumentInput,
    selected_blocks: Option<&[BlockId]>,
    syntax: &Arc<forge_syntax::syntax::SourceAnalysis>,
  ) -> Result<ReviewResponse> {
    if matches!(input.action.as_str(), "walkthrough_next" | "walkthrough_previous") {
      return Ok(ReviewResponse::Walkthrough(Box::new(
        self.walkthrough(&input, syntax).await?,
      )));
    }
    self.with_document(&input.document, |document| {
      Self::apply_action(document, &input, selected_blocks)
    })
  }

  /// Step in authored order and load the destination file before publishing its
  /// jump.
  async fn walkthrough(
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
      (index, file.clone(), review.saved_digest().to_owned(), deferred)
    };
    let result = if deferred {
      self
        .load_file(&input.document, &digest, &file, syntax)
        .await?
    }
    else {
      None
    };
    let mut store = self.lock_documents()?;
    let (review, admission) = store
      .get_mut(&input.document)
      .context("plan review document is closed")?;
    admission.check()?;
    // Publish loaded rows even when newer input supersedes the jump.
    if review.saved_digest() == digest && review.view.get(&input.view) == Some(&input.sequence) {
      return review.walkthrough_jump(index, result);
    }
    Ok(WalkthroughResponse {
      change: result,
      navigation: None,
    })
  }

  /// An unfold names the saved revision and file, independently of its current
  /// section. Release the store during syntax analysis and publish against the
  /// latest file location.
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
    let sides =
      {
        let store = self.lock_documents()?;
        let (document, admission) = store.get(id).context("plan review document is closed")?;
        admission.check()?;
        ensure!(document.saved_digest() == digest, "plan file revision changed");
        let inventory = document
          .source
          .files
          .as_ref()
          .context("plan has no file inventory")?;
        if inventory.loaded.contains(file) {
          return Ok(None);
        }
        let heading = inventory.files.iter().find(|heading| heading.id == file);
        let path = heading.map(|heading| &heading.path).or_else(|| {
          document.source.revealed.iter().find_map(|(path, ..)| {
            (file == format!("plan:design:file:{}", crate::digest(path.as_bytes()))).then_some(path)
          })
        });
        let design = &document.source.document.design;
        design.parsed()?;
        let mut sides = Vec::new();
        if let Some(path) = path {
          for side in [SourceSide::Old, SourceSide::New] {
            let declaration = document
              .source
              .analysis
              .clone()
              .run(|| design.declaration(path, side))?;
            if let Some(declaration) = declaration {
              sides.push((side, path.clone(), declaration));
            }
          }
        }
        else {
          ensure!(
            design.document.tests.iter().any(
              |test| file == format!("plan:tests:file:{}", crate::digest(test.file.as_bytes()))
            ),
            "plan file is missing"
          );
        }
        sides
      };
    let mut handles = Vec::new();
    for (side, path, presentation) in sides {
      if let Some(handle) =
        crate::review_source::analyze_review_side(&path, &presentation, syntax, || Ok(())).await?
      {
        handles.push((path, side, handle));
      }
    }
    let mut store = self.lock_documents()?;
    let (document, admission) = store
      .get_mut(id)
      .context("plan review document is closed")?;
    admission.check()?;
    ensure!(document.saved_digest() == digest, "plan file revision changed");
    if document
      .document
      .block_index(&BlockId(file.to_owned()))
      .is_none()
    {
      // A visibility toggle can dismiss an unchanged contextual destination
      // during analysis.
      return Ok(None);
    }
    for (path, side, handle) in handles {
      document.source.syntax.remember(path, side, handle);
    }
    document.materialize_file(file)
  }

  /// Save annotation edits against the displayed source digest.
  pub fn save_annotations(
    &self,
    id: &DocumentId,
    digest: &str,
    annotation: Vec<ReviewAnnotation>,
  ) -> Result<()> {
    self.with_document(id, |document| document.save_annotations(digest, annotation))
  }

  /// Save supplied annotations before capturing the plan and comments on display.
  pub fn capture_submission(
    &self,
    input: DocumentInput,
    draft: Option<Vec<ReviewAnnotation>>,
    draft_source_digest: Option<&str>,
  ) -> Result<ReviewSubmission> {
    self.with_document(&input.document, |document| {
      if let Some(annotation) = draft {
        let digest =
          draft_source_digest.context("plan annotation capture requires its saved source digest")?;
        document.save_annotations(digest, annotation)?;
      }
      edit::submission(document, &input)
    })
  }

  fn insert(
    &self,
    mut document: ReadOnlyPlanReview,
    admission: DocumentAdmission,
  ) -> Result<Box<OpenedReview>> {
    let mut store = self.lock_documents()?;
    admission.check()?;
    let source_edit = super::source_rows::changes(&mut document);
    let opened = Box::new(OpenedReview {
      snapshot: document.snapshot(),
      plan_id: document.source.document.plan_id.clone(),
      path: document.source.path.clone(),
      diff_view: document.diff_view(),
      annotation: document.annotation.annotation().to_vec(),
      source_edit,
      state: document.review_state()?,
    });

    store.insert(document.id.clone(), (document, Arc::new(admission)));
    Ok(opened)
  }

  /// Accept a definition only while its original action and source remain
  /// current.
  pub fn definition(
    &self,
    input: &DocumentInput,
    source: &crate::WorkspaceDefinition,
    target: &crate::DefinitionLocation,
  ) -> Result<ReviewResponse> {
    self.with_document(&input.document, |document| {
      Self::resolve_definition(document, input, source, target)
    })
  }

  fn resolve_definition(
    document: &mut ReadOnlyPlanReview,
    input: &DocumentInput,
    source: &crate::WorkspaceDefinition,
    target: &crate::DefinitionLocation,
  ) -> Result<ReviewResponse> {
    ensure!(
      matches!(input.action.as_str(), "jump_entity" | "open")
        && document.view.get(&input.view) == Some(&input.sequence),
      "definition action was superseded"
    );
    let (row, identity) = ReadOnlyPlanReview::input_row(&document.id, &document.document, input)?;
    let identity = identity.context("definition action has no target")?;
    let anchor = document
      .target
      .get(&identity)
      .context("definition target is unavailable")?
      .clone();
    let design = &document.source.document.design;
    ensure!(
      navigation::workspace_definition(document, &anchor, row, input.position.column)?.as_ref()
        == Some(source),
      "definition source changed"
    );
    ensure!(
      target.line > 0 && std::path::Path::new(&target.path).is_absolute(),
      "invalid definition location"
    );
    let crate::PlanReviewTarget::Declaration { side, .. } = &anchor.target
    else {
      crate::error::bail!("definition target is unavailable")
    };
    let (absolute, workspace) = document
      .source
      .storage
      .definition_paths(std::path::Path::new(&target.path), &document.source.workspace)?;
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
        let saved = if side == "baseline" {
          Some(&baseline.text)
        }
        else {
          design.parsed()?.proposed.get(&relative)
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
              .join(&relative)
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
    Ok(ReviewResponse::DefinitionResult(Box::new(DefinitionResult {
      source: target.clone(),
    })))
  }

  fn apply_action(
    document: &mut ReadOnlyPlanReview,
    input: &DocumentInput,
    selected_blocks: Option<&[BlockId]>,
  ) -> Result<ReviewResponse> {
    let action = input.action.as_str();
    if matches!(action, "viewed" | "unviewed") {
      document.validate_input(input)?;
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
      }
      else {
        document.group_review_files(&files)?
      };
      document.source.viewed_files = files;
      return Ok(result);
    }
    if action == "references" || action == "rename_entity" {
      let column = input.position.column;
      let (anchor, row) = document.action(input)?;
      return if action == "rename_entity" {
        edit::rename(document, &anchor, &row, column)
      }
      else {
        navigation::references(document, &anchor, &row, column)
      };
    }
    if let Some(id) = action.strip_prefix("reveal_reference:") {
      document.validate_input(input)?;
      return navigation::reveal_reference(document, id);
    }
    if action == "schema" {
      document.validate_input(input)?;
      let text = forge_protocol::codec::to_string_pretty(&document.source.document)?;
      let text = forge_buffer::text::BufferText::from_rows(text.lines())?;
      let snapshot =
        BufferDocument::new(DocumentId(format!("plan:schema:{}", uuid::Uuid::new_v4())), vec![
          forge_buffer::block::BufferBlock {
            id: forge_buffer::identity::BlockId("schema".into()),
            text,
            metadata: Default::default(),
          },
        ])?
        .snapshot();
      return Ok(ReviewResponse::ReviewAction(Box::new(ReviewAction::Schema(snapshot))));
    }
    let filter_toggle = match action {
      "toggle_visibility" => Some(FilterToggle::Public),
      "toggle_tests" => Some(FilterToggle::Tests),
      "toggle_imports" => Some(FilterToggle::Imports),
      _ => None,
    };
    if let Some(toggle) = filter_toggle {
      document.validate_input(input)?;
      return document.toggle_visibility(toggle);
    }
    if action.starts_with("source_gap:") {
      document.validate_input(input)?;
      return document.expand_gap(input);
    }
    if action == "toggle_declaration" {
      document.validate_input(input)?;
      return document.toggle_declaration(&input.block);
    }
    let column = input.position.column;
    let (anchor, row) = document.action(input)?;
    navigation::describe(document, anchor, action, &row, column)
  }

  /// Change the view size and return the resulting review rows.
  pub fn view(
    &self,
    id: &DocumentId,
    view: ViewId,
    width: Option<WidthProfile>,
  ) -> Result<ReviewResponse> {
    self.with_document(id, |document| document.update_view(view, width))
  }

  /// Cancel a review and wait for its document admission to release.
  pub async fn close(&self, id: &DocumentId) -> Result<()> {
    self.admission.cancel(id);
    self.lock_documents()?.remove(id);
    self.admission.wait_closed(id).await;
    Ok(())
  }

  /// Revoke all admissions and clear the open documents during shutdown.
  pub fn close_all(&self) -> Result<()> {
    self.admission.cancel_all();
    self.lock_documents()?.clear();
    Ok(())
  }

  fn with_document<T>(
    &self,
    id: &DocumentId,
    apply: impl FnOnce(&mut ReadOnlyPlanReview) -> Result<T>,
  ) -> Result<T> {
    let mut store = self.lock_documents()?;
    let (document, admission) = store.get_mut(id).context("plan review document is closed")?;
    admission.check()?;
    apply(document)
  }

  fn lock_documents(&self) -> Result<MutexGuard<'_, OpenReviews>> {
    self
      .document
      .lock()
      .map_err(|_| crate::error::PlanReviewError::Poisoned("plan review store lock poisoned"))
  }
}

#[cfg(test)]
mod tests;
