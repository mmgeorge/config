use {
  forge_rpc_macros::commands,
  crate::error::{Context, Result, ensure},
  base64::{Engine, engine::general_purpose::STANDARD},
  forge_buffer::{
    BodyState,
    admission::{DocumentAdmission, DocumentAdmissionStore},
    block::{BlockMetadata, BufferBlock},
    document::BufferDocument,
    identity::{BlockId, DocumentId, InputSequence, ViewId},
    input::DocumentInput,
    patch::{BufferPatch, BufferSnapshot},
    text::BufferText,
  },
  forge_diff_view::blocks::{append_syntax_row, optional_syntax},
  forge_git::{
    RepositoryPath,
    content::{ContentSource, acquire_source},
    store::RepositoryStore,
  },
  forge_syntax::{
    source::SourceVersion,
    syntax::{HighlightedSource, ParseRequest, SourceAnalysis, SyntaxLanguage},
    workers::WorkPriority,
  },
  serde::{Deserialize, Serialize},
  std::{
    collections::HashMap,
    path::PathBuf,
    sync::{
      Arc, Mutex,
      atomic::{AtomicBool, Ordering},
    },
  },
};

mod saved;
#[cfg(test)]
mod tests;

#[derive(Deserialize)]
#[serde(tag = "operation", rename_all = "snake_case", deny_unknown_fields)]
enum SourceRequest {
  BeforeAfter {
    document: DocumentId,
    directory: PathBuf,
    #[serde(default)]
    hide_rename_references: bool,
  },
  Open {
    document: DocumentId,
    workspace: PathBuf,
    revision: String,
    path: String,
  },
  CommitMessage {
    document: DocumentId,
    workspace: PathBuf,
    oid: String,
  },
  AboutMessage {
    document: DocumentId,
    text: String,
  },
  Demand {
    input: DocumentInput,
  },
  Snapshot {
    document: DocumentId,
  },
  CloseView {
    document: DocumentId,
    view: ViewId,
  },
  Close {
    document: DocumentId,
  },
}

#[derive(Serialize)]
#[serde(untagged)]
enum SourceReply {
  Open(SourceOpen),
  Update(SourceDocumentUpdate),
  Snapshot(SourceSnapshot),
  Closed { closed: bool },
}

/// Initial editor state for an opened source document.
#[derive(Debug, Serialize)]
pub struct SourceOpen {
  #[serde(skip_serializing_if = "Option::is_none")]
  diff_view: Option<forge_diff_view::view::DiffViewOptions>,
  snapshot: BufferSnapshot,
  state: BodyState,
  more: bool,
  title: String,
  object: String,
  revision: String,
  #[serde(skip_serializing_if = "Option::is_none")]
  syntax_diagnostic: Option<String>,
}

/// Source document state and its optional buffer patch.
#[derive(Debug, Serialize)]
struct SourceDocumentUpdate {
  #[serde(skip_serializing_if = "Option::is_none")]
  diff_view: Option<forge_diff_view::view::DiffViewOptions>,
  patch: Option<BufferPatch>,
  state: BodyState,
  more: bool,
}

#[derive(Debug, Serialize)]
struct SourceSnapshot {
  #[serde(flatten)]
  snapshot: BufferSnapshot,
  #[serde(skip_serializing_if = "Option::is_none")]
  diff_view: Option<forge_diff_view::view::DiffViewOptions>,
  more: bool,
}

/// Own the source documents opened by editor commands and host services.
pub struct SourceDocumentService {
  store: Arc<RepositoryStore>,
  diff: Arc<forge_diff::engine::DiffEngine>,
  syntax: Arc<SourceAnalysis>,
  document: Mutex<HashMap<DocumentId, Arc<tokio::sync::Mutex<SourceDocument>>>>,
  admitted: Arc<DocumentAdmissionStore>,
  closed: AtomicBool,
}

#[commands]
impl SourceDocumentService {
  /// Share the repository and analysis resources used to open source documents.
  pub fn new(
    store: Arc<RepositoryStore>,
    diff: Arc<forge_diff::engine::DiffEngine>,
    syntax: Arc<SourceAnalysis>,
  ) -> Self {
    Self {
      store,
      diff,
      syntax,
      document: Mutex::new(HashMap::new()),
      admitted: Arc::new(DocumentAdmissionStore::default()),
      closed: AtomicBool::new(false),
    }
  }

  /// Open saved comparison text and retain its raw rows if analysis fails.
  pub async fn open_saved_diff(
    &self,
    id: DocumentId,
    title: String,
    source: forge_diff::saved_source::SavedDiffSource,
  ) -> Result<SourceOpen> {
    saved::open(self, id, title, saved::SavedInput::Patch(source)).await
  }

  /// Open all matching before and after snapshots underneath the selected
  /// directory.
  async fn open_before_after(
    &self,
    id: DocumentId,
    directory: PathBuf,
    hide_rename_references: bool,
  ) -> Result<SourceOpen> {
    ensure!(directory.is_absolute(), "comparison directory must be absolute");
    saved::open(
      self,
      id,
      "Before / After".into(),
      saved::SavedInput::Directory(directory, hide_rename_references),
    )
    .await
  }

  /// Publish immutable literal text under a new document identity.
  fn open_text(&self, id: DocumentId, title: String, text: Vec<u8>) -> Result<SourceOpen> {
    self.open_literal(id, title, text, "text")
  }

  fn open_literal(
    &self,
    id: DocumentId,
    title: String,
    text: Vec<u8>,
    kind: &str,
  ) -> Result<SourceOpen> {
    let admission = self.admit_literal(&id, &title)?;
    let source = SourceVersion::new(text, forge_syntax::source::Representation::Raw)
      .context("invalid literal source")?;
    self.adopt_version(id, title, source, None, kind, admission)
  }

  fn admit_literal(&self, id: &DocumentId, title: &str) -> Result<DocumentAdmission> {
    id.validate()?;
    ensure!(!title.contains(['\0', '\n', '\r']), "invalid source title");
    ensure!(!self.closed.load(Ordering::Acquire), "source document service is closed");
    Ok(self.admitted.admit(id.clone())?)
  }

  fn adopt_version(
    &self,
    id: DocumentId,
    title: String,
    source: SourceVersion,
    saved_diagnostic: Option<String>,
    kind: &str,
    admission: DocumentAdmission,
  ) -> Result<SourceOpen> {
    let object = source
      .identity()
      .content_hash
      .iter()
      .map(|byte| format!("{byte:02x}"))
      .collect();
    let mut document = SourceDocument {
      saved: None,
      saved_diagnostic: saved_diagnostic.clone(),
      diff_view: (kind == "diff").then(forge_diff_view::view::DiffViewState::default),
      buffer: BufferDocument::new(id.clone(), Vec::new())?,
      source: Some(source),
      syntax: None,
      offset: 0,
      row: 0,
      state: BodyState::Partial,
      input: HashMap::new(),
      _admission: admission,
    };
    document.append_page()?;
    if kind == "diff" && document.buffer.block_count() == 0 {
      document.buffer.edit(0..0, vec![BufferBlock {
        id: BlockId("source:0".into()),
        text: BufferText::from_rows(["No changed files"])?,
        metadata: BlockMetadata::default(),
      }])?;
    }
    self.publish(id, document, title, object, kind.into(), saved_diagnostic)
  }

  async fn open(
    &self,
    id: DocumentId,
    workspace: PathBuf,
    revision: String,
    path: Vec<u8>,
  ) -> Result<SourceOpen> {
    id.validate()?;
    ensure!(!self.closed.load(Ordering::Acquire), "source document service is closed");
    let admission = self.admitted.admit(id.clone())?;
    let path = RepositoryPath::new(path)?;
    let repository = self
      .store
      .open(workspace)
      .await?
      .context("source document path has no Git repository")?;
    let resolved = forge_git::revision::resolve_file(
      &self.store,
      Arc::clone(&repository),
      revision,
      path.clone(),
    )
    .await?
    .value;
    let revision = match resolved.origin {
      forge_git::revision::RevisionOrigin::Commit(commit) => commit.to_string()[..12].to_owned(),
      forge_git::revision::RevisionOrigin::Index => "index".into(),
      forge_git::revision::RevisionOrigin::Object(blob) => {
        format!("blob-{}", &blob.to_string()[..12])
      },
    };
    let title = format!("{} @ {revision}", path.display_label());
    let mut document = SourceDocument {
      saved: None,
      saved_diagnostic: None,
      diff_view: None,
      buffer: BufferDocument::new(id.clone(), Vec::new())?,
      source: None,
      syntax: None,
      offset: 0,
      row: 0,
      state: BodyState::Ready,
      input: HashMap::new(),
      _admission: admission,
    };
    let mut syntax_diagnostic = None;
    match acquire_source(&self.store, &repository, Some(ContentSource::Object(resolved.blob))).await
    {
      Ok(source) => {
        if let Some(language) = SyntaxLanguage::for_path(&path.display_label()) {
          let (syntax, diagnostic) = optional_syntax(&self.syntax, ParseRequest {
            source: source.clone(),
            language,
            priority: WorkPriority::Visible,
            deadline: None,
          })
          .await;
          document.syntax = syntax;
          syntax_diagnostic = diagnostic;
        }
        document.source = Some(source);
        document.state = BodyState::Partial;
        document.append_page()?;
      },
      Err(error) => {
        document.state = if matches!(error.kind(), forge_git::GitError::SourceUnavailableError(_)) {
          BodyState::Unavailable(format!("{error:#}"))
        }
        else {
          BodyState::Failed(format!("{error:#}"))
        }
      },
    }
    self.publish(id, document, title, resolved.blob.to_string(), revision, syntax_diagnostic)
  }

  fn publish(
    &self,
    id: DocumentId,
    document: SourceDocument,
    title: String,
    object: String,
    revision: String,
    syntax_diagnostic: Option<String>,
  ) -> Result<SourceOpen> {
    let output = SourceOpen {
      diff_view: document.diff_view.as_ref().map(|view| view.committed()),
      snapshot: document.buffer.snapshot(),
      state: document.state.clone(),
      more: document.state == BodyState::Partial,
      title,
      object,
      revision,
      syntax_diagnostic,
    };
    let mut documents = self.document.lock().expect("source document lock");
    ensure!(
      !self.closed.load(Ordering::Acquire),
      "source document service closed during open"
    );
    ensure!(!documents.contains_key(&id), "source document identity is already open");
    document._admission.check()?;
    documents.insert(id, Arc::new(tokio::sync::Mutex::new(document)));
    Ok(output)
  }

  async fn demand(&self, input: DocumentInput) -> Result<SourceDocumentUpdate> {
    input.validate()?;
    ensure!(
      matches!(
        input.action.as_str(),
        "demand"
          | "toggle_visibility"
          | "toggle_presentation"
          | "toggle_context"
          | "source_expand"
          | "source_collapse"
          | "toggle_replacement"
          | "toggle_extraction"
      ) || input.action.starts_with("source_gap:")
        || forge_diff_view::view::DiffViewAction::from_command(&input.action).is_some(),
      "unsupported source document input"
    );
    let owner = self.get(&input.document)?;
    if owner.lock().await.saved.is_some() {
      return saved::saved_input(self, owner, input).await;
    }
    ensure!(
      !matches!(
        input.action.as_str(),
        "source_expand" | "source_collapse" | "toggle_replacement" | "toggle_extraction"
      ) && !input.action.starts_with("source_gap:"),
      "plain source has no semantic sections"
    );
    ensure!(input.target.is_none(), "plain source input cannot name a semantic target");
    let mut document = owner.lock().await;
    ensure!(
      document.buffer.revision() == input.revision,
      "source document input revision is stale"
    );
    document.input_block(&input)?;
    ensure!(
      document
        .input
        .get(&input.view)
        .is_none_or(|previous| input.sequence > *previous),
      "source input sequence is stale"
    );
    if input.action != "demand" {
      let result = document.change_diff_view(
        forge_diff_view::view::DiffViewAction::from_command(&input.action)
          .context("unsupported diff control")?,
      )?;
      document.input.insert(input.view, input.sequence);
      return Ok(result);
    }
    document.input.insert(input.view, input.sequence);
    document.append_page()
  }

  async fn snapshot_state(&self, id: &DocumentId) -> Result<SourceSnapshot> {
    let owner = self.get(id)?;
    let document = owner.lock().await;
    Ok(SourceSnapshot {
      snapshot: document.buffer.snapshot(),
      diff_view: document.diff_view.as_ref().map(|view| view.committed()),
      more: document.state == BodyState::Partial,
    })
  }

  async fn close_view(&self, id: &DocumentId, view: &ViewId) -> Result<()> {
    self.get(id)?.lock().await.input.remove(view);
    Ok(())
  }

  fn close(&self, id: &DocumentId) -> bool {
    let mut documents = self.document.lock().expect("source document lock");
    let admitted = self.admitted.cancel(id);
    documents.remove(id).is_some() || admitted
  }

  async fn close_collected(&self, id: &DocumentId) -> bool {
    let closed = self.close(id);
    self.admitted.wait_closed(id).await;
    closed
  }

  /// Revoke pending opens and release all published source documents.
  pub fn close_all(&self) {
    let mut documents = self.document.lock().expect("source document lock");
    self.closed.store(true, Ordering::Release);
    self.admitted.cancel_all();
    documents.clear();
  }

  #[command("repository.source.document")]
  async fn source_document(&self, request: SourceRequest) -> Result<SourceReply> {
    Ok(match request {
      SourceRequest::BeforeAfter { document, directory, hide_rename_references } => {
        SourceReply::Open(self.open_before_after(document, directory, hide_rename_references).await?)
      },
      SourceRequest::Open { document, workspace, revision, path } => {
        let path = STANDARD.decode(path)?;
        SourceReply::Open(self.open(document, workspace, revision, path).await?)
      },
      SourceRequest::CommitMessage { document, workspace, oid } => {
        let title = format!("Commit {oid}");
        let mut text = forge_git::history::commit_message(&self.store, workspace, oid).await?;
        text.push_str("\n\n");
        SourceReply::Open(self.open_text(document, title, text.into_bytes())?)
      },
      SourceRequest::AboutMessage { document, text } => {
        SourceReply::Open(self.open_text(document, "About".into(), text.into_bytes())?)
      },
      SourceRequest::Demand { input } => SourceReply::Update(self.demand(input).await?),
      SourceRequest::Snapshot { document } => {
        SourceReply::Snapshot(self.snapshot_state(&document).await?)
      },
      SourceRequest::CloseView { document, view } => {
        self.close_view(&document, &view).await?;
        SourceReply::Closed { closed: true }
      },
      SourceRequest::Close { document } => SourceReply::Closed {
        closed: self.close_collected(&document).await,
      },
    })
  }

  fn get(&self, id: &DocumentId) -> Result<Arc<tokio::sync::Mutex<SourceDocument>>> {
    self
      .document
      .lock()
      .expect("source document lock")
      .get(id)
      .cloned()
      .context("unknown source document")
  }
}

struct SourceDocument {
  saved: Option<saved::SavedDocument>,
  saved_diagnostic: Option<String>,
  diff_view: Option<forge_diff_view::view::DiffViewState>,
  buffer: BufferDocument,
  source: Option<SourceVersion>,
  syntax: Option<HighlightedSource>,
  offset: usize,
  row: usize,
  state: BodyState,
  input: HashMap<ViewId, InputSequence>,
  _admission: DocumentAdmission,
}

impl SourceDocument {
  fn input_block(&self, input: &DocumentInput) -> Result<&BufferBlock> {
    let saved = self.saved.is_some();
    let prefix = if saved { "saved source" } else { "source" };
    let block = self
      .buffer
      .block(&input.block)
      .with_context(|| format!("{prefix} input block disappeared"))?;
    let row = block.text.row(input.position.row).with_context(|| {
      if saved {
        "saved source input row is outside its block"
      }
      else {
        "source input row is outside block"
      }
    })?;
    ensure!(
      input.position.column <= row.len() && row.is_char_boundary(input.position.column),
      "{prefix} input column is invalid"
    );
    Ok(block)
  }

  fn change_diff_view(
    &mut self,
    action: forge_diff_view::view::DiffViewAction,
  ) -> Result<SourceDocumentUpdate> {
    self._admission.check()?;
    let request = self
      .diff_view
      .as_mut()
      .context("plain sources have no diff controls")?
      .request(action)
      .map_err(|error| crate::error::rejected!("source diff control failed: {error:?}"))?;
    let patch = (|| -> Result<_> {
      let fallback = BlockId("source:diff:fallback".into());
      let previous = usize::from(self.buffer.block_index(&fallback).is_some());
      let block = if request.options == forge_diff_view::view::DiffViewOptions::default() {
        Vec::new()
      }
      else {
        vec![BufferBlock {
          id: fallback,
          text: BufferText::from_rows(
            format!(
              "Unclassified source changes: {}",
              self
                .saved_diagnostic
                .as_deref()
                .unwrap_or("complete captured sources are unavailable")
            )
            .lines(),
          )?,
          metadata: BlockMetadata::default(),
        }]
      };
      ensure!(
        self
          .diff_view
          .as_ref()
          .expect("validated controls")
          .requested()
          == request,
        "source diff control was superseded"
      );
      self._admission.check()?;
      Ok(self.buffer.splice(0..previous, block)?)
    })();
    let view = self.diff_view.as_mut().expect("validated diff controls");
    let patch = match patch {
      Ok(patch) => patch,
      Err(failure) => {
        view.fail(request);
        return Err(failure);
      },
    };
    assert!(view.commit(request), "validated source diff request");
    Ok(self.editor_update(patch))
  }

  fn append_page(&mut self) -> Result<SourceDocumentUpdate> {
    self._admission.check()?;
    if self.state != BodyState::Partial {
      return Ok(self.editor_update(None));
    }
    let source = self
      .source
      .as_ref()
      .context("source document content missing")?;
    let mut rows = Vec::new();
    let mut metadata = BlockMetadata::default();
    let mut bytes = 0;
    let mut offset = self.offset;
    while offset < source.bytes().len() && rows.len() < 256 {
      let remaining = &source.text()[offset..];
      let end = remaining.find('\n').unwrap_or(remaining.len());
      let text = if end < remaining.len() {
        remaining[..end]
          .strip_suffix('\r')
          .unwrap_or(&remaining[..end])
      }
      else {
        &remaining[..end]
      };
      if !rows.is_empty() && bytes + text.len() > 128 * 1024 {
        break;
      }
      let mut row_metadata = BlockMetadata::default();
      if let Some(syntax) = &self.syntax {
        // Historical Markdown keeps file-line coordinates and authored
        // delimiters. Use source captures without applying display-only
        // replacements.
        append_syntax_row(&mut row_metadata, syntax, self.row + rows.len(), rows.len(), text)?;
      }
      if !rows.is_empty()
        && metadata.visible_decoration.len() + row_metadata.visible_decoration.len() > 8192
      {
        break;
      }
      metadata
        .visible_decoration
        .extend(row_metadata.visible_decoration);
      rows.push(text.to_owned());
      bytes += text.len();
      offset += end + usize::from(end < remaining.len());
    }
    let patch = if rows.is_empty() {
      None
    }
    else {
      let count = rows.len();
      let block = BufferBlock {
        id: BlockId(format!("source:{}", self.row)),
        text: BufferText::from_rows(rows)?,
        metadata,
      };
      let end = self.buffer.block_count();
      let patch = self.buffer.edit(end..end, vec![block])?;
      self.offset = offset;
      self.row += count;
      patch
    };
    if self.offset == source.bytes().len() {
      self.state = BodyState::Ready;
    }
    Ok(self.editor_update(patch))
  }

  fn editor_update(&self, patch: Option<BufferPatch>) -> SourceDocumentUpdate {
    SourceDocumentUpdate {
      diff_view: self.diff_view.as_ref().map(|view| view.committed()),
      patch,
      state: self.state.clone(),
      more: self.state == BodyState::Partial,
    }
  }
}
