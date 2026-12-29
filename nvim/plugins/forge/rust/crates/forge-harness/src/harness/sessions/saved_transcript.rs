use {
  super::{Arc, HarnessHost, Path, PathBuf, CommandOutput, Result, RwLockReadGuard, SessionRegistry},
  crate::{
    error::SessionNotFoundError,
    history::ReadStore,
    protocol::{
      history::TranscriptRequest,
      session::{Attachment, SessionPreview, SessionPreviewRequest},
    },
    session::timeline::{OpenedTranscript, SessionTimeline, SharedTimeline},
    settings::SettingsStore,
  },
};

/// Keep shutdown behind the saved-history read and its response send.
pub(super) struct SessionHistory<'runtime> {
  pub(super) runtime: &'runtime HarnessHost,
  pub(super) _activity: RwLockReadGuard<'runtime, ()>,
  pub(super) registry: Arc<SessionRegistry>,
}

impl SessionHistory<'_> {
  /// Read and encode the preview on the bounded repository read queue.
  pub(super) async fn preview(&self, preview: SessionPreviewRequest) -> Result<CommandOutput> {
    let root = PathBuf::from(&self.registry.initialize.data_root);
    self
      .runtime
      .repositories
      .reads
      .submit_wait(move |cancellation| {
        cancellation.check()?;
        Ok(
          read_preview(&preview, &root)
            .and_then(|snapshot| Ok(CommandOutput::encode(snapshot)?)),
        )
      })
      .await?
      .finish()
      .await?
  }

  /// Open a read-only transcript, or read its history again if the editor
  /// already shows it.
  pub(super) async fn transcript(
    &self,
    session_id: String,
    request: TranscriptRequest,
  ) -> Result<SavedTranscript> {
    let view = request.attachment;
    let retained = self
      .registry
      .sessions
      .read()
      .await
      .saved_timeline(&view.document_id);
    let timeline = retained
      .clone()
      .unwrap_or_else(|| Arc::new(SharedTimeline::new(SessionTimeline::new(session_id.clone()))));
    let registry = self.registry.clone();
    let opened = {
      let timeline = timeline.clone();
      tokio::task::spawn_blocking(move || {
        SavedTranscript::open(&registry, &session_id, &timeline, view)
      })
      .await??
    };
    if retained.is_none() {
      let mut sessions = self.registry.sessions.write().await;
      sessions.saved_timelines.push(timeline);
    }
    Ok(opened)
  }
}

/// The first page of a saved transcript with its session and display settings.
#[derive(serde::Serialize)]
pub(crate) struct SavedTranscript {
  session: crate::session::SessionInfo,
  show_transcript_guides: bool,
  show_exchange_timestamps: bool,
  show_sticky_prompt: bool,
  document: OpenedTranscript,
}

impl SavedTranscript {
  fn open(
    registry: &SessionRegistry,
    session_id: &str,
    timeline: &SharedTimeline,
    view: Attachment,
  ) -> Result<Self> {
    let root = Path::new(&registry.initialize.data_root);
    let store = ReadStore::current(root)?;
    let session = SessionNotFoundError::require(store.load_session(session_id)?, session_id)?;
    let workspace = registry.runtime.workspace_kind().path();
    crate::error::ensure!(
      crate::workspace::same(&session.workspace, &workspace.to_string_lossy()),
      "session uses a different workspace"
    );
    let settings = SettingsStore::read_only(root)?
      .get(&session.workspace, session_id, session.provider.as_str())?
      .desired;
    let display = settings.heading_display();
    let refresh = timeline.read(|timeline| timeline.holds(&view.document_id))?;
    let document = if refresh {
      timeline.with_display(display, Some(&view.document_id), |timeline| {
        timeline.open_prepared_attachment(
          view.document_id.clone(),
          view.view_id,
          view.width,
          view.viewport_rows,
          None,
        )
      })?
    }
    else {
      timeline.with_display(display, None, |_| Ok(()))?;
      timeline.with_attachment(
        view.width,
        view.viewport_rows,
        || Ok(()),
        |window| window.read(&store),
        |timeline, width, prepared| {
          timeline.open_prepared_attachment(
            view.document_id,
            view.view_id,
            width,
            view.viewport_rows,
            prepared,
          )
        },
      )?
    };
    Ok(Self {
      session,
      show_transcript_guides: settings.show_transcript_guides.unwrap_or(true),
      show_exchange_timestamps: settings.show_exchange_timestamps.unwrap_or(true),
      show_sticky_prompt: settings.show_sticky_prompt.unwrap_or(true),
      document,
    })
  }
}

/// Read a saved timeline without opening a session handle or acquiring its
/// lease.
fn read_preview(request: &SessionPreviewRequest, data_root: &Path) -> Result<SessionPreview> {
  let session_id = request.session_id.as_str();
  let store = ReadStore::current(data_root)?;
  let (workspace, provider) = SessionNotFoundError::require(
    crate::history::saved_timeline::preview_scope(&store, session_id)?,
    session_id,
  )?;
  let settings = SettingsStore::read_only(data_root)?.get(&workspace, session_id, &provider)?;
  let entries = crate::history::saved_timeline::preview_window(
    &store,
    session_id,
    &request.width,
    settings.desired.heading_display(),
    request.viewport_rows,
  )?
  .entries
  .into_iter()
  .map(|row| row.entry)
  .collect();
  let transcript = forge_transcript::history::preview_snapshot(session_id, entries)?;
  Ok(SessionPreview {
    transcript,
    show_transcript_guides: settings.desired.show_transcript_guides.unwrap_or(true),
    show_exchange_timestamps: settings.desired.show_exchange_timestamps.unwrap_or(true),
    show_sticky_prompt: settings.desired.show_sticky_prompt.unwrap_or(true),
  })
}
