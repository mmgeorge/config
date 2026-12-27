use super::{
    Arc, HarnessHost, Path, PathBuf, Response, Result, RwLockReadGuard,
    SessionRegistry,
};
use crate::error::SessionNotFoundError;
use crate::history::ReadStore;
use crate::protocol::history::TranscriptRequest;
use crate::protocol::session::{Attachment, SessionPreview, SessionPreviewRequest};
use crate::session::timeline::{OpenedTranscript, SessionTimeline};
use crate::settings::SettingsStore;

/// Keep shutdown behind the saved-history read and its response send.
pub struct SessionHistory<'runtime> {
    pub(super) runtime: &'runtime HarnessHost,
    pub(super) _activity: RwLockReadGuard<'runtime, ()>,
    pub(super) registry: Arc<SessionRegistry>,
}

impl SessionHistory<'_> {
    /// Read and encode the preview on the bounded repository read queue.
    pub async fn preview(
        &self,
        request_id: u64,
        preview: SessionPreviewRequest,
    ) -> Result<Response> {
        let root = PathBuf::from(&self.registry.initialize.data_root);
        self.runtime
            .repositories
            .reads
            .submit_wait(move |cancellation| {
                cancellation.check()?;
                Ok(read_preview(&preview, &root)
                    .and_then(|snapshot| Ok(Response::success(request_id, snapshot)?)))
            })
            .await?
            .finish()
            .await?
    }

    /// Open a read-only transcript, or read its history again if the editor already shows it.
    pub async fn transcript(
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
        let timeline = retained.clone().unwrap_or_else(|| {
            Arc::new(std::sync::Mutex::new(SessionTimeline::new(
                session_id.clone(),
            )))
        });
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
pub struct SavedTranscript {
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
        timeline: &std::sync::Mutex<SessionTimeline>,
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
        let refresh = SessionTimeline::lock(timeline)?
            .holds(&view.document_id)
            .then_some(&view.document_id);
        let mut timeline =
            SessionTimeline::lock_for_display(timeline, settings.heading_display(), refresh)?;
        let page = timeline
            .history_to_load(&view.width, view.viewport_rows, None)
            .map(|window| window.read(&store))
            .transpose()?;
        let document = timeline.open_prepared_attachment(
            view.document_id,
            view.view_id,
            view.width,
            view.viewport_rows,
            page,
        )?;
        Ok(Self {
            session,
            show_transcript_guides: settings.show_transcript_guides.unwrap_or(true),
            show_exchange_timestamps: settings.show_exchange_timestamps.unwrap_or(true),
            show_sticky_prompt: settings.show_sticky_prompt.unwrap_or(true),
            document,
        })
    }
}

/// Read a saved timeline without opening a session handle or acquiring its lease.
fn read_preview(request: &SessionPreviewRequest, data_root: &Path) -> Result<SessionPreview> {
    let session_id = request.session_id.as_str();
    let store = ReadStore::current(data_root)?;
    let (workspace, provider) =
        SessionNotFoundError::require(crate::history::saved_timeline::preview_scope(&store, session_id)?, session_id)?;
    let settings = SettingsStore::read_only(data_root)?
        .get(&workspace, session_id, &provider)?;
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
