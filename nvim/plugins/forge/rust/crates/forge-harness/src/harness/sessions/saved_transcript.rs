use crate::protocol::history::{DetailRequest, TranscriptRequest, TranscriptResponse};

use super::{
    Arc, HarnessHost, MessageSender, PathBuf, Request, Response, Result, RuntimeMethod,
    RwLockReadGuard, SessionRegistry,
};
use crate::error::SessionNotFound;

use crate::history::{HistoryReader, SqliteStore};
use crate::protocol::session::{SessionPreview, SessionPreviewRequest};
use forge_timeline::history::{SavedDetailRead, SavedTranscriptSource};

/// Committed inputs for one saved transcript response.
enum SavedRead {
    Transcript {
        session: crate::session::HarnessSession,
        show_transcript_guides: bool,
        show_exchange_timestamps: bool,
        show_sticky_prompt: bool,
        source: SavedTranscriptSource,
    },
    Detail(SavedDetailRead),
}

/// Keep shutdown behind the saved-history read and its response publication.
pub struct SessionHistory<'runtime> {
    runtime: &'runtime HarnessHost,
    _activity: RwLockReadGuard<'runtime, ()>,
    registry: Arc<SessionRegistry>,
}

impl HarnessHost {
    /// Admit a history read without acquiring a live conversation owner.
    pub async fn history(&self, sink: &MessageSender) -> Result<SessionHistory<'_>> {
        let (activity, registry) = self.admit_initialized(sink).await?;
        Ok(SessionHistory {
            runtime: self,
            _activity: activity,
            registry,
        })
    }
}

impl SessionHistory<'_> {
    /// Read and encode the preview on the bounded repository read queue.
    pub async fn preview(
        &self,
        request_id: u64,
        preview: crate::protocol::session::SessionPreviewRequest,
    ) -> Result<Response> {
        let root = PathBuf::from(&self.registry.initialize.data_root);
        self.runtime
            .repositories
            .reads
            .submit_wait(
                root.as_os_str().len() + preview.session_id.len(),
                move |cancellation| {
                    cancellation.check()?;
                    Ok(preview
                        .read(&root)
                        .and_then(|snapshot| Ok(Response::success(request_id, snapshot)?)))
                },
            )
            .await?
            .finish()
            .await?
    }

    /// Load a consistent transcript or detail, then render and encode it on the blocking worker.
    pub async fn transcript(&self, session_id: String, request: Request) -> Result<Response> {
        let registry = &self.registry;
        let root = std::path::PathBuf::from(&registry.initialize.data_root);
        let workspace = match registry.runtime.workspace_kind() {
            crate::workspace::WorkspaceKind::Git(path)
            | crate::workspace::WorkspaceKind::Untracked(path) => path.clone(),
        };
        tokio::task::spawn_blocking(move || -> Result<Response> {
            let store = HistoryReader::current(&root)?;
            let read = store.read_snapshot(|| {
                read_saved_response(&store, &root, &session_id, &workspace, &request)
            })?;
            match read {
                SavedRead::Transcript {
                    session,
                    show_transcript_guides,
                    show_exchange_timestamps,
                    show_sticky_prompt,
                    source,
                } => {
                    let (snapshot, target, focus_block) = source.render(&session_id)?;
                    Ok(Response::success(
                        request.id,
                        TranscriptResponse {
                            snapshot,
                            session,
                            show_transcript_guides,
                            show_exchange_timestamps,
                            show_sticky_prompt,
                            target,
                            focus_block,
                        },
                    )?)
                }
                SavedRead::Detail(source) => Ok(Response::success(request.id, source.render()?)?),
            }
        })
        .await?
    }
}

fn read_saved_response(
    store: &SqliteStore,
    root: &std::path::Path,
    session_id: &str,
    workspace: &std::path::Path,
    request: &Request,
) -> Result<SavedRead> {
    let session = SessionNotFound::require(store.load_session(session_id)?, session_id)?;
    crate::error::ensure!(
        !session.background,
        "source session is a Background conversation"
    );
    crate::error::ensure!(
        crate::workspace::same(&session.workspace, &workspace.to_string_lossy()),
        "session uses a different workspace"
    );
    let settings = crate::settings::SettingsStore::read_only(root)?.get(
        &session.workspace,
        session_id,
        session.provider.as_str(),
    )?;
    let heading_display = settings.desired.heading_display();

    match RuntimeMethod::decode(&request.method)? {
        RuntimeMethod::SessionTranscriptGet => {
            let params: TranscriptRequest = request.decode_params()?;
            let focus = params
                .focus
                .as_ref()
                .map(|focus| (focus.exchange_id.as_str(), focus.stream_id.as_str()));
            let source =
                store.saved_transcript_source(session_id, &params.width, heading_display, focus)?;
            Ok(SavedRead::Transcript {
                session,
                show_transcript_guides: settings.desired.show_transcript_guides.unwrap_or(true),
                show_exchange_timestamps: settings.desired.show_exchange_timestamps.unwrap_or(true),
                show_sticky_prompt: settings.desired.show_sticky_prompt.unwrap_or(true),
                source,
            })
        }
        RuntimeMethod::SessionTranscriptDetailGet => {
            let params: DetailRequest = request.decode_params()?;
            let detail = store.saved_detail_source(
                session_id,
                &params.width,
                heading_display,
                params.target,
            )?;
            Ok(SavedRead::Detail(detail))
        }
        _ => crate::error::bail!("unknown saved transcript method {}", request.method),
    }
}

impl SessionPreviewRequest {
    /// Read a saved timeline without opening a session controller or acquiring its lease.
    pub(crate) fn read(&self, data_root: &std::path::Path) -> Result<SessionPreview> {
        let session_id = self.session_id.as_str();
        let store = HistoryReader::current(data_root)?;
        let (workspace, provider) =
            SessionNotFound::require(store.indexed_preview_scope(session_id)?, session_id)?;
        let settings = crate::settings::SettingsStore::read_only(data_root)?
            .get(&workspace, session_id, &provider)?;
        let entries = store
            .indexed_preview_window(
                session_id,
                &self.width,
                settings.desired.heading_display(),
                self.viewport_rows,
            )?
            .entries;
        let transcript =
            crate::session::presentation::session::preview_snapshot(session_id, entries)?;
        Ok(SessionPreview {
            transcript,
            show_transcript_guides: settings.desired.show_transcript_guides.unwrap_or(true),
            show_exchange_timestamps: settings.desired.show_exchange_timestamps.unwrap_or(true),
            show_sticky_prompt: settings.desired.show_sticky_prompt.unwrap_or(true),
        })
    }
}
