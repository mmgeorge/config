use crate::protocol::history::{DetailRequest, TranscriptRequest, TranscriptResponse};

use super::{
    Arc, HarnessHost, MessageSender, PathBuf, Request, Response, Result, RwLockReadGuard,
    SessionRegistry,
};
use crate::error::SessionNotFoundError;

use crate::history::{HistoryStore, ReadStore};
use crate::protocol::session::{SessionPreview, SessionPreviewRequest};
use crate::settings::{SettingsSnapshot, SettingsStore};
use forge_transcript::heading::HeadingDisplay;

/// Keep shutdown behind the saved-history read and its response publication.
pub struct SessionHistory<'runtime> {
    runtime: &'runtime HarnessHost,
    _activity: RwLockReadGuard<'runtime, ()>,
    registry: Arc<SessionRegistry>,
}

impl HarnessHost {
    /// Read saved transcript data without opening a live session.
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

    /// Render a saved transcript from one committed snapshot.
    pub async fn transcript(&self, session_id: String, request: Request) -> Result<Response> {
        let request_id = request.id;
        self.render_saved(
            session_id,
            move |store, session, headings| {
                let params: TranscriptRequest = request.decode_params()?;
                let focus = params
                    .focus
                    .as_ref()
                    .map(|focus| (focus.exchange_id.as_str(), focus.stream_id.as_str()));
                store.saved_transcript_source(session, &params.width, headings, focus)
            },
            move |session, settings, source| {
                let (snapshot, target, focus_block) = source.render(&session.id)?;
                Ok(Response::success(
                    request_id,
                    TranscriptResponse {
                        snapshot,
                        session,
                        show_transcript_guides: settings
                            .desired
                            .show_transcript_guides
                            .unwrap_or(true),
                        show_exchange_timestamps: settings
                            .desired
                            .show_exchange_timestamps
                            .unwrap_or(true),
                        show_sticky_prompt: settings.desired.show_sticky_prompt.unwrap_or(true),
                        target,
                        focus_block,
                    },
                )?)
            },
        )
        .await
    }

    /// Render the requested saved transcript detail from one committed snapshot.
    pub async fn detail(&self, session_id: String, request: Request) -> Result<Response> {
        let request_id = request.id;
        self.render_saved(
            session_id,
            move |store, session, headings| {
                let params: DetailRequest = request.decode_params()?;
                store.saved_detail_source(session, &params.width, headings, params.target)
            },
            move |_, _, source| Ok(Response::success(request_id, source.render()?)?),
        )
        .await
    }

    async fn render_saved<T>(
        &self,
        session_id: String,
        read: impl FnOnce(&HistoryStore, &str, HeadingDisplay) -> Result<T> + Send + 'static,
        render: impl FnOnce(crate::session::SessionInfo, SettingsSnapshot, T) -> Result<Response>
        + Send
        + 'static,
    ) -> Result<Response> {
        let registry = &self.registry;
        let root = std::path::PathBuf::from(&registry.initialize.data_root);
        let workspace = match registry.runtime.workspace_kind() {
            crate::workspace::WorkspaceKind::Git(path)
            | crate::workspace::WorkspaceKind::Untracked(path) => path.clone(),
        };
        tokio::task::spawn_blocking(move || -> Result<Response> {
            let store = ReadStore::current(&root)?;
            let (session, settings, source) = store.read_snapshot(|| {
                let (session, settings) = saved_scope(&store, &root, &session_id, &workspace)?;
                let source = read(&store, &session.id, settings.desired.heading_display())?;
                Ok((session, settings, source))
            })?;
            drop(store);
            render(session, settings, source)
        })
        .await?
    }
}

fn saved_scope(
    store: &HistoryStore,
    root: &std::path::Path,
    session_id: &str,
    workspace: &std::path::Path,
) -> Result<(crate::session::SessionInfo, SettingsSnapshot)> {
    let session = SessionNotFoundError::require(store.load_session(session_id)?, session_id)?;
    crate::error::ensure!(
        !session.background,
        "source session is a Background conversation"
    );
    crate::error::ensure!(
        crate::workspace::same(&session.workspace, &workspace.to_string_lossy()),
        "session uses a different workspace"
    );
    let settings = SettingsStore::read_only(root)?.get(
        &session.workspace,
        session_id,
        session.provider.as_str(),
    )?;
    Ok((session, settings))
}

impl SessionPreviewRequest {
    /// Read a saved timeline without opening a session handle or acquiring its lease.
    pub(crate) fn read(&self, data_root: &std::path::Path) -> Result<SessionPreview> {
        let session_id = self.session_id.as_str();
        let store = ReadStore::current(data_root)?;
        let (workspace, provider) =
            SessionNotFoundError::require(store.indexed_preview_scope(session_id)?, session_id)?;
        let settings = crate::settings::SettingsStore::read_only(data_root)?
            .get(&workspace, session_id, &provider)?;
        let entries = store
            .indexed_preview_window(
                session_id,
                &self.width,
                settings.desired.heading_display(),
                self.viewport_rows,
            )?
            .entries
            .into_iter()
            .map(|row| row.entry)
            .collect();
        let transcript =
            forge_transcript::history::preview_snapshot(session_id, entries)?;
        Ok(SessionPreview {
            transcript,
            show_transcript_guides: settings.desired.show_transcript_guides.unwrap_or(true),
            show_exchange_timestamps: settings.desired.show_exchange_timestamps.unwrap_or(true),
            show_sticky_prompt: settings.desired.show_sticky_prompt.unwrap_or(true),
        })
    }
}
