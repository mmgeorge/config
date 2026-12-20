use crate::protocol::history::{DetailRequest, TranscriptRequest, TranscriptResponse};

use super::{
    Arc, MessageSender, PathBuf, Request, Response, Result, RuntimeMethod, RwLockReadGuard,
    SessionControllerRegistry, SessionRuntime,
};
use crate::broker::SessionNotFound;
use crate::session::SessionStore;
use crate::storage::HistoryReader;

/// Keep shutdown behind the saved-history read and its response publication.
pub struct SessionHistory<'runtime> {
    runtime: &'runtime SessionRuntime,
    _activity: RwLockReadGuard<'runtime, ()>,
    registry: Arc<SessionControllerRegistry>,
}

impl SessionRuntime {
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
        preview: crate::broker::SessionPreviewRequest,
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

    /// Encode the transcript or detail on the blocking worker that holds its read snapshot.
    pub async fn transcript(&self, session_id: String, request: Request) -> Result<Response> {
        let registry = &self.registry;
        let root = std::path::PathBuf::from(&registry.initialize.data_root);
        let workspace = match registry.runtime.workspace_kind() {
            crate::workspace::WorkspaceKind::Git(path)
            | crate::workspace::WorkspaceKind::Untracked(path) => path.clone(),
        };
        tokio::task::spawn_blocking(move || -> Result<Response> {
            let store = HistoryReader::current(&root)?;
            store.read_snapshot(|| {
                let session =
                    SessionNotFound::require(store.load_session(&session_id)?, &session_id)?;
                crate::error::ensure!(
                    !session.background,
                    "source session is a Background conversation"
                );
                crate::error::ensure!(
                    crate::workspace::same(&session.workspace, &workspace.to_string_lossy()),
                    "session uses a different workspace"
                );
                let settings = crate::settings::SettingsStore::read_only(&root)?.get(
                    &session.workspace,
                    &session_id,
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
                        let (snapshot, target, focus_block) = store.saved_transcript(
                            &session_id,
                            &params.width,
                            heading_display,
                            focus,
                        )?;
                        Ok(Response::success(
                            request.id,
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
                                show_sticky_prompt: settings
                                    .desired
                                    .show_sticky_prompt
                                    .unwrap_or(true),
                                target,
                                focus_block,
                            },
                        )?)
                    }
                    RuntimeMethod::SessionTranscriptDetailGet => {
                        let params: DetailRequest = request.decode_params()?;
                        let detail = store.saved_transcript_detail(
                            &session_id,
                            &params.width,
                            heading_display,
                            params.target,
                        )?;
                        Ok(Response::success(request.id, detail)?)
                    }
                    _ => crate::error::bail!("unknown saved transcript method {}", request.method),
                }
            })
        })
        .await?
    }
}
