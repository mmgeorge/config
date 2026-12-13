use forge_buffer::{identity::BlockId, patch::BufferSnapshot, width::WidthProfile};
use serde::{Deserialize, Serialize};

use super::{
    Arc, Instant, MessageSender, PathBuf, Request, Response, Result, RuntimeMethod,
    RwLockReadGuard, SessionControllerRegistry, SessionRuntime, Value,
};
use crate::broker::SessionNotFound;
use crate::session::SessionStore;
use crate::storage::{HistoryReader, SavedTranscriptTarget};

#[derive(Deserialize)]
struct TranscriptRequest {
    #[serde(default)]
    width: WidthProfile,
    focus: Option<TranscriptFocus>,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct TranscriptFocus {
    exchange_id: String,
    stream_id: String,
}

#[derive(Deserialize)]
struct DetailRequest {
    #[serde(default)]
    width: WidthProfile,
    target: SavedTranscriptTarget,
}

#[derive(Serialize)]
struct TranscriptResponse {
    #[serde(flatten)]
    snapshot: BufferSnapshot,
    session: crate::session::HarnessSession,
    show_transcript_guides: bool,
    target: Vec<SavedTranscriptTarget>,
    #[serde(skip_serializing_if = "Option::is_none")]
    focus_block: Option<BlockId>,
}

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
    pub async fn preview(&self, request_id: u64, params: Value) -> Result<Value> {
        let root = PathBuf::from(&self.registry.initialize.data_root);
        let preview: crate::broker::SessionPreviewRequest = serde_json::from_value(params)?;
        let request_id = Some(request_id);
        let submitted = Instant::now();
        self.runtime
            .repositories
            .reads
            .submit_wait(
                root.as_os_str().len() + preview.session_id.len(),
                move |cancellation| {
                    cancellation.check()?;
                    preview.trace_phase(request_id, "read_queue", submitted);
                    let snapshot = preview.read(&root, request_id)?;
                    let started = Instant::now();
                    let result = serde_json::to_value(snapshot)?;
                    preview.trace_phase(request_id, "encode_result", started);
                    Ok(result)
                },
            )
            .await?
            .finish()
            .await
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
                anyhow::ensure!(
                    !session.background,
                    "source session is a Background conversation"
                );
                anyhow::ensure!(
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
                        let params: TranscriptRequest = serde_json::from_value(request.params)?;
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
                                target,
                                focus_block,
                            },
                        )?)
                    }
                    RuntimeMethod::SessionTranscriptDetailGet => {
                        let params: DetailRequest = serde_json::from_value(request.params)?;
                        let detail = store.saved_transcript_detail(
                            &session_id,
                            &params.width,
                            heading_display,
                            params.target,
                        )?;
                        Ok(Response::success(request.id, detail)?)
                    }
                    _ => anyhow::bail!("unknown saved transcript method {}", request.method),
                }
            })
        })
        .await?
    }
}
