use forge_buffer::{identity::BlockId, patch::BufferSnapshot, width::WidthProfile};
use serde::{Deserialize, Serialize};

use super::{MessageSender, Request, Response, Result, RuntimeMethod, SessionControllerRegistry};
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

/// Read a committed transcript or one of its detail targets without acquiring a session owner.
pub(super) async fn respond(
    registry: &SessionControllerRegistry,
    session_id: String,
    request: Request,
    sink: &MessageSender,
) -> Result<()> {
    let root = std::path::PathBuf::from(&registry.initialize.data_root);
    let workspace = match registry.runtime.workspace_kind() {
        crate::workspace::WorkspaceKind::Git(path)
        | crate::workspace::WorkspaceKind::Untracked(path) => path.clone(),
    };
    let response = tokio::task::spawn_blocking(move || -> Result<Response> {
        let store = HistoryReader::current(&root)?;
        store.read_snapshot(|| {
            let session = SessionNotFound::require(store.load_session(&session_id)?, &session_id)?;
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
            let show_token_usage = settings.desired.show_token_usage.unwrap_or(true);
            match RuntimeMethod::decode(&request.method)? {
                RuntimeMethod::SessionTranscriptGet => {
                    let params: TranscriptRequest = serde_json::from_value(request.params)?;
                    let focus = params.focus.as_ref()
                        .map(|focus| (focus.exchange_id.as_str(), focus.stream_id.as_str()));
                    let (snapshot, target, focus_block) =
                        store.saved_transcript(&session_id, &params.width, show_token_usage, focus)?;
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
                        show_token_usage,
                        params.target,
                    )?;
                    Ok(Response::success(request.id, detail)?)
                }
                _ => anyhow::bail!("unknown saved transcript method {}", request.method),
            }
        })
    })
    .await??;
    sink.send_response(response).await?;
    Ok(())
}
