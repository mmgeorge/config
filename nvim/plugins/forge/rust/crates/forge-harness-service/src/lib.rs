//! Route host requests to the single Harness session runtime.

#![recursion_limit = "256"]

use forge_diff::engine::DiffEngine;
use forge_git::store::RepositoryStore;
use forge_harness::error::{Context, Result};
use forge_harness::{
    harness::sessions::HarnessHost, markdown_math::MarkdownMath, protocol::RuntimeMethod,
    session::timeline::ViewRequest,
};
use forge_protocol::{
    message::{Request, Response},
    outbound::MessageSender,
};
use forge_syntax::syntax::SourceAnalysis;
use std::sync::Arc;

pub use forge_harness::harness::sessions::SessionViewReply;

/// Translate host requests while Harness owns session state and execution.
pub struct HarnessService {
    /// Shared application runtime for direct operations such as generation and shutdown.
    pub sessions: HarnessHost,
}

impl HarnessService {
    /// Construct the service without opening a session or launching a provider.
    pub fn new(
        providers: impl Into<forge_provider_api::registry::ProviderSource>,
        repositories: Arc<RepositoryStore>,
        diff: Arc<DiffEngine>,
        syntax: Arc<SourceAnalysis>,
    ) -> Self {
        Self {
            sessions: HarnessHost::new(providers, repositories, diff, syntax),
        }
    }

    /// Share the host converter with all sessions.
    pub fn with_markdown_math(mut self, convert: Arc<MarkdownMath>) -> Self {
        self.sessions = self.sessions.with_markdown_math(convert);
        self
    }

    /// Resolve the saved diff source without mutating the live session document.
    pub async fn saved_diff(
        &self,
        session_id: Option<String>,
        input: forge_buffer::input::DocumentInput,
    ) -> Result<forge_diff::saved_source::SavedDiffSource> {
        self.sessions.saved_diff(session_id, input).await
    }

    /// Apply a document operation to the explicitly addressed session.
    pub async fn document(
        &self,
        session_id: Option<String>,
        request: ViewRequest,
    ) -> Result<SessionViewReply> {
        self.sessions.view(session_id, request).await
    }

    /// Route an operation through the same owner admission as the transport.
    pub async fn handle_request(
        &self,
        session_id: Option<String>,
        method: RuntimeMethod,
        request: Request,
        sink: &MessageSender,
    ) -> Result<()> {
        // The session must validate a supplied command, including null.
        if request.params.get("_command").is_none() {
            if method == RuntimeMethod::SessionPreview {
                let history = self.sessions.history(sink).await?;
                let preview = history
                    .preview(request.id, request.decode_params()?)
                    .await?;
                sink.send_response(preview).await?;
                return Ok(());
            }
            if method == RuntimeMethod::SessionTranscriptGet {
                let history = self.sessions.history(sink).await?;
                let id = session_id.context("an explicit session_id is required")?;
                let transcript = history.transcript(id, request.decode_params()?).await?;
                sink.send_response(Response::success(request.id, transcript)?)
                    .await?;
                return Ok(());
            }
        }
        self.sessions
            .handle_request(session_id, method, request, sink)
            .await
    }
}
