//! Route host requests to the single Harness session runtime.

#![recursion_limit = "256"]

use forge_diff::engine::DiffEngine;
use forge_git::store::RepositoryStore;
use forge_harness::error::{Context, Result};
use forge_harness::{
    harness::sessions::{self, HarnessHost, InitializationMode, SessionQuestion},
    markdown_math::MarkdownMath,
    protocol::RuntimeMethod,
    session::presentation::session::PresentationRequest,
    session::state::InitializeRequest,
};
use forge_protocol::{
    message::{Request, Response},
    outbound::MessageSender,
};
use forge_syntax::syntax::SourceAnalysis;
use serde::Serialize;
use std::{sync::Arc, time::Duration};

pub use forge_harness::harness::sessions::DocumentReply;

#[derive(Serialize)]
#[serde(rename_all = "snake_case")]
enum ShutdownReply {
    Shutdown(bool),
    Stopped(bool),
}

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

    /// Share the host converter with all sessions, including background generation.
    pub fn with_markdown_math(mut self, convert: Arc<MarkdownMath>) -> Self {
        self.sessions = self.sessions.with_markdown_math(convert);
        self
    }

    /// Open the initial conversation and preserve lease-conflict recovery details.
    pub async fn open_session(
        &self,
        request_id: u64,
        initialize: InitializeRequest,
    ) -> Result<Response> {
        self.initialize(request_id, initialize, InitializationMode::Session)
            .await
    }

    /// Reserve an editor destination while its first native binding opens.
    pub async fn open_interactive_session(
        &self,
        request_id: u64,
        initialize: InitializeRequest,
    ) -> Result<Response> {
        self.initialize(request_id, initialize, InitializationMode::Interactive)
            .await
    }

    /// Initialize shared services without creating or selecting a conversation.
    pub async fn initialize_services(
        &self,
        request_id: u64,
        initialize: InitializeRequest,
    ) -> Result<Response> {
        self.initialize(request_id, initialize, InitializationMode::Services)
            .await
    }

    async fn initialize(
        &self,
        request_id: u64,
        initialize: InitializeRequest,
        mode: InitializationMode,
    ) -> Result<Response> {
        self.sessions
            .initialize_session(initialize, mode, |result| match result {
                Ok(snapshot) => Ok(Response::success(request_id, snapshot)?),
                Err(error) => Ok(initialize_failure(request_id, &error)),
            })
            .await
    }

    /// Resolve the saved diff source without mutating the live session document.
    pub async fn saved_diff(
        &self,
        session_id: Option<String>,
        input: forge_buffer::input::DocumentInput,
    ) -> Result<forge_diff::saved_source::SavedDiffSource> {
        self.sessions
            .document(session_id)
            .await?
            .saved_diff(input)
            .await
    }

    /// Apply a document operation to the explicitly addressed session.
    pub async fn document(
        &self,
        session_id: Option<String>,
        request: PresentationRequest,
    ) -> Result<DocumentReply> {
        let document = self.sessions.document(session_id).await?;
        if let Some(result) = document.update_diff(&request).await? {
            return Ok(DocumentReply::Diff(result));
        }
        Ok(match request {
            PresentationRequest::Recap { model } => DocumentReply::Generated {
                text: document.generate_recap(model).await?,
            },
            PresentationRequest::SessionName {
                generation,
                opening_exchange_id,
            } => DocumentReply::Generated {
                text: document
                    .generate_session_name(*generation, opening_exchange_id)
                    .await?,
            },
            PresentationRequest::TerminateTerminal { id } => {
                document.terminate_terminal(id).await?;
                DocumentReply::Empty {}
            }
            PresentationRequest::BackgroundTerminals => match document.terminals().await? {
                Some(snapshot) => DocumentReply::Terminals(snapshot),
                None => DocumentReply::Unavailable {
                    supported: false,
                    reason: "Provider does not expose background terminal inventory",
                    terminal: [],
                },
            },
            request => document.render(request).await?,
        })
    }

    /// Resolve aliases and prepare a question payload without selecting a session.
    fn normalize_request(
        method: RuntimeMethod,
        request: &mut Request,
    ) -> Result<Option<SessionQuestion>> {
        if method == RuntimeMethod::SessionQuestionAnswerBatch {
            return Ok(Some(SessionQuestion::prepare_batch(request)?));
        }
        if matches!(
            method,
            RuntimeMethod::SessionQuestionAnswer | RuntimeMethod::SessionQuestionSkip
        ) {
            if let Some(command) = SessionQuestion::prepare_command(request)? {
                return Ok(Some(command));
            }
            normalize_operation_id(request)?;
            return Ok(None);
        }
        normalize_operation_id(request)?;
        Ok(None)
    }

    /// Route an operation through the same owner admission as the transport.
    pub async fn dispatch(
        &self,
        session_id: Option<String>,
        method: RuntimeMethod,
        mut request: Request,
        sink: &MessageSender,
    ) -> Result<()> {
        let question = Self::normalize_request(method, &mut request)?;
        let owner = self
            .sessions
            .prepare_owner(session_id.as_deref(), &request)
            .await?;
        let method = if question.is_some() {
            RuntimeMethod::SessionQuestionAnswer
        } else {
            method
        };
        // A present command, including null, requires coordinator validation.
        if request.params.get("_command").is_none() {
            if method == RuntimeMethod::SessionPreview {
                let history = self.sessions.history(sink).await?;
                let preview = history
                    .preview(request.id, request.decode_params()?)
                    .await?;
                sink.send_response(preview).await?;
                return Ok(());
            }
            if matches!(
                method,
                RuntimeMethod::SessionTranscriptGet | RuntimeMethod::SessionTranscriptDetailGet
            ) {
                let history = self.sessions.history(sink).await?;
                let id = session_id.context("an explicit session_id is required")?;
                sink.send_response(history.transcript(id, request).await?)
                    .await?;
                return Ok(());
            }
            if method == RuntimeMethod::HostShutdown {
                let initialized = self.sessions.initialized().await;
                self.sessions.shutdown(Duration::from_secs(2)).await?;
                let result = if initialized {
                    ShutdownReply::Shutdown(true)
                } else {
                    ShutdownReply::Stopped(true)
                };
                sink.send_terminal_response(Response::success(request.id, result)?)?;
                return Ok(());
            }
            if method == RuntimeMethod::SettingsProviderSet {
                let selection: forge_harness::protocol::settings::SetProvider =
                    request.decode_params()?;
                if let Some(root) = selection.data_root.clone() {
                    let provider = self.sessions.provider_preference(&root, Some(selection))?;
                    sink.send_response(Response::success(
                        request.id,
                        forge_harness::protocol::settings::ProviderPreference { provider },
                    )?)
                    .await?;
                    return Ok(());
                }
            }
        }
        if let Some(reply) = self
            .sessions
            .dispatch(session_id, method, request, sink, owner, question)
            .await?
        {
            reply
                .publish(sink, |completion| command_response(method, completion))
                .await?;
        }
        Ok(())
    }
}

/// Use the caller's command identity unless the operation already has an explicit one.
fn normalize_operation_id(request: &mut Request) -> Result<()> {
    if request.params.get("operation_id").is_some() {
        return Ok(());
    }
    if let Some(id) = request
        .params
        .get("_command")
        .and_then(|command| command.get("id"))
        .and_then(|id| id.as_str())
        .map(str::to_owned)
    {
        sessions::identify_operation(request, &id)?;
    }
    Ok(())
}

/// Preserve legacy undo fields while attaching the complete durable receipt.
fn command_response(
    method: RuntimeMethod,
    completion: sessions::CommandCompletion,
) -> impl Serialize {
    #[derive(Serialize)]
    struct UndoCompletion {
        id: String,
        operation_id: String,
        #[serde(flatten)]
        state: forge_harness::protocol::CommandCompletionState,
        action: &'static str,
    }
    #[derive(Serialize)]
    struct CommandResponse {
        #[serde(flatten)]
        completion: sessions::CommandCompletion,
        #[serde(flatten)]
        undo: Option<UndoCompletion>,
    }
    let undo = (method == RuntimeMethod::SessionCommandApply).then(|| UndoCompletion {
        id: completion.id().to_owned(),
        operation_id: completion.id().to_owned(),
        state: forge_harness::protocol::CommandCompletionState::Completed,
        action: "undo",
    });
    CommandResponse { completion, undo }
}

fn initialize_failure(request_id: u64, error: &forge_harness::HarnessError) -> Response {
    eprintln!("Forge initialization failed: {error:#}");
    session_lease_conflict_response(request_id, error).unwrap_or_else(|| {
        Response::failure(
            request_id,
            "initialize_failed",
            forge_harness::history::error_message(error),
        )
    })
}

/// Encode a lease failure with the exact requested or selected session identity.
fn session_lease_conflict_response(
    request_id: u64,
    error: &forge_harness::HarnessError,
) -> Option<Response> {
    let forge_harness::HarnessError::SessionLeaseConflict(conflict) = error.kind() else {
        return None;
    };
    Some(
        Response::failure_with_details(
            request_id,
            "session_lease_conflict",
            conflict.to_string(),
            conflict,
        )
        .expect("session lease conflicts contain a single identity"),
    )
}

/// Encode session recovery details or the application error code.
pub fn request_failure_response(request_id: u64, error: &forge_harness::HarnessError) -> Response {
    if let Some(response) = session_lease_conflict_response(request_id, error) {
        return response;
    }
    let code = match error.kind() {
        forge_harness::HarnessError::TranscriptProjectionFailure(_) => "invalid_state",
        _ => forge_harness::session::state::request_failure_code(error),
    };
    Response::failure(
        request_id,
        code,
        forge_harness::history::error_message(error),
    )
}
