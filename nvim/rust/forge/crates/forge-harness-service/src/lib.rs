//! Route host requests to the single Harness session runtime.

#![recursion_limit = "256"]

use anyhow::{Context, Result};
use forge_diff::engine::DiffEngine;
use forge_git::store::RepositoryStore;
use forge_harness::{
    broker::InitializeRequest,
    buffer::session::PresentationRequest,
    markdown_math::MarkdownMath,
    protocol::RuntimeMethod,
    provider::TextGeneration,
    service::{self, InitializationMode, SessionHandle, SessionQuestion, SessionRuntime},
    session::SessionLeaseConflict,
};
use forge_protocol::{
    message::{Request, Response},
    outbound::MessageSender,
};
use forge_syntax::syntax::SourceAnalysis;
use serde::{Deserialize, Serialize};
use serde_json::Value;
use std::{sync::Arc, time::Duration};

#[derive(Serialize)]
struct GeneratedText {
    text: String,
}

#[derive(Serialize)]
struct Empty {}

#[derive(Serialize)]
struct UnavailableTerminals {
    supported: bool,
    reason: &'static str,
    terminal: [(); 0],
}

#[derive(Serialize)]
struct ProviderRegistry {
    default_provider: forge_provider_api::ProviderId,
    providers: Vec<forge_provider_api::registration::ProviderRegistration>,
}

#[derive(Serialize)]
#[serde(rename_all = "snake_case")]
enum ShutdownReply {
    Shutdown(bool),
    Stopped(bool),
}

/// Carry the validated question payload through transport admission.
pub struct PreparedQuestionRequest(SessionQuestion);

/// Hold the exact session owner selected before transport dispatch.
pub struct PreparedOwner(SessionHandle);

/// Translate host requests while Harness owns session state and execution.
pub struct HarnessService {
    /// Shared application runtime for direct operations such as generation and shutdown.
    pub sessions: SessionRuntime,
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
            sessions: SessionRuntime::new(providers, repositories, diff, syntax),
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
        _sink: &MessageSender,
    ) -> Result<Value> {
        let document = self.sessions.document(session_id).await?;
        if let Some(result) = document.update_diff(&request).await? {
            return Ok(result);
        }
        match request {
            PresentationRequest::Recap { model } => Ok(serde_json::to_value(GeneratedText {
                text: document.generate(TextGeneration::Recap, model).await?,
            })?),
            PresentationRequest::SessionName { model } => {
                Ok(serde_json::to_value(GeneratedText {
                    text: document
                        .generate(TextGeneration::SessionName, model)
                        .await?,
                })?)
            }
            PresentationRequest::TerminateTerminal { id } => {
                document.terminate_terminal(id).await?;
                Ok(serde_json::to_value(Empty {})?)
            }
            PresentationRequest::BackgroundTerminals => match document.terminals().await? {
                Some(snapshot) => Ok(serde_json::to_value(snapshot)?),
                None => Ok(serde_json::to_value(UnavailableTerminals {
                    supported: false,
                    reason: "Provider does not expose background terminal inventory",
                    terminal: [],
                })?),
            },
            request => document.render(request).await,
        }
    }

    /// Select the local controller before admitting provider execution.
    pub async fn prepare_owner(
        &self,
        session_id: Option<&str>,
        request: &Request,
    ) -> Result<Option<PreparedOwner>> {
        Ok(self
            .sessions
            .prepare_owner(session_id, request)
            .await?
            .map(PreparedOwner))
    }

    /// Resolve task commands before choosing provider execution admission.
    ///
    /// Preserves command identity across repeated normalization and resolves
    /// acceptance replay from its receipt before consulting the current task.
    pub async fn normalize_request(
        &self,
        _session_id: Option<&str>,
        request: &mut Request,
    ) -> Result<Option<PreparedQuestionRequest>> {
        let method = RuntimeMethod::decode(&request.method)?;
        if method == RuntimeMethod::SessionQuestionAnswerBatch {
            return Ok(Some(PreparedQuestionRequest(
                SessionQuestion::prepare_batch(request)?,
            )));
        }
        if matches!(
            method,
            RuntimeMethod::SessionQuestionAnswer | RuntimeMethod::SessionQuestionSkip
        ) {
            if let Some(command) = SessionQuestion::prepare_command(request)? {
                return Ok(Some(PreparedQuestionRequest(command)));
            }
            normalize_operation_id(request)?;
            return Ok(None);
        }
        normalize_operation_id(request)?;
        if method != RuntimeMethod::SessionQuestionContinue
            && let Some(task) = service::task_request(request)?
        {
            // SessionCommand carries the command identity through canonicalization.
            *request = task;
        }
        Ok(None)
    }

    /// Route an operation through the same owner admission as the transport.
    pub async fn dispatch(
        &self,
        session_id: Option<String>,
        request: Request,
        sink: &MessageSender,
    ) -> Result<()> {
        // Callers can combine requests without putting each admitted future in their frame.
        Box::pin(self.dispatch_admitted(session_id, request, sink, None, None)).await
    }

    /// Dispatch against the admitted controller and release execution before publishing completion.
    pub async fn dispatch_admitted(
        &self,
        session_id: Option<String>,
        mut request: Request,
        sink: &MessageSender,
        owner: Option<PreparedOwner>,
        question: Option<PreparedQuestionRequest>,
    ) -> Result<()> {
        let question = match question {
            Some(question) => Some(question),
            None => {
                self.normalize_request(session_id.as_deref(), &mut request)
                    .await?
            }
        };
        let owner = match owner {
            Some(owner) => Some(owner),
            None => self.prepare_owner(session_id.as_deref(), &request).await?,
        };
        self.route_request(session_id, request, sink, owner, question)
            .await
    }

    /// Resolve transport-only requests before entering the controller's admission lane.
    async fn route_request(
        &self,
        session_id: Option<String>,
        request: Request,
        sink: &MessageSender,
        owner: Option<PreparedOwner>,
        question: Option<PreparedQuestionRequest>,
    ) -> Result<()> {
        let method = RuntimeMethod::decode(&request.method)?;
        // Commands must pass through the coordinator even when their method is host-scoped.
        if CommandPresence::deserialize(&request.params)
            .unwrap_or_default()
            .command
            .is_none()
        {
            if method == RuntimeMethod::SessionPreview {
                let history = self.sessions.history(sink).await?;
                let preview = history.preview(request.id, request.params).await?;
                sink.send_response(Response::success(request.id, preview)?)
                    .await?;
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
            if method == RuntimeMethod::ProviderRegistryList {
                let result = ProviderRegistry {
                    default_provider: self.sessions.providers.default_id(),
                    providers: self.sessions.providers.descriptors(),
                };
                sink.send_response(Response::success(request.id, result)?)
                    .await?;
                return Ok(());
            }
            if matches!(
                method,
                RuntimeMethod::SettingsProviderGet | RuntimeMethod::SettingsProviderSet
            ) && let Some(root) =
                forge_harness::protocol::settings::GetProvider::deserialize(&request.params)
                    .ok()
                    .and_then(|query| query.data_root)
            {
                let provider = self
                    .sessions
                    .provider_preference(&root, method, &request.params)?;
                sink.send_response(report_response(
                    request.id,
                    service::SharedReport::ProviderPreference(provider),
                )?)
                .await?;
                return Ok(());
            }
        }
        if let Some(reply) = self
            .sessions
            .dispatch(
                session_id,
                request,
                sink,
                owner.map(|owner| owner.0),
                question.map(|question| question.0),
                report_response,
            )
            .await?
        {
            reply
                .publish(sink, |completion| command_response(method, completion))
                .await?;
        }
        Ok(())
    }
}

/// Presence includes null and malformed identities, which still require coordinator validation.
#[derive(Default, Deserialize)]
struct CommandPresence {
    #[serde(default, rename = "_command", deserialize_with = "supplied")]
    command: Option<serde::de::IgnoredAny>,
}

fn supplied<'de, D: serde::Deserializer<'de>>(
    input: D,
) -> Result<Option<serde::de::IgnoredAny>, D::Error> {
    serde::de::IgnoredAny::deserialize(input).map(Some)
}

/// Use the caller's command identity unless the operation already has an explicit one.
fn normalize_operation_id(request: &mut Request) -> Result<()> {
    #[derive(Deserialize)]
    struct Command<'a> {
        id: &'a str,
    }
    #[derive(Deserialize)]
    struct Operation<'a> {
        #[serde(default, deserialize_with = "supplied")]
        operation_id: Option<serde::de::IgnoredAny>,
        #[serde(borrow, rename = "_command")]
        command: Command<'a>,
    }
    #[derive(Serialize)]
    struct IdentifiedOperation<'a> {
        #[serde(flatten)]
        params: &'a Value,
        operation_id: &'a str,
    }
    if let Ok(Operation {
        operation_id: None,
        command,
    }) = Operation::deserialize(&request.params)
    {
        request.params = serde_json::to_value(IdentifiedOperation {
            params: &request.params,
            operation_id: command.id,
        })?;
    }
    Ok(())
}

/// Encode the report while Harness still holds admission and any command response observer.
fn report_response(id: u64, report: service::SharedReport) -> Result<Response> {
    use forge_harness::protocol::settings::{
        FeatureReport, ProviderPreference, SettingsReceipt, SettingsState,
    };
    use service::SharedReport;
    Ok(match report {
        SharedReport::Sessions(sessions) => Response::success(id, sessions)?,
        SharedReport::Usage(usage) => Response::success(id, usage)?,
        SharedReport::Performance(samples) => Response::success(id, samples)?,
        SharedReport::ProviderPreference(provider) => {
            Response::success(id, ProviderPreference { provider })?
        }
        SharedReport::ProviderFeatures { revision, features } => Response::success(
            id,
            FeatureReport {
                revision,
                provider_features: features,
            },
        )?,
        SharedReport::SavedSettings {
            revision,
            operation,
        } => Response::success(
            id,
            SettingsReceipt {
                state: SettingsState::Saved,
                revision: Some(revision),
                id: operation,
            },
        )?,
    })
}

/// Preserve legacy undo fields while attaching the complete durable receipt.
fn command_response(method: RuntimeMethod, completion: service::CommandCompletion) -> Value {
    #[derive(Serialize)]
    struct UndoCompletion<'a> {
        id: &'a str,
        operation_id: &'a str,
        #[serde(flatten)]
        state: forge_harness::protocol::CommandCompletionState,
        action: &'static str,
    }
    #[derive(Serialize)]
    struct CommandResponse<'a> {
        #[serde(flatten)]
        body: &'a Value,
        #[serde(flatten)]
        undo: Option<UndoCompletion<'a>>,
        command_result: &'a Value,
    }
    let service::CommandCompletion { id, body, receipt } = completion;
    if !body.is_object() {
        return body;
    }
    let undo = (method == RuntimeMethod::SessionCommandApply).then_some(UndoCompletion {
        id: &id,
        operation_id: &id,
        state: forge_harness::protocol::CommandCompletionState::Completed,
        action: "undo",
    });
    serde_json::to_value(CommandResponse {
        body: &body,
        undo,
        command_result: &receipt,
    })
    .expect("completed command bodies and receipts already contain JSON")
}

fn initialize_failure(request_id: u64, error: &anyhow::Error) -> Response {
    eprintln!("Forge initialization failed: {error:#}");
    tracing::error!(target: "forge::ipc", event_name = "ipc.initialize.failed",
        request_id, error = %format_args!("{error:#}"));
    session_lease_conflict_response(request_id, error).unwrap_or_else(|| {
        Response::failure(
            request_id,
            "initialize_failed",
            forge_harness::storage::error_message(error),
        )
    })
}

/// Encode a lease failure with the exact requested or selected session identity.
pub fn session_lease_conflict_response(request_id: u64, error: &anyhow::Error) -> Option<Response> {
    let conflict = error.downcast_ref::<SessionLeaseConflict>()?;
    Some(Response::failure_with_data(
        request_id,
        "session_lease_conflict",
        conflict.to_string(),
        serde_json::to_value(conflict).expect("session lease conflicts contain a single identity"),
    ))
}
