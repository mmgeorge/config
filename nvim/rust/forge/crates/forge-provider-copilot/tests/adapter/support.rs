//! Build Copilot sessions and host callbacks for framed SDK scenarios.
use crate::{CopilotProvider, SpillDirectory, test_peer};
use async_trait::async_trait;
use forge_provider_api::{
    BindingId, OpenedSession, OperationContext, ProviderError, SessionConfiguration,
    SessionHistory,
    control::{ProviderTools, ToolCall},
    permissions::{PermissionRequest, PermissionResponse, ProviderPermissions},
    provider::Provider,
    session::{ModelSelection, PromptRequest, SessionRequest},
    turn_control::{HostTurnStatus, TurnControl},
};
use std::sync::{
    Arc,
    atomic::{AtomicU64, Ordering},
};

pub(crate) struct NullTrace;
impl forge_provider_api::trace::ProviderTrace for NullTrace {
    fn record(&self, _: forge_provider_api::trace::ProviderTraceRecord) {}
}

pub(crate) struct Authority;

#[async_trait]
impl ProviderPermissions for Authority {
    async fn authorize(
        &self,
        _: &forge_provider_api::InvocationScope,
        _: PermissionRequest,
    ) -> PermissionResponse {
        PermissionResponse::Allow
    }
    async fn before_tool(
        &self,
        _: &forge_provider_api::InvocationScope,
    ) -> Result<(), ProviderError> {
        Ok(())
    }
}

#[async_trait]
impl ProviderTools for Authority {
    async fn call(
        &self,
        _: &forge_provider_api::InvocationScope,
        _: ToolCall,
    ) -> Result<String, ProviderError> {
        Ok("tool completed".into())
    }
}

#[async_trait]
impl TurnControl for Authority {
    async fn before_send(
        &self,
        _: &forge_provider_api::InvocationScope,
    ) -> Result<(), ProviderError> {
        Ok(())
    }
    async fn receive(&self, _: &forge_provider_api::InvocationScope) -> Result<(), ProviderError> {
        std::future::pending().await
    }
    async fn close(&self, _: &forge_provider_api::InvocationScope) -> Result<(), ProviderError> {
        Ok(())
    }
    async fn status(
        &self,
        _: &forge_provider_api::InvocationScope,
    ) -> Result<HostTurnStatus, ProviderError> {
        Ok(HostTurnStatus {
            replay_safe: true,
            cancelled: false,
            error: None,
        })
    }
}

/// Allocate explicit bounded operation authority for one deterministic fixture command.
pub(crate) fn context(id: &str) -> OperationContext {
    let (_, cancellation) = forge_provider_api::OperationCancellation::channel();
    OperationContext::new(
        forge_provider_api::OperationId::new(id).unwrap(),
        std::time::Duration::from_secs(10),
        cancellation,
    )
    .unwrap()
}

struct QueuedHostEffects;
#[async_trait]
impl forge_provider_api::session::ProviderHostEffects for QueuedHostEffects {
    async fn settle_foreground(
        &self,
        _: &BindingId,
        _: &forge_provider_api::InvocationScope,
    ) -> Result<(), forge_provider_api::session::HostEffectFailure> {
        panic!("preparation cancellation waited for unrelated host effects")
    }
}

pub(crate) struct AcceptedReceipt {
    pub(crate) id: forge_provider_api::SubmissionId,
    pub(crate) attempt: forge_provider_api::DeliveryAttemptId,
    pub(crate) accepted: AtomicU64,
}

#[async_trait]
impl forge_provider_api::submission::InputReceipt for AcceptedReceipt {
    fn id(&self) -> &forge_provider_api::SubmissionId {
        &self.id
    }
    fn attempt_id(&self) -> Result<forge_provider_api::DeliveryAttemptId, ProviderError> {
        Ok(self.attempt.clone())
    }
    async fn record_sending(
        self: Arc<Self>,
        _: Option<forge_provider_api::RecoveryToken>,
    ) -> Result<(), ProviderError> {
        Ok(())
    }
    async fn record_accepted(
        self: Arc<Self>,
        _: Option<forge_provider_api::RecoveryToken>,
    ) -> Result<(), ProviderError> {
        self.accepted.fetch_add(1, Ordering::AcqRel);
        Ok(())
    }
    async fn record_rejected(self: Arc<Self>, error: ProviderError) -> Result<(), ProviderError> {
        Err(error)
    }
    async fn record_failure(self: Arc<Self>, error: ProviderError) -> Result<(), ProviderError> {
        Err(error)
    }
}

pub(crate) fn queued_request<R: forge_provider_api::submission::InputReceipt + 'static>(
    binding: &BindingId,
    scope: forge_provider_api::InvocationScope,
    configuration: SessionConfiguration,
    receipt: Arc<R>,
) -> PromptRequest {
    let (dispatch, _) = forge_provider_api::submission::DispatchReporter::channel(
        binding.clone(),
        scope.clone(),
        receipt.id().clone(),
        receipt.attempt_id().unwrap(),
    );
    let authority = Arc::new(Authority);
    PromptRequest {
        thread_id: (scope).thread_id.clone(),
        turn_id: (scope)
            .turn_id()
            .expect("admitted scope has a nonempty host turn identity"),

        scope,
        execution: forge_provider_api::ExecutionMode::Default,
        configuration: forge_provider_api::session::InvocationConfiguration {
            model: configuration.model,
            access: configuration.access,
            approval: configuration.approval,
        },
        tools: Vec::new(),
        tool_endpoint: None,
        resource_lease: None,
        submission_id: receipt.id().clone(),
        attempt_id: receipt.attempt_id().unwrap(),
        input: forge_provider_api::forge::TurnInput::user(forge_provider_api::PromptInput::Text(
            "never dispatch".into(),
        )),
        dispatch,
        recovered_inputs: Vec::new(),
        context: Default::default(),
        attachments: Default::default(),
        receipt,
        permissions: authority.clone(),
        provider_tools: authority.clone(),
        turn_control: authority,
        host_effects: Arc::new(QueuedHostEffects),
    }
}

pub(crate) fn configuration() -> SessionConfiguration {
    SessionConfiguration {
        model: ModelSelection::default(),
        access: forge_provider_api::access::AccessPolicy {
            sandbox: false,
            ..Default::default()
        },
        approval: forge_provider_api::approval::ApprovalMode::Deny,
        resources: forge_provider_api::ResourceSelection::default(),
    }
}

/// Open one binding against the supplied SDK peer.
pub(crate) async fn open(
    root: tempfile::TempDir,
    spill_directory: Option<SpillDirectory>,
    handler: impl FnMut(&crate::test_peer::Request) -> Vec<test_peer::Outbound> + Send + 'static,
) -> (
    CopilotProvider,
    OpenedSession,
    tempfile::TempDir,
    test_peer::SdkPeer,
) {
    let (reader, writer, peer) = test_peer::streams(handler);
    let provider = CopilotProvider::new(Vec::new(), root.path().to_owned()).unwrap();
    let request = session_request(root.path());
    provider
        .attach_streams(
            Some(&request.thread_id),
            reader,
            writer,
            root.path().to_owned(),
            spill_directory,
        )
        .await
        .unwrap();
    let opened = provider
        .thread_open(context("open"), request)
        .await
        .unwrap();
    (provider, opened, root, peer)
}

/// Request a durable root session in the fixture workspace.
pub(crate) fn session_request(workspace: &std::path::Path) -> SessionRequest {
    SessionRequest {
        thread_id: forge_provider_api::testing::root_thread("lifecycle-fixture"),
        mode: forge_provider_api::SessionMode::Interactive,
        workspace: workspace.to_string_lossy().into_owned(),
        history: SessionHistory::Durable { resume: None },
        configuration: configuration(),
        resource_lease: None,
        tools: Vec::new(),
        tool_endpoint: None,
        system_instructions: String::new(),
        trace: Arc::new(NullTrace),
    }
}

/// Answer session setup, foreground input and teardown through SDK messages.
pub(crate) fn session_reply(request: &crate::test_peer::Request) -> Vec<test_peer::Outbound> {
    let result = match request.method.as_str() {
        "status.get" => test_peer::response(request, test_peer::status()),
        "models.list" => test_peer::response(request, test_peer::selection()),
        "mcp.discover" | "session.mcp.listConfigured" => test_peer::response(
            request,
            github_copilot_sdk::rpc::McpDiscoverResult::default(),
        ),
        "session.skills.list" => test_peer::response(
            request,
            github_copilot_sdk::rpc::SessionSkillsListResult::default(),
        ),
        // A binding's first turn reads its instruction sources once.
        "session.instructions.getSources" => test_peer::response(
            request,
            github_copilot_sdk::rpc::InstructionsGetSourcesResult::default(),
        ),
        "session.create" | "session.resume" => test_peer::response(
            request,
            crate::test_peer::opened(request, Some(std::env::temp_dir())),
        ),
        "session.send" => {
            let mut frames = vec![
                test_peer::response(request, crate::test_peer::message("accepted-input", None)),
                test_peer::notification(
                    request.session_id(),
                    "accepted-user",
                    None,
                    "user.message",
                    crate::test_peer::message("accepted-input", Some("0")),
                ),
            ];
            frames.extend([
                test_peer::notification(
                    request.session_id(),
                    "native-start",
                    Some("accepted-user"),
                    "assistant.turn_start",
                    crate::test_peer::turn("0"),
                ),
                test_peer::notification(
                    request.session_id(),
                    "native-answer",
                    Some("native-start"),
                    "assistant.message",
                    test_peer::answer("answer", "Native answer"),
                ),
                test_peer::notification(
                    request.session_id(),
                    "native-end",
                    Some("native-answer"),
                    "assistant.turn_end",
                    crate::test_peer::turn("0"),
                ),
                test_peer::notification(
                    request.session_id(),
                    "native-idle",
                    Some("native-end"),
                    "session.idle",
                    test_peer::Empty {},
                ),
            ]);
            return frames;
        }
        "session.plan.readSqlTodosWithDependencies" => {
            #[derive(serde::Serialize)]
            #[serde(rename_all = "camelCase")]
            struct Todos {
                rows: [(); 0],
                dependencies: [(); 0],
            }
            test_peer::response(
                request,
                Todos {
                    rows: [],
                    dependencies: [],
                },
            )
        }
        "session.eventLog.tail" => {
            #[derive(serde::Serialize)]
            #[serde(rename_all = "camelCase")]
            struct Tail<'a> {
                cursor: &'a str,
            }
            test_peer::response(
                request,
                Tail {
                    cursor: "before-input",
                },
            )
        }
        "session.eventLog.read" => test_peer::response(
            request,
            github_copilot_sdk::rpc::EventsReadResult {
                cursor: "anchor".into(),
                cursor_status: github_copilot_sdk::rpc::EventsCursorStatus::Ok,
                has_more: false,
                events: Vec::new(),
            },
        ),
        "session.skills.reload" | "session.name.set" => {
            test_peer::response(request, test_peer::Empty {})
        }
        "session.options.update" | "session.detach" => {
            test_peer::response(request, crate::test_peer::success())
        }
        "session.delete" => test_peer::response(request, test_peer::Empty {}),
        "session.queue.setDrainPaused" => test_peer::response(request, test_peer::Empty {}),

        "session.tasks.refresh" => test_peer::response(request, test_peer::Empty {}),
        "session.model.switchTo" => {
            #[derive(serde::Serialize)]
            #[serde(rename_all = "camelCase")]
            struct Switched<'a> {
                status: &'a str,
                deferred: bool,
                model_id: &'a str,
            }
            #[derive(serde::Deserialize)]
            #[serde(rename_all = "camelCase")]
            struct Selection<'a> {
                model_id: &'a str,
            }
            test_peer::response(
                request,
                Switched {
                    status: "applied",
                    deferred: false,
                    model_id: request.params::<Selection>().model_id,
                },
            )
        }
        "session.tasks.list" => test_peer::response(
            request,
            github_copilot_sdk::rpc::SessionTasksListResult::default(),
        ),
        method => panic!("unexpected lifecycle fixture method: {method}"),
    };
    vec![result]
}
