//! Share the native peer and host inputs across ACP lifecycle and submission tests.

mod peer;

use crate::AcpProvider;
use async_trait::async_trait;
use forge_provider_api::submission::InputReceipt;
use forge_provider_api::{ProviderError, RecoveryToken, SubmissionId};
pub(crate) use peer::InMemoryPeer;
use serde_json::{Value, json};
use std::sync::{Arc, Mutex};

/// Track which delivery transitions reached the host journal.
#[derive(Default)]
pub(crate) struct ReceiptState {
    pub(crate) sending: bool,
    pub(crate) accepted: bool,
    pub(crate) rejected: bool,
    pub(crate) failed: bool,
}

/// Record one tracked input and signal its acceptance.
pub(crate) struct FixtureReceipt {
    pub(crate) id: SubmissionId,
    pub(crate) state: Mutex<ReceiptState>,
    /// Wakes a scenario that waits for the adapter to commit acceptance.
    pub(crate) acceptance_recorded: tokio::sync::Notify,
}

impl FixtureReceipt {
    /// Allocate an independent journal identity for one wire request.
    pub(crate) fn named(id: &str) -> Arc<Self> {
        Arc::new(Self {
            id: SubmissionId::try_from(id.to_owned()).unwrap(),
            state: Mutex::new(ReceiptState::default()),
            acceptance_recorded: Default::default(),
        })
    }
}

#[async_trait]
impl InputReceipt for FixtureReceipt {
    fn id(&self) -> &SubmissionId {
        &self.id
    }
    fn attempt_id(&self) -> Result<forge_provider_api::DeliveryAttemptId, ProviderError> {
        Ok(forge_provider_api::DeliveryAttemptId::new(format!(
            "attempt-{}",
            self.id.as_str()
        ))?)
    }
    async fn record_sending(
        self: Arc<Self>,
        _: Option<RecoveryToken>,
    ) -> Result<(), ProviderError> {
        self.state.lock().unwrap().sending = true;
        Ok(())
    }
    async fn record_accepted(
        self: Arc<Self>,
        _: Option<RecoveryToken>,
    ) -> Result<(), ProviderError> {
        self.state.lock().unwrap().accepted = true;
        self.acceptance_recorded.notify_one();
        Ok(())
    }
    async fn record_rejected(self: Arc<Self>, _: ProviderError) -> Result<(), ProviderError> {
        self.state.lock().unwrap().rejected = true;
        Ok(())
    }
    async fn record_failure(self: Arc<Self>, _: ProviderError) -> Result<(), ProviderError> {
        self.state.lock().unwrap().failed = true;
        Ok(())
    }
}

/// Create the scripted agent for a single connection.
pub(crate) fn wire_peer_handler(mode: String) -> peer::PeerHandler {
    let mut held_prompt: Option<Value> = None;
    let mut pending_cancellation = Vec::new();
    let mut cancelled = false;
    let mut prompt_count = 0;
    Box::new(move |request| {
        let method = request["method"].as_str().unwrap_or_default();
        let mut outgoing = Vec::new();
        let Some(request_id) = request.get("id").filter(|id| !id.is_null()).cloned() else {
            if method == "session/cancel" && mode == "cancel_multiple" {
                cancelled = true;
                outgoing.extend(
                    pending_cancellation.drain(..).map(
                        |prompt_id| json!({"id":prompt_id,"result":{"stopReason":"cancelled"}}),
                    ),
                );
            }
            if method == "session/cancel"
                && mode != "held_cancel"
                && let Some(prompt_id) = held_prompt.take()
            {
                outgoing.push(json!({"id":prompt_id,"result":{"stopReason":"cancelled"}}));
            }
            return outgoing;
        };
        let mut result = json!({});
        if method == "fixture/release"
            && let Some(prompt_id) = held_prompt.take()
        {
            // Antigravity reports the whole turn's token counts on the reply that ends it.
            let result = if mode == "steering_split" {
                json!({"stopReason":"end_turn","usage":{
                    "inputTokens":16290,"outputTokens":3756,"cachedReadTokens":12485,
                    "cachedWriteTokens":0,"thoughtTokens":2467,"totalTokens":32531}})
            } else {
                json!({"stopReason":"end_turn"})
            };
            outgoing.push(json!({"id":prompt_id,"result":result}));
        }
        if method == "initialize" {
            let mut capabilities = json!({"loadSession":true,"sessionCapabilities":{"resume":{},"close":{}},"mcpCapabilities":{"http":true}});
            if mode == "title" {
                capabilities["sessionCapabilities"]["title"] = json!({});
            }
            if mode == "native_instructions" {
                capabilities["_meta"] = json!({"antigravity":{"systemPrompt":{"append":true}}});
            }
            result = json!({
                "protocolVersion":1,
                "agentInfo":{"version":"99.0.0"},
                "agentCapabilities":capabilities,
            });
        }
        if (method == "initialize" && mode == "initialize_auth_required")
            || (matches!(method, "session/new" | "session/resume" | "session/load")
                && mode == "auth_required")
        {
            outgoing.push(json!({
                "id":request_id,
                "error":{"code":-32000,"message":"Authentication required with fixture detail",
                    "data":{"token":"fixture-private"}},
            }));
            return outgoing;
        }
        if method == "session/set_model" && mode == "model_rejected" {
            return vec![json!({
                "id":request_id,
                "error":{"code":-32602,"message":"No quota for other",
                    "data":{"token":"fixture-private"}},
            })];
        }
        if method == "session/resume" && mode == "missing_history" {
            let history = request["params"]["sessionId"].as_str().unwrap();
            outgoing.push(json!({
                "id":request_id,
                "error":{
                    "code":-32603,
                    "message":format!("Failed to read session {history}; retry, or load it with session/load"),
                },
            }));
            return outgoing;
        }
        if method == "session/close" {
            match mode.as_str() {
                "close_rejected" => {
                    return vec![json!({
                        "id":request_id,
                        "error":{"code":-32603,"message":"native close failed"},
                    })];
                }
                "close_unanswered" => return outgoing,
                _ => {}
            }
        }
        if method == "session/new" || method == "session/resume" || method == "session/load" {
            let effort = json!({
                "id":"effort","currentValue":"medium",
                "options":[{"value":"low"},{"value":"medium"},{"value":"high"}],
            });
            result = json!({
                "sessionId":"fixture",
                "models":{
                    "currentModelId":"default-model",
                    "availableModels":[
                        {"modelId":"default-model"},
                        {"modelId":"other","name":"Other 1.0"},
                    ],
                },
                "configOptions":[effort],
            });
        }
        if method == "session/set_title" {
            result = json!({"title":request["params"]["title"]});
        }
        if method == "session/prompt" {
            if mode == "cancel_multiple" && !cancelled {
                pending_cancellation.push(request_id);
                return outgoing;
            }
            if mode == "steering_split" {
                if let Some(previous) = held_prompt.replace(request_id) {
                    outgoing.push(json!({"id":previous,"result":{"stopReason":"end_turn"}}));
                }
                return outgoing;
            }
            if mode == "steer_ends_first" {
                prompt_count += 1;
                if prompt_count == 1 {
                    held_prompt = Some(request_id);
                } else {
                    outgoing.push(json!({"id":request_id,"result":{"stopReason":"cancelled"}}));
                }
                return outgoing;
            }
            if matches!(mode.as_str(), "steer_echo" | "cancelled_steer_echo") {
                let original_chunk = |text: &str| {
                    json!({"method":"session/update","params":{
                        "sessionId":"fixture",
                        "update":{"sessionUpdate":"agent_message_chunk","messageId":"original",
                            "content":{"type":"text","text":text}},
                    }})
                };
                if let Some(primary) = held_prompt.take() {
                    let reason = if mode == "steer_echo" {
                        "end_turn"
                    } else {
                        "cancelled"
                    };
                    outgoing.push(json!({"id":request_id,"result":{"stopReason":reason}}));
                    outgoing.push(original_chunk(" answer"));
                    outgoing.push(json!({"id":primary,"result":{"stopReason":"end_turn"}}));
                } else {
                    outgoing.push(original_chunk("Original"));
                    held_prompt = Some(request_id);
                }
                return outgoing;
            }
            if mode == "attachment_steer" {
                if let Some(primary) = held_prompt.take() {
                    outgoing.push(json!({"id":primary,"result":{"stopReason":"end_turn"}}));
                } else {
                    outgoing.push(json!({"method":"session/update","params":{
                        "sessionId":"fixture",
                        "update":{
                            "sessionUpdate":"agent_message_chunk",
                            "content":{"type":"text","text":"answer"},
                        },
                    }}));
                    held_prompt = Some(request_id);
                    return outgoing;
                }
            }
            if mode == "held" || mode == "held_cancel" {
                outgoing.push(json!({"method":"session/update","params":{
                    "sessionId":"fixture",
                    "update":{
                        "sessionUpdate":"agent_message_chunk",
                        "content":{"type":"text","text":"answer"},
                    },
                }}));
            }
            if matches!(mode.as_str(), "held" | "held_cancel" | "held_no_start") {
                held_prompt = Some(request_id);
                return outgoing;
            }
            if matches!(mode.as_str(), "remote_error" | "unknown_error") {
                let code = if mode == "unknown_error" {
                    -32123
                } else {
                    -32603
                };
                outgoing.push(json!({
                    "id":request_id,
                    "error":{"code":code,"message":"Native prompt error λ\nsecond line",
                        "data":{"token":"fixture-private"}},
                }));
                return outgoing;
            }
            let stop_reason = if mode == "cancelled" {
                "cancelled"
            } else {
                "end_turn"
            };
            result = json!({"stopReason":stop_reason});
        }
        outgoing.push(json!({"id":request_id,"result":result}));
        outgoing
    })
}

/// Maintain a temporary runtime and the agent serving its sessions.
pub(crate) struct WireFixture {
    pub(crate) peer: InMemoryPeer,
    pub(crate) directory: tempfile::TempDir,
}

impl WireFixture {
    /// Prepare the agent before opening a session or attempting discovery.
    pub(crate) fn new(mode: &str) -> Self {
        let directory = tempfile::tempdir().unwrap();
        let mode = mode.to_owned();
        let peer = InMemoryPeer::register(
            directory.path(),
            Box::new(move || wire_peer_handler(mode.clone())),
        );
        Self { peer, directory }
    }

    /// Create a provider that opens a new connection to this agent for each launch.
    pub(crate) fn provider(&self) -> AcpProvider {
        AcpProvider::from_connector(
            vec![self.peer.program()],
            self.directory.path().join("runtime"),
            self.peer.connector(),
        )
        .unwrap()
    }
}

/// Discard trace entries while the fixture records requests on the wire.
pub(crate) struct IgnoreTrace;

impl forge_provider_api::trace::ProviderTrace for IgnoreTrace {
    fn record(&self, _: forge_provider_api::trace::ProviderTraceRecord) {}
}

/// Open a production ACP binding against the deterministic native-wire peer.
pub(crate) async fn provider_fixture(
    mode: &str,
    system_instructions: &str,
) -> (WireFixture, AcpProvider, forge_provider_api::OpenedSession) {
    use forge_provider_api::provider::Provider;
    let fixture = WireFixture::new(mode);
    let provider = fixture.provider();
    let opened = provider
        .thread_open(
            operation_context(),
            forge_provider_api::SessionRequest {
                thread_id: (forge_provider_api::testing::root_thread("fixture-owner")).clone(),
                mode: forge_provider_api::SessionMode::Interactive,
                workspace: fixture.directory.path().to_string_lossy().into_owned(),
                history: forge_provider_api::SessionHistory::Durable { resume: None },
                configuration: forge_provider_api::SessionConfiguration {
                    model: Default::default(),
                    access: forge_provider_api::access::AccessPolicy {
                        sandbox: false,
                        ..Default::default()
                    },
                    approval: forge_provider_api::approval::ApprovalMode::Ask,
                    resources: Default::default(),
                },
                resource_lease: None,
                tools: Vec::new(),
                tool_endpoint: None,
                system_instructions: system_instructions.to_owned(),
                trace: Arc::new(IgnoreTrace),
            },
        )
        .await
        .unwrap();
    (fixture, provider, opened)
}

/// Create a fresh bounded host operation whose dropped cancellation source stays inert.
pub(crate) fn operation_context() -> forge_provider_api::OperationContext {
    let (_, cancellation) = forge_provider_api::OperationCancellation::channel();
    forge_provider_api::OperationContext::new(
        forge_provider_api::OperationId::new(uuid::Uuid::new_v4().to_string()).unwrap(),
        std::time::Duration::from_secs(10),
        cancellation,
    )
    .unwrap()
}
