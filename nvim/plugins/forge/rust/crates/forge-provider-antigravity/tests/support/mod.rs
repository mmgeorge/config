//! Share the native peer and host inputs across ACP lifecycle and submission tests.

pub(crate) mod peer;

use crate::AcpProvider;
use async_trait::async_trait;
use forge_provider_api::submission::InputReceipt;
use forge_provider_api::{ProviderError, RecoveryToken, SubmissionId};
pub(crate) use peer::InMemoryPeer;
use peer::RequestId;
use peer::{Empty, Message, failure, reply};
use serde::Serialize;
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

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct Terminal<'a> {
    stop_reason: &'a str,
    #[serde(skip_serializing_if = "Option::is_none")]
    usage: Option<Usage>,
}

/// Send the native completion of a prompt.
fn terminal(id: &RequestId, stop_reason: &str) -> Message {
    reply(
        id,
        Terminal {
            stop_reason,
            usage: None,
        },
    )
}

/// Send a single piece of the current model response.
fn chunk(message_id: Option<&str>, text: &str) -> Message {
    #[derive(Serialize)]
    #[serde(rename_all = "camelCase")]
    struct Update<'a> {
        session_id: &'static str,
        update: Chunk<'a>,
    }
    #[derive(Serialize)]
    #[serde(rename_all = "camelCase")]
    struct Chunk<'a> {
        session_update: &'static str,
        #[serde(skip_serializing_if = "Option::is_none")]
        message_id: Option<&'a str>,
        content: agent_client_protocol::v1::schema::ContentBlock,
    }
    peer::call(
        None,
        "session/update",
        Update {
            session_id: "fixture",
            update: Chunk {
                session_update: "agent_message_chunk",
                message_id,
                content: text.into(),
            },
        },
    )
}

fn child_metadata() -> Message {
    use agent_client_protocol::v1::schema::{SessionNotification, SessionUpdate, SubagentUpdate};

    let update = SubagentUpdate::new("orchard")
        .title("Orchard survey")
        .description("Count flowering trees");
    peer::call(
        None,
        "session/update",
        SessionNotification::new("fixture", SessionUpdate::SubagentUpdate(update)),
    )
}

fn rewind() -> Message {
    #[derive(Serialize)]
    #[serde(rename_all = "camelCase")]
    struct Rewound {
        session_update: &'static str,
        cursor_id: &'static str,
    }

    #[derive(Serialize)]
    #[serde(rename_all = "camelCase")]
    struct Update {
        session_id: &'static str,
        update: Rewound,
    }

    peer::call(None, "session/update", Update {
        session_id: "fixture",
        update: Rewound { session_update: "session_rewound", cursor_id: "orchard-cursor" },
    })
}

fn elicitation() -> Message {
    use agent_client_protocol::v1::schema::{
        CreateElicitationRequest, ElicitationFormMode, ElicitationSchema, ElicitationSessionScope,
    };

    let request = CreateElicitationRequest::new(
        ElicitationFormMode::new(
            ElicitationSessionScope::new("fixture"),
            ElicitationSchema::new().string("cultivar", true),
        ),
        "Which cultivar should the orchard grow?",
    );
    peer::call(Some("orchard-form"), "elicitation/create", request)
}

/// Advertise only the features negotiated for the current scenario.
pub(crate) fn handshake(mode: &str) -> impl Serialize {
    #[derive(Serialize)]
    #[serde(rename_all = "camelCase")]
    struct Handshake {
        protocol_version: u8,
        agent_info: AgentInfo,
        agent_capabilities: Capabilities,
    }

    #[derive(Serialize)]
    struct AgentInfo {
        version: &'static str,
    }

    #[derive(Serialize)]
    #[serde(rename_all = "camelCase")]
    struct Capabilities {
        session_capabilities: Sessions,
        mcp_capabilities: Mcp,
        #[serde(rename = "_meta", skip_serializing_if = "Option::is_none")]
        meta: Option<peer::Metadata<bool>>,
    }

    #[derive(Serialize)]
    struct Sessions {
        resume: Empty,
        close: Empty,
        #[serde(skip_serializing_if = "Option::is_none")]
        fork: Option<Empty>,
        #[serde(skip_serializing_if = "Option::is_none")]
        subagents: Option<Empty>,
        #[serde(skip_serializing_if = "Option::is_none")]
        title: Option<Empty>,
    }

    #[derive(Serialize)]
    struct Mcp {
        http: bool,
    }

    Handshake {
        protocol_version: 1,
        agent_info: AgentInfo { version: "99.0.0" },
        agent_capabilities: Capabilities {
            session_capabilities: Sessions {
                resume: Empty {},
                close: Empty {},
                fork: (mode == "live_fork").then_some(Empty {}),
                subagents: (mode == "children").then_some(Empty {}),
                title: (mode == "title").then_some(Empty {}),
            },
            mcp_capabilities: Mcp { http: true },
            meta: (mode == "native_instructions").then_some(peer::Metadata {
                antigravity: peer::Agent {
                    system_prompt: peer::Instructions { append: true },
                },
            }),
        },
    }
}

/// Open the native session with a choice of effort levels and models.
fn opened_session(session_id: &str) -> impl Serialize {
    #[derive(Serialize)]
    #[serde(rename_all = "camelCase")]
    struct Session {
        session_id: String,
        models: Models,
        config_options: [Control; 1],
    }

    #[derive(Serialize)]
    #[serde(rename_all = "camelCase")]
    struct Models {
        current_model_id: &'static str,
        available_models: [Model; 2],
    }

    #[derive(Serialize)]
    #[serde(rename_all = "camelCase")]
    struct Model {
        model_id: &'static str,
        name: Option<&'static str>,
    }

    #[derive(Serialize)]
    #[serde(rename_all = "camelCase")]
    struct Control {
        id: &'static str,
        current_value: &'static str,
        options: [Choice; 3],
    }

    #[derive(Serialize)]
    struct Choice {
        value: &'static str,
    }

    Session {
        session_id: session_id.to_owned(),
        models: Models {
            current_model_id: "default-model",
            available_models: [
                Model {
                    model_id: "default-model",
                    name: None,
                },
                Model {
                    model_id: "other",
                    name: Some("Other 1.0"),
                },
            ],
        },
        config_options: [Control {
            id: "effort",
            current_value: "medium",
            options: ["low", "medium", "high"].map(|value| Choice { value }),
        }],
    }
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct Usage {
    input_tokens: u64,
    output_tokens: u64,
    cached_read_tokens: u64,
    cached_write_tokens: u64,
    thought_tokens: u64,
    total_tokens: u64,
}

/// Create the scripted agent for a single connection.
pub(crate) fn wire_peer_handler(mode: String) -> peer::PeerHandler {
    let mut held_prompt: Option<RequestId> = None;
    let mut pending_cancellation = Vec::new();
    let mut cancelled = false;
    let mut prompt_count = 0;
    Box::new(move |request| {
        let method = request.method.as_str();
        let mut outgoing = Vec::new();
        if request.id == RequestId::Notification {
            if method == "session/cancel" && mode == "cancel_multiple" {
                cancelled = true;
                outgoing.extend(
                    pending_cancellation
                        .drain(..)
                        .map(|id| terminal(&id, "cancelled")),
                );
            }
            if method == "session/cancel"
                && mode != "held_cancel"
                && let Some(id) = held_prompt.take()
            {
                outgoing.push(terminal(&id, "cancelled"));
            }
            return outgoing;
        }
        let id = &request.id;
        if mode == "elicitation" && *id == RequestId::Text("orchard-form".into()) {
            if let Some(prompt_id) = held_prompt.take() {
                outgoing.push(chunk(None, "Orchard survey continued."));
                outgoing.push(terminal(&prompt_id, "end_turn"));
            }
            return outgoing;
        }
        if (method == "initialize" && mode == "initialize_auth_required")
            || (matches!(method, "session/new" | "session/resume" | "session/load")
                && mode == "auth_required")
        {
            return vec![failure(
                id,
                -32000,
                "Authentication required with fixture detail",
                true,
            )];
        }
        let result = match method {
            "fixture/release" => {
                if let Some(prompt_id) = held_prompt.take() {
                    let usage = (mode == "steering_split").then_some(Usage {
                        input_tokens: 16290,
                        output_tokens: 3756,
                        cached_read_tokens: 12485,
                        cached_write_tokens: 0,
                        thought_tokens: 2467,
                        total_tokens: 32531,
                    });
                    outgoing.push(reply(
                        &prompt_id,
                        Terminal {
                            stop_reason: "end_turn",
                            usage,
                        },
                    ));
                }
                reply(id, Empty {})
            }
            "initialize" => reply(id, handshake(&mode)),
            "session/set_model" if mode == "model_rejected" => {
                failure(id, -32602, "No quota for other", true)
            }
            "session/resume" if mode == "missing_history" => {
                let history = &request.params.session_id;
                failure(
                    id,
                    -32603,
                    format!(
                        "Failed to read session {history}; retry, or load it with session/load"
                    ),
                    false,
                )
            }
            "session/close" if mode == "close_rejected" => {
                failure(id, -32603, "native close failed", false)
            }
            "session/close" if mode == "close_unanswered" => return outgoing,
            "session/new" => reply(id, opened_session("fixture")),
            "session/fork" if mode == "live_fork" => {
                assert!(held_prompt.is_some(), "the source prompt must still be running");
                reply(
                    id,
                    agent_client_protocol::v1::schema::ForkSessionResponse::new("orchard-copy"),
                )
            }
            "session/resume" | "session/load" => {
                reply(id, opened_session(&request.params.session_id))
            }
            "session/set_title" => {
                #[derive(Serialize)]
                struct Title<'a> {
                    title: &'a str,
                }
                reply(
                    id,
                    Title {
                        title: &request.params.title,
                    },
                )
            }
            "session/prompt" => match mode.as_str() {
                "elicitation" => {
                    held_prompt = Some(id.clone());
                    outgoing.push(elicitation());
                    return outgoing;
                }
                "children" => {
                    outgoing.push(child_metadata());
                    terminal(id, "end_turn")
                }
                "rewind" => {
                    outgoing.push(rewind());
                    terminal(id, "end_turn")
                }
                "invalid_accounting" => reply(
                    id,
                    Terminal {
                        stop_reason: "end_turn",
                        usage: Some(Usage {
                            input_tokens: 9,
                            output_tokens: 2,
                            cached_read_tokens: 0,
                            cached_write_tokens: 0,
                            thought_tokens: 4,
                            total_tokens: 11,
                        }),
                    },
                ),
                "cancel_multiple" if !cancelled => {
                    pending_cancellation.push(id.clone());
                    return outgoing;
                }
                "steering_split" => {
                    if let Some(previous) = held_prompt.replace(id.clone()) {
                        outgoing.push(terminal(&previous, "end_turn"));
                    }
                    return outgoing;
                }
                "steer_ends_first" => {
                    prompt_count += 1;
                    if prompt_count == 1 {
                        held_prompt = Some(id.clone());
                        return outgoing;
                    }
                    terminal(id, "cancelled")
                }
                "steer_echo" | "cancelled_steer_echo" => {
                    if let Some(primary) = held_prompt.take() {
                        let reason = if mode == "steer_echo" {
                            "end_turn"
                        } else {
                            "cancelled"
                        };
                        outgoing.push(terminal(id, reason));
                        outgoing.push(chunk(Some("original"), " answer"));
                        outgoing.push(terminal(&primary, "end_turn"));
                    } else {
                        outgoing.push(chunk(Some("original"), "Original"));
                        held_prompt = Some(id.clone());
                    }
                    return outgoing;
                }
                "attachment_steer" => {
                    if let Some(primary) = held_prompt.take() {
                        outgoing.push(terminal(&primary, "end_turn"));
                    } else {
                        outgoing.push(chunk(None, "answer"));
                        held_prompt = Some(id.clone());
                        return outgoing;
                    }
                    terminal(id, "end_turn")
                }
                "held" | "held_cancel" | "held_no_start" | "live_fork" => {
                    if mode != "held_no_start" {
                        outgoing.push(chunk(None, "answer"));
                    }
                    held_prompt = Some(id.clone());
                    return outgoing;
                }
                "remote_error" | "unknown_error" => {
                    let code = if mode == "unknown_error" {
                        -32123
                    } else {
                        -32603
                    };
                    failure(id, code, "Native prompt error λ\nsecond line", true)
                }
                "unknown_stop" => terminal(id, "new_stop_reason"),
                "degraded_observations" => {
                    outgoing.push(peer::call(None, "session/update", serde_json::json!({
                        "sessionId": "fixture",
                        "update": { "sessionUpdate": "subagent_update", "title": "Count pear trees" }
                    })));
                    terminal(id, "new_stop_reason")
                }
                "cancelled" => terminal(id, "cancelled"),
                _ => terminal(id, "end_turn"),
            },
            _ => reply(id, Empty {}),
        };
        outgoing.push(result);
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
                        resources: forge_provider_api::session::ResourceOverrides {
                            native_agents: mode == "children",
                            ..Default::default()
                        },
                },
                resource_lease: None,
                tools: Vec::new(),
                tool_endpoint: None,
                system_instructions: system_instructions.to_owned(),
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
