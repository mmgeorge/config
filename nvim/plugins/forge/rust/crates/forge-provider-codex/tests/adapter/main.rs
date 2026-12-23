//! Exercise the Codex adapter against a local app-server peer.
mod callbacks;
mod configuration;
mod history;
mod peer;
mod turns;

use peer::{ACK, Envelope, Reply, admitted, completed, empty_page, error, opened};
use serde::Serialize;

use async_trait::async_trait;
use forge_provider_api::{
    HostEffectFailure,
    access::AccessPolicy,
    approval::ApprovalMode,
    control::{ProviderTools, ToolCall},
    permissions::{PermissionRequest, PermissionResponse, ProviderPermissions},
    session::InvocationConfiguration,
    submission::InputReceipt,
    turn_control::{HostTurnStatus, TurnControl},
};
use forge_provider_api::{
    OperationContext, ProviderError, ProviderFailureKind, ProviderOperation,
    events::ProviderEventStream,
    input::PromptInput,
    provider::Provider,
    session::{
        BindingId, ModelSelection, PromptRequest, SessionBinding, SessionRequest,
        SteeringAcceptance, SteeringRequest,
    },
};
use forge_provider_api::{ProviderEvent, turn::TurnOutcome};
use forge_provider_runtime::error::failure;
use futures_util::{SinkExt, StreamExt};
use peer::Frame;
use std::sync::Arc;
use tokio::net::TcpListener;
use tokio_tungstenite::tungstenite::Message;
type Socket = tokio_tungstenite::WebSocketStream<tokio::net::TcpStream>;

struct Session {
    binding: SessionBinding,
    workspace: String,
    configuration: forge_provider_api::SessionConfiguration,
    _directory: tempfile::TempDir,
    listener: TcpListener,
}

/// Open a conversation through the adapter's ordinary handshake and resource setup.
async fn open_durable() -> (impl Provider + Clone, Session, ProviderEventStream, Socket) {
    open(forge_provider_api::SessionHistory::Durable { resume: None }).await
}

async fn no_background_terminals(socket: &mut Socket) {
    answer_native_request(socket, "thread/backgroundTerminals/list", empty_page()).await;
}

async fn open(
    history: forge_provider_api::SessionHistory,
) -> (impl Provider + Clone, Session, ProviderEventStream, Socket) {
    let (provider, result, socket, directory, listener) =
        open_version(history, Some("codex/0.167.0"), true, false).await;
    let opened = result.unwrap();
    let session = Session {
        binding: opened.binding,
        workspace: directory.path().to_string_lossy().into_owned(),
        configuration: configuration(),
        _directory: directory,
        listener,
    };
    (provider, session, opened.events, socket)
}

/// Reply to startup through the first terminal snapshot, or stop at version rejection.
async fn open_version(
    history: forge_provider_api::SessionHistory,
    version: Option<&str>,
    accepted: bool,
    native_agents: bool,
) -> (
    impl Provider + Clone,
    Result<forge_provider_api::OpenedSession, ProviderError>,
    Socket,
    tempfile::TempDir,
    TcpListener,
) {
    let directory = tempfile::tempdir().unwrap();
    let listener = TcpListener::bind("127.0.0.1:0").await.unwrap();
    let port = listener.local_addr().unwrap().port().try_into().unwrap();
    let provider = forge_provider_codex::local_app_server(port, Default::default());
    let isolated = matches!(history, forge_provider_api::SessionHistory::Temporary);
    let mut settings = configuration();
    settings.resources.native_agents = native_agents;
    let mut resources = peer::native_settings();
    let path = directory.path().join(".codex/agents/port-surveyor.toml");
    let original = "name = 'port-surveyor'\ndeveloper_instructions = 'Survey docks.'\nsandbox_mode = 'read-only'\nmodel = 'tide'\nmodel_reasoning_effort = 'high'\nservice_tier = 'fast'\n";
    if native_agents && let Reply::Result(settings_reply) = &mut resources {
        std::fs::create_dir_all(path.parent().unwrap()).unwrap();
        std::fs::write(&path, original).unwrap();
        settings_reply.config.agents.insert(
            "port-surveyor".into(),
            peer::Role {
                config_file: path.clone(),
            },
        );
        settings.resources.agent_overrides.insert(
            "port-surveyor".into(),
            forge_provider_api::AgentOverride {
                source: Some(path.clone()),
                model: Some("native-model".into()),
                effort: Some("low".into()),
                enabled: None,
            },
        );
    }
    let method = if history.resume_id().is_some() {
        "thread/resume"
    } else {
        "thread/start"
    };
    let request = SessionRequest {
        thread_id: forge_provider_api::testing::root_thread("continuation-test"),
        mode: forge_provider_api::SessionMode::Interactive,
        workspace: directory.path().to_string_lossy().into_owned(),
        history,
        configuration: settings,
        resource_lease: None,
        tools: Vec::new(),
        tool_endpoint: None,
        system_instructions: String::new(),
    };
    let peer = async {
        let (stream, _) = listener.accept().await.unwrap();
        stream.set_nodelay(true).unwrap();
        let mut socket = tokio_tungstenite::accept_async(stream).await.unwrap();
        answer_native_request(
            &mut socket,
            "initialize",
            Reply::Result(peer::Initialize {
                user_agent: version,
            }),
        )
        .await;
        if accepted {
            assert_eq!(receive(&mut socket).await.method, "initialized");
            answer_native_request(&mut socket, "config/read", resources).await;
            if isolated {
                let skills = peer::WorkspaceSkills {
                    skills: vec![peer::SkillChoice {
                        name: "forecast".into(),
                        enabled: true,
                    }],
                };
                answer_native_request(
                    &mut socket,
                    "skills/list",
                    Reply::Result(peer::Page { data: vec![skills] }),
                )
                .await;
            }
            answer_native_request(&mut socket, "model/list", peer::models()).await;
            let start = answer_native_request(&mut socket, method, opened(peer::THREAD)).await;
            let config = start.parameters::<peer::ThreadSettings>().config;
            assert_eq!(config.dynamic_tools, native_agents.then_some(true));
            assert_eq!(
                config.disable_native_tools,
                (!native_agents).then_some(true)
            );
            if native_agents {
                let copy = &config.agents["port-surveyor"].config_file;
                assert_ne!(copy, &path);
                let text = std::fs::read_to_string(copy).unwrap();
                let role: toml::Table = toml::from_str(&text).unwrap();
                assert_eq!(role["model"].as_str(), Some("native-model"));
                assert_eq!(role["model_reasoning_effort"].as_str(), Some("low"));
                assert_eq!(role["service_tier"].as_str(), Some("fast"));
                assert_eq!(
                    role["developer_instructions"].as_str(),
                    Some("Survey docks.")
                );
                assert_eq!(role["sandbox_mode"].as_str(), Some("read-only"));
                assert_eq!(std::fs::read_to_string(&path).unwrap(), original);
            }
            if isolated {
                let servers = config.mcp_servers.unwrap();
                assert_eq!(servers.len(), 3);
                assert!(servers.values().all(|server| !server.enabled));
                assert!(!config.plugins.unwrap()["calendar"].enabled);
                let skills = config.skills.unwrap();
                assert!(!skills.bundled.unwrap().enabled);
                assert_eq!(skills.config[0].name, "maps");
                assert!(!skills.config[0].enabled);
                assert_eq!(skills.config[1].name, "forecast");
                assert!(!skills.config[1].enabled);
            } else {
                assert!(config.mcp_servers.is_none());
                assert!(config.plugins.is_none());
                assert!(config.skills.is_none());
            }
            no_background_terminals(&mut socket).await;
        }
        socket
    };
    let (result, socket) = tokio::join!(provider.thread_open(context(), request), peer);
    (provider, result, socket, directory, listener)
}

#[tokio::test]
async fn closing_a_binding_preserves_the_sibling_app_server_connection() {
    sibling_survives_binding_close(CloseRoute::Requested).await;
}

#[tokio::test]
async fn closing_a_disconnected_binding_verifies_release_before_the_sibling_continues() {
    sibling_survives_binding_close(CloseRoute::SocketLost).await;
}

enum CloseRoute {
    Requested,
    SocketLost,
}

async fn sibling_survives_binding_close(route: CloseRoute) {
    #[derive(Serialize)]
    struct Subscription {
        status: &'static str,
    }

    #[derive(serde::Deserialize)]
    #[serde(rename_all = "camelCase")]
    struct ReleasedThread {
        thread_id: String,
    }

    let (provider, stopped, mut stopped_events, stopped_socket) = open_durable().await;
    let sibling_peer = async {
        let (stream, _) = stopped.listener.accept().await.unwrap();
        stream.set_nodelay(true).unwrap();
        let mut socket = tokio_tungstenite::accept_async(stream).await.unwrap();
        answer_native_request(
            &mut socket,
            "initialize",
            Reply::Result(peer::Initialize {
                user_agent: Some("codex/0.167.0"),
            }),
        )
        .await;
        assert_eq!(receive(&mut socket).await.method, "initialized");
        answer_native_request(&mut socket, "config/read", peer::native_settings()).await;
        // The first connection already populated the provider's model cache.
        answer_native_request(&mut socket, "thread/start", opened("sibling-thread")).await;
        no_background_terminals(&mut socket).await;
        socket
    };
    let sibling_request = SessionRequest {
        thread_id: forge_provider_api::testing::root_thread("codex-sibling"),
        mode: forge_provider_api::SessionMode::Interactive,
        workspace: stopped.workspace.clone(),
        history: forge_provider_api::SessionHistory::Durable { resume: None },
        configuration: stopped.configuration.clone(),
        resource_lease: None,
        tools: Vec::new(),
        tool_endpoint: None,
        system_instructions: String::new(),
    };
    let (sibling, mut sibling_socket) = tokio::join!(
        provider.thread_open(context(), sibling_request),
        sibling_peer
    );
    let sibling = sibling.unwrap();

    let close = provider.thread_close(context(), &stopped.binding.id);
    let _control = match route {
        CloseRoute::Requested => {
            close.await.unwrap();
            None
        }
        CloseRoute::SocketLost => {
            drop(stopped_socket);
            loop {
                let event = stopped_events.recv().await.unwrap().unwrap().event;
                if matches!(
                    event,
                    ProviderEvent::Provider {
                        event: forge_provider_api::ProviderConnectionEvent::Unavailable(_),
                    }
                ) {
                    break;
                }
            }
            let control = async {
                let (stream, _) = stopped.listener.accept().await.unwrap();
                let mut socket = tokio_tungstenite::accept_async(stream).await.unwrap();
                answer_native_request(
                    &mut socket,
                    "initialize",
                    Reply::Result(peer::Initialize {
                        user_agent: Some("codex/0.167.0"),
                    }),
                )
                .await;
                assert_eq!(receive(&mut socket).await.method, "initialized");
                let unsubscribe = answer_native_request(
                    &mut socket,
                    "thread/unsubscribe",
                    Reply::Result(Subscription {
                        status: "notLoaded",
                    }),
                )
                .await;
                let thread = unsubscribe.parameters::<ReleasedThread>();
                assert_eq!(thread.thread_id, peer::THREAD);
                answer_native_request(&mut socket, "thread/loaded/list", empty_page()).await;
                socket
            };
            let (closed, socket) = tokio::join!(close, control);
            closed.unwrap();
            Some(socket)
        }
    };
    let mut events = sibling.events;
    let sibling = Session {
        binding: sibling.binding,
        workspace: stopped.workspace,
        configuration: stopped.configuration,
        _directory: stopped._directory,
        listener: stopped.listener,
    };
    let peer = async {
        if matches!(route, CloseRoute::SocketLost) {
            answer_native_request(&mut sibling_socket, "model/list", peer::models()).await;
        }
        answer_native_request(&mut sibling_socket, "thread/inject_items", ACK).await;
        answer_native_request(&mut sibling_socket, "turn/start", admitted("survey")).await;
    };
    let (accepted, ()) = tokio::join!(
        provider.turn_start(context(), &sibling.binding.id, request(&sibling)),
        peer
    );
    accepted.unwrap();

    // The other socket's turn can reuse the same request-local identity.
    send(&mut sibling_socket, completed("survey", "failed")).await;
    let mut own_completion = completed("survey", "completed");
    own_completion.params.thread_id = "sibling-thread";
    send(&mut sibling_socket, own_completion).await;
    assert!(matches!(
        completion(&mut events).await.outcome(),
        TurnOutcome::Completed { .. }
    ));
    provider.shutdown(context()).await.unwrap();
}

/// Choose the default model with interactive permission requests.
fn configuration() -> forge_provider_api::SessionConfiguration {
    forge_provider_api::SessionConfiguration {
        model: ModelSelection::default(),
        access: AccessPolicy::default(),
        approval: ApprovalMode::Ask,
        resources: Default::default(),
    }
}

/// Validate each new connection using only the minimum CLI version, including newer releases.
#[tokio::test]
async fn initialization_accepts_newer_versions_and_reports_invalid_versions() {
    for (reported, accepted) in [
        (Some("codex/0.163.0"), false),
        (Some("codex/0.164.0"), true),
        (Some("codex/0.167.0"), true),
        (Some("codex/99.0.0"), true),
        (None, false),
        (Some("codex/invalid"), false),
    ] {
        let (provider, result, _socket, _directory, _listener) = open_version(
            forge_provider_api::SessionHistory::Temporary,
            reported,
            accepted,
            false,
        )
        .await;
        if accepted {
            assert!(
                result
                    .unwrap()
                    .capabilities
                    .supports(forge_provider_api::capability::CapabilityId::IsolatedGeneration)
            );
        } else {
            assert!(matches!(result, Err(ProviderError::RuntimeVersion(_))));
        }
        provider.shutdown(context()).await.unwrap();
        provider.shutdown(context()).await.unwrap();
    }
}

/// Simulate a runtime that predates developer item injection.
async fn reject_context(provider: &impl Provider, session: &Session, socket: &mut Socket) {
    reject_start(provider, session, socket, request(session), true).await;
}

/// Reject before admission so a later turn can reuse the idle binding.
async fn reject_start(
    provider: &impl Provider,
    session: &Session,
    socket: &mut Socket,
    input: PromptRequest,
    first: bool,
) -> peer::StartTurn {
    let peer = async {
        if first {
            answer_unsupported(socket).await;
        }
        answer_native_request(socket, "turn/start", error(-32602, Some("test reply"))).await
    };
    let (result, frame) = tokio::join!(
        provider.turn_start(context(), &session.binding.id, input),
        peer
    );
    assert!(
        matches!(result, Err(ProviderError::InputNotConsumed(Some(_)))),
        "{result:?}"
    );
    frame.parameters()
}

/// Reject the first injection with the app-server's unknown-method shape.
async fn answer_unsupported(socket: &mut Socket) {
    answer_native_request(
        socket,
        "thread/inject_items",
        error(-32600, Some("unknown variant `thread/inject_items`")),
    )
    .await;
}

/// Read one native JSON frame.
async fn receive(socket: &mut Socket) -> Frame {
    serde_json::from_str(socket.next().await.unwrap().unwrap().to_text().unwrap()).unwrap()
}

/// Send one native notification or callback.
async fn send(socket: &mut Socket, message: impl Serialize) {
    socket
        .send(Message::Text(
            serde_json::to_string(&message).unwrap().into(),
        ))
        .await
        .unwrap();
}

/// Deliver the turn context and acknowledge this invocation.
async fn start(
    provider: &impl Provider,
    session: &Session,
    socket: &mut Socket,
    input: PromptRequest,
    turn: &str,
) -> Frame {
    let peer = async {
        answer_native_request(socket, "thread/inject_items", ACK).await;
        answer_native_request(socket, "turn/start", admitted(turn)).await
    };
    let (result, frame) = tokio::join!(
        provider.turn_start(context(), &session.binding.id, input),
        peer
    );
    result.unwrap();
    frame
}

/// Send the terminal notification and collect the public completion for the current turn.
async fn finish(
    socket: &mut Socket,
    events: &mut ProviderEventStream,
    turn: &str,
    status: &str,
) -> forge_provider_api::TurnResult {
    send(socket, completed(turn, status)).await;
    completion(events).await
}

/// Ignore metadata until the adapter reports the turn outcome.
async fn completion(events: &mut ProviderEventStream) -> forge_provider_api::TurnResult {
    loop {
        match events.recv().await.unwrap().unwrap().event {
            ProviderEvent::Turn {
                event: forge_provider_api::TurnEvent::Completed(completed),
                ..
            } => return completed.result().clone(),
            ProviderEvent::Agent { .. } => panic!("unexpected native delegation"),
            _ => {}
        }
    }
}

/// Answer one native request on the rewind fixture's socket and return the request.
async fn answer_native_request(
    socket: &mut tokio_tungstenite::WebSocketStream<tokio::net::TcpStream>,
    method: &str,
    reply: Reply<'_, impl Serialize>,
) -> Frame {
    use futures_util::StreamExt;
    let frame = socket.next().await.unwrap().unwrap();
    reply_native_request(socket, frame, method, reply).await
}

/// Check that `frame` is a request for `method`, answer it with `reply`, and return it.
async fn reply_native_request(
    socket: &mut tokio_tungstenite::WebSocketStream<tokio::net::TcpStream>,
    frame: tokio_tungstenite::tungstenite::Message,
    method: &str,
    reply: Reply<'_, impl Serialize>,
) -> Frame {
    let frame: Frame = serde_json::from_str(frame.to_text().unwrap()).unwrap();
    assert_eq!(frame.method, method, "{frame:?}");
    send(
        socket,
        Envelope {
            id: frame.id.unwrap(),
            body: reply,
        },
    )
    .await;
    frame
}

/// Allocate one immutable host operation identity; dropping its source never requests cancellation.
fn context() -> OperationContext {
    let (_, cancellation) = forge_provider_api::OperationCancellation::channel();
    OperationContext::new(
        forge_provider_api::OperationId::new(uuid::Uuid::new_v4().to_string()).unwrap(),
        std::time::Duration::from_secs(10),
        cancellation,
    )
    .unwrap()
}

struct FixtureAuthority;

#[async_trait]
impl ProviderPermissions for FixtureAuthority {
    async fn authorize(
        &self,
        _: &forge_provider_api::InvocationScope,
        _: PermissionRequest,
    ) -> PermissionResponse {
        PermissionResponse::Deny { reason: None }
    }

    async fn before_tool(
        &self,
        _: &forge_provider_api::InvocationScope,
    ) -> Result<(), ProviderError> {
        Ok(())
    }
}

#[async_trait]
impl ProviderTools for FixtureAuthority {
    async fn call(
        &self,
        _: &forge_provider_api::InvocationScope,
        _: ToolCall,
    ) -> Result<String, ProviderError> {
        Err(failure(
            ProviderOperation::TurnStart,
            ProviderFailureKind::Rejected,
        ))
    }
}

#[async_trait]
impl TurnControl for FixtureAuthority {
    async fn before_send(
        &self,
        _: &forge_provider_api::InvocationScope,
    ) -> Result<(), ProviderError> {
        Ok(())
    }
    async fn receive(&self, _: &forge_provider_api::InvocationScope) -> Result<(), ProviderError> {
        Ok(())
    }
    async fn close(&self, _: &forge_provider_api::InvocationScope) -> Result<(), ProviderError> {
        Ok(())
    }
    async fn status(
        &self,
        _: &forge_provider_api::InvocationScope,
    ) -> Result<HostTurnStatus, ProviderError> {
        Ok(HostTurnStatus {
            replay_safe: false,
            cancelled: false,
            error: None,
        })
    }
}

#[async_trait]
impl forge_provider_api::ProviderHostEffects for FixtureAuthority {
    async fn settle_foreground(
        &self,
        _: &BindingId,
        _: &forge_provider_api::InvocationScope,
    ) -> Result<(), HostEffectFailure> {
        Ok(())
    }
}

struct FixtureReceipt(forge_provider_api::SubmissionId);

#[async_trait]
impl InputReceipt for FixtureReceipt {
    fn id(&self) -> &forge_provider_api::SubmissionId {
        &self.0
    }
    fn attempt_id(&self) -> Result<forge_provider_api::DeliveryAttemptId, ProviderError> {
        Ok(forge_provider_api::DeliveryAttemptId::new("attempt")?)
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
        Ok(())
    }
    async fn record_rejected(self: Arc<Self>, _: ProviderError) -> Result<(), ProviderError> {
        Ok(())
    }
    async fn record_failure(self: Arc<Self>, _: ProviderError) -> Result<(), ProviderError> {
        Ok(())
    }
}

fn request(session: &Session) -> PromptRequest {
    request_for(session, "invocation")
}

fn request_for(session: &Session, invocation: &'static str) -> PromptRequest {
    let authority = Arc::new(FixtureAuthority);
    let scope =
        forge_provider_api::InvocationScope::new(session.binding.thread_id.clone(), invocation);
    let (dispatch, _) = forge_provider_api::submission::DispatchReporter::channel(
        session.binding.id.clone(),
        scope.clone(),
        forge_provider_api::SubmissionId::try_from("submission").unwrap(),
        forge_provider_api::DeliveryAttemptId::new("attempt").unwrap(),
    );
    PromptRequest {
        dispatch,
        thread_id: scope.thread_id.clone(),
        turn_id: scope.turn_id().unwrap(),
        scope,
        execution: forge_provider_api::ExecutionMode::Default,
        configuration: InvocationConfiguration {
            agent_overrides: Default::default(),
            model: ModelSelection::default(),
            access: AccessPolicy::default(),
            approval: ApprovalMode::Ask,
        },
        tools: Vec::new(),
        tool_endpoint: None,
        resource_lease: None,
        attempt_id: forge_provider_api::DeliveryAttemptId::new("attempt").unwrap(),
        submission_id: forge_provider_api::SubmissionId::try_from("submission".to_owned())
            .expect("fixture identity is valid"),
        // A kind with instructions makes the turn inject one developer message first.
        input: forge_provider_api::forge::TurnInput::new(
            forge_provider_api::forge::TurnKind::PlanDiscussion {
                input: PromptInput::Text("original request".into()),
            },
        ),
        recovered_inputs: Vec::new(),
        context: Default::default(),
        attachments: Default::default(),
        receipt: Arc::new(FixtureReceipt(
            forge_provider_api::SubmissionId::try_from("submission".to_owned())
                .expect("fixture identity is valid"),
        )),
        permissions: authority.clone(),
        provider_tools: authority.clone(),
        turn_control: authority.clone(),
        host_effects: authority,
    }
}
#[tokio::test]
async fn terminating_the_instance_disconnects_a_pending_open() {
    let (provider, anchor, _events, _anchor_peer) = open_durable().await;
    let request = SessionRequest {
        thread_id: forge_provider_api::testing::root_thread("pending-orchard"),
        mode: forge_provider_api::SessionMode::Interactive,
        workspace: anchor.workspace,
        history: forge_provider_api::SessionHistory::Durable { resume: None },
        configuration: configuration(),
        resource_lease: None,
        tools: Vec::new(),
        tool_endpoint: None,
        system_instructions: String::new(),
    };
    let terminate = async {
        let (stream, _) = anchor.listener.accept().await.unwrap();
        let mut peer = tokio_tungstenite::accept_async(stream).await.unwrap();
        assert_eq!(receive(&mut peer).await.method, "initialize");
        provider.terminate(context()).await.unwrap();
        let disconnect = peer.next().await;
        assert!(matches!(disconnect, None | Some(Err(_))));
    };
    let (opened, ()) = tokio::join!(provider.thread_open(context(), request), terminate);
    assert!(opened.is_err());
    assert!(!provider.instance_healthy());
}
