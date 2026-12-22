//! Drive native callbacks on the same connection as ordinary turn observations.
use super::*;
use forge_provider_api::{ItemCompletion, ItemEvent, agent::AgentProfile, tool::ToolOutcome};

#[tokio::test]
async fn unsupported_user_input_returns_an_error_and_allows_turn_completion() {
    let (provider, session, mut events, mut socket) = open_durable().await;
    start(&provider, &session, &mut socket, request(&session), "atlas").await;
    send(&mut socket, peer::request_user_input(71, "atlas")).await;
    let reply = receive(&mut socket).await;
    assert_eq!(reply.id, Some(71));
    assert!(reply.error.is_some());
    send(&mut socket, completed("atlas", "completed")).await;
    let (warnings, result) = turns::warnings_and_completion(&mut events).await;
    assert!(matches!(warnings.as_slice(), [warning]
        if warning.severity == forge_provider_api::ProviderNoticeSeverity::Error));
    assert!(matches!(result.outcome(), TurnOutcome::Completed { .. }));
}

#[tokio::test]
async fn mcp_elicitation_rejects_interactive_forms_and_keeps_approval_only_requests() {
    #[derive(serde::Deserialize)]
    struct ApprovalReply {
        result: ElicitationDecision,
    }
    #[derive(serde::Deserialize)]
    struct ElicitationDecision {
        action: String,
    }

    let (provider, session, mut events, mut socket) = open_durable().await;
    start(&provider, &session, &mut socket, request(&session), "atlas").await;
    for (id, prompt) in [(81, peer::mcp_form(81, Some("chart"))), (82, peer::mcp_url(82))] {
        send(&mut socket, prompt).await;
        let reply = receive(&mut socket).await;
        assert_eq!(reply.id, Some(id));
        assert!(reply.error.is_some());
    }
    send(&mut socket, peer::mcp_form(83, None)).await;
    let reply = socket.next().await.unwrap().unwrap();
    let reply: ApprovalReply = serde_json::from_str(reply.to_text().unwrap()).unwrap();
    assert_eq!(reply.result.action, "decline");
    send(&mut socket, completed("atlas", "completed")).await;
    let (warnings, result) = turns::warnings_and_completion(&mut events).await;
    assert_eq!(warnings.len(), 2);
    assert!(warnings.iter().all(|warning| warning.severity == forge_provider_api::ProviderNoticeSeverity::Error));
    assert!(matches!(result.outcome(), TurnOutcome::Completed { .. }));
}

#[tokio::test]
async fn guardian_review_clears_status_and_explains_the_declined_tool() {
    let (provider, session, mut events, mut socket) = open_durable().await;
    start(&provider, &session, &mut socket, request(&session), "native-turn").await;
    begin_command(&mut socket, &mut events, "chart-survey").await;
    send(&mut socket, peer::guardian_review("item/autoApprovalReview/started", "inProgress")).await;
    send(&mut socket, peer::guardian_review("item/autoApprovalReview/completed", "denied")).await;
    send(&mut socket, command_item("item/completed", "chart-survey", "declined")).await;
    no_background_terminals(&mut socket).await;
    send(&mut socket, completed("native-turn", "completed")).await;
    let mut pauses = Vec::new();
    let mut denial = None;
    loop {
        match events.recv().await.unwrap().unwrap().event {
            ProviderEvent::Turn { event: forge_provider_api::TurnEvent::Status(status), .. } => pauses.push(status),
            ProviderEvent::Item {
                event: ItemEvent::Completed(ItemCompletion::CommandExecution(completion)),
                ..
            } => denial = Some(completion.outcome),
            ProviderEvent::Turn { event: forge_provider_api::TurnEvent::Completed(_), .. } => break,
            _ => {}
        }
    }
    assert!(matches!(pauses.as_slice(), [Some(status), None] if status.as_str().contains("Guardian")));
    assert!(matches!(denial, Some(ToolOutcome::Denied { reason })
        if reason.as_str().contains("risk level: high") && reason.as_str().contains("protected charts")));
}

#[tokio::test]
async fn terminal_input_streams_text_and_empty_input_backgrounds_the_command() {
    use forge_provider_api::{TextUpdate, ToolInputUpdate, ToolItemEvent};
    let (provider, session, mut events, mut socket) = open_durable().await;
    start(&provider, &session, &mut socket, request(&session), "native-turn").await;
    begin_command(&mut socket, &mut events, "chart-survey").await;
    send(&mut socket, peer::terminal_input("chart-index\n")).await;
    no_background_terminals(&mut socket).await;
    send(&mut socket, peer::terminal_input("")).await;
    no_background_terminals(&mut socket).await;
    let mut input_seen = false;
    loop {
        match events.recv().await.unwrap().unwrap().event {
            ProviderEvent::Item { event: ItemEvent::Tool { event: ToolItemEvent::Input(
                ToolInputUpdate::Text(TextUpdate::Append(text))
            ) }, .. } => {
                assert_eq!(text, "chart-index\n");
                input_seen = true;
            }
            ProviderEvent::Item { event: ItemEvent::Tool { event: ToolItemEvent::Backgrounded }, .. } => break,
            _ => {}
        }
    }
    assert!(input_seen);
}

/// Fail the fixture if a child callback reaches the root tool endpoint.
struct UnreachableChildCallbacks;

#[async_trait]
impl ProviderTools for UnreachableChildCallbacks {
    async fn call(
        &self,
        _: &forge_provider_api::InvocationScope,
        _: forge_provider_api::control::ToolCall,
    ) -> Result<String, ProviderError> {
        panic!("native child must never reach the root callback");
    }

    async fn call_observed_child(
        &self,
        parent: &forge_provider_api::InvocationScope,
        child: &forge_provider_api::TurnAddress,
        call: ToolCall,
    ) -> Result<String, ProviderError> {
        assert_ne!(child.thread_id, parent.thread_id);
        assert_eq!(call.name, "survey");
        Ok("Confirmed".into())
    }
}

struct DelegationAuthority;

#[async_trait]
impl ProviderPermissions for DelegationAuthority {
    async fn before_tool(&self, _: &forge_provider_api::InvocationScope) -> Result<(), ProviderError> {
        Ok(())
    }

    async fn authorize(
        &self,
        _: &forge_provider_api::InvocationScope,
        _: PermissionRequest,
    ) -> PermissionResponse {
        panic!("the root must never authorize this child callback")
    }
}

#[derive(serde::Deserialize)]
struct ChildReply {
    id: u64,
    result: ToolResult,
}

#[derive(serde::Deserialize)]
struct ToolResult {
    success: bool,
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct RoleThread {
    id: &'static str,
    agent_role: &'static str,
    parent_thread_id: &'static str,
}

#[derive(serde::Deserialize)]
#[serde(rename_all = "camelCase")]
struct ChildLookup {
    thread_id: String,
    include_turns: bool,
}

#[derive(Clone, Copy, PartialEq)]
enum RoleEvidence {
    Announced,
    Reply,
    WrongParent,
    Withheld,
}

async fn surveyor(provider: &impl Provider, session: &Session) -> forge_provider_api::catalog::AgentDefinition {
    let binding = forge_provider_api::QueryContext::Binding(session.binding.id.clone());
    provider.agent_definition_list(context(), binding).await.unwrap().unwrap()
        .into_iter().find(|role| role.name == "port-surveyor").unwrap()
}

/// A child can start before the parent reports its relationship and finish after the parent.
#[tokio::test]
async fn v2_routes_early_child_turn_to_its_own_callback_and_waits_for_collection() {
    observe_role_settings(RoleEvidence::Announced).await;
}

#[tokio::test]
async fn v2_recovers_missing_role_during_child_activity() {
    observe_role_settings(RoleEvidence::Reply).await;
}

#[tokio::test]
async fn v2_ignores_profile_metadata_for_another_parent() {
    observe_role_settings(RoleEvidence::WrongParent).await;
}

#[tokio::test]
async fn v2_child_completion_does_not_wait_for_profile_metadata() {
    observe_role_settings(RoleEvidence::Withheld).await;
}

async fn open_v2() -> (impl Provider + Clone, Session, ProviderEventStream, Socket) {
    let (provider, opened, socket, directory, listener) = open_version(
        forge_provider_api::SessionHistory::Durable { resume: None },
        Some("codex/0.177.3"),
        true,
        true,
    ).await;
    let opened = opened.unwrap();
    let session = Session {
        binding: opened.binding,
        workspace: directory.path().to_string_lossy().into_owned(),
        configuration: configuration(),
        _directory: directory,
        listener,
    };
    (provider, session, opened.events, socket)
}

/// A stray turn and an invalid launch cannot authorize tools or cancel Main.
#[tokio::test]
async fn native_child_unlinked_activity_warns_and_rejects_only_its_callback() {
    let (provider, session, mut events, mut socket) = open_v2().await;
    let mut input = request(&session);
    input.permissions = Arc::new(DelegationAuthority);
    input.provider_tools = Arc::new(UnreachableChildCallbacks);
    start(&provider, &session, &mut socket, input, "dock").await;
    send(&mut socket, peer::Notification {
        method: "thread/started",
        params: peer::Thread {
            thread: RoleThread {
                id: "beacon",
                agent_role: "port-surveyor",
                parent_thread_id: peer::THREAD,
            },
        },
    }).await;
    let mut stray = completed("signal", "inProgress");
    stray.method = "turn/started";
    stray.params.thread_id = "beacon";
    send(&mut socket, stray).await;
    send(&mut socket, peer::Notification {
        method: "item/completed",
        params: Delegation {
            thread_id: peer::THREAD,
            turn_id: "dock",
            item: Child {
                id: "loop",
                kind: "started",
                agent_thread_id: peer::THREAD,
                model: None,
                reasoning_effort: None,
            },
        },
    }).await;
    no_background_terminals(&mut socket).await;
    send(&mut socket, tool_call(17, "beacon", "signal", "scan", "survey")).await;
    let reply = receive(&mut socket).await;
    assert_eq!(reply.id, Some(17));
    assert!(reply.error.is_some());
    send(&mut socket, completed("dock", "completed")).await;
    let mut warnings = Vec::new();
    loop {
        match events.recv().await.unwrap().unwrap().event {
            ProviderEvent::Provider {
                event: forge_provider_api::ProviderConnectionEvent::Warning(warning),
            } => warnings.push(warning.message.as_str().to_owned()),
            ProviderEvent::Turn { event: forge_provider_api::TurnEvent::Completed(done), .. } => {
                assert!(matches!(done.result().outcome(), TurnOutcome::Completed { .. }));
                break;
            }
            ProviderEvent::Agent { .. } => panic!("unexpected child attribution"),
            _ => {}
        }
    }
    assert!(warnings.iter().any(|reason| reason.contains("target is Main")));
    assert!(warnings.iter().any(|reason| reason.contains("no matching launch")));
    provider.shutdown(context()).await.unwrap();
}

/// A shared app-server can broadcast a callback before or after its owner sees it.
#[tokio::test]
async fn shared_server_routes_child_callbacks_once() {
    let (provider, owner, mut events, mut socket) = open_v2().await;
    let (sibling, mut sibling_events, mut sibling_socket) =
        open_callback_sibling(&provider, &owner).await;
    let mut input = request(&owner);
    input.permissions = Arc::new(DelegationAuthority);
    input.provider_tools = Arc::new(UnreachableChildCallbacks);
    input.tools.push(forge_provider_api::control::ControlToolDefinition {
        name: "survey",
        description: "Measure depth",
        input_schema: Default::default(),
    });
    start(&provider, &owner, &mut socket, input, "harbor").await;
    let mut sibling_input = request(&sibling);
    let scope = sibling_input.scope.clone();
    sibling_input.permissions = Arc::new(CancelledApproval);

    send(&mut sibling_socket, tool_call(101, "unknown-raft", "drift", "unknown", "survey")).await;
    send(&mut socket, tool_call(101, "unknown-raft", "drift", "unknown", "survey")).await;
    let announce = || peer::Notification {
        method: "thread/started",
        params: peer::Thread {
            thread: RoleThread {
                id: "sounder",
                agent_role: "port-surveyor",
                parent_thread_id: peer::THREAD,
            },
        },
    };
    send(&mut sibling_socket, announce()).await;
    send(&mut socket, announce()).await;
    let launch = || peer::Notification {
        method: "item/completed",
        params: Delegation {
            thread_id: peer::THREAD,
            turn_id: "harbor",
            item: Child {
                id: "dispatch",
                kind: "started",
                agent_thread_id: "sounder",
                model: None,
                reasoning_effort: None,
            },
        },
    };
    send(&mut sibling_socket, launch()).await;
    send(&mut socket, launch()).await;
    no_background_terminals(&mut socket).await;
    let mut child_started = completed("soundings", "inProgress");
    child_started.method = "turn/started";
    child_started.params.thread_id = "sounder";
    send(&mut sibling_socket, &child_started).await;
    send(&mut socket, child_started).await;

    send(&mut sibling_socket, tool_call(103, "sounder", "soundings", "first", "survey")).await;
    send(&mut socket, tool_call(103, "sounder", "soundings", "first", "survey")).await;
    assert!(tool_succeeded(&mut socket, 103).await);
    start(&provider, &sibling, &mut sibling_socket, sibling_input, "harbor").await;

    send(&mut socket, tool_call(104, "sounder", "soundings", "second", "survey")).await;
    send(&mut sibling_socket, tool_call(104, "sounder", "soundings", "second", "survey")).await;
    assert!(tool_succeeded(&mut socket, 104).await);
    send(&mut sibling_socket, tool_call(105, "sibling-dock", "harbor", "own", "unknown")).await;
    assert!(!tool_succeeded(&mut sibling_socket, 105).await);

    let stopping = provider.turn_interrupt(context(), &sibling.binding.id, forge_provider_api::CancelRequest {
        scope,
        input: forge_provider_api::operations::InterruptInput::Retain,
    });
    let peer = async {
        answer_native_request(&mut sibling_socket, "turn/interrupt", ACK).await;
        send(&mut sibling_socket, tool_call(106, "sounder", "soundings", "third", "survey")).await;
        send(&mut socket, tool_call(106, "sounder", "soundings", "third", "survey")).await;
        assert!(tool_succeeded(&mut socket, 106).await);
        send(&mut sibling_socket, tool_call(109, "sibling-dock", "harbor", "cancelled", "unknown")).await;
        let rejected = receive(&mut sibling_socket).await;
        assert_eq!(rejected.id, Some(109));
        assert!(rejected.error.is_some());
        let mut stopped = completed("harbor", "interrupted");
        stopped.params.thread_id = "sibling-dock";
        send(&mut sibling_socket, stopped).await;
    };
    let (stopped, ()) = tokio::join!(stopping, peer);
    stopped.unwrap();
    assert!(matches!(completion(&mut sibling_events).await.outcome(), TurnOutcome::Interrupted));
    provider.thread_close(context(), &sibling.binding.id).await.unwrap();

    send(&mut socket, tool_call(107, "sounder", "soundings", "fourth", "survey")).await;
    assert!(tool_succeeded(&mut socket, 107).await);
    let mut child_terminal = completed("soundings", "completed");
    child_terminal.params.thread_id = "sounder";
    send(&mut socket, completed("harbor", "completed")).await;
    send(&mut socket, child_terminal).await;
    loop {
        if let ProviderEvent::Turn { thread_id, event: forge_provider_api::TurnEvent::Completed(done), .. } =
            events.recv().await.unwrap().unwrap().event
            && thread_id == owner.binding.thread_id
        {
            assert!(matches!(done.result().outcome(), TurnOutcome::Completed { .. }));
            break;
        }
    }
}

async fn tool_succeeded(socket: &mut Socket, id: u64) -> bool {
    let message = socket.next().await.unwrap().unwrap();
    let response = message.to_text().unwrap();
    let child: ChildReply = serde_json::from_str(response).unwrap();
    assert_eq!(child.id, id);
    child.result.success
}

async fn open_callback_sibling(
    provider: &impl Provider,
    owner: &Session,
) -> (Session, ProviderEventStream, Socket) {
    let directory = tempfile::tempdir().unwrap();
    let workspace = owner.workspace.clone();
    let configuration = owner.configuration.clone();
    let request = SessionRequest {
        thread_id: forge_provider_api::testing::root_thread("sibling-dock"),
        mode: forge_provider_api::SessionMode::Interactive,
        workspace: workspace.clone(),
        history: forge_provider_api::SessionHistory::Durable { resume: None },
        configuration: configuration.clone(),
        resource_lease: None,
        tools: Vec::new(),
        tool_endpoint: None,
        system_instructions: String::new(),
    };
    let peer = async {
        let (stream, _) = owner.listener.accept().await.unwrap();
        stream.set_nodelay(true).unwrap();
        let mut socket = tokio_tungstenite::accept_async(stream).await.unwrap();
        answer_native_request(&mut socket, "initialize", Reply::Result(peer::Initialize {
            user_agent: Some("codex/0.177.3"),
        })).await;
        assert_eq!(receive(&mut socket).await.method, "initialized");
        answer_native_request(&mut socket, "config/read", peer::native_settings()).await;
        answer_native_request(&mut socket, "thread/start", opened("sibling-dock")).await;
        no_background_terminals(&mut socket).await;
        socket
    };
    let (opened, socket) = tokio::join!(provider.thread_open(context(), request), peer);
    let opened = opened.unwrap();
    let session = Session {
        binding: opened.binding,
        workspace,
        configuration,
        _directory: directory,
        listener: TcpListener::bind("127.0.0.1:0").await.unwrap(),
    };
    (session, opened.events, socket)
}

async fn observe_role_settings(evidence: RoleEvidence) {
    let (provider, session, mut events, mut socket) = open_v2().await;
    let role = surveyor(&provider, &session).await;
    assert!(role.controls.model && role.controls.effort);
    assert!(role.applied.is_none());
    let mut input = request(&session);
    input.permissions = Arc::new(DelegationAuthority);
    input.provider_tools = Arc::new(UnreachableChildCallbacks);
    input.tools.push(forge_provider_api::control::ControlToolDefinition {
        name: "survey",
        description: "Measure depth",
        input_schema: Default::default(),
    });
    start(&provider, &session, &mut socket, input, "harbor").await;
    let identity = || peer::Thread {
        thread: RoleThread {
            id: "sonar",
            agent_role: "port-surveyor",
            parent_thread_id: if evidence == RoleEvidence::WrongParent { "another-harbor" } else { peer::THREAD },
        },
    };
    if evidence == RoleEvidence::Announced {
        send(&mut socket, peer::Notification {
            method: "thread/started",
            params: identity(),
        }).await;
    }
    let mut child = completed("depth", "inProgress");
    child.method = "turn/started";
    child.params.thread_id = "sonar";
    send(&mut socket, child).await;
    send(&mut socket, peer::Notification {
        method: "item/completed",
        params: Delegation {
            thread_id: peer::THREAD,
            turn_id: "harbor",
            item: Child {
                id: "assign",
                kind: "started",
                agent_thread_id: "sonar",
                model: Some("native-model"),
                reasoning_effort: Some("low"),
            },
        },
    }).await;
    no_background_terminals(&mut socket).await;
    let mut metadata_request = if evidence == RoleEvidence::Announced {
        None
    } else {
        Some(socket.next().await.unwrap().unwrap())
    };
    // A report to Main and a message to a peer neither spawn nor reparent the recipient.
    for (id, target) in [("report", peer::THREAD), ("compare", "buoy")] {
        send(&mut socket, peer::Notification {
            method: "item/completed",
            params: Delegation {
                thread_id: "sonar",
                turn_id: "depth",
                item: Child {
                    id,
                    kind: "interacted",
                    agent_thread_id: target,
                    model: None,
                    reasoning_effort: None,
                },
            },
        }).await;
        no_background_terminals(&mut socket).await;
    }
    send(&mut socket, tool_call(32, "sonar", "depth", "measure", "survey")).await;
    let frame = socket.next().await.unwrap().unwrap();
    let reply: ChildReply = serde_json::from_str(frame.to_text().unwrap()).unwrap();
    assert!(reply.result.success);
    let profile = match evidence {
        RoleEvidence::Announced | RoleEvidence::Reply => AgentProfile::Known("port-surveyor".into()),
        RoleEvidence::WrongParent | RoleEvidence::Withheld => AgentProfile::Unavailable,
    };
    let mut early_interactions = Vec::new();
    if evidence != RoleEvidence::Withheld && let Some(frame) = metadata_request.take() {
        let lookup = reply_native_request(&mut socket, frame, "thread/read", Reply::Result(identity())).await
            .parameters::<ChildLookup>();
        assert_eq!(lookup.thread_id, "sonar");
        assert!(!lookup.include_turns);
        // Leave a completion barrier until the active child sees the matching reply.
        loop {
            match events.recv().await.unwrap().unwrap().event {
                ProviderEvent::Agent {
                    event: forge_provider_api::AgentEvent::Lifecycle {
                        event: forge_provider_api::AgentLifecycleEvent::Updated { agent, .. },
                    },
                    ..
                } => {
                    assert_eq!(agent.definition, profile);
                    break;
                }
                ProviderEvent::Agent { event: forge_provider_api::AgentEvent::Interaction(interaction), .. } => {
                    early_interactions.push(interaction);
                }
                _ => {}
            }
        }
    }
    send(&mut socket, completed("harbor", "completed")).await;
    let mut terminal = completed("depth", "completed");
    terminal.params.thread_id = "sonar";
    send(&mut socket, terminal).await;
    let mut finished = false;
    let mut interactions = early_interactions;
    loop {
        match events.recv().await.unwrap().unwrap().event {
            ProviderEvent::Agent {
                event: forge_provider_api::AgentEvent::Interaction(interaction),
                ..
            } => interactions.push(interaction),
            ProviderEvent::Agent {
                event: forge_provider_api::AgentEvent::Lifecycle {
                    event: forge_provider_api::AgentLifecycleEvent::Finished { agent, .. },
                },
                ..
            } => {
                assert_eq!(agent.model.as_deref(), Some("native-model"));
                assert_eq!(agent.reasoning_effort.as_deref(), Some("low"));
                assert_eq!(agent.definition, profile);
                finished = true;
            }
            ProviderEvent::Turn {
                thread_id,
                event: forge_provider_api::TurnEvent::Completed(_),
                ..
            } if thread_id == session.binding.thread_id => break,
            _ => {}
        }
    }
    assert!(finished);
    assert_eq!(interactions.len(), 2);
    assert!(interactions.iter().all(|event| event.thread_id == session.binding.thread_id));
    assert_eq!(interactions[0].target_label.as_deref(), Some("Main"));
    let role = surveyor(&provider, &session).await;
    if profile == AgentProfile::Unavailable {
        assert!(role.applied.is_none());
        if let Some(frame) = metadata_request {
            let lookup = reply_native_request(&mut socket, frame, "thread/read", Reply::Result(identity())).await
                .parameters::<ChildLookup>();
            assert_eq!(lookup.thread_id, "sonar");
            assert!(!lookup.include_turns);
        }
        provider.shutdown(context()).await.unwrap();
        return;
    }
    let applied = role.applied.unwrap();
    assert_eq!(applied.model.as_deref(), Some("native-model"));
    assert_eq!(applied.effort.as_deref(), Some("low"));
    // V2 emits an interaction instead of another spawn on a follow-up.
    let mut input = request_for(&session, "return-visit");
    input.permissions = Arc::new(DelegationAuthority);
    input.provider_tools = Arc::new(UnreachableChildCallbacks);
    input.tools.push(forge_provider_api::control::ControlToolDefinition {
        name: "survey",
        description: "Measure depth",
        input_schema: Default::default(),
    });
    start(&provider, &session, &mut socket, input, "inlet").await;
    let mut child = completed("tide", "inProgress");
    child.method = "turn/started";
    child.params.thread_id = "sonar";
    send(&mut socket, child).await;
    send(&mut socket, peer::Notification {
        method: "item/completed",
        params: Delegation {
            thread_id: peer::THREAD,
            turn_id: "inlet",
            item: Child {
                id: "revisit",
                kind: "interacted",
                agent_thread_id: "sonar",
                model: None,
                reasoning_effort: None,
            },
        },
    }).await;
    no_background_terminals(&mut socket).await;
    send(&mut socket, tool_call(33, "sonar", "tide", "measure", "survey")).await;
    let frame = socket.next().await.unwrap().unwrap();
    let reply: ChildReply = serde_json::from_str(frame.to_text().unwrap()).unwrap();
    assert!(reply.result.success);
    let mut terminal = completed("tide", "completed");
    terminal.params.thread_id = "sonar";
    send(&mut socket, terminal).await;
    send(&mut socket, completed("inlet", "completed")).await;
    let mut collected = false;
    loop {
        match events.recv().await.unwrap().unwrap().event {
            ProviderEvent::Agent {
                event: forge_provider_api::AgentEvent::Lifecycle {
                    event: forge_provider_api::AgentLifecycleEvent::Finished { .. },
                },
                ..
            } => collected = true,
            ProviderEvent::Turn {
                thread_id,
                event: forge_provider_api::TurnEvent::Completed(_),
                ..
            } if thread_id == session.binding.thread_id => break,
            _ => {}
        }
    }
    assert!(collected);
    // Interactions carry no new creation settings and cannot invalidate a confirmed override.
    assert_eq!(surveyor(&provider, &session).await.applied, Some(applied));
    provider.shutdown(context()).await.unwrap();
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct SurveyThread {
    id: &'static str,
    agent_role: &'static str,
    parent_thread_id: &'static str,
    ephemeral: bool,
    turns: Vec<SurveyTurn>,
}

#[derive(Serialize)]
struct SurveyTurn {
    id: &'static str,
    status: &'static str,
    items: Vec<SurveyMessage>,
}

#[derive(Serialize)]
#[serde(tag = "type", rename = "agentMessage")]
struct SurveyMessage {
    id: &'static str,
    phase: &'static str,
    text: &'static str,
}

#[tokio::test]
async fn v2_recovers_only_the_linked_persistent_child_answer() {
    assert_eq!(survey_replies(Some(peer::THREAD)).await, ["shallow"]);
    assert!(survey_replies(Some("another-parent")).await.is_empty());
}

#[tokio::test]
async fn v2_parent_completion_does_not_wait_for_child_history() {
    assert!(survey_replies(None).await.is_empty());
}

/// Omit live child output and supply a persistent thread with an unrelated older turn.
async fn survey_replies(parent_thread_id: Option<&'static str>) -> Vec<String> {
    let (provider, session, mut events, mut socket) = open_v2().await;
    let mut input = request(&session);
    input.permissions = Arc::new(DelegationAuthority);
    start(&provider, &session, &mut socket, input, "bay").await;
    let thread = SurveyThread {
        id: "soundings", agent_role: "cartographer", parent_thread_id: peer::THREAD,
        ephemeral: false, turns: Vec::new(),
    };
    send(&mut socket, peer::Notification {
        method: "thread/started",
        params: peer::Thread { thread },
    }).await;
    send(&mut socket, peer::Notification {
        method: "item/completed",
        params: Delegation {
            thread_id: peer::THREAD,
            turn_id: "bay",
            item: Child {
                id: "chart", kind: "started", agent_thread_id: "soundings",
                model: None, reasoning_effort: None,
            },
        },
    }).await;
    no_background_terminals(&mut socket).await;
    let mut child = completed("reef", "inProgress");
    child.method = "turn/started";
    child.params.thread_id = "soundings";
    send(&mut socket, child).await;
    let mut terminal = completed("reef", "completed");
    terminal.params.thread_id = "soundings";
    send(&mut socket, terminal).await;
    let turn = |id, text| SurveyTurn {
        id,
        status: "completed",
        items: vec![
            SurveyMessage { id: "note", phase: "commentary", text: "measuring" },
            SurveyMessage { id: "report", phase: "final_answer", text },
        ],
    };
    #[derive(serde::Deserialize)]
    #[serde(rename_all = "camelCase")]
    struct Read {
        thread_id: String,
        include_turns: bool,
    }
    let frame = socket.next().await.unwrap().unwrap();
    let frame = if let Some(parent_thread_id) = parent_thread_id {
        let history = peer::Thread { thread: SurveyThread {
            id: "soundings", agent_role: "cartographer", parent_thread_id, ephemeral: false,
            turns: vec![turn("bank", "deep"), turn("reef", "shallow")],
        }};
        reply_native_request(&mut socket, frame, "thread/read", Reply::Result(history)).await
    } else {
        send(&mut socket, completed("bay", "completed")).await;
        let frame: Frame = serde_json::from_str(frame.to_text().unwrap()).unwrap();
        assert_eq!(frame.method, "thread/read");
        frame
    };
    let request = frame.parameters::<Read>();
    assert_eq!(request.thread_id, "soundings");
    assert!(request.include_turns);
    let mut answers = Vec::new();
    let mut missing_reply = false;
    loop {
        match events.recv().await.unwrap().unwrap().event {
            ProviderEvent::Provider {
                event: forge_provider_api::ProviderConnectionEvent::Warning(warning),
            } if warning.message.as_str().contains("no unique final answer") => {
                missing_reply = true;
            }
            ProviderEvent::Item {
                thread_id,
                event: ItemEvent::Completed(ItemCompletion::AgentMessage(message)), ..
            } => {
                assert_ne!(thread_id, session.binding.thread_id);
                answers.push(message.text.as_ref().clone());
            }
            ProviderEvent::Agent {
                event: forge_provider_api::AgentEvent::Lifecycle {
                    event: forge_provider_api::AgentLifecycleEvent::Finished { .. },
                },
                ..
            } => break,
            _ => {}
        }
    }
    if parent_thread_id.is_some() {
        send(&mut socket, completed("bay", "completed")).await;
    }
    assert!(matches!(completion(&mut events).await.outcome(), TurnOutcome::Completed { .. }));
    assert_eq!(missing_reply, parent_thread_id == Some("another-parent"));
    provider.shutdown(context()).await.unwrap();
    answers
}

/// Native delegation metadata cannot authorize the child's native callback.
#[tokio::test]
async fn native_child_host_callback_is_rejected() {
    let (provider, session, mut events, mut socket) = open_durable().await;
    let mut input = request(&session);
    input.provider_tools = Arc::new(UnreachableChildCallbacks);
    start(&provider, &session, &mut socket, input, "parent").await;
    send(
        &mut socket,
        peer::Notification {
            method: "item/completed",
            params: Delegation {
                thread_id: peer::THREAD,
                turn_id: "parent",
                item: Child {
                    id: "delegation",
                    kind: "started",
                    agent_thread_id: "native-child",
                    model: None,
                    reasoning_effort: None,
                },
            },
        },
    )
    .await;
    no_background_terminals(&mut socket).await;
    send(
        &mut socket,
        tool_call(10, "native-child", "child-turn", "child-call", "lsp_rename"),
    )
    .await;
    let response = receive(&mut socket).await;
    assert_eq!(response.id, Some(10));
    assert!(response.error.is_some());
    finish(&mut socket, &mut events, "parent", "completed").await;
    provider.shutdown(context()).await.unwrap();
}

/// Refuse every approval with the reason Harness gives for a shell file write.
struct ReasonedDenial;

const SHELL_WRITE_REASON: &str = "Set-Content writes files through the shell.";

#[async_trait]
impl ProviderPermissions for ReasonedDenial {
    async fn authorize(
        &self,
        _: &forge_provider_api::InvocationScope,
        _: PermissionRequest,
    ) -> PermissionResponse {
        PermissionResponse::Deny {
            reason: Some(SHELL_WRITE_REASON.into()),
        }
    }

    async fn before_tool(
        &self,
        _: &forge_provider_api::InvocationScope,
    ) -> Result<(), ProviderError> {
        Ok(())
    }
}

/// Cancel every approval, as Harness does when it stops the turn that waits on one.
struct CancelledApproval;

#[async_trait]
impl ProviderPermissions for CancelledApproval {
    async fn authorize(
        &self,
        _: &forge_provider_api::InvocationScope,
        _: PermissionRequest,
    ) -> PermissionResponse {
        PermissionResponse::Cancelled
    }

    async fn before_tool(
        &self,
        _: &forge_provider_api::InvocationScope,
    ) -> Result<(), ProviderError> {
        Err(ProviderError::Cancelled)
    }
}

/// Collect command outcomes through the end of the turn, including any duplicate completions.
async fn command_results(
    socket: &mut Socket,
    events: &mut ProviderEventStream,
    command: &str,
) -> Vec<ToolOutcome> {
    send(socket, command_item("item/completed", command, "declined")).await;
    no_background_terminals(socket).await;
    send(socket, completed("native-turn", "completed")).await;
    let mut results = Vec::new();
    loop {
        match events.recv().await.unwrap().unwrap().event {
            ProviderEvent::Item {
                event: ItemEvent::Completed(ItemCompletion::CommandExecution(completion)),
                ..
            } => results.push(completion.outcome),
            ProviderEvent::Turn {
                event: forge_provider_api::TurnEvent::Completed(_),
                ..
            } => return results,
            _ => {}
        }
    }
}

/// Associate the native tool item with its owning turn.
#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct ToolEvent<Item> {
    thread_id: &'static str,
    turn_id: &'static str,
    item: Item,
}

#[derive(Serialize)]
#[serde(tag = "type", rename = "fileChange")]
struct FileChange {
    id: &'static str,
    status: &'static str,
    changes: Vec<Change>,
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct Change {
    path: &'static str,
    kind: &'static str,
    move_path: Option<&'static str>,
    diff: &'static str,
}

#[derive(Serialize)]
#[serde(tag = "type", rename = "commandExecution")]
struct Command<'a> {
    id: &'static str,
    cwd: &'static str,
    command: &'a str,
    status: &'a str,
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct Approval<'a> {
    thread_id: &'static str,
    turn_id: &'static str,
    item_id: &'static str,
    command: &'a str,
    cwd: &'static str,
}

fn command_item<'a>(
    method: &'static str,
    command: &'a str,
    status: &'a str,
) -> peer::Notification<ToolEvent<Command<'a>>> {
    peer::Notification {
        method,
        params: ToolEvent {
            thread_id: peer::THREAD,
            turn_id: "native-turn",
            item: Command {
                id: "waited-command",
                cwd: ".",
                command,
                status,
            },
        },
    }
}

/// Collect the final file snapshot emitted for a successful patch.
async fn file_changes(
    socket: &mut Socket,
    events: &mut ProviderEventStream,
    changes: Vec<Change>,
) -> forge_provider_api::ProviderChangeSet {
    send(
        socket,
        peer::Notification {
            method: "item/completed",
            params: ToolEvent {
                thread_id: peer::THREAD,
                turn_id: "native-turn",
                item: FileChange { id: "plants", status: "completed", changes },
            },
        },
    )
    .await;
    no_background_terminals(socket).await;
    send(socket, completed("native-turn", "completed")).await;
    loop {
        match events.recv().await.unwrap().unwrap().event {
            ProviderEvent::Item {
                event: ItemEvent::Completed(ItemCompletion::FileChange(completion)),
                ..
            } => {
                super::completion(events).await;
                return completion.changes;
            }
            ProviderEvent::Turn { event: forge_provider_api::TurnEvent::Completed(_), .. } => {
                panic!("missing file change")
            }
            _ => {}
        }
    }
}

/// Distinguish a move separator from a patch and from literal file contents.
#[tokio::test]
async fn pure_moves_discard_only_the_line_separator() {
    use forge_provider_api::ProviderChangeKind::Move;

    let (provider, session, mut events, mut socket) = open_durable().await;
    start(&provider, &session, &mut socket, request(&session), "native-turn").await;
    let changes = vec![
        Change { path: "fern", kind: "update", move_path: None, diff: "\n\nMoved to: moss" },
        Change { path: "oak", kind: "move", move_path: Some("ash"), diff: "\r\n" },
        Change {
            path: "pine",
            kind: "update",
            move_path: None,
            diff: "@@ -1 +1 @@\n-red\n+white\n\nMoved to: fir",
        },
        Change { path: "elm", kind: "add", move_path: None, diff: "\n" },
    ];
    let changes = file_changes(&mut socket, &mut events, changes).await;
    provider.shutdown(context()).await.unwrap();
    let [pure, explicit, edited, added] = changes.files() else {
        panic!("{changes:?}")
    };
    assert_eq!(pure.kind, Move);
    assert_eq!(pure.move_path.as_deref(), Some("moss"));
    assert_eq!(pure.diff, "");
    assert_eq!(explicit.diff, "");
    assert_eq!(edited.move_path.as_deref(), Some("fir"));
    assert_eq!(edited.diff, "@@ -1 +1 @@\n-red\n+white\n");
    assert_eq!(added.diff, "\n");
}

/// Wait for the command to reach the public event stream before requesting approval.
async fn begin_command(socket: &mut Socket, events: &mut ProviderEventStream, command: &str) {
    send(socket, command_item("item/started", command, "inProgress")).await;
    no_background_terminals(socket).await;
    loop {
        if let ProviderEvent::Item {
            event: ItemEvent::Started(_),
            ..
        } = events.recv().await.unwrap().unwrap().event
        {
            break;
        }
    }
}

/// Ask for a decision on the command the peer has just announced.
async fn approval(socket: &mut Socket, command: &str) {
    send(
        socket,
        Envelope {
            id: 21,
            body: peer::Notification {
                method: "item/commandExecution/requestApproval",
                params: Approval {
                    thread_id: peer::THREAD,
                    turn_id: "native-turn",
                    item_id: "waited-command",
                    command,
                    cwd: ".",
                },
            },
        },
    )
    .await;
}

/// Codex's decline reply has no reason field and tells the model the user rejected the call,
/// so the host's reason reaches the model as a developer message queued into the running
/// turn before the decline, and reaches the user on the declined item.
///
/// Without the message, a model whose shell write Harness refused read the refusal as the
/// user's, never learned to use its file-editing tool, and blocked its goal waiting for an
/// approval the user was never asked for.
#[tokio::test]
async fn host_denial_reason_reaches_the_model_and_the_declined_command() {
    let (provider, session, mut events, mut socket) = open_durable().await;
    let mut input = request(&session);
    input.permissions = Arc::new(ReasonedDenial);
    start(&provider, &session, &mut socket, input, "native-turn").await;
    let command = "Set-Content notes.txt wave";
    begin_command(&mut socket, &mut events, command).await;
    approval(&mut socket, command).await;
    let injection = answer_native_request(&mut socket, "thread/inject_items", ACK).await;
    let reply = receive(&mut socket).await;
    let injection: peer::Injection = injection.parameters();
    assert_eq!(injection.thread_id, "compaction-thread");
    let item = &injection.items[0];
    assert_eq!(item.role, "developer");
    let note = &item.content[0].text;
    assert!(note.contains(SHELL_WRITE_REASON), "{note}");
    assert!(note.contains("rejected by user"), "{note}");
    assert_eq!(reply.result.unwrap().decision, "decline");

    let outcomes = command_results(&mut socket, &mut events, command).await;
    assert!(
        matches!(outcomes.as_slice(), [ToolOutcome::Denied { reason }] if reason.as_str() == SHELL_WRITE_REASON)
    );
    provider.shutdown(context()).await.unwrap();
}

/// Reject a tool callback whose host authority was revoked during a stop.
#[tokio::test]
async fn tool_callback_cancellation_preserves_observation() {
    use futures_util::StreamExt;

    let (provider, session, mut events, mut socket) = open_durable().await;
    let mut request = request(&session);
    request.permissions = Arc::new(CancelledApproval);
    request
        .tools
        .push(forge_provider_api::control::ControlToolDefinition {
            name: "agent_spawn",
            description: "fixture",
            input_schema: Default::default(),
        });
    start(&provider, &session, &mut socket, request, "native-turn").await;
    let callback = tool_call(23, peer::THREAD, "native-turn", "delegate", "agent_spawn");
    send(&mut socket, callback).await;
    let message = socket.next().await.unwrap().unwrap();
    let reply: Frame = serde_json::from_str(message.to_text().unwrap()).unwrap();
    assert_eq!(reply.id, Some(23));
    assert!(reply.error.is_some(), "{reply:?}");
    finish(&mut socket, &mut events, "native-turn", "completed").await;
    provider.shutdown(context()).await.unwrap();
}

/// An approval that Harness cancelled because it stopped the turn is not a denial, although
/// Codex reports the command it then abandons as declined.
///
/// The command kept a `denied` status, so after a compaction stopped a turn whose command
/// waited for approval, the rerun turn read that status through the session tools and
/// answered that the command "was denied before it ran", which nobody had done.
#[tokio::test]
async fn approval_cancelled_by_a_stop_leaves_the_declined_command_cancelled() {
    let (provider, session, mut events, mut socket) = open_durable().await;
    let mut input = request(&session);
    input.permissions = Arc::new(CancelledApproval);
    start(&provider, &session, &mut socket, input, "native-turn").await;
    let command = "check-project";
    begin_command(&mut socket, &mut events, command).await;
    approval(&mut socket, command).await;
    let reply = receive(&mut socket).await;
    assert_eq!(reply.result.unwrap().decision, "cancel");
    let outcomes = command_results(&mut socket, &mut events, command).await;
    assert_eq!(outcomes, [ToolOutcome::Cancelled]);
    provider.shutdown(context()).await.unwrap();
}

/// A command the turn still waits on is foreground work, never a background terminal.
///
/// Codex can include a foreground command in its terminal list around a native interrupt.
#[tokio::test]
async fn terminal_inventory_omits_commands_of_unfinished_turns() {
    let (provider, session, mut events, mut socket) = open_durable().await;
    start(
        &provider,
        &session,
        &mut socket,
        request(&session),
        "native-turn",
    )
    .await;
    begin_command(&mut socket, &mut events, "check-project").await;
    let (result, _) = tokio::join!(
        provider.terminal_list(context(), &session.binding.id),
        answer_native_request(
            &mut socket,
            "thread/backgroundTerminals/list",
            Reply::Result(Terminals {
                data: [
                    Terminal {
                        process_id: "waited",
                        item_id: "waited-command",
                        command: "check-project"
                    },
                    Terminal {
                        process_id: "server",
                        item_id: "earlier-command",
                        command: "npm run dev"
                    },
                ],
                next_cursor: None
            })
        )
    );
    let inventory = result.unwrap();
    assert_eq!(
        inventory
            .terminal
            .iter()
            .map(|terminal| terminal.command.as_str())
            .collect::<Vec<_>>(),
        ["npm run dev"]
    );

    finish(&mut socket, &mut events, "native-turn", "completed").await;
    provider.shutdown(context()).await.unwrap();
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct Delegation {
    thread_id: &'static str,
    turn_id: &'static str,
    item: Child,
}

#[derive(Serialize)]
#[serde(tag = "type", rename = "subAgentActivity", rename_all = "camelCase")]
struct Child {
    model: Option<&'static str>,
    reasoning_effort: Option<&'static str>,
    id: &'static str,
    kind: &'static str,
    agent_thread_id: &'static str,
}

#[derive(Serialize)]
struct Callback {
    id: u64,
    method: &'static str,
    params: ToolRequest,
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct ToolRequest {
    thread_id: &'static str,
    turn_id: &'static str,
    call_id: &'static str,
    tool: &'static str,
    arguments: peer::Empty,
}

fn tool_call(
    id: u64,
    thread_id: &'static str,
    turn_id: &'static str,
    call_id: &'static str,
    tool: &'static str,
) -> Callback {
    Callback {
        id,
        method: "item/tool/call",
        params: ToolRequest {
            thread_id,
            turn_id,
            call_id,
            tool,
            arguments: peer::Empty {},
        },
    }
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct Terminals {
    data: [Terminal; 2],
    next_cursor: Option<String>,
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct Terminal {
    process_id: &'static str,
    item_id: &'static str,
    command: &'static str,
}
