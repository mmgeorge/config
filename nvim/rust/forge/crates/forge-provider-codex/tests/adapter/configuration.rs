//! Check configuration replacement and retained history ownership.
use super::*;

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct NativeStatus {
    name: &'static str,
    runtime_status: &'static str,
    tools: Vec<&'static str>,
}

#[derive(serde::Deserialize)]
#[serde(rename_all = "camelCase")]
struct DetailsQuery {
    server_name: String,
    thread_id: String,
}

#[derive(serde::Deserialize)]
struct SkillQuery {
    cwds: Vec<String>,
}

/// Ordinary resume and opening a durable fork both rebuild overrides from the original file.
#[tokio::test]
async fn resumed_role_receives_a_private_override_until_a_child_confirms_it() {
    let history = forge_provider_api::SessionHistory::Durable {
        resume: Some(forge_provider_api::ProviderSessionId::try_from(peer::THREAD.to_owned()).unwrap()),
    };
    let (provider, opened, _socket, _directory, _listener) =
        open_version(history, Some("codex/0.177.3"), true, true).await;
    let opened = opened.unwrap();
    let query = forge_provider_api::QueryContext::Binding(opened.binding.id.clone());
    let roles = provider.agent_definition_list(context(), query).await.unwrap().unwrap();
    let role = roles.iter().find(|role| role.name == "port-surveyor").unwrap();
    assert!(role.controls.model && role.controls.effort);
    assert!(role.applied.is_none());
    provider.shutdown(context()).await.unwrap();
}

/// Resolve editable role files without implying the running thread accepted them.
#[tokio::test]
async fn agent_files_follow_workspace_layers_and_refresh_for_bindings() {
    use forge_provider_api::catalog::{QueryContext, WorkspaceContext};
    let (provider, session, _events, _socket) = open_durable().await;
    let directory = std::path::Path::new(&session.workspace).join(".codex/agents");
    std::fs::create_dir_all(&directory).unwrap();
    let path = directory.join("charts.toml");
    std::fs::write(&path, "name = 'tide-reader'\ndeveloper_instructions = 'Read charts.'\nmodel = 'coastal'").unwrap();
    std::fs::write(directory.join("bad.toml"), "name = [").unwrap();
    let query = QueryContext::Workspace(WorkspaceContext { workspace: session.workspace.clone() });
    let roles = provider.agent_definition_list(context(), query).await.unwrap().unwrap();
    let role = roles.iter().find(|role| role.name == "tide-reader").unwrap();
    assert_eq!(role.path.as_ref(), Some(&path));
    assert_eq!(role.model.as_deref(), Some("coastal"));
    assert_eq!(role.enabled, None);
    assert!(!role.controls.model && !role.controls.effort);
    let scoped = QueryContext::Binding(session.binding.id.clone());
    let observed = provider.agent_definition_list(context(), scoped).await.unwrap().unwrap();
    let same = observed.iter().find(|role| role.name == "tide-reader").unwrap();
    assert!(!same.controls.model && !same.controls.effort);
    assert!(same.applied.is_none());
    std::fs::remove_file(&path).unwrap();
    let binding = QueryContext::Binding(session.binding.id.clone());
    let roles = provider.agent_definition_list(context(), binding).await.unwrap().unwrap();
    assert!(!roles.iter().any(|role| role.path.as_ref() == Some(&path)));
}

/// Resolve native skills in the requested workspace even when the server's cwd differs.
#[tokio::test]
async fn skill_discovery_queries_the_binding_workspace() {
    let (provider, session, _events, mut socket) = open_durable().await;
    let binding = forge_provider_api::catalog::QueryContext::Binding(session.binding.id.clone());
    #[derive(Serialize)]
    struct Report {
        skills: Vec<ReportedSkill>,
    }
    #[derive(Serialize)]
    struct ReportedSkill {
        name: &'static str,
        #[serde(skip_serializing_if = "Option::is_none")]
        enabled: Option<bool>,
    }
    let workspace = Report {
        skills: vec![
            ReportedSkill { name: "barometer", enabled: Some(false) },
            ReportedSkill { name: "wind", enabled: None },
            ReportedSkill { name: "rainfall", enabled: Some(true) },
        ],
    };
    let reply = Reply::Result(peer::Page {
        data: vec![workspace],
    });
    let (skills, request) = tokio::join!(
        provider.skill_list(context(), binding),
        answer_native_request(&mut socket, "skills/list", reply)
    );
    assert_eq!(request.parameters::<SkillQuery>().cwds, [session.workspace]);
    let skills = skills.unwrap();
    assert_eq!(skills[0].name, "barometer");
    assert!(!skills[0].enabled);
    assert_eq!(
        skills.iter().filter(|skill| skill.enabled).map(|skill| skill.name.as_str()).collect::<Vec<_>>(),
        ["rainfall"]
    );
    provider.shutdown(context()).await.unwrap();
}

/// Preserve native tool details and readiness without launching a private alias.
#[tokio::test]
async fn native_server_details_update_the_live_catalog() {
    use forge_provider_api::catalog::{McpQuery, McpStatus, QueryContext};

    let (provider, session, _events, mut socket) = open_durable().await;
    let binding = QueryContext::Binding(session.binding.id.clone());
    let query = McpQuery::Details {
        context: binding.clone(),
        name: "weather".into(),
    };
    let status = NativeStatus {
        name: "weather",
        runtime_status: "ready",
        tools: vec!["outlook"],
    };
    let reply = Reply::Result(peer::Page { data: vec![status] });
    let (details, request) = tokio::join!(
        provider.mcp_list(context(), query),
        answer_native_request(&mut socket, "mcpServerStatus/list", reply)
    );
    let request: DetailsQuery = request.parameters();
    assert_eq!(request.thread_id, peer::THREAD);
    assert_eq!(request.server_name, "weather");
    let details = details.unwrap();
    assert_eq!(details.len(), 1);
    assert_eq!(details[0].tools[0].name, "outlook");
    let rows = provider
        .mcp_list(context(), McpQuery::Observed(binding))
        .await
        .unwrap();
    let status = |name| rows.iter().find(|row| row.name == name).unwrap().status;
    assert_eq!(status("charts"), McpStatus::Disabled);
    assert_eq!(status("weather"), McpStatus::Connected);
    provider.shutdown(context()).await.unwrap();
}

/// Fail a replacement after the adapter has handed off observation.
async fn invalidate(
    provider: &impl Provider,
    session: &Session,
    socket: &mut Socket,
    reply: Reply<'_>,
) -> ProviderError {
    let peer = async {
        no_background_terminals(socket).await;
        let (stream, _) = session.listener.accept().await.unwrap();
        let mut replacement = tokio_tungstenite::accept_async(stream).await.unwrap();
        answer_native_request(
            &mut replacement,
            "initialize",
            Reply::Result(peer::Initialize {
                user_agent: Some("codex/0.167.0"),
            }),
        )
        .await;
        assert_eq!(receive(&mut replacement).await.method, "initialized");
        answer_native_request(&mut replacement, "config/read", reply).await;
        replacement
    };
    let (result, _replacement) = tokio::join!(
        provider.thread_configure(context(), &session.binding.id, configuration()),
        peer
    );
    result.expect_err("replacement must fail")
}

/// Keep native configuration text independent of observer ownership and effect classification.
#[tokio::test]
async fn provider_error_message_survives_configuration_handoff() {
    use forge_provider_api::{FailureDisposition, ProviderPhase};

    for message in [None, Some("configuration refused")] {
        let (provider, session, _events, mut socket) = open_durable().await;
        let reply = error(-32602, message);
        let (result, _) = tokio::join!(
            provider.thread_configure(context(), &session.binding.id, configuration()),
            answer_native_request(&mut socket, "thread/backgroundTerminals/list", reply)
        );
        let preflight = result.expect_err("preflight must fail");
        assert_eq!(preflight.message(), message);
        let failure = preflight.primary_failure().unwrap();
        assert_eq!(failure.operation(), ProviderOperation::ThreadConfigure);
        assert_eq!(failure.phase(), ProviderPhase::Admission);
        assert_eq!(failure.disposition(), FailureDisposition::Unchanged);

        let invalidated = invalidate(&provider, &session, &mut socket, reply).await;
        assert_eq!(invalidated.message(), message);
        let failure = invalidated.primary_failure().unwrap();
        assert_eq!(failure.operation(), ProviderOperation::ThreadConfigure);
        assert_eq!(failure.phase(), ProviderPhase::Observation);
        assert_eq!(failure.disposition(), FailureDisposition::Invalidated);
        assert!(
            provider
                .terminal_list(context(), &session.binding.id)
                .await
                .is_err()
        );
        provider.shutdown(context()).await.unwrap();
    }
}

/// Concurrent resumes under different owners cannot acquire the same retained durable history.
#[tokio::test]
async fn duplicate_resume_is_excluded_until_invalidated_history_owner_is_collected() {
    let (provider, session, _events, mut socket) = open_durable().await;
    invalidate(
        &provider,
        &session,
        &mut socket,
        error(-32602, Some("configuration refused")),
    )
    .await;
    let request = |owner| SessionRequest {
        thread_id: (forge_provider_api::testing::root_thread(owner)).clone(),
        mode: forge_provider_api::SessionMode::Interactive,
        workspace: "workspace".into(),
        history: forge_provider_api::SessionHistory::Durable {
            resume: session.binding.provider_session_id.clone(),
        },
        configuration: forge_provider_api::SessionConfiguration {
            model: ModelSelection::default(),
            access: AccessPolicy::default(),
            approval: ApprovalMode::Ask,
            resources: Default::default(),
        },
        resource_lease: None,
        tools: Vec::new(),
        tool_endpoint: None,
        system_instructions: String::new(),
    };
    let (first, second) = tokio::select! {
        opened = async {tokio::join!(
        provider.thread_open(context(), request("first-owner")),
        provider.thread_open(context(), request("second-owner")))} => opened,
        connection = session.listener.accept() => panic!("duplicate resume reached the native peer: {connection:?}"),
    };
    for opened in [first, second] {
        let error = match opened {
            Ok(_) => panic!("duplicate writable history binding admitted"),
            Err(error) => error,
        };
        assert!(
            matches!(error, ProviderError::Failure { failure, .. } if failure.operation() == ProviderOperation::ThreadOpen && failure.kind() == ProviderFailureKind::ResourceConflict)
        );
    }
    provider.shutdown(context()).await.unwrap();
}
