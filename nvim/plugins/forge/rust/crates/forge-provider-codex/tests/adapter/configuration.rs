//! Check live configuration, replacement, and retained history ownership.
use super::*;

#[derive(serde::Deserialize)]
#[serde(rename_all = "camelCase")]
struct SettingsUpdate {
    thread_id: String,
    model: Option<String>,
    effort: Option<String>,
    sandbox_policy: Option<UpdateSandbox>,
}

#[derive(Debug, PartialEq, Eq, serde::Deserialize)]
#[serde(tag = "type", rename_all = "camelCase")]
enum UpdateSandbox {
    DangerFullAccess,
}

#[tokio::test]
async fn configures_existing_codex_thread_without_replacing_its_socket() {
    let (provider, session, _events, mut socket) = open_durable().await;
    let mut updated = configuration();
    updated.model.model = Some("native-model".into());
    updated.access.sandbox = false;
    let peer = async {
        no_background_terminals(&mut socket).await;
        let frame = answer_native_request(&mut socket, "thread/settings/update", ACK).await;
        let request: SettingsUpdate = frame.parameters();
        assert_eq!(request.thread_id, peer::THREAD);
        assert_eq!(request.model.as_deref(), Some("native-model"));
        assert_eq!(request.effort.as_deref(), Some("low"));
        assert_eq!(
            request.sandbox_policy,
            Some(UpdateSandbox::DangerFullAccess)
        );
    };
    let (configured, ()) = tokio::join!(
        provider.thread_configure(context(), &session.binding.id, updated.clone()),
        peer
    );
    assert_eq!(configured.unwrap().configuration, updated);
    provider.shutdown(context()).await.unwrap();
}

#[tokio::test]
async fn changes_codex_read_scope_without_a_native_request() {
    let (provider, session, _events, mut socket) = open_durable().await;
    let mut desired = configuration();
    desired.access.read_access = forge_provider_api::access::DirectoryScope::Full;
    let configured = tokio::select! {
        result = provider.thread_configure(context(), &session.binding.id, desired.clone()) => result.unwrap(),
        request = receive(&mut socket) => panic!("unexpected native request {}", request.method),
        connection = session.listener.accept() => panic!("unexpected connection {connection:?}"),
    };
    assert_eq!(configured.configuration, desired);
    provider.shutdown(context()).await.unwrap();
}

#[tokio::test]
async fn rejected_live_codex_update_preserves_the_existing_binding() {
    use forge_provider_api::FailureDisposition;
    let (provider, session, _events, mut socket) = open_durable().await;
    let mut updated = configuration();
    updated.model.model = Some("native-model".into());
    let (result, _) = tokio::join!(
        provider.thread_configure(context(), &session.binding.id, updated.clone()),
        answer_native_request(
            &mut socket,
            "thread/settings/update",
            error(-32602, Some("model refused"))
        )
    );
    let error = result.unwrap_err();
    assert_eq!(error.message(), Some("model refused"));
    assert_eq!(
        error.primary_failure().unwrap().disposition(),
        FailureDisposition::Unchanged
    );
    let (retry, _) = tokio::join!(
        provider.thread_configure(context(), &session.binding.id, updated),
        answer_native_request(&mut socket, "thread/settings/update", ACK)
    );
    retry.unwrap();
    provider.shutdown(context()).await.unwrap();
}

#[tokio::test]
async fn malformed_live_codex_update_reply_invalidates_configuration() {
    use forge_provider_api::FailureDisposition;
    let (provider, session, _events, mut socket) = open_durable().await;
    let mut updated = configuration();
    updated.model.model = Some("native-model".into());
    let (result, _) = tokio::join!(
        provider.thread_configure(context(), &session.binding.id, updated),
        answer_native_request(&mut socket, "thread/settings/update", Reply::Result(42))
    );
    let error = result.unwrap_err();
    let failure = error.primary_failure().unwrap();
    assert_eq!(failure.disposition(), FailureDisposition::Invalidated);
    provider.shutdown(context()).await.unwrap();
}

#[tokio::test]
async fn mixed_codex_settings_resume_history_in_one_configuration_step() {
    let history = forge_provider_api::ProviderSessionId::try_from(peer::THREAD.to_owned()).unwrap();
    let (provider, session, _events, mut socket) =
        open(forge_provider_api::SessionHistory::Durable {
            resume: Some(history),
        })
        .await;
    let mut desired = resource_configuration();
    desired.model.model = Some("native-model".into());
    let peer = async {
        no_background_terminals(&mut socket).await;
        let mut replacement = replacement_socket(&session).await;
        answer_native_request(&mut replacement, "config/read", peer::native_settings()).await;
        #[derive(Serialize)]
        struct Subscription {
            status: &'static str,
        }
        answer_native_request(
            &mut socket,
            "thread/unsubscribe",
            Reply::Result(Subscription {
                status: "unsubscribed",
            }),
        )
        .await;
        answer_native_request(&mut socket, "thread/loaded/list", empty_page()).await;
        let resumed =
            answer_native_request(&mut replacement, "thread/resume", opened(peer::THREAD)).await;
        let resources = resumed.parameters::<peer::ThreadSettings>().config;
        assert!(
            resources
                .skills
                .unwrap()
                .config
                .iter()
                .any(|skill| skill.name == "dock-check" && !skill.enabled)
        );
        replacement
    };
    let (result, _replacement) = tokio::join!(
        provider.thread_configure(context(), &session.binding.id, desired.clone()),
        peer
    );
    assert_eq!(result.unwrap().configuration, desired);
    provider.shutdown(context()).await.unwrap();
}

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

/// Workspace discovery reuses models observed while opening the conversation.
#[tokio::test]
async fn workspace_models_reuse_the_initialized_catalog_without_opening_a_socket() {
    let (provider, session, _events, _socket) = open_durable().await;
    let query = forge_provider_api::QueryContext::Workspace(
        forge_provider_api::catalog::WorkspaceContext {
            workspace: session.workspace.clone(),
        },
    );
    let models = tokio::select! {
        result = provider.model_list(context(), query) => result.unwrap(),
        _ = session.listener.accept() => panic!("cached discovery opened another connection"),
    };
    assert_eq!(models.len(), 1);
    assert_eq!(models[0].id, "native-model");
    provider.shutdown(context()).await.unwrap();
}

/// A new registry lease can read the catalog after its dedicated predecessor shuts down.
#[tokio::test]
async fn dedicated_registry_leases_reuse_the_same_catalog() {
    use forge_provider_api::{
        ProviderLaunch, QueryContext,
        catalog::WorkspaceContext,
        registration::{ProviderDefinition, ProviderInstance, ProviderResources},
        registry::{ProviderCatalog, ProviderInstanceRegistry, ProviderPurpose},
    };

    fn open_local(
        launch: ProviderLaunch,
        _: std::path::PathBuf,
        resources: ProviderResources,
    ) -> Result<ProviderInstance, ProviderError> {
        let port = launch.command[1].parse().unwrap();
        Ok(ProviderInstance {
            adapter: Arc::new(forge_provider_codex::local_app_server(port, resources)),
            test_control: None,
        })
    }

    const PROVIDERS: &[ProviderDefinition] = &[ProviderDefinition {
        create: open_local,
        ..forge_provider_codex::REGISTRATION
    }];
    let registry = ProviderInstanceRegistry::from(ProviderCatalog::new(PROVIDERS).unwrap());
    let listener = TcpListener::bind("127.0.0.1:0").await.unwrap();
    let directory = tempfile::tempdir().unwrap();
    let launch = ProviderLaunch {
        kind: forge_provider_codex::REGISTRATION.identity(),
        command: vec![
            "codex".into(),
            listener.local_addr().unwrap().port().to_string(),
        ],
    };
    let acquire = || {
        registry
            .acquire(
                launch.clone(),
                directory.path().join("runtime"),
                directory.path(),
                ProviderPurpose::Discovery,
            )
            .unwrap()
    };
    let query = QueryContext::Workspace(WorkspaceContext {
        workspace: directory.path().to_string_lossy().into_owned(),
    });
    let first = acquire();
    let peer = async {
        let (stream, _) = listener.accept().await.unwrap();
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
        answer_native_request(&mut socket, "model/list", peer::models()).await;
        socket
    };
    let (models, _socket) = tokio::join!(first.adapter().model_list(context(), query.clone()), peer);
    let models = models.unwrap();
    assert_eq!(models[0].id, "native-model");
    first.adapter().shutdown(context()).await.unwrap();

    let second = acquire();
    assert!(!Arc::ptr_eq(first.adapter(), second.adapter()));
    let cached = tokio::select! {
        result = second.adapter().model_list(context(), query) => result.unwrap(),
        _ = listener.accept() => panic!("second lease reopened the discovery connection"),
    };
    assert_eq!(cached[0].id, models[0].id);
    second.adapter().shutdown(context()).await.unwrap();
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
        let mut replacement = replacement_socket(session).await;
        answer_native_request(&mut replacement, "config/read", reply).await;
        replacement
    };
    let (result, _replacement) = tokio::join!(
        provider.thread_configure(context(), &session.binding.id, resource_configuration()),
        peer
    );
    result.expect_err("replacement must fail")
}

async fn replacement_socket(session: &Session) -> Socket {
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
    replacement
}

fn resource_configuration() -> forge_provider_api::SessionConfiguration {
    let mut configuration = configuration();
    configuration
        .resources
        .skill_overrides
        .insert("dock-check".into(), false);
    configuration
}

/// Keep native configuration text independent of observer ownership and effect classification.
#[tokio::test]
async fn provider_error_message_survives_configuration_handoff() {
    use forge_provider_api::{FailureDisposition, ProviderPhase};

    for message in [None, Some("configuration refused")] {
        let (provider, session, _events, mut socket) = open_durable().await;
        let reply = error(-32602, message);
        let (result, _) = tokio::join!(
            provider.thread_configure(context(), &session.binding.id, resource_configuration()),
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
