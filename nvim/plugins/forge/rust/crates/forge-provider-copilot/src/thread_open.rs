use super::client::CopilotClient;
use super::thread::CopilotThread;
use super::workspace_config::CopilotConfig;
use crate::provider::callbacks::CallbackRouter;
use copilot_sdk::handler::{DenyAllHandler, PermissionHandler};
use copilot_sdk::session_events::ReasoningSummary;
use copilot_sdk::types::{AutopilotOptions, MemoryConfiguration, ToolSearchConfig};
use copilot_sdk::{CreateSessionOptions, ResumeSessionOptions, SessionId, SystemMessageConfig};
use forge_provider_api::host_tools::ToolDefinition;
use forge_provider_api::{
    ProviderError, ProviderErrorKind, ProviderOperation, ProviderOperationError,
};
use forge_provider_runtime::error::LockUnpoisoned;
use forge_provider_runtime::running_operation;
use std::path::PathBuf;
use std::sync::Arc;

/// Keep Forge-owned workflows separate from native delegation controls.
const EXCLUDED_NATIVE_TOOLS: &[&str] = &[
    "builtin:ask_user",
    "builtin:exit_plan_mode",
    "builtin:task_complete",
];

const DELEGATION_TOOLS: &[&str] = &[
    "builtin:task",
    "builtin:read_agent",
    "builtin:write_agent",
    "builtin:list_agents",
    "builtin:send_inbox",
    "builtin:context_board",
    "builtin:search_code_subagent",
];

/// Use identical exclusions for fresh and resumed sessions.
pub(crate) fn excluded_tools(native_agents: bool) -> Vec<String> {
    let delegation = if native_agents {
        &[][..]
    } else {
        DELEGATION_TOOLS
    };
    EXCLUDED_NATIVE_TOOLS
        .iter()
        .chain(delegation)
        .map(|name| (*name).to_owned())
        .collect()
}

/// Collect only explicit exclusions. Native policy still controls inherited defaults.
pub(crate) fn excluded(
    overrides: &std::collections::BTreeMap<String, bool>,
) -> Option<Vec<String>> {
    let names = overrides
        .iter()
        .filter(|(_, enabled)| !**enabled)
        .map(|(name, _)| name.clone())
        .collect::<Vec<_>>();
    (!names.is_empty()).then_some(names)
}

/// Inputs for creating or resuming a Copilot session.
pub(crate) struct ThreadOpenOptions {
    /// Suppress every inherited source and persist no temporary history.
    pub(crate) isolated_text: bool,
    pub(crate) native_session_id: Option<String>,
    pub(crate) model: Option<String>,
    pub(crate) reasoning_effort: Option<String>,
    pub(crate) context_tier: Option<String>,
    pub(crate) workspace: PathBuf,
    pub(crate) system_message: String,
    pub(crate) resources: forge_provider_api::ResourceOverrides,
    pub(crate) tools: Vec<ToolDefinition>,
    pub(crate) native_callbacks: Arc<CallbackRouter>,
}

/// Create or resume the native session, subscribing to its events before it starts.
///
/// The caller must keep the session, apply its settings with [`apply_settings`], and disconnect it
/// even if a later step fails.
pub(crate) async fn open(
    client: &CopilotClient,
    options: &ThreadOpenOptions,
    correlation_id: &str,
) -> Result<CopilotThread, ProviderError> {
    running_operation::check()?;
    client.ensure_healthy()?;
    let native_id = options
        .native_session_id
        .clone()
        .unwrap_or_else(|| uuid::Uuid::new_v4().to_string());
    let config = session_options(client, options, &native_id).await?;
    running_operation::check()?;
    let (method, prepared) = if options.native_session_id.is_some() {
        let config = resume_options(SessionId::new(native_id.clone()), config);
        (
            "session.resume",
            client.inner.prepare_resume_session(config),
        )
    } else {
        ("session.create", client.inner.prepare_session(config))
    };
    let prepared = prepared.map_err(|error| startup_failure(error.into()))?;
    let mut events = crate::events::stream::SessionEventStream::from_subscription(
        prepared.subscribe(),
        native_id,
        correlation_id.to_owned(),
    );
    let started = match running_operation::start_mutation() {
        Ok(()) => crate::transport::request::typed(method, prepared.start())
            .await
            .map_err(|error| start_failure(client, error)),
        Err(error) => Err(error),
    };
    events.finish_startup(started.is_ok());
    let session = match started {
        Ok(session) => session,
        Err(cause) => {
            return Err(match events.close().await {
                Ok(()) => cause,
                Err(cleanup) => {
                    cause.with_secondary(super::error::subscription_cleanup_failure(cleanup))
                }
            });
        }
    };
    let generation = client.generation.clone();
    Ok(CopilotThread {
        agent_settings: Default::default(),
        sdk_session: Arc::new(session),
        events: crate::events::intake::SessionIntake::new(events, generation.clone()),
        generation,
        instructions: Default::default(),
        disabled_instruction_sources: Default::default(),
    })
}

/// Apply instruction exclusions and agent overrides, which Copilot accepts only after startup.
pub(crate) async fn apply_settings(
    thread: &CopilotThread,
    options: &ThreadOpenOptions,
) -> Result<(), ProviderError> {
    if options.isolated_text {
        return Ok(());
    }
    let disabled = super::workspace_config::apply_exclusions(
        &options.workspace,
        &thread.sdk_session,
        &options.resources.copilot_instruction_exclusions,
        options.native_session_id.is_some(),
    )
    .await
    .map_err(workspace_config_failure)?;
    *thread.disabled_instruction_sources.lock_unpoisoned() = disabled;
    if options.resources.native_agents {
        crate::agent_settings::apply_agents(
                thread,
                &options.resources.agent_overrides,
                ProviderOperation::ThreadOpen,
            )
            .await?;
    }
    Ok(())
}

/// Build the settings shared by created and resumed sessions.
async fn session_options(
    client: &CopilotClient,
    options: &ThreadOpenOptions,
    native_id: &str,
) -> Result<CreateSessionOptions, ProviderError> {
    let isolated = options.isolated_text;
    let resources = &options.resources;
    let callbacks = &options.native_callbacks;
    let mut config = CreateSessionOptions::default();
    config.session_id = Some(SessionId::new(native_id));
    config.events.buffer_capacity = Some(forge_protocol::MAX_PENDING_FRAMES);
    config.events.streaming = Some(true);
    config.events.include_sub_agent_streaming_events = Some(true);
    config.execution.autopilot = Some(AutopilotOptions {
        continuation_enabled: Some(false),
        max_continues: Some(0),
    });
    config.model = options.model.clone();
    config.inference.reasoning_effort = options.reasoning_effort.clone();
    config.inference.reasoning_summary = Some(ReasoningSummary::Concise);
    config.inference.context_tier = options.context_tier.clone();
    config.system_message = Some(
        SystemMessageConfig::new()
            .with_mode(if isolated { "replace" } else { "append" })
            .with_content(options.system_message.clone()),
    );
    config.working_directory = Some(options.workspace.clone());
    config.state.memory = Some(MemoryConfiguration::disabled());
    config.enable_config_discovery = Some(!isolated);
    config.instructions.on_demand_discovery = Some(!isolated);
    config.tools.excluded_tools = Some(excluded_tools(resources.native_agents && !isolated));
    config.tools.search = Some(ToolSearchConfig::new().with_enabled(false));
    config.skills.disabled_skills = excluded(&resources.skill_overrides);
    if isolated {
        isolate(&mut config);
        config.mcp.disabled_servers = Some(inherited_servers(client, &options.workspace).await?);
        return Ok(config);
    }
    config.mcp.disabled_servers = excluded(&resources.mcp_overrides);
    let workspace_config = running_operation::wait(CopilotConfig::load(&options.workspace))
        .await?
        .map_err(workspace_config_failure)?;
    config.instructions.directories = workspace_config
        .instruction_directories()
        .map(<[_]>::to_vec);
    config.tools.definitions = Some(session_tools(client, options, native_id).await?);
    config.permissions.on_request = Some(crate::tools::permissions::handler(callbacks.clone()));
    config.hooks.handlers = Some(crate::tools::permissions::checkpoint_hooks(
        callbacks.clone(),
    ));
    Ok(config)
}

/// Remove every inherited capability from a private text generation.
fn isolate(config: &mut CreateSessionOptions) {
    let deny_all: Arc<dyn PermissionHandler> = Arc::new(DenyAllHandler);
    config.permissions.on_request = Some(deny_all);
    config.tools.available_tools = Some(Vec::new());
    config.tools.definitions = Some(Vec::new());
    config.skills.enabled = Some(false);
    config.hooks.enable_repository_hooks = Some(false);
    config.hooks.enable_host_hooks = Some(false);
    config.instructions.skip_custom_instructions = Some(true);
    config.mcp.servers = Some(Default::default());
    config.state.enable_cross_session_store = Some(false);
    config.github.telemetry_enabled = Some(false);
}

/// Name every configured MCP server, so an isolated session excludes it before any handshake.
async fn inherited_servers(
    client: &CopilotClient,
    workspace: &std::path::Path,
) -> Result<Vec<String>, ProviderError> {
    let mut names = running_operation::wait(client.discover_mcp(&workspace.to_string_lossy()))
        .await??
        .into_iter()
        .map(|server| server.name)
        .collect::<Vec<_>>();
    names.sort();
    names.dedup();
    Ok(names)
}

/// Expose the host's tools and the binding's shell helper to the model.
async fn session_tools(
    client: &CopilotClient,
    options: &ThreadOpenOptions,
    native_id: &str,
) -> Result<Vec<copilot_sdk::Tool>, ProviderError> {
    let callbacks = &options.native_callbacks;
    let mut tools = crate::tools::forge::tool_list(options.tools.clone(), callbacks.clone());
    if let Some(shell) = callbacks.shell() {
        shell
            .set_connection(client.clone(), options.workspace.clone(), native_id)
            .await?;
        tools.extend(crate::tools::shell_tools::tools(shell));
    }
    Ok(tools)
}

/// Resume saved history with the settings of a new session, without restarting its pending work.
fn resume_options(id: SessionId, config: CreateSessionOptions) -> ResumeSessionOptions {
    let mut resumed = ResumeSessionOptions::new(id);
    resumed.suppress_resume_event = Some(true);
    resumed.continue_pending_work = Some(false);
    resumed.events = config.events;
    resumed.execution = config.execution;
    resumed.model = config.model;
    resumed.inference = config.inference;
    resumed.system_message = config.system_message;
    resumed.working_directory = config.working_directory;
    resumed.state = config.state;
    resumed.enable_config_discovery = config.enable_config_discovery;
    resumed.instructions.on_demand_discovery = config.instructions.on_demand_discovery;
    resumed.instructions.directories = config.instructions.directories;
    resumed.instructions.skip_custom_instructions = config.instructions.skip_custom_instructions;
    resumed.tools = config.tools;
    resumed.skills = config.skills;
    resumed.mcp = config.mcp;
    resumed.permissions = config.permissions;
    resumed.hooks = config.hooks;
    resumed.github = config.github;
    resumed
}

/// Distinguish missing history and a lost client from a session that Copilot refused to start.
fn start_failure(client: &CopilotClient, error: copilot_sdk::Error) -> ProviderError {
    use copilot_sdk::{ErrorKind, SessionErrorKind};
    if matches!(
        error.kind(),
        ErrorKind::Session(SessionErrorKind::NotFound(_))
    ) {
        return super::error::sdk_failure(
            ProviderOperation::ThreadOpen,
            ProviderErrorKind::SessionMissing,
            error,
        );
    }
    match client.ensure_healthy() {
        Ok(()) => startup_failure(error.into()),
        Err(lost) => lost,
    }
}

/// Keep only SDK-provided message text from a failed native open.
fn startup_failure(error: crate::CopilotError) -> ProviderError {
    super::error::contextual_failure(
        ProviderOperation::ThreadOpen,
        ProviderErrorKind::Initialization,
        error,
    )
}

/// Report a workspace config failure without forwarding a native response body.
pub(super) fn workspace_config_failure(error: crate::CopilotError) -> ProviderError {
    let error = match error.into_provider() {
        Ok(error) => return error,
        Err(error) => error,
    };
    if matches!(error.kind(), crate::CopilotError::Sdk(_)) {
        return startup_failure(error);
    }
    ProviderError::from_failure(
        ProviderOperationError::new(
            ProviderOperation::ThreadOpen,
            ProviderErrorKind::Initialization,
        ),
        Some(error.to_string()),
    )
}

/// Confirm the native instruction policy before publishing an isolated binding.
/// The SDK applies this flag after create, but does not check the response's success field.
pub(super) async fn confirm_isolated_instructions(
    session: &super::thread::CopilotThread,
) -> Result<(), ProviderError> {
    running_operation::check()?;
    let patch = copilot_sdk::rpc::SessionUpdateOptionsParams {
        instructions: Some(copilot_sdk::rpc::SessionUpdateInstructionOptions {
            skip_custom_instructions: Some(true),
            ..Default::default()
        }),
        ..Default::default()
    };
    let result = crate::transport::request::typed(
        "session.options.update",
        session.sdk_session.rpc().options().update(patch),
    )
    .await
    .map_err(|error| {
        ProviderError::from_failure(
            ProviderOperationError::new(ProviderOperation::ThreadOpen, ProviderErrorKind::Policy)
                .at_phase(
                    forge_provider_api::ProviderPhase::TransportSetup,
                    forge_provider_api::FailureDisposition::Invalidated,
                ),
            super::error::sdk_message(&error).map(str::to_owned),
        )
    })?;
    if !result.success {
        return Err(ProviderError::from(
            ProviderOperationError::new(ProviderOperation::ThreadOpen, ProviderErrorKind::Policy)
                .at_phase(
                    forge_provider_api::ProviderPhase::TransportSetup,
                    forge_provider_api::FailureDisposition::Invalidated,
                ),
        ));
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{client::CopilotClient, test_peer};

    /// Start with no selected resources or inherited workspace settings.
    fn options(workspace: PathBuf) -> ThreadOpenOptions {
        ThreadOpenOptions {
            isolated_text: false,
            native_session_id: None,
            model: None,
            reasoning_effort: None,
            context_tier: None,
            workspace,
            system_message: String::new(),
            resources: Default::default(),
            tools: Vec::new(),
            native_callbacks: Default::default(),
        }
    }

    /// Keep the SDK framing and the production session handshake in the same fixture.
    async fn start(
        options: ThreadOpenOptions,
        handler: impl FnMut(&crate::test_peer::Request) -> Vec<test_peer::Outbound> + Send + 'static,
    ) -> (
        Result<crate::thread::CopilotThread, ProviderError>,
        CopilotClient,
        test_peer::SdkPeer,
    ) {
        let (reader, writer, peer) = test_peer::streams(handler);
        let native = copilot_sdk::Client::from_streams(
            copilot_sdk::ClientMode::CodingAgent,
            reader,
            writer,
            options.workspace.clone(),
        )
        .unwrap();
        let client = CopilotClient::new(native, None);
        let session = async {
            let thread = open(&client, &options, "startup-fixture").await?;
            apply_settings(&thread, &options).await?;
            Ok::<_, ProviderError>(thread)
        }
        .await;
        (session, client, peer)
    }

    /// Exercise the SDK replacement semantics without modifying persisted agent defaults.
    #[tokio::test]
    async fn live_agent_overrides_preserve_defaults_and_send_updates() {
        use copilot_sdk::rpc::{
            AgentInfo, AgentInfoSource, AgentList, AgentModelPolicy, SubagentSettingsConfig,
            SubagentSettingsEntry, ToolsGetSubagentSettingsResult, UpdateSubagentSettingsRequest,
        };
        let root = tempfile::tempdir().unwrap();
        let mut options = options(root.path().to_owned());
        options.resources.native_agents = true;
        let mut selection = std::collections::BTreeMap::from([(
            "miller".to_owned(),
            forge_provider_api::AgentOverride {
                source: None,
                enabled: Some(false),
                model: Some("wheat".into()),
                effort: Some("low".into()),
            },
        )]);
        options.resources.agent_overrides = selection.clone();
        let original = SubagentSettingsConfig {
            max_depth: Some(3),
            disabled_subagents: Some(vec!["baker".into()]),
            agents: Some(
                [(
                    "miller".into(),
                    SubagentSettingsEntry {
                        model: Some("rye".into()),
                        auto_invoke: Some(false),
                        ..Default::default()
                    },
                )]
                .into(),
            ),
            ..Default::default()
        };
        let mut current = original.clone();
        let mut updates = 0;
        let (session, client, peer) = start(options, move |request| {
            vec![match request.method.as_str() {
                "session.create" => test_peer::response(request, test_peer::opened(request, None)),
                "session.agent.list" => {
                    let hidden = current
                        .disabled_subagents
                        .as_ref()
                        .unwrap()
                        .iter()
                        .any(|name| name == "miller");
                    test_peer::response(
                        request,
                        AgentList {
                            agents: if hidden {
                                vec![]
                            } else {
                                vec![AgentInfo {
                                    name: "miller".into(),
                                    id: "miller".into(),
                                    source: Some(AgentInfoSource::Builtin),
                                    ..Default::default()
                                }]
                            },
                        },
                    )
                }
                "session.tools.getSubagentSettings" => test_peer::response(
                    request,
                    ToolsGetSubagentSettingsResult {
                        subagents: Some(current.clone()),
                    },
                ),
                "session.tools.updateSubagentSettings" => {
                    let change = request.params::<UpdateSubagentSettingsRequest>().subagents;
                    updates += 1;
                    if updates == 3 {
                        assert!(change.is_none());
                    } else {
                        let block = change.as_ref().unwrap();
                        assert_eq!(block.max_depth, Some(3));
                        let item = &block.agents.as_ref().unwrap()["miller"];
                        assert_eq!(item.auto_invoke, Some(false));
                        assert_eq!(item.model.as_deref(), Some("wheat"));
                        assert_eq!(item.model_policy, Some(AgentModelPolicy::Required));
                        if updates == 1 {
                            assert_eq!(item.effort_level.as_deref(), Some("low"));
                            assert_eq!(
                                block.disabled_subagents.as_ref().unwrap(),
                                &["baker", "miller"]
                            );
                        } else {
                            assert!(item.effort_level.is_none());
                            assert_eq!(block.disabled_subagents.as_ref().unwrap(), &["baker"]);
                        }
                    }
                    current = change.unwrap_or_else(|| original.clone());
                    test_peer::response(request, test_peer::Empty {})
                }
                "session.detach" => test_peer::response(request, test_peer::success()),
                _ => panic!("unexpected SDK method {}", request.method),
            }]
        })
        .await;
        let session = session.unwrap();
        let mut roles = Vec::new();
        session.agent_settings.lock().await.describe(&mut roles);
        assert_eq!(roles[0].name, "miller");
        assert!(roles[0].applied.is_none());
        let old = session.agent_settings.lock().await.child_models();
        let choice = selection.get_mut("miller").unwrap();
        choice.effort = None;
        choice.enabled = None;
        crate::agent_settings::apply_agents(&session, &selection, ProviderOperation::ThreadConfigure)
            .await
            .unwrap();
        old.record("miller", "wheat".into(), Some("low".into()));
        let settings = session.agent_settings.lock().await;
        settings.describe(&mut roles);
        assert!(roles[0].applied.is_none());
        settings
            .child_models()
            .record("miller", "wheat".into(), None);
        settings.describe(&mut roles);
        assert_eq!(roles[0].applied.as_ref(), selection.get("miller"));
        drop(settings);
        crate::agent_settings::apply_agents(&session, &Default::default(), ProviderOperation::TurnStart)
            .await
            .unwrap();
        session.disconnect().await.unwrap();
        client.stop().await.unwrap();
        let requests = peer.collected().await;
        assert_eq!(
            requests
                .iter()
                .filter(|r| r.method == "session.tools.updateSubagentSettings")
                .count(),
            3
        );
    }

    /// Apply explicit exclusions at startup while retaining native discovery for chat.
    #[tokio::test]
    async fn create_and_resume_apply_resource_selection_before_use() {
        let fixture = tempfile::tempdir().unwrap();
        let workspace = fixture.path().join("checkout");
        let config = workspace.join(".forge");
        let shared = fixture.path().join("shared/.github/instructions");
        std::fs::create_dir_all(&config).unwrap();
        std::fs::create_dir_all(&shared).unwrap();
        std::fs::write(
            config.join("config.toml"),
            r#"
[providers.copilot.instructions]
include = ["../../shared/.github/instructions"]
"#,
        )
        .unwrap();
        let shared = dunce::canonicalize(shared).unwrap();
        let workspace = dunce::canonicalize(workspace).unwrap();
        for resumed in [false, true] {
            for (isolated, selected) in [(false, true), (false, false), (true, true)] {
                let mut options = options(workspace.clone());
                options.isolated_text = isolated;
                options.resources.native_agents = selected;
                options.native_session_id = resumed.then(|| "saved-session".to_owned());
                if selected {
                    options.resources.mcp_overrides =
                        [("selected".into(), false), ("workspace-extra".into(), true)].into();
                    options.resources.skill_overrides = [("tidy".into(), false)].into();
                }
                if !isolated {
                    options.resources.copilot_instruction_exclusions = [
                        ".github/copilot-instructions.md",
                        ".github/instructions/general.instructions.md",
                    ]
                    .into_iter()
                    .map(|path| workspace.join(path).to_string_lossy().into_owned())
                    .collect();
                }
                #[derive(serde::Serialize)]
                struct Server {
                    name: &'static str,
                    source: &'static str,
                    enabled: bool,
                }
                #[derive(serde::Serialize)]
                struct Servers {
                    servers: [Server; 3],
                }
                #[derive(serde::Serialize)]
                #[serde(rename_all = "camelCase")]
                struct Source {
                    id: &'static str,
                    source_path: String,
                    label: &'static str,
                    location: &'static str,
                    #[serde(rename = "type")]
                    kind: &'static str,
                    content: &'static str,
                    apply_to: Option<[&'static str; 1]>,
                }
                #[derive(serde::Serialize)]
                struct Sources {
                    sources: [Source; 5],
                }
                let shared_source = shared.join("general.instructions.md");
                let (session, client, peer) = start(options, move |request| {
                    let result = match request.method.as_str() {
                        "mcp.discover" => test_peer::response(
                            request,
                            Servers {
                                servers: [
                                    ("github", "builtin"),
                                    ("selected", "user"),
                                    ("workspace-extra", "workspace"),
                                ]
                                .map(|(name, source)| Server {
                                    name,
                                    source,
                                    enabled: true,
                                }),
                            },
                        ),
                        "session.create" | "session.resume" => {
                            test_peer::response(request, crate::test_peer::opened(request, None))
                        }
                        "session.skills.reload" => {
                            test_peer::response(request, test_peer::Empty {})
                        }
                        "session.instructions.getSources" => {
                            let sources = [
                                ("root", ".github/copilot-instructions.md".into(), None),
                                (
                                    "scoped",
                                    ".github/instructions/nested/code.instructions.md".into(),
                                    Some(["**/*.ts"]),
                                ),
                                (
                                    "top",
                                    ".github/instructions/general.instructions.md".into(),
                                    None,
                                ),
                                ("shared", shared_source.to_string_lossy().into_owned(), None),
                                ("agents", "AGENTS.md".into(), None),
                            ]
                            .map(|(id, path, apply_to)| Source {
                                id,
                                source_path: path,
                                label: id,
                                location: "repository",
                                kind: "path-specific",
                                content: "",
                                apply_to,
                            });
                            test_peer::response(request, Sources { sources })
                        }
                        "session.options.update" | "session.detach" => {
                            test_peer::response(request, crate::test_peer::success())
                        }
                        method => panic!("unexpected session setup request: {method}"),
                    };
                    vec![result]
                })
                .await;
                let session = session.unwrap();
                assert!(
                    !session
                        .disabled_instruction_sources
                        .lock()
                        .unwrap()
                        .contains("scoped")
                );
                session.disconnect().await.unwrap();
                client.stop().await.unwrap();
                let requests = peer.collected().await;
                let open = if isolated {
                    assert_eq!(requests[0].method, "mcp.discover");
                    &requests[1]
                } else {
                    &requests[0]
                };
                assert_eq!(
                    open.method,
                    if resumed {
                        "session.resume"
                    } else {
                        "session.create"
                    }
                );
                #[derive(serde::Deserialize)]
                #[serde(rename_all = "camelCase")]
                struct OpenMcp {
                    disabled_servers: Option<Vec<String>>,
                    servers: Option<std::collections::HashMap<String, serde::de::IgnoredAny>>,
                }
                #[derive(serde::Deserialize)]
                #[serde(rename_all = "camelCase")]
                struct Open {
                    tools: copilot_sdk::rpc::SessionOpenToolOptions,
                    mcp: OpenMcp,
                    skills: Option<copilot_sdk::rpc::SessionOpenSkillOptions>,
                    instructions: Option<copilot_sdk::rpc::SessionOpenInstructionOptions>,
                    enable_config_discovery: bool,
                }
                #[derive(serde::Deserialize)]
                #[serde(rename_all = "camelCase")]
                struct Update {
                    instructions: copilot_sdk::rpc::SessionUpdateInstructionOptions,
                }
                let params = open.params::<Open>();
                let excluded = params.tools.excluded_tools.unwrap();
                for name in [
                    "builtin:task",
                    "builtin:read_agent",
                    "builtin:search_code_subagent",
                ] {
                    assert_eq!(
                        excluded.iter().any(|tool| tool == name),
                        isolated || !selected
                    );
                }
                assert!(excluded.iter().any(|tool| tool == "builtin:exit_plan_mode"));
                let mcp = params.mcp;
                let skills = params.skills.unwrap_or_default();
                let instructions = params.instructions.unwrap_or_default();
                let expected: Option<Vec<String>> = if isolated {
                    Some(
                        ["github", "selected", "workspace-extra"]
                            .map(String::from)
                            .to_vec(),
                    )
                } else {
                    selected.then(|| vec!["selected".to_owned()])
                };
                assert_eq!(mcp.disabled_servers, expected);
                assert_eq!(params.enable_config_discovery, !isolated);
                assert!(skills.directories.is_none());
                if isolated {
                    assert!(instructions.directories.is_none());
                } else {
                    assert!(mcp.servers.is_none());
                    assert_eq!(
                        skills.disabled_skills,
                        selected.then(|| vec!["tidy".to_owned()])
                    );
                    assert_eq!(
                        instructions.directories,
                        Some(vec![shared.to_string_lossy().into_owned()])
                    );
                    assert_eq!(instructions.on_demand_discovery, Some(true));
                    let update = requests
                        .iter()
                        .find(|request| request.method == "session.options.update")
                        .unwrap();
                    assert_eq!(
                        update
                            .params::<Update>()
                            .instructions
                            .disabled_sources
                            .unwrap(),
                        ["root", "top"]
                    );
                }
                assert_eq!(requests.last().unwrap().method, "session.detach");
            }
        }
    }
}
