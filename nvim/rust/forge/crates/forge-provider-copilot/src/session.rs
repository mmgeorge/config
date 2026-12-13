use super::request::SdkRequest;
use super::workspace_config::CopilotConfig;
use anyhow::{Context, Result};
use forge_provider_api::control::{ControlToolDefinition, ProviderTools};
use forge_provider_api::permissions::ProviderPermissions;
use forge_provider_api::trace::ProviderTrace;
use forge_provider_api::{ProviderError, ProviderFailure, ProviderFailureKind, ProviderOperation};
use github_copilot_sdk::session_events::ReasoningSummary;
use github_copilot_sdk::types::ToolSearchConfig;
use github_copilot_sdk::{ResumeSessionConfig, SessionConfig, SessionId, SystemMessageConfig};
use std::path::PathBuf;
use std::sync::Arc;

/// Native workflows whose question, task, and agent state belongs to Harness.
const EXCLUDED_NATIVE_TOOLS: &[&str] = &[
    "builtin:ask_user",
    "builtin:exit_plan_mode",
    "builtin:task_complete",
    "builtin:task",
    "builtin:read_agent",
    "builtin:write_agent",
    "builtin:list_agents",
    "builtin:send_inbox",
    "builtin:context_board",
];

/// Retain the complete host-selected resources without implicit native discovery.
#[derive(Default)]
pub struct SessionResources {
    pub skill_directories: Vec<PathBuf>,
    pub selected_mcp: Vec<String>,
    /// Saved instruction paths to resolve for this native binding.
    pub excluded_instructions: std::collections::BTreeSet<String>,
}

/// Prepared session settings without an SDK configuration or host workflow state.
pub struct SessionOptions {
    /// Suppress every inherited source and persist no temporary history.
    pub isolated_text: bool,
    pub session_id: Option<String>,
    pub model: Option<String>,
    pub reasoning_effort: Option<String>,
    pub context_tier: Option<String>,
    pub workspace: PathBuf,
    pub system_message: String,
    pub resources: SessionResources,
    pub tools: Vec<ControlToolDefinition>,
    pub native_callbacks: Option<Arc<dyn super::provider::NativeCallbackRouter>>,
}

/// Create or resume through the SDK while host callbacks retain policy and tools.
pub async fn open(
    client: &super::handle::CopilotClient,
    options: SessionOptions,
    _permissions: Arc<dyn ProviderPermissions>,
    _tools: Arc<dyn ProviderTools>,
    trace: Arc<dyn ProviderTrace>,
    correlation_id: &str,
) -> Result<super::handle::CopilotSession, ProviderError> {
    super::operation::check()?;
    client.ensure_healthy()?;
    let generation = client.generation.clone();
    // Discover inherited sources before creating a session that could start or authenticate them.
    let selection = if options.isolated_text {
        &[][..]
    } else {
        &options.resources.selected_mcp
    };
    let discovered =
        super::operation::wait(client.discover_mcp(&options.workspace.to_string_lossy())).await??;
    let mut disabled_mcp = discovered
        .into_iter()
        .filter(|server| !selection.iter().any(|selected| selected == &server.name))
        .map(|server| server.name)
        .collect::<Vec<_>>();
    disabled_mcp.sort();
    disabled_mcp.dedup();
    let shell_client = client.clone();
    let client = &client.inner;
    let native_id = options
        .session_id
        .clone()
        .unwrap_or_else(|| uuid::Uuid::new_v4().to_string());
    // Install the subscription before native session startup and retain its cleanup owner.
    let result: Result<super::handle::CopilotSession> = async {
        let workspace_config = if options.isolated_text {
            CopilotConfig::default()
        } else {
            super::operation::wait(CopilotConfig::load(&options.workspace))
                .await?
                .map_err(workspace_config_failure)?
        };
        let skill_directories = options.resources.skill_directories.clone();
        let reasoning_effort = options.reasoning_effort.clone();
        let callbacks: Arc<dyn super::provider::NativeCallbackRouter> = options
            .native_callbacks
            .clone()
            .unwrap_or_else(|| Arc::new(super::provider::NoopNativeCallbacks));
        let mut tool_list = super::control::tool_list(options.tools, callbacks.clone());
        if !options.isolated_text
            && let Some(shell) = callbacks.shell()
        {
            shell
                .prepare(shell_client, options.workspace.clone(), &native_id)
                .await?;
            tool_list.extend(super::shell_tools::tools(shell));
        }
        let system_message = SystemMessageConfig::new()
            .with_mode(if options.isolated_text {
                "replace"
            } else {
                "append"
            })
            .with_content(options.system_message.clone());
        let permission_handler: Arc<dyn github_copilot_sdk::handler::PermissionHandler> =
            if options.isolated_text {
                Arc::new(github_copilot_sdk::handler::DenyAllHandler)
            } else {
                super::permission::handler(callbacks.clone())
            };
        let checkpoint_hooks = super::permission::checkpoint_hooks(callbacks);
        super::operation::check()?;
        let (method, prepared) = if let Some(session_id) = options.session_id.as_deref() {
            let mut config = ResumeSessionConfig::new(SessionId::new(session_id));
            config.event_buffer_capacity = Some(forge_protocol::MAX_PENDING_FRAMES);
            config.suppress_resume_event = Some(true);
            config.continue_pending_work = Some(false);
            config.excluded_tools = Some(
                EXCLUDED_NATIVE_TOOLS
                    .iter()
                    .map(|name| (*name).to_owned())
                    .collect(),
            );
            config.autopilot = Some(github_copilot_sdk::types::AutopilotOptions {
                continuation_enabled: Some(false),
                max_continues: Some(0),
            });
            config.model = options.model.clone();
            config.reasoning_effort = reasoning_effort.clone();
            config.reasoning_summary = Some(ReasoningSummary::Concise);
            config.context_tier = options.context_tier.clone();
            config.streaming = Some(true);
            config.system_message = Some(system_message);
            config.tools = Some(tool_list);
            config.tool_search = Some(ToolSearchConfig::new().with_enabled(false));
            config.working_directory = Some(options.workspace.clone());
            config.include_sub_agent_streaming_events = Some(true);
            config.enable_config_discovery = Some(false);
            config.memory = Some(github_copilot_sdk::types::MemoryConfiguration::disabled());
            config.enable_on_demand_instruction_discovery = Some(!options.isolated_text);
            config.instruction_directories = workspace_config
                .instruction_directories()
                .map(<[_]>::to_vec);
            config.enable_skills = Some(true);
            config.mcp_servers = Some(Default::default());
            config.skill_directories = Some(skill_directories.clone());
            config.disabled_skills = Some(Vec::new());
            config.disabled_mcp_servers = Some(disabled_mcp.clone());
            if options.isolated_text {
                config.available_tools = Some(Vec::new());
                config.tools = Some(Vec::new());
                config.enable_config_discovery = Some(false);
                config.enable_skills = Some(false);
                config.enable_file_hooks = Some(false);
                config.hooks = Some(false);
                config.skip_custom_instructions = Some(true);
                config.mcp_servers = Some(Default::default());
                config.enable_session_store = Some(false);
                config.enable_session_telemetry = Some(false);
            }
            let config = config.with_permission_handler(permission_handler);
            let config = if options.isolated_text {
                config
            } else {
                config.with_hooks(checkpoint_hooks)
            };
            (
                "session.resume",
                client
                    .prepare_resume_session(config)
                    .map_err(|error| match error.kind() {
                        github_copilot_sdk::ErrorKind::Session(
                            github_copilot_sdk::SessionErrorKind::NotFound(_),
                        ) => anyhow::Error::new(super::error::sdk_failure(
                            ProviderOperation::ThreadOpen,
                            ProviderFailureKind::SessionMissing,
                            &error,
                        )),
                        _ => error.into(),
                    })
                    .context("resume Copilot session")?,
            )
        } else {
            let mut config = SessionConfig::default();
            config.event_buffer_capacity = Some(forge_protocol::MAX_PENDING_FRAMES);
            config.session_id = Some(SessionId::new(native_id.clone()));
            config.excluded_tools = Some(
                EXCLUDED_NATIVE_TOOLS
                    .iter()
                    .map(|name| (*name).to_owned())
                    .collect(),
            );
            config.autopilot = Some(github_copilot_sdk::types::AutopilotOptions {
                continuation_enabled: Some(false),
                max_continues: Some(0),
            });
            config.model = options.model.clone();
            config.reasoning_effort = reasoning_effort;
            config.reasoning_summary = Some(ReasoningSummary::Concise);
            config.context_tier = options.context_tier.clone();
            config.streaming = Some(true);
            config.system_message = Some(system_message);
            config.tools = Some(tool_list);
            config.tool_search = Some(ToolSearchConfig::new().with_enabled(false));
            config.working_directory = Some(options.workspace.clone());
            config.include_sub_agent_streaming_events = Some(true);
            config.enable_config_discovery = Some(false);
            config.memory = Some(github_copilot_sdk::types::MemoryConfiguration::disabled());
            config.enable_on_demand_instruction_discovery = Some(!options.isolated_text);
            config.instruction_directories = workspace_config
                .instruction_directories()
                .map(<[_]>::to_vec);
            config.enable_skills = Some(true);
            config.mcp_servers = Some(Default::default());
            config.skill_directories = Some(skill_directories);
            config.disabled_skills = Some(Vec::new());
            config.disabled_mcp_servers = Some(disabled_mcp.clone());
            if options.isolated_text {
                config.available_tools = Some(Vec::new());
                config.tools = Some(Vec::new());
                config.enable_config_discovery = Some(false);
                config.enable_skills = Some(false);
                config.enable_file_hooks = Some(false);
                config.hooks = Some(false);
                config.skip_custom_instructions = Some(true);
                config.mcp_servers = Some(Default::default());
                config.enable_session_store = Some(false);
                config.enable_session_telemetry = Some(false);
            }
            let config = config.with_permission_handler(permission_handler);
            let config = if options.isolated_text {
                config
            } else {
                config.with_hooks(checkpoint_hooks)
            };
            (
                "session.create",
                client
                    .prepare_session(config)
                    .context("prepare Copilot session")?,
            )
        };
        let mut events = super::event_stream::SessionEventStream::from_subscription(
            prepared.subscribe(),
            native_id,
            |_| true,
            trace.clone(),
            correlation_id.to_owned(),
            super::event_stream::StartupState::Pending,
            generation.clone(),
        );
        let start = || prepared.start().trace_request(method);
        let started = async {
            super::operation::dispatch()?;
            start()
                .await
                .map_err(|error| match error.kind() {
                    github_copilot_sdk::ErrorKind::Session(
                        github_copilot_sdk::SessionErrorKind::NotFound(_),
                    ) => anyhow::Error::new(super::error::sdk_failure(
                        ProviderOperation::ThreadOpen,
                        ProviderFailureKind::SessionMissing,
                        &error,
                    )),
                    _ => error.into(),
                })
                .context("start prepared Copilot session")
        }
        .await;
        events.finish_startup(match &started {
            Ok(_) => super::event_stream::StartupOutcome::Started,
            Err(_) => super::event_stream::StartupOutcome::Failed,
        });
        let session = match started {
            Ok(session) => session,
            Err(error) => {
                tracing::error!(target: "forge::provider", event_name = "provider.session.failed",
                    provider = "copilot", error = %format_args!("{error:#}"));
                let cause = error.downcast::<ProviderError>().unwrap_or_else(|error| {
                    generation
                        .failure()
                        .map(ProviderError::Observation)
                        .unwrap_or_else(|| startup_failure(&error))
                });
                if let Err(_cleanup) = events.close().await {
                    return Err(ProviderError::PreparationCleanup {
                        cause: Box::new(cause),
                        cleanup: Box::new(super::error::native_failure(
                            ProviderOperation::ThreadClose,
                            ProviderFailureKind::Runtime,
                        )),
                    }
                    .into());
                }
                return Err(cause.into());
            }
        };
        let mut session = super::handle::CopilotSession {
            inner: Arc::new(session),
            events: super::intake::SessionIntake::new(events, generation.clone()),
            generation,
            instructions: Default::default(),
            disabled_instruction_sources: Default::default(),
        };
        let exclusions = if options.isolated_text {
            Ok(Default::default())
        } else {
            super::workspace_config::apply_exclusions(
                &options.workspace,
                &session.inner,
                &options.resources.excluded_instructions,
                options.session_id.is_some(),
            )
            .await
        };
        match exclusions {
            Ok(ids) => session.disabled_instruction_sources = ids,
            Err(error) => {
                let cause = workspace_config_failure(error);
                return match session.disconnect().await {
                    Ok(()) => Err(cause.into()),
                    Err(cleanup) => Err(ProviderError::PreparationCleanup {
                        cause: Box::new(cause),
                        cleanup: Box::new(cleanup),
                    }
                    .into()),
                };
            }
        }
        Ok(session)
    }
    .await;
    result.map_err(|error| {
        tracing::error!(target: "forge::provider", event_name = "provider.session.failed",
            provider = "copilot", error = %format_args!("{error:#}"));
        error
            .downcast::<ProviderError>()
            .unwrap_or_else(|error| startup_failure(&error))
    })
}

/// Keep only SDK-provided message text from a failed native open.
fn startup_failure(error: &anyhow::Error) -> ProviderError {
    super::error::contextual_failure(
        ProviderOperation::ThreadOpen,
        ProviderFailureKind::Initialization,
        error,
    )
}

/// Report a workspace config failure without forwarding a native response body.
pub(super) fn workspace_config_failure(error: anyhow::Error) -> ProviderError {
    let error = match error.downcast::<ProviderError>() {
        Ok(error) => return error,
        Err(error) => error,
    };
    if error.is::<github_copilot_sdk::Error>() {
        return startup_failure(&error);
    }
    ProviderError::from_failure(
        ProviderFailure::new(
            ProviderOperation::ThreadOpen,
            ProviderFailureKind::Initialization,
        ),
        Some(error.to_string()),
    )
}

/// Confirm the native instruction policy before publishing an isolated binding.
/// The SDK applies this flag after create, but does not check the response's success field.
pub(super) async fn confirm_isolated_instructions(
    session: &super::handle::CopilotSession,
) -> Result<(), ProviderError> {
    super::operation::check()?;
    let patch = github_copilot_sdk::rpc::SessionUpdateOptionsParams {
        skip_custom_instructions: Some(true),
        ..Default::default()
    };
    let result = session
        .inner
        .rpc()
        .options()
        .update(patch)
        .trace_request("session.options.update")
        .await
        .map_err(|error| {
            ProviderError::from_failure(
                ProviderFailure::new(ProviderOperation::ThreadOpen, ProviderFailureKind::Policy)
                    .at_phase(
                        forge_provider_api::ProviderPhase::Preparation,
                        forge_provider_api::FailureDisposition::Invalidated,
                    ),
                super::error::sdk_message(&error).map(str::to_owned),
            )
        })?;
    if !result.success {
        return Err(ProviderError::from(
            ProviderFailure::new(ProviderOperation::ThreadOpen, ProviderFailureKind::Policy)
                .at_phase(
                    forge_provider_api::ProviderPhase::Preparation,
                    forge_provider_api::FailureDisposition::Invalidated,
                ),
        ));
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{handle::CopilotClient, test_peer};

    struct Host;

    #[async_trait::async_trait]
    impl ProviderPermissions for Host {
        async fn authorize(
            &self,
            _: &forge_provider_api::InvocationScope,
            _: forge_provider_api::permissions::PermissionRequest,
        ) -> forge_provider_api::permissions::PermissionResponse {
            forge_provider_api::permissions::PermissionResponse::Cancelled
        }

        async fn before_tool(
            &self,
            _: &forge_provider_api::InvocationScope,
        ) -> Result<(), ProviderError> {
            Ok(())
        }
    }

    #[async_trait::async_trait]
    impl ProviderTools for Host {
        async fn call(
            &self,
            _: &forge_provider_api::InvocationScope,
            _: forge_provider_api::control::ToolCall,
        ) -> Result<String, ProviderError> {
            panic!("startup must not call a tool")
        }
    }

    impl ProviderTrace for Host {
        fn record(&self, _: forge_provider_api::trace::ProviderTraceRecord) {}
    }

    /// Start with no selected resources or inherited workspace settings.
    fn options(workspace: PathBuf) -> SessionOptions {
        SessionOptions {
            isolated_text: false,
            session_id: None,
            model: None,
            reasoning_effort: None,
            context_tier: None,
            workspace,
            system_message: String::new(),
            resources: SessionResources::default(),
            tools: Vec::new(),
            native_callbacks: None,
        }
    }

    /// Keep the SDK framing and the production session handshake in the same fixture.
    async fn start(
        options: SessionOptions,
        handler: impl FnMut(&crate::test_peer::Request) -> Vec<test_peer::Outbound> + Send + 'static,
    ) -> (
        Result<crate::handle::CopilotSession, ProviderError>,
        CopilotClient,
        test_peer::SdkPeer,
    ) {
        let (reader, writer, peer) = test_peer::streams(handler);
        let native =
            github_copilot_sdk::Client::from_streams(reader, writer, options.workspace.clone())
                .unwrap();
        let client = CopilotClient::new(native, None);
        let session = open(
            &client,
            options,
            Arc::new(Host),
            Arc::new(Host),
            Arc::new(Host),
            "startup-fixture",
        )
        .await;
        (session, client, peer)
    }

    /// Disable inherited servers before opening and apply only workspace-selected instructions.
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
                options.session_id = resumed.then(|| "saved-session".to_owned());
                if selected {
                    options.resources.selected_mcp.push("selected".into());
                }
                if !isolated {
                    options.resources.excluded_instructions = [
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
                assert!(!session.disabled_instruction_sources.contains("scoped"));
                session.disconnect().await.unwrap();
                client.stop().await.unwrap();
                let requests = peer.collected().await;
                assert_eq!(requests[0].method, "mcp.discover");
                let open = &requests[1];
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
                struct Open {
                    disabled_mcp_servers: Vec<String>,
                    enable_config_discovery: bool,
                    instruction_directories: Option<Vec<std::path::PathBuf>>,
                    enable_on_demand_instruction_discovery: Option<bool>,
                }
                #[derive(serde::Deserialize)]
                #[serde(rename_all = "camelCase")]
                struct Update {
                    disabled_instruction_sources: Vec<String>,
                }
                let params = open.params::<Open>();
                let expected = if isolated || !selected {
                    vec!["github", "selected", "workspace-extra"]
                } else {
                    vec!["github", "workspace-extra"]
                };
                assert_eq!(params.disabled_mcp_servers, expected);
                assert!(!params.enable_config_discovery);
                if isolated {
                    assert!(params.instruction_directories.is_none());
                } else {
                    assert_eq!(params.instruction_directories, Some(vec![shared.clone()]));
                    assert_eq!(params.enable_on_demand_instruction_discovery, Some(true));
                    let update = requests
                        .iter()
                        .find(|request| request.method == "session.options.update")
                        .unwrap();
                    assert_eq!(
                        update.params::<Update>().disabled_instruction_sources,
                        ["root", "top"]
                    );
                }
                assert_eq!(requests.last().unwrap().method, "session.detach");
            }
        }
    }
}
