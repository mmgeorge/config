//! Outbound parameters for the Codex app-server protocol.
use crate::{
    attachments::Input,
    resources::ResourceConfig,
    security::{CodexSecurity, SandboxConfig, ThreadSecurity, TurnSecurity},
    tools::policy::ToolPolicy,
};
use forge_provider_api::{ServiceTier, host_tools::ToolDefinition};
use serde::Serialize;

/// Empty parameter object, distinct from a null method argument.
#[derive(Serialize)]
pub(crate) struct Empty {}

/// Identify Forge and request experimental operations.
#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
pub(crate) struct Initialize {
    client_info: ClientInfo,
    capabilities: Capabilities,
}

impl Initialize {
    pub(crate) const FORGE: Self = Self {
        client_info: ClientInfo {
            name: "forge",
            title: "Forge",
            version: env!("CARGO_PKG_VERSION"),
        },
        capabilities: Capabilities {
            experimental_api: true,
        },
    };
}

#[derive(Serialize)]
struct ClientInfo {
    name: &'static str,
    title: &'static str,
    version: &'static str,
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct Capabilities {
    experimental_api: bool,
}

/// Model resolved from the active runtime's catalog.
pub(crate) struct Model {
    pub(crate) supports_v2: bool,
    pub(crate) model: String,
    pub(crate) service_tier: ServiceTier,
    pub(crate) reasoning: Option<String>,
}

/// Describe how the server should establish the target thread.
#[derive(Serialize)]
#[serde(untagged, rename_all_fields = "camelCase")]
pub(crate) enum History<'a> {
    Start {
        ephemeral: bool,
        history_mode: &'static str,
        experimental_raw_events: bool,
        dynamic_tools: &'a [ToolDefinition],
    },
    Existing {
        thread_id: &'a str,
        exclude_turns: bool,
        #[serde(skip_serializing_if = "Option::is_none")]
        last_turn_id: Option<&'a str>,
    },
}

impl<'a> History<'a> {
    /// Choose the start or resume parameters for a complete thread configuration.
    pub(crate) fn open(
        thread: Option<&'a str>,
        tools: &'a [ToolDefinition],
        isolated: bool,
    ) -> Self {
        match thread {
            Some(thread_id) => Self::Existing {
                thread_id,
                exclude_turns: true,
                last_turn_id: None,
            },
            None => Self::Start {
                ephemeral: isolated,
                history_mode: "paginated",
                experimental_raw_events: true,
                dynamic_tools: tools,
            },
        }
    }
}

/// Apply the selected policy consistently on start, resume, reconfiguration and fork.
#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
pub(crate) struct OpenThread<'a> {
    cwd: &'a str,
    #[serde(flatten)]
    history: History<'a>,
    developer_instructions: Option<&'a str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    base_instructions: Option<&'a str>,
    model: &'a str,
    service_tier: ServiceTier,
    #[serde(flatten)]
    security: ThreadSecurity,
    config: ThreadConfig<'a>,
}

impl<'a> OpenThread<'a> {
    /// Apply native configuration while retaining the borrowed launch secrets in their owner.
    pub(crate) fn new(
        cwd: &'a str,
        history: History<'a>,
        instructions: &'a str,
        model: &'a Model,
        security: &CodexSecurity<'_>,
        resources: &'a ResourceConfig,
        isolated: bool,
    ) -> Self {
        Self {
            cwd,
            history,
            developer_instructions: (!isolated).then_some(instructions),
            base_instructions: isolated.then_some(instructions),
            model: &model.model,
            service_tier: model.service_tier,
            security: security.thread(isolated),
            config: ThreadConfig {
                agents: (resources.native_agents
                    && model.supports_v2
                    && !resources.agents.is_empty())
                .then_some(&resources.agents),
                thread_unload_delay_secs: 0,
                suppress_unstable_features_warning: true,
                tools: ToolPolicy::new(resources.native_agents && model.supports_v2),
                resources,
                model_reasoning_effort: model.reasoning.as_deref(),
                sandbox: security.config(cwd),
                web_search: isolated.then_some("disabled"),
                project_doc_max_bytes: isolated.then_some(0),
            },
        }
    }
}

#[derive(Serialize)]
struct ThreadConfig<'a> {
    #[serde(skip_serializing_if = "Option::is_none")]
    agents: Option<&'a std::collections::BTreeMap<String, crate::resources::RoleFile>>,
    thread_unload_delay_secs: u32,
    suppress_unstable_features_warning: bool,
    #[serde(flatten)]
    tools: ToolPolicy,
    #[serde(flatten)]
    resources: &'a ResourceConfig,
    model_reasoning_effort: Option<&'a str>,
    #[serde(flatten)]
    sandbox: SandboxConfig,
    #[serde(skip_serializing_if = "Option::is_none")]
    web_search: Option<&'static str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    project_doc_max_bytes: Option<u32>,
}

/// A turn with complete per-invocation overrides.
#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
pub(crate) struct UpdateThreadSettings<'a> {
    pub(crate) thread_id: &'a str,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) model: Option<&'a str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) effort: Option<&'a str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) service_tier: Option<ServiceTier>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) sandbox_policy: Option<crate::security::SandboxPolicy>,
}

/// Acknowledge a settings update after the app-server applies it.
#[derive(serde::Deserialize)]
pub(crate) struct UpdatedThreadSettings {}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
pub(crate) struct StartTurn<'a> {
    thread_id: &'a str,
    input: Vec<Input>,
    client_user_message_id: String,
    model: &'a str,
    service_tier: ServiceTier,
    summary: &'static str,
    config: TurnConfig<'a>,
    collaboration_mode: Collaboration<'a>,
    #[serde(flatten)]
    security: TurnSecurity,
}

impl<'a> StartTurn<'a> {
    /// Keep collaboration settings aligned with the effective native model.
    pub(crate) fn new(
        thread_id: &'a str,
        input: Vec<Input>,
        client_user_message_id: String,
        model: &'a Model,
        instructions: &'a str,
        security: TurnSecurity,
        native_agents: bool,
    ) -> Self {
        Self {
            thread_id,
            input,
            client_user_message_id,
            model: &model.model,
            service_tier: model.service_tier,
            // The status preview needs summaries even when the model catalog defaults omit them.
            summary: "concise",
            config: TurnConfig {
                model_reasoning_effort: model.reasoning.as_deref(),
                tools: ToolPolicy::new(native_agents && model.supports_v2),
            },
            collaboration_mode: Collaboration {
                mode: "default",
                settings: Settings {
                    model: &model.model,
                    reasoning_effort: model.reasoning.as_deref(),
                    developer_instructions: instructions,
                },
            },
            security,
        }
    }
}

#[derive(Serialize)]
struct Collaboration<'a> {
    mode: &'static str,
    settings: Settings<'a>,
}

#[derive(Serialize)]
struct Settings<'a> {
    model: &'a str,
    reasoning_effort: Option<&'a str>,
    developer_instructions: &'a str,
}

#[derive(Serialize)]
struct TurnConfig<'a> {
    model_reasoning_effort: Option<&'a str>,
    #[serde(flatten)]
    tools: ToolPolicy,
}

/// Append input to a running turn.
#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
pub(crate) struct Steer<'a> {
    pub(crate) thread_id: &'a str,
    pub(crate) expected_turn_id: &'a str,
    pub(crate) input: Vec<Input>,
    pub(crate) client_user_message_id: String,
}

/// Select one thread.
#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
pub(crate) struct Thread<'a> {
    pub(crate) thread_id: &'a str,
}

/// Read existing turns.
#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
pub(crate) struct ReadThread<'a> {
    pub(crate) thread_id: &'a str,
    pub(crate) include_turns: bool,
}

/// Remove all turns beginning at the supplied identity.
#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
pub(crate) struct Revert<'a> {
    pub(crate) thread_id: &'a str,
    pub(crate) before_turn_id: &'a str,
}

/// Target the exact execution being cancelled.
#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
pub(crate) struct Interrupt<'a> {
    pub(crate) thread_id: &'a str,
    pub(crate) turn_id: &'a str,
}

/// Target one native terminal.
#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
pub(crate) struct Terminate<'a> {
    pub(crate) thread_id: &'a str,
    pub(crate) process_id: &'a str,
}

/// Select a page from a thread's terminal list.
#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
pub(crate) struct Terminals<'a> {
    pub(crate) thread_id: &'a str,
    pub(crate) limit: usize,
    pub(crate) cursor: Option<&'a str>,
}

/// Select a page of loaded threads.
#[derive(Serialize)]
pub(crate) struct Page<'a> {
    pub(crate) limit: usize,
    pub(crate) cursor: Option<&'a str>,
}

/// Read the effective workspace config.
#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
pub(crate) struct ReadConfig<'a> {
    pub(crate) cwd: &'a str,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) include_layers: Option<bool>,
}

/// Read skills for one workspace.
#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
pub(crate) struct ListSkills<'a> {
    pub(crate) cwds: [&'a str; 1],
    pub(crate) force_reload: bool,
}

/// Request tools and auth for one native MCP server.
#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
pub(crate) struct ServerStatus<'a> {
    pub(crate) detail: &'static str,
    pub(crate) cursor: Option<&'a str>,
    pub(crate) server_name: &'a str,
    pub(crate) thread_id: &'a str,
}
