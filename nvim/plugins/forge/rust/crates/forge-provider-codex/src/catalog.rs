use forge_provider_api::ProviderModel;
use forge_provider_api::catalog::{
    McpDefinition, McpStatus, McpToolDefinition, McpTransportKind, SkillDefinition,
};
use forge_provider_api::diagnostic::SanitizedMessage;
use forge_provider_runtime::error::McpError;
use serde::{Deserialize, de::IgnoredAny};
use std::collections::{BTreeMap, HashSet};

#[derive(Deserialize)]
pub(super) struct SkillCatalog {
    #[serde(default)]
    data: Vec<Workspace>,
}

#[derive(Deserialize)]
struct Workspace {
    #[serde(default)]
    skills: Vec<Skill>,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct Skill {
    name: Option<String>,
    description: Option<String>,
    enabled: Option<bool>,
    user_invocable: Option<bool>,
    path: Option<String>,
    scope: Option<String>,
    argument_hint: Option<String>,
}

/// Decode native skill discovery into provider-neutral catalog entries.
pub(super) fn parse_skill_catalog(result: SkillCatalog) -> Vec<SkillDefinition> {
    result
        .data
        .into_iter()
        .flat_map(|workspace| workspace.skills)
        .filter_map(|skill| {
            Some(SkillDefinition {
                scope: match skill.scope.as_deref() {
                    Some("user") => Some(forge_provider_api::catalog::ResourceScope::Global),
                    Some("repo") => Some(forge_provider_api::catalog::ResourceScope::Workspace),
                    _ => None,
                },
                resource_id: None,
                name: skill.name?,
                description: skill.description.unwrap_or_default(),
                enabled: skill.enabled.unwrap_or(false),
                user_invocable: skill.user_invocable.unwrap_or(true),
                path: skill.path,
                source: skill.scope,
                argument_hint: skill.argument_hint,
            })
        })
        .collect()
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
pub(super) struct ServerPage {
    pub(crate) data: Vec<ServerStatus>,
    pub(crate) next_cursor: Option<String>,
}

#[derive(Default, Deserialize)]
#[serde(rename_all = "camelCase")]
pub(super) struct ServerStatus {
    name: Option<String>,
    server: Option<String>,
    runtime_status: Option<RuntimeStatus>,
    status: Option<RuntimeStatus>,
    auth_status: Option<String>,
    enabled: Option<bool>,
    tools_error: Option<McpError>,
    tool_error: Option<McpError>,
    error: Option<McpError>,
    #[serde(default, deserialize_with = "read_tools")]
    tools: Option<DiscoveredTools>,
    transport: Option<Transport>,
    r#type: Option<String>,
}

impl ServerStatus {
    /// Include a server first seen in an MCP startup notification.
    pub(super) fn named(name: String) -> Self {
        Self {
            name: Some(name),
            ..Default::default()
        }
    }

    /// A string runtimeStatus is the native acknowledgement for this server's live status.
    pub(super) fn acknowledges(&self, name: &str) -> bool {
        self.name.as_deref() == Some(name)
            && matches!(self.runtime_status, Some(RuntimeStatus::Name(_)))
    }
}

#[derive(Deserialize)]
#[serde(untagged)]
enum RuntimeStatus {
    Name(String),
    Detail { status: Option<String> },
}

impl RuntimeStatus {
    fn name(self) -> Option<String> {
        match self {
            Self::Name(name) => Some(name),
            Self::Detail { status } => status,
        }
    }
}

#[derive(Deserialize)]
#[serde(untagged)]
enum Transport {
    Name(String),
    Detail { r#type: String },
    Unknown(IgnoredAny),
}

impl Transport {
    fn name(&self) -> Option<&str> {
        match self {
            Self::Name(name) | Self::Detail { r#type: name } => Some(name),
            Self::Unknown(_) => None,
        }
    }
}

fn diagnostic(error: McpError, fallback: &str) -> SanitizedMessage {
    error.detail().unwrap_or_else(|| {
        SanitizedMessage::new(fallback).expect("static diagnostic text is nonempty")
    })
}

struct DiscoveredTools {
    definitions: Vec<McpToolDefinition>,
    token_count: u64,
}

#[derive(Deserialize)]
struct Tool {
    name: Option<String>,
    description: Option<String>,
}

#[derive(Deserialize)]
#[serde(untagged)]
enum ListedTool {
    Name(String),
    Definition(Tool),
    Other(IgnoredAny),
}

#[derive(Deserialize)]
#[serde(untagged)]
enum Tools {
    ByName(BTreeMap<String, ListedTool>),
    List(Vec<ListedTool>),
    Other(IgnoredAny),
}

fn read_tools<'de, D: serde::Deserializer<'de>>(
    input: D,
) -> Result<Option<DiscoveredTools>, D::Error> {
    // Count the complete native schemas, including arbitrary JSON Schema extensions.
    let source = serde_json::Value::deserialize(input)?;
    let token_count = serde_json::to_vec(&source)
        .map_err(serde::de::Error::custom)?
        .len()
        .div_ceil(4) as u64;
    let definitions = match Tools::deserialize(source).map_err(serde::de::Error::custom)? {
        Tools::ByName(tools) => tools
            .into_iter()
            .map(|(name, tool)| match tool {
                ListedTool::Definition(tool) => McpToolDefinition {
                    name: tool.name.unwrap_or(name),
                    description: tool.description,
                },
                _ => McpToolDefinition {
                    name,
                    description: None,
                },
            })
            .collect(),
        Tools::List(tools) => tools
            .into_iter()
            .filter_map(|tool| match tool {
                ListedTool::Name(name) => Some(McpToolDefinition {
                    name,
                    description: None,
                }),
                ListedTool::Definition(tool) => Some(McpToolDefinition {
                    name: tool.name?,
                    description: tool.description,
                }),
                ListedTool::Other(_) => None,
            })
            .collect(),
        Tools::Other(_) => Vec::new(),
    };
    Ok(Some(DiscoveredTools {
        definitions,
        token_count,
    }))
}

#[derive(Default, Deserialize)]
pub(super) struct ServerConfig {
    #[serde(default)]
    config: Config,
}

impl ServerConfig {
    /// Codex auto-discovers user roles without adding a config_file to config/read.
    /// A workspace file still needs a matching native declaration before promotion.
    pub(super) fn accepts_role(
        &self,
        role: &forge_provider_api::catalog::AgentDefinition,
        scope: forge_provider_api::catalog::ResourceScope,
    ) -> bool {
        match self
            .config
            .agents
            .as_ref()
            .and_then(|agents| agents.get(&role.name))
        {
            Some(AgentSetting::Role {
                config_file: Some(config_file),
            }) => config_file.is_absolute() && role.path.as_ref() == Some(config_file),
            Some(AgentSetting::Other(_)) => false,
            Some(AgentSetting::Role { config_file: None }) | None => {
                scope == forge_provider_api::catalog::ResourceScope::Global
                    && role
                        .description
                        .as_deref()
                        .is_some_and(|text| !text.trim().is_empty())
            }
        }
    }

    /// Keep user and managed restrictions stronger than an interactive opt-in.
    pub(super) fn permits_agents(&self) -> bool {
        let Some(features) = &self.config.features else {
            return true;
        };
        features.multi_agent != Some(false)
            && features.multi_agent_v2_dynamic_tools != Some(false)
            && !matches!(
                features.multi_agent_v2,
                Some(AgentFeature::Enabled(false))
                    | Some(AgentFeature::Settings {
                        disable_native_tools: Some(true),
                        ..
                    })
                    | Some(AgentFeature::Settings {
                        enabled: Some(false),
                        ..
                    })
            )
    }

    /// A thread override replaces the native array. Preserve earlier name and path rules.
    pub(super) fn skill_rules(&self) -> Vec<crate::resources::SkillRule> {
        self.config
            .skills
            .as_ref()
            .and_then(|skills| skills.config.clone())
            .unwrap_or_default()
    }

    /// Get configured server names without exposing transport settings.
    pub(super) fn server_names(&self) -> impl Iterator<Item = &String> {
        self.config
            .mcp_servers
            .as_ref()
            .or(self.config.legacy_servers.as_ref())
            .into_iter()
            .flat_map(BTreeMap::keys)
    }

    /// Enumerate plugin names for temporary threads without retaining plugin settings.
    pub(super) fn plugin_names(&self) -> impl Iterator<Item = &String> {
        self.config.plugins.iter().flat_map(BTreeMap::keys)
    }
}

#[derive(Default, Deserialize)]
struct Config {
    agents: Option<BTreeMap<String, AgentSetting>>,
    features: Option<Features>,
    skills: Option<SkillSettings>,
    // Temporary threads only need plugin names to disable inherited plugins.
    plugins: Option<BTreeMap<String, IgnoredAny>>,
    mcp_servers: Option<BTreeMap<String, Server>>,
    #[serde(rename = "mcpServers")]
    legacy_servers: Option<BTreeMap<String, Server>>,
}

/// The same native table includes scalar controls such as max_threads.
#[derive(Deserialize)]
#[serde(untagged)]
enum AgentSetting {
    Role {
        config_file: Option<std::path::PathBuf>,
    },
    Other(IgnoredAny),
}

#[derive(Deserialize)]
struct Features {
    multi_agent: Option<bool>,
    multi_agent_v2_dynamic_tools: Option<bool>,
    multi_agent_v2: Option<AgentFeature>,
}

#[derive(Deserialize)]
#[serde(untagged)]
enum AgentFeature {
    Enabled(bool),
    Settings {
        enabled: Option<bool>,
        disable_native_tools: Option<bool>,
    },
}

#[derive(Deserialize)]
struct SkillSettings {
    config: Option<Vec<crate::resources::SkillRule>>,
}

#[derive(Deserialize)]
struct Server {
    command: Option<IgnoredAny>,
    url: Option<IgnoredAny>,
    enabled: Option<bool>,
    transport: Option<Transport>,
}

impl Server {
    fn transport(&self) -> Option<&str> {
        if self.command.is_some() {
            Some("stdio")
        } else if self.url.is_some() {
            Some("http")
        } else {
            self.transport.as_ref().and_then(Transport::name)
        }
    }
}

/// Merge native runtime status with configured MCP servers without losing disabled entries.
pub(super) fn parse_mcp_catalog(
    mut rows: Vec<ServerStatus>,
    native: &ServerConfig,
) -> Vec<McpDefinition> {
    let empty = BTreeMap::new();
    let config_map = native
        .config
        .mcp_servers
        .as_ref()
        .or(native.config.legacy_servers.as_ref())
        .unwrap_or(&empty);
    let listed: HashSet<_> = rows
        .iter()
        .filter_map(|server| server.name.as_ref().or(server.server.as_ref()).cloned())
        .collect();
    rows.extend(
        config_map
            .keys()
            .filter(|name| !listed.contains(*name))
            .map(|name| ServerStatus {
                name: Some(name.clone()),
                ..Default::default()
            }),
    );
    let mut definition_list =
        rows.into_iter()
            .filter_map(|server| {
                let name = server.name.or(server.server)?;
                let config = config_map.get(&name);
                let status_text = server
                    .runtime_status
                    .or(server.status)
                    .and_then(RuntimeStatus::name)
                    .unwrap_or_default()
                    .to_ascii_lowercase();
                let auth_text = server.auth_status.unwrap_or_default().to_ascii_lowercase();
                let enabled = server
                    .enabled
                    .or_else(|| config.and_then(|config| config.enabled))
                    .unwrap_or(!status_text.contains("disabled"));
                let tool_error = server.tools_error.or(server.tool_error).map(|error| {
                    diagnostic(error, "Provider reported an MCP tool discovery error")
                });
                let error = server
                    .error
                    .map(|error| diagnostic(error, "Provider reported an MCP server error"));
                let status = if !enabled || status_text.contains("disabled") {
                    McpStatus::Disabled
                } else if auth_text == "notloggedin"
                    || auth_text.contains("needs")
                    || status_text.contains("auth")
                {
                    McpStatus::NeedsAuthentication
                } else if error.is_some()
                    || status_text.contains("fail")
                    || status_text.contains("error")
                {
                    McpStatus::Failed
                } else if status_text == "notstarted" || status_text == "cancelled" {
                    McpStatus::Unavailable
                } else if status_text.contains("start")
                    || status_text.contains("load")
                    || status_text.contains("pending")
                {
                    McpStatus::Loading
                } else if status_text.contains("connect")
                    || status_text.contains("ready")
                    || server.tools.is_some()
                {
                    McpStatus::Connected
                } else {
                    McpStatus::Unavailable
                };
                let (tools, token_count) = server
                    .tools
                    .map(|tools| (tools.definitions, Some(tools.token_count)))
                    .unwrap_or_default();
                let transport = config
                    .and_then(Server::transport)
                    .or_else(|| server.transport.as_ref().and_then(Transport::name))
                    .or(server.r#type.as_deref())
                    .map(|transport| match transport.to_ascii_lowercase().as_str() {
                        "stdio" => McpTransportKind::Stdio,
                        "http" => McpTransportKind::Http,
                        "sse" => McpTransportKind::Sse,
                        _ => McpTransportKind::Unknown,
                    })
                    .unwrap_or(McpTransportKind::Unknown);
                Some(McpDefinition {
                    scope: None,
                    source_path: None,
                    resource_id: None,
                    name,
                    transport,
                    enabled,
                    status,
                    status_detail: error,
                    token_count,
                    token_estimated: token_count.is_some(),
                    tools,
                    tool_error,
                })
            })
            .collect::<Vec<_>>();
    definition_list.sort_by(|left, right| left.name.cmp(&right.name));
    definition_list
}

#[derive(Deserialize)]
pub(super) struct ModelCatalog {
    #[serde(default)]
    data: Vec<Model>,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct Model {
    model: Option<String>,
    multi_agent_version: Option<String>,
    id: Option<String>,
    display_name: Option<String>,
    default_reasoning_effort: Option<String>,
    supported_reasoning_efforts: Option<Vec<Effort>>,
    service_tiers: Option<Vec<Tier>>,
    supports_vision: Option<bool>,
    description: Option<String>,
    is_default: Option<bool>,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct Effort {
    reasoning_effort: Option<String>,
}

#[derive(Deserialize)]
struct Tier {
    id: Option<String>,
}

/// Keep the adapter-only V2 decision with the exact model catalog generation.
#[derive(Clone)]
pub(crate) struct CatalogModel {
    pub(crate) model: ProviderModel,
    pub(crate) supports_v2: bool,
}

/// Decode supported models, reasoning levels, and service tiers.
pub(super) fn parse_model_catalog(result: ModelCatalog) -> Vec<CatalogModel> {
    result
        .data
        .into_iter()
        .filter_map(|model| {
            let effort = model
                .supported_reasoning_efforts
                .unwrap_or_default()
                .into_iter()
                .filter_map(|entry| entry.reasoning_effort)
                .collect();
            let supports_v2 = model.multi_agent_version.as_deref() == Some("v2");
            let model = ProviderModel {
                service_tiers: model
                    .service_tiers
                    .unwrap_or_default()
                    .into_iter()
                    .filter_map(|tier| match tier.id.as_deref() {
                        Some("priority" | "fast") => Some(forge_provider_api::ServiceTier::Fast),
                        Some("ultrafast") => Some(forge_provider_api::ServiceTier::Ultrafast),
                        _ => None,
                    })
                    .collect(),
                id: model.model.or(model.id)?,
                label: model.display_name.filter(|name| !name.trim().is_empty()),
                default_reasoning: model.default_reasoning_effort,
                reasoning: ordered_efforts(effort),
                selected_reasoning: None,
                context_window: Vec::new(),
                default_context_window: None,
                selected_context_window: None,
                vision: model.supports_vision.unwrap_or_default(),
                description: model.description,
                is_default: model.is_default.unwrap_or_default(),
            };
            Some(CatalogModel { model, supports_v2 })
        })
        .collect()
}

/// Order this provider's native effort vocabulary before publishing its model catalog.
fn ordered_efforts(mut choices: Vec<String>) -> Vec<String> {
    let order = [
        "none", "minimal", "low", "medium", "high", "xhigh", "max", "ultra",
    ];
    choices.sort_by_key(|value| {
        order
            .iter()
            .position(|item| *item == value)
            .unwrap_or(order.len())
    });
    choices
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn mcp_catalog_preserves_native_diagnostics() {
        let server = ServerStatus {
            name: Some("sample".into()),
            error: Some(McpError::Detail {
                message: "handshake closed".into(),
            }),
            tools_error: Some(McpError::Text("tools/list timed out".into())),
            ..Default::default()
        };
        let rows = parse_mcp_catalog(vec![server], &ServerConfig::default());
        assert_eq!(
            rows[0].status_detail.as_ref().unwrap().as_str(),
            "handshake closed"
        );
        assert_eq!(
            rows[0].tool_error.as_ref().unwrap().as_str(),
            "tools/list timed out"
        );
    }
}
