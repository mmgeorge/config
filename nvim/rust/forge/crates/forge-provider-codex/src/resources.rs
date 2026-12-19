use crate::transport::requests::{ListSkills, ReadConfig};
use crate::transport::rpc::NativeRpc;
use forge_provider_api::{
    ProviderError,
    catalog::McpDefinition,
    error::{ProviderFailureKind, ProviderOperation},
    session::{McpLaunch, McpTransport, ResourceOverrides},
};
use forge_provider_runtime::error::failure;
use serde::Serialize;
use sha2::{Digest, Sha256};
use std::collections::BTreeMap;
use std::collections::HashMap;
use std::path::Path;

/// Apply explicit changes without replacing the native configuration of other resources.
#[derive(Serialize)]
pub(super) struct ResourceConfig<'a> {
    #[serde(skip)]
    pub(super) agents: BTreeMap<String, RoleFile>,
    #[serde(skip)]
    pub(crate) native_agents: bool,
    #[serde(skip_serializing_if = "BTreeMap::is_empty")]
    mcp_servers: BTreeMap<String, Server<'a>>,
    #[serde(skip_serializing_if = "BTreeMap::is_empty")]
    plugins: BTreeMap<String, Enablement>,
    #[serde(skip_serializing_if = "Option::is_none")]
    skills: Option<Skills>,
}

#[derive(Serialize)]
pub(super) struct RoleFile {
    config_file: std::path::PathBuf,
}

#[derive(Serialize)]
struct Skills {
    #[serde(skip_serializing_if = "Option::is_none")]
    bundled: Option<Enablement>,
    config: Vec<SkillRule>,
}

#[derive(Clone, serde::Deserialize, Serialize)]
pub(super) struct SkillRule {
    #[serde(skip_serializing_if = "Option::is_none")]
    name: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    path: Option<String>,
    enabled: bool,
}

#[derive(Serialize, Default)]
struct Enablement {
    enabled: bool,
}

#[derive(Serialize)]
#[serde(untagged)]
enum Server<'a> {
    Override(Enablement),
    Selected {
        enabled: bool,
        #[serde(flatten)]
        transport: Transport<'a>,
        #[serde(skip_serializing_if = "Option::is_none")]
        enabled_tools: Option<Vec<&'a str>>,
        #[serde(skip_serializing_if = "Option::is_none")]
        tool_timeout_sec: Option<f64>,
    },
}

#[derive(Serialize)]
#[serde(untagged)]
enum Transport<'a> {
    Stdio {
        command: &'a str,
        args: &'a [String],
        env: &'a BTreeMap<String, String>,
        #[serde(skip_serializing_if = "Option::is_none")]
        cwd: Option<&'a Path>,
    },
    Http {
        url: &'a str,
        http_headers: &'a BTreeMap<String, String>,
    },
}

/// Own native MCP aliases and Codex resource configuration for one binding.
pub(super) struct CodexResources {
    /// Retain private copies through publication and the entire native binding.
    role_files: BTreeMap<String, tempfile::NamedTempFile>,
    confirmed_roles: std::collections::BTreeSet<String>,
    /// Child creation observations without a role on the notification stream.
    pub(super) pending_roles: BTreeMap<String, RoleObservation>,
    selection: ResourceOverrides,
    native_name: HashMap<String, String>,
    native: crate::catalog::ServerConfig,
}

#[derive(Clone, PartialEq)]
pub(super) struct RoleObservation {
    pub parent: String,
    pub model: Option<String>,
    pub effort: Option<String>,
}

impl CodexResources {
    pub(super) fn needs_role_confirmation(&self) -> bool {
        !self.role_files.is_empty()
    }

    /// Build native MCP aliases from already admitted normalized resources.
    pub(super) fn new(selection: ResourceOverrides) -> Self {
        let native_name = selection
            .mcp
            .iter()
            .map(|resource| {
                let digest = Sha256::digest(resource.name.as_bytes());
                let label = resource
                    .name
                    .chars()
                    .map(|character| {
                        if character.is_ascii_alphanumeric() || character == '_' {
                            character
                        } else {
                            '_'
                        }
                    })
                    .take(40)
                    .collect::<String>();
                (
                    resource.name.clone(),
                    format!("forge_{}_{}", &hex::encode(digest)[..12], label),
                )
            })
            .collect();
        Self {
            role_files: BTreeMap::new(),
            confirmed_roles: std::collections::BTreeSet::new(),
            pending_roles: BTreeMap::new(),
            selection,
            native_name,
            native: crate::catalog::ServerConfig::default(),
        }
    }

    /// Map private launch aliases back to canonical resource names before publishing activity.
    pub(super) fn mcp_aliases(&self) -> HashMap<String, String> {
        self.native_name
            .iter()
            .map(|(canonical, native)| (native.clone(), canonical.clone()))
            .collect()
    }

    /// Resolve session flags against the native catalog without changing user settings.
    pub(super) async fn configure(
        &mut self,
        rpc: &NativeRpc,
        workspace: &str,
        retired_aliases: &[String],
        isolated: bool,
    ) -> Result<ResourceConfig<'_>, ProviderError> {
        self.native = rpc
            .request_typed(
                "config/read",
                ReadConfig {
                    cwd: workspace,
                    include_layers: Some(false),
                },
                ProviderOperation::ThreadConfigure,
            )
            .await?;
        let mut servers = BTreeMap::new();
        for name in self.native.server_names() {
            if self.native_name.values().any(|alias| alias == name)
                || self.native_name.contains_key(name)
            {
                return Err(failure(
                    ProviderOperation::ThreadConfigure,
                    ProviderFailureKind::Rejected,
                ));
            }
            if isolated {
                servers.insert(name.clone(), Server::Override(Enablement::default()));
            } else if let Some(&enabled) = self.selection.mcp_overrides.get(name) {
                servers.insert(name.clone(), Server::Override(Enablement { enabled }));
            }
        }
        for resource in &self.selection.mcp {
            let alias = &self.native_name[&resource.name];
            if servers
                .insert(alias.clone(), native_server(resource)?)
                .is_some()
            {
                return Err(failure(
                    ProviderOperation::ThreadConfigure,
                    ProviderFailureKind::Rejected,
                ));
            }
        }
        // Thread resume merges its prior overrides. Retire only Forge's own removed launches.
        for name in retired_aliases {
            if self.native.server_names().any(|server| server == name) {
                continue;
            }
            servers
                .entry(name.clone())
                .or_insert_with(|| Server::Override(Enablement::default()));
        }
        let mut plugins = BTreeMap::new();
        let mut overrides = self.selection.skill_overrides.clone();
        if isolated {
            plugins.extend(
                self.native
                    .plugin_names()
                    .map(|name| (name.clone(), Enablement::default())),
            );
            let catalog = rpc
                .request_typed(
                    "skills/list",
                    ListSkills {
                        cwds: [workspace],
                        force_reload: true,
                    },
                    ProviderOperation::ThreadConfigure,
                )
                .await?;
            overrides.extend(
                crate::catalog::parse_skill_catalog(catalog)
                    .into_iter()
                    .map(|skill| (skill.name, false)),
            );
        }
        let skills = (isolated || !overrides.is_empty()).then(|| {
            let mut config = self.native.skill_rules();
            config.extend(overrides.into_iter().map(|(name, enabled)| SkillRule {
                name: Some(name),
                path: None,
                enabled,
            }));
            Skills {
                bundled: isolated.then(Enablement::default),
                config,
            }
        });
        let native_agents = !isolated && self.selection.native_agents && self.native.permits_agents();
        let mut agents = BTreeMap::new();
        if native_agents && !self.selection.agent_overrides.is_empty() {
            // A file may have moved or acquired a second declaration since it was selected.
            let directory = workspace.to_owned();
            let eligible = tokio::task::spawn_blocking(move || {
                crate::provider::catalog::agent_files(&directory)
            })
            .await
            .map_err(|error| role_error().with_source(error))?
            .map_err(|error| role_error().with_source(error))?;
            for (name, preference) in &self.selection.agent_overrides {
                let Some(source) = preference.source.as_deref() else {
                    continue;
                };
                let matches_source = eligible.iter().any(|(item, scope)| {
                    item.name == *name
                        && item.controls.model
                        && item.path.as_deref() == Some(source)
                        && self.native.accepts_role(item, *scope)
                });
                if !matches_source
                    || preference.enabled.is_some()
                    || (preference.model.is_none() && preference.effort.is_none())
                {
                    continue;
                }
                let source = source.to_owned();
                let role = name.clone();
                let preference = preference.clone();
                let copy = tokio::task::spawn_blocking(move || {
                    private_role(&source, &role, &preference)
                })
                .await
                .map_err(|error| role_error().with_source(error))??;
                agents.insert(name.clone(), RoleFile { config_file: copy.path().to_owned() });
                self.role_files.insert(name.clone(), copy);
            }
        }
        Ok(ResourceConfig {
            agents,
            native_agents,
            mcp_servers: servers,
            plugins,
            skills,
        })
    }

    /// Require the same named child to confirm every requested field. A parent model and a
    /// successful thread/start reply do not establish which configuration a role actually used.
    pub(super) fn observe_role(&mut self, name: &str, model: Option<&str>, effort: Option<&str>) {
        if !self.role_files.contains_key(name) {
            return;
        }
        let Some(saved) = self.selection.agent_overrides.get(name) else {
            return;
        };
        if saved.model.as_deref().is_none_or(|value| model == Some(value))
            && saved.effort.as_deref().is_none_or(|value| effort == Some(value))
        {
            self.confirmed_roles.insert(name.to_owned());
        } else {
            self.confirmed_roles.remove(name);
        }
    }

    pub(super) fn describe_role(
        &self,
        role: &mut forge_provider_api::catalog::AgentDefinition,
        scope: forge_provider_api::catalog::ResourceScope,
    ) {
        if !self.native.accepts_role(role, scope) {
            role.controls = Default::default();
            return;
        }
        if role.controls.model && self.confirmed_roles.contains(&role.name) {
            role.applied = self.selection.agent_overrides.get(&role.name)
                .filter(|saved| saved.source == role.path)
                .cloned();
        }
    }

    /// Resolve an enabled, user-invocable skill through native discovery before encoding its item.
    pub(super) async fn skill_path(
        &self,
        rpc: &NativeRpc,
        workspace: &str,
        name: &str,
    ) -> Result<String, ProviderError> {
        let catalog = rpc
            .request_typed(
                "skills/list",
                ListSkills {
                    cwds: [workspace],
                    force_reload: true,
                },
                ProviderOperation::ThreadConfigure,
            )
            .await?;
        crate::catalog::parse_skill_catalog(catalog)
            .into_iter()
            .find(|skill| {
                skill.name == name
                    && skill.enabled
                    && skill.user_invocable
                    && self.selection.skill_overrides.get(name) != Some(&false)
            })
            .and_then(|skill| skill.path)
            .ok_or_else(|| failure(ProviderOperation::TurnStart, ProviderFailureKind::Rejected))
    }

    /// Retain inherited entries and restore the names of any Forge-supplied launches.
    pub(super) fn normalize_mcp(
        &self,
        statuses: Vec<crate::catalog::ServerStatus>,
    ) -> Vec<McpDefinition> {
        let mut rows = crate::catalog::parse_mcp_catalog(statuses, &self.native);
        for selection in &self.selection.mcp {
            let alias = &self.native_name[&selection.name];
            if let Some(row) = rows.iter_mut().find(|row| &row.name == alias) {
                row.name.clone_from(&selection.name);
            }
        }
        rows
    }

    /// Get the private launch alias or preserve a native server's own name.
    pub(super) fn mcp_name<'a>(&'a self, name: &'a str) -> &'a str {
        self.native_name.get(name).map_or(name, String::as_str)
    }

    /// Combine the open-time catalog with startup events, including plugin-provided servers.
    pub(super) fn status_rows(
        &self,
        statuses: &crate::transport::rpc::McpStatuses,
    ) -> Vec<McpDefinition> {
        let names = statuses
            .keys()
            .cloned()
            .map(crate::catalog::ServerStatus::named)
            .collect();
        let mut rows = self.normalize_mcp(names);
        for row in &mut rows {
            if row.enabled
                && let Some(status) = statuses.get(self.mcp_name(&row.name))
            {
                (row.status, row.status_detail) = status.clone();
            }
        }
        rows
    }
}

/// Validate the exact provider-owned role and resolve paths before relocating it.
pub(super) fn role_document(
    source: &Path,
    role: &str,
    original: &str,
) -> Result<toml::Table, ProviderError> {
    let directory = source.parent().ok_or_else(role_error)?;
    if source.is_symlink() || directory.is_symlink() || !source.is_file() || role.is_empty()
        || !role.chars().all(|c| c.is_ascii_alphanumeric() || matches!(c, '_' | '-'))
    {
        return Err(role_error());
    }
    let mut document = toml::from_str::<toml::Table>(original).map_err(|_| role_error())?;
    if document.get("name").and_then(toml::Value::as_str) != Some(role)
        || document.get("developer_instructions").and_then(toml::Value::as_str)
            .is_none_or(|instructions| instructions.trim().is_empty())
    {
        return Err(role_error());
    }
    for (key, value) in document.iter_mut() {
        match key.as_str() {
            "name" | "description" | "developer_instructions" | "nickname_candidates"
            | "model" | "model_reasoning_effort" | "service_tier" | "sandbox_mode" | "approval_policy"
            | "model_reasoning_summary" | "model_verbosity" | "web_search" | "tools" => {}
            "model_instructions_file" | "experimental_instructions_file" => {
                let path = directory.join(value.as_str().ok_or_else(role_error)?);
                *value = toml::Value::String(path.to_str().ok_or_else(role_error)?.to_owned());
            }
            _ => return Err(role_error()),
        }
    }
    Ok(document)
}

/// Copy the full role into a private file without changing the provider's original.
fn private_role(
    source: &Path,
    role: &str,
    preference: &forge_provider_api::session::AgentOverride,
) -> Result<tempfile::NamedTempFile, ProviderError> {
    use std::io::Write;
    if source.is_symlink() || !source.is_file() {
        return Err(role_error());
    }
    let original = std::fs::read_to_string(source).map_err(|error| role_error().with_source(error))?;
    let mut document = role_document(source, role, &original)?;
    for (key, setting) in [
        ("model", &preference.model),
        ("model_reasoning_effort", &preference.effort),
    ] {
        if let Some(setting) = setting {
            document.insert(key.to_owned(), toml::Value::String(setting.clone()));
        }
    }
    let text = toml::to_string(&document).map_err(|_| role_error())?;
    let mut file = tempfile::Builder::new()
        .suffix(".toml")
        .tempfile()
        .map_err(|error| role_error().with_source(error))?;
    file.write_all(text.as_bytes()).map_err(|error| role_error().with_source(error))?;
    Ok(file)
}

fn role_error() -> ProviderError {
    failure(ProviderOperation::ThreadConfigure, ProviderFailureKind::Policy)
}

fn native_server(resource: &McpLaunch) -> Result<Server<'_>, ProviderError> {
    let transport = match &resource.transport {
        McpTransport::Stdio {
            command,
            arguments,
            environment,
        } => Transport::Stdio {
            command,
            args: arguments,
            env: environment,
            cwd: resource.working_directory.as_deref(),
        },
        McpTransport::Http { url, headers } | McpTransport::Sse { url, headers } => {
            Transport::Http {
                url,
                http_headers: headers,
            }
        }
    };
    let enabled_tools = match &resource.tools {
        Some(forge_provider_api::session::McpToolSelection::Only(tools)) => {
            Some(tools.iter().map(|tool| tool.as_str()).collect())
        }
        _ => None,
    };
    let tool_timeout_sec = resource.timeout.map(|timeout| timeout.as_secs_f64());
    if tool_timeout_sec.is_some_and(|seconds| !seconds.is_finite() || seconds <= 0.0) {
        return Err(failure(
            ProviderOperation::ThreadConfigure,
            ProviderFailureKind::Rejected,
        ));
    }
    Ok(Server::Selected {
        enabled: true,
        transport,
        enabled_tools,
        tool_timeout_sec,
    })
}
