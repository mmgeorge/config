use crate::transport::requests::{ListSkills, ReadConfig};
use crate::transport::rpc::NativeRpc;
use forge_provider_api::{
    ProviderError,
    catalog::{McpDefinition, McpStatus, McpTransportKind, ResourceScope},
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
    #[serde(skip_serializing_if = "BTreeMap::is_empty")]
    mcp_servers: BTreeMap<String, Server<'a>>,
    #[serde(skip_serializing_if = "BTreeMap::is_empty")]
    plugins: BTreeMap<String, Enablement>,
    #[serde(skip_serializing_if = "Option::is_none")]
    skills: Option<Skills>,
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
    selection: ResourceOverrides,
    native_name: HashMap<String, String>,
    native: crate::catalog::ServerConfig,
}

impl CodexResources {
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
        self.native.apply(&self.selection.mcp_overrides);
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
        Ok(ResourceConfig {
            mcp_servers: servers,
            plugins,
            skills,
        })
    }

    /// Reflect per-thread skill choices over the workspace-level app-server response.
    pub(super) fn apply_skills(&self, skills: &mut [forge_provider_api::catalog::SkillDefinition]) {
        for skill in skills {
            if let Some(enabled) = self.selection.skill_overrides.get(&skill.name) {
                skill.enabled = *enabled;
            }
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
        let mut skills = crate::catalog::parse_skill_catalog(catalog);
        self.apply_skills(&mut skills);
        skills
            .into_iter()
            .find(|skill| skill.name == name && skill.enabled && skill.user_invocable)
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
            } else {
                rows.push(configured(selection));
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

fn configured(resource: &McpLaunch) -> McpDefinition {
    let transport = match &resource.transport {
        McpTransport::Stdio { .. } => McpTransportKind::Stdio,
        McpTransport::Http { .. } => McpTransportKind::Http,
        McpTransport::Sse { .. } => McpTransportKind::Sse,
    };
    McpDefinition {
        resource_id: None,
        scope: Some(ResourceScope::Workspace),
        source_path: resource
            .working_directory
            .as_ref()
            .map(|path| path.to_string_lossy().into_owned()),
        name: resource.name.clone(),
        transport,
        enabled: true,
        status: McpStatus::Unavailable,
        status_detail: None,
        token_count: None,
        token_estimated: false,
        tools: Vec::new(),
        tool_error: None,
    }
}
