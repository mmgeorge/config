use crate::transport::requests::{ListSkills, ReadConfig};
use crate::transport::rpc::NativeRpc;
use forge_provider_api::{
    ProviderError,
    catalog::{McpDefinition, McpStatus, McpTransportKind, ResourceScope},
    error::{ProviderFailureKind, ProviderOperation},
    session::{McpLaunch, McpTransport, ResourceSelection},
};
use forge_provider_runtime::error::failure;
use serde::{Deserialize, Serialize, de::IgnoredAny};
use sha2::{Digest, Sha256};
use std::collections::BTreeMap;
use std::collections::HashMap;
use std::path::{Path, PathBuf};

#[derive(Deserialize)]
struct InheritedResources {
    #[serde(default)]
    config: InheritedConfig,
}

/// Codex sends servers and plugins as objects keyed by user-defined names.
/// Forge only needs the keys to disable inherited entries. IgnoredAny skips
/// each configuration without allocating it or collecting a second set of names.
/// Hooks must retain their values because thread overrides forward them unchanged.
#[derive(Default, Deserialize)]
struct InheritedConfig {
    mcp_servers: Option<BTreeMap<String, IgnoredAny>>,
    plugins: Option<BTreeMap<String, IgnoredAny>>,
    hooks: Option<BTreeMap<String, serde_json::Value>>,
}

/// Configure only the selected resources and suppress inherited native defaults.
#[derive(Serialize)]
pub(super) struct ResourceConfig<'a> {
    mcp_servers: BTreeMap<String, Server<'a>>,
    plugins: BTreeMap<String, Disabled>,
    hooks: BTreeMap<String, serde_json::Value>,
    skills: Skills,
}

#[derive(Serialize)]
struct Skills {
    bundled: Disabled,
    config: Vec<Skill>,
}

#[derive(Serialize)]
struct Skill {
    path: PathBuf,
    enabled: bool,
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct SkillRoots {
    extra_roots: Vec<String>,
}

#[derive(Serialize, Default)]
struct Disabled {
    enabled: bool,
}

#[derive(Serialize)]
#[serde(untagged)]
enum Server<'a> {
    Disabled(Disabled),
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
    selection: ResourceSelection,
    native_name: HashMap<String, String>,
    profile_root: std::path::PathBuf,
}

impl CodexResources {
    /// Build native MCP aliases from already admitted normalized resources.
    pub(super) fn new(selection: ResourceSelection, profile_root: std::path::PathBuf) -> Self {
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
            profile_root,
        }
    }

    /// Map private launch aliases back to canonical resource names before publishing activity.
    pub(super) fn mcp_aliases(&self) -> HashMap<String, String> {
        self.native_name
            .iter()
            .map(|(canonical, native)| (native.clone(), canonical.clone()))
            .collect()
    }

    /// Create native config that disables inherited providers and enables only admitted resources.
    pub(super) async fn configure(
        &self,
        rpc: &NativeRpc,
        workspace: &str,
        retired_aliases: &[String],
    ) -> Result<ResourceConfig<'_>, ProviderError> {
        let native: InheritedResources = rpc
            .request_typed(
                "config/read",
                ReadConfig {
                    cwd: workspace,
                    include_layers: Some(false),
                },
                ProviderOperation::ThreadConfigure,
            )
            .await?;
        let servers =
            self.server_configuration(native.config.mcp_servers.as_ref(), retired_aliases)?;
        let mut roots = Vec::new();
        for skill in self.selection.skills.iter().filter(|skill| skill.enabled) {
            if skill.path.is_none() {
                return Err(failure(
                    ProviderOperation::ThreadConfigure,
                    ProviderFailureKind::Rejected,
                ));
            }
            let root = self
                .profile_root
                .join("skills")
                .to_string_lossy()
                .into_owned();
            if !roots.contains(&root) {
                roots.push(root);
            }
        }
        rpc.acknowledge(
            "skills/extraRoots/set",
            SkillRoots { extra_roots: roots },
            ProviderOperation::ThreadConfigure,
        )
        .await?;
        let discovered = rpc
            .request_typed(
                "skills/list",
                ListSkills {
                    cwd: workspace,
                    force_reload: true,
                },
                ProviderOperation::ThreadConfigure,
            )
            .await?;
        let mut skills = crate::catalog::parse_skill_catalog(discovered)
            .into_iter()
            .filter_map(|skill| {
                skill.path.map(|path| Skill {
                    path: path.into(),
                    enabled: false,
                })
            })
            .collect::<Vec<_>>();
        skills.extend(
            self.selection
                .skills
                .iter()
                .filter(|skill| skill.enabled)
                .filter_map(|skill| {
                    let file_name = std::path::Path::new(skill.path.as_deref()?).file_name()?;
                    let path = self
                        .profile_root
                        .join("skills")
                        .join(&skill.name)
                        .join(file_name);
                    Some(Skill {
                        path,
                        enabled: true,
                    })
                }),
        );
        let plugins = native
            .config
            .plugins
            .unwrap_or_default()
            .into_keys()
            .map(|name| (name, Disabled::default()))
            .collect();
        Ok(ResourceConfig {
            mcp_servers: servers,
            plugins,
            hooks: native.config.hooks.unwrap_or_default(),
            skills: Skills {
                bundled: Disabled::default(),
                config: skills,
            },
        })
    }

    /// Exclude inherited and retired launches even when no selected server remains.
    fn server_configuration(
        &self,
        inherited: Option<&BTreeMap<String, IgnoredAny>>,
        retired_aliases: &[String],
    ) -> Result<BTreeMap<String, Server<'_>>, ProviderError> {
        let mut servers = BTreeMap::new();
        if let Some(inherited) = inherited {
            for name in inherited.keys() {
                servers.insert(name.clone(), Server::Disabled(Disabled::default()));
            }
        }
        for resource in &self.selection.mcp {
            let native_name = self.native_name.get(&resource.name).ok_or_else(|| {
                failure(
                    ProviderOperation::ThreadConfigure,
                    ProviderFailureKind::Unknown,
                )
            })?;
            if servers.contains_key(native_name) {
                return Err(failure(
                    ProviderOperation::ThreadConfigure,
                    ProviderFailureKind::Rejected,
                ));
            }
            servers.insert(native_name.clone(), native_server(resource)?);
        }
        // Thread resume merges its prior overrides; omission would preserve an old launch.
        for name in retired_aliases {
            servers
                .entry(name.clone())
                .or_insert_with(|| Server::Disabled(Disabled::default()));
        }
        Ok(servers)
    }

    /// Resolve an enabled, user-invocable skill through native discovery before encoding its item.
    pub(super) async fn skill_path(
        &self,
        rpc: &NativeRpc,
        workspace: &str,
        name: &str,
    ) -> Result<String, ProviderError> {
        let selected = self
            .selection
            .skills
            .iter()
            .find(|skill| skill.name == name && skill.enabled && skill.user_invocable)
            .and_then(|skill| {
                let file_name = std::path::Path::new(skill.path.as_deref()?).file_name()?;
                Some(
                    self.profile_root
                        .join("skills")
                        .join(&skill.name)
                        .join(file_name)
                        .to_string_lossy()
                        .into_owned(),
                )
            });
        if let Some(path) = selected {
            return Ok(path);
        }
        let catalog = rpc
            .request_typed(
                "skills/list",
                ListSkills {
                    cwd: workspace,
                    force_reload: true,
                },
                ProviderOperation::ThreadConfigure,
            )
            .await?;
        crate::catalog::parse_skill_catalog(catalog)
            .into_iter()
            .find(|skill| skill.name == name && skill.enabled && skill.user_invocable)
            .and_then(|skill| skill.path)
            .ok_or_else(|| failure(ProviderOperation::TurnStart, ProviderFailureKind::Rejected))
    }

    /// Restore canonical names and hide inherited rows from normalized MCP discovery.
    pub(super) fn normalize_mcp(&self, native: Vec<McpDefinition>) -> Vec<McpDefinition> {
        let mut native = native
            .into_iter()
            .map(|entry| (entry.name.clone(), entry))
            .collect::<HashMap<_, _>>();
        self.selection
            .mcp
            .iter()
            .map(|selection| {
                let mut entry = native
                    .remove(&self.native_name[&selection.name])
                    .unwrap_or_else(|| disabled(selection));
                entry.name = selection.name.clone();
                entry.resource_id = None;
                entry.scope = None;
                entry
            })
            .collect()
    }

    /// Get the configured native alias for a single tool catalog request.
    pub(super) fn mcp_name(&self, name: &str) -> Option<String> {
        self.native_name.get(name).cloned()
    }

    /// Project each selected server's most recent startup event using its canonical name.
    pub(super) fn status_rows(
        &self,
        statuses: &crate::transport::rpc::McpStatuses,
    ) -> Vec<McpDefinition> {
        self.selection
            .mcp
            .iter()
            .map(|selection| {
                let mut row = disabled(selection);
                row.enabled = true;
                (row.status, row.status_detail) = statuses
                    .get(&self.native_name[&selection.name])
                    .cloned()
                    .unwrap_or((McpStatus::Unavailable, None));
                row
            })
            .collect()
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

fn disabled(resource: &McpLaunch) -> McpDefinition {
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
        enabled: false,
        status: McpStatus::Disabled,
        status_detail: None,
        token_count: None,
        token_estimated: false,
        tools: Vec::new(),
        tool_error: None,
    }
}
