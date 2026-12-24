use super::{SettingsStore, SkillResource};
use crate::error::Result;
use crate::session::provider::{McpDefinition, McpStatus, ResourceCatalogScope, SkillDefinition};
use forge_provider_api::capability::CapabilityId;
use forge_provider_api::registry::ProviderCatalog;
use forge_provider_api::session::{McpLaunch, McpTransport, ResourceOverrides};
use forge_provider_api::{ProviderError, ProviderOperationError, ProviderErrorKind, ProviderOperation};
use std::collections::{BTreeMap, HashMap};
use std::path::Path;

/// Keeps native overrides separate from resources explicitly supplied for launch.
#[derive(Default)]
pub(crate) struct SessionResources {
    pub(crate) native_agents: bool,
    pub(crate) agent_overrides: BTreeMap<String, forge_provider_api::session::AgentOverride>,
    pub(crate) native_skills: BTreeMap<String, bool>,
    pub(crate) native_servers: BTreeMap<String, bool>,
    /// Imported or embedded skills with their effective enabled state.
    pub(crate) skill: Vec<SkillDefinition>,
    /// Explain which workspace sources displaced enabled global skills.
    pub(crate) skill_overrides: Vec<String>,
    /// Scope temporary bundle access to these resolved sources.
    pub(crate) selected_skill: Vec<SkillResource>,
    /// Imported servers with credential failures isolated to their own rows.
    pub(crate) mcp: Vec<McpDefinition>,
    /// Contains typed launch requests with ephemeral credentials, never persisted in history.
    pub(crate) launch: Vec<McpLaunch>,
    /// Maps resources skipped for missing executables to their user-facing explanation.
    pub(crate) launch_notice: std::collections::HashMap<String, String>,
    /// Saved Copilot exclusions for the workspace being opened.
    pub(crate) copilot_instruction_exclusions: std::collections::BTreeSet<String>,
}

/// Separate native enablement from changes to the set of launched servers.
/// Clearing an explicit native override also restores provider defaults.
pub(crate) fn mcp_changes(
    provider: &str,
    previous: &BTreeMap<String, bool>,
    desired: &BTreeMap<String, bool>,
    definition_changed: bool,
) -> Vec<CapabilityId> {
    let prefix = format!("native:{provider}:");
    let mut native = false;
    let mut launches = definition_changed;
    for key in previous.keys().chain(desired.keys()) {
        if previous.get(key) == desired.get(key) {
            continue;
        }
        if key.starts_with(&prefix) {
            native = true;
            launches |= !desired.contains_key(key);
        } else if !key.starts_with("native:") {
            launches = true;
        }
    }
    let mut changes = Vec::new();
    if native {
        changes.push(CapabilityId::McpMutation);
    }
    if launches {
        changes.push(CapabilityId::McpDefinition);
    }
    changes
}

impl SessionResources {
    /// Supply admitted selections without choosing any provider wire representation.
    pub(crate) fn selection(&self) -> ResourceOverrides {
        ResourceOverrides {
            native_agents: self.native_agents,
            agent_overrides: self.agent_overrides.clone(),
            skill_overrides: self.native_skills.clone(),
            mcp_overrides: self.native_servers.clone(),
            skills: self.skill.clone(),
            mcp: self.launch.clone(),
            copilot_instruction_exclusions: self.copilot_instruction_exclusions.clone(),
        }
    }

    /// Resolve persisted selection and reject provider-name collisions before launching a session.
    pub(crate) fn load(
        providers: ProviderCatalog,
        root: &Path,
        scope: ResourceCatalogScope<'_>,
        descriptor: &forge_provider_api::ProviderDescriptor,
    ) -> Result<Self> {
        Self::load_with_selection(providers, root, scope, descriptor, None)
    }

    /// Resolve a proposed selection before committing it to the host settings store.
    pub(crate) fn load_with_selection(
        providers: ProviderCatalog,
        root: &Path,
        scope: ResourceCatalogScope<'_>,
        descriptor: &forge_provider_api::ProviderDescriptor,
        selection: Option<&super::PortableSettings>,
    ) -> Result<Self> {
        let provider = descriptor.kind.as_str();
        let store = SettingsStore::read_only(root)?;
        let snapshot =
            store.workspace_settings(scope.workspace, provider, Some(scope.session_id))?;
        let settings = selection.unwrap_or(&snapshot.catalog.settings.desired);
        Self::from_workspace(providers, scope.workspace, descriptor, &snapshot, settings)
    }

    /// Apply a decoded workspace snapshot to one session's effective resource choices.
    pub(crate) fn from_workspace(
        providers: ProviderCatalog,
        workspace: &str,
        descriptor: &forge_provider_api::ProviderDescriptor,
        snapshot: &super::WorkspaceSettings,
        settings: &super::PortableSettings,
    ) -> Result<Self> {
        let provider = descriptor.kind.as_str();
        let skills = select_skills(snapshot.catalog.skill.clone(), settings)?;
        let prefix = format!("native:{provider}:");
        let choices = |settings: &BTreeMap<String, bool>| {
            settings
                .iter()
                .filter_map(|(key, enabled)| {
                    key.strip_prefix(&prefix)
                        .map(|name| (name.to_owned(), *enabled))
                })
                .collect()
        };
        let mut mcp = Vec::new();
        let mut launch = Vec::new();
        let mut launch_notice = std::collections::HashMap::new();
        let mut selected_name = HashMap::new();
        for definition in snapshot.catalog.server.iter().cloned() {
            let enabled = settings
                .mcp
                .get(&definition.id)
                .copied()
                .unwrap_or(definition.enabled);
            let (status, status_detail) = if enabled {
                match definition.launch() {
                    Ok(payload) => {
                        if let Some(first) =
                            selected_name.insert(definition.name.clone(), definition.source.clone())
                        {
                            return Err(resource_collision(
                                "MCP server",
                                &definition.name,
                                &first,
                                &definition.source,
                            )
                            .into());
                        }
                        let skipped = providers.mcp_launch_incompatibility(provider, &payload)
                            .map(|reason| format!("MCP server {} was not started. {reason}.", definition.name))
                            .or_else(|| {
                                unavailable_command(&payload, Path::new(workspace)).map(|command| {
                                    let retry = if provider == "antigravity" {
                                        "Install it and open a new binding."
                                    } else {
                                        "Install it and retry in /mcp."
                                    };
                                    format!(
                                        "MCP server {} was not started: executable '{command}' was not found or is not executable. {retry}",
                                        definition.name
                                    )
                                })
                            });
                        if let Some(message) = skipped {
                            launch_notice.insert(definition.id.clone(), message.clone());
                            (McpStatus::Unavailable, Some(message))
                        } else {
                            launch.push(payload);
                            (McpStatus::Loading, None)
                        }
                    }
                    Err(error) => {
                        let message = error.to_string();
                        launch_notice.insert(definition.id.clone(), message.clone());
                        (McpStatus::Unavailable, Some(message))
                    }
                }
            } else {
                (McpStatus::Disabled, None)
            };
            mcp.push(McpDefinition {
                scope: definition.scope,
                source_path: Some(definition.source),
                resource_id: Some(definition.id),
                name: definition.name,
                transport: match definition.transport {
                    super::catalog::ServerTransport::Stdio => {
                        forge_provider_api::catalog::McpTransportKind::Stdio
                    }
                    super::catalog::ServerTransport::Http => {
                        forge_provider_api::catalog::McpTransportKind::Http
                    }
                    super::catalog::ServerTransport::Sse => {
                        forge_provider_api::catalog::McpTransportKind::Sse
                    }
                },
                enabled,
                status,
                status_detail: status_detail
                    .and_then(|message| forge_provider_api::SanitizedMessage::new(message).ok()),
                token_count: None,
                token_estimated: false,
                tools: Vec::new(),
                tool_error: None,
            });
        }
        // Tool isolation is reported independently of the delegation toggle.
        let native_agents = descriptor.capability.integration.native_delegation
            && settings.subagent_tools.unwrap_or(true);
        Ok(Self {
            native_agents,
            agent_overrides: if native_agents {
                snapshot.agent_overrides.clone()
            } else {
                BTreeMap::new()
            },
            mcp,
            launch,
            launch_notice,
            copilot_instruction_exclusions: snapshot.copilot_instruction_exclusions.clone(),
            native_skills: choices(&settings.skill),
            native_servers: choices(&settings.mcp),
            ..skills
        })
    }
}

/// Resolve each scope independently so an override cannot hide a same-scope conflict.
pub(crate) fn select_skills(
    definitions: Vec<SkillResource>,
    settings: &super::PortableSettings,
) -> Result<SessionResources> {
    use crate::session::provider::ResourceScope;
    let requested = |entry: &SkillResource| settings.skill.get(&entry.id) != Some(&false);
    let mut workspace = HashMap::new();
    let mut global = HashMap::new();
    for definition in &definitions {
        if !requested(definition) {
            continue;
        }
        let scope = match definition.scope {
            Some(ResourceScope::Workspace) => &mut workspace,
            Some(ResourceScope::Global) | None => &mut global,
        };
        if let Some(first) = scope.insert(definition.name.clone(), definition.source.clone()) {
            return Err(
                resource_collision("Skill", &definition.name, &first, &definition.source).into(),
            );
        }
    }

    let mut resources = SessionResources::default();
    let mut listed = std::collections::HashSet::new();
    for definition in definitions {
        let mut enabled = requested(&definition);
        if enabled
            && definition.scope != Some(ResourceScope::Workspace)
            && let Some(local) = workspace.get(&definition.name)
        {
            if definition.scope.is_none() {
                return Err(resource_collision(
                    "Skill",
                    &definition.name,
                    local,
                    &definition.source,
                )
                .into());
            }
            resources.skill_overrides.push(format!(
                "Workspace skill {:?} at \"{local}\" overrides the global skill at \"{}\".",
                definition.name, definition.source
            ));
            enabled = false;
        }
        // The provider toggles a native skill by name. Keep the higher-precedence
        // workspace source even when the preference disables both copies.
        if !listed.insert(definition.id.clone()) {
            continue;
        }
        if enabled {
            resources.selected_skill.push(definition.clone());
        }
        let source = if definition.id.starts_with("memory:") {
            "memory"
        } else if definition.id.starts_with("import:") {
            "imported"
        } else {
            "native"
        };
        resources.skill.push(SkillDefinition {
            scope: definition.scope,
            resource_id: Some(definition.id),
            name: definition.name,
            description: definition.description,
            enabled,
            user_invocable: definition.user_invocable,
            path: Some(definition.source),
            source: Some(source.into()),
            argument_hint: None,
        });
    }
    Ok(resources)
}

/// Explain a conflicting selection without exposing either definition's contents.
fn resource_collision(kind: &str, name: &str, first: &str, second: &str) -> ProviderError {
    ProviderError::from_failure(
        ProviderOperationError::new(ProviderOperation::ThreadOpen, ProviderErrorKind::Rejected),
        Some(format!(
            "{kind} {name:?} is enabled in both \"{first}\" and \"{second}\". Disable one definition and reopen the session."
        )),
    )
}

fn unavailable_command(payload: &McpLaunch, workspace: &Path) -> Option<String> {
    let McpTransport::Stdio {
        command,
        environment,
        ..
    } = &payload.transport
    else {
        return None;
    };
    let directory = payload
        .working_directory
        .as_ref()
        .map(|directory| workspace.join(directory))
        .unwrap_or_else(|| workspace.to_path_buf());
    let inherited_path = std::env::var_os("PATH").unwrap_or_default();
    let path = {
        environment.iter().find(|(name, _)| {
            if cfg!(windows) {
                name.eq_ignore_ascii_case("PATH")
            } else {
                name.as_str() == "PATH"
            }
        })
    }
    .map(|(_, value)| value.as_str())
    .map(std::ffi::OsStr::new)
    .unwrap_or(&inherited_path);
    forge_process::process::executable_at(command, &directory, path)
        .is_none()
        .then(|| command.to_owned())
}
