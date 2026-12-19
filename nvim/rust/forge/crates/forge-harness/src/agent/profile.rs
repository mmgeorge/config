use std::{
    collections::BTreeMap,
    fs,
    path::{Path, PathBuf},
};

use crate::error::{Context, Result, ensure};
use forge_provider_api::registry::ProviderCatalog;
use serde::{Deserialize, Serialize};
use sha2::{Digest, Sha256};

use super::builtin::{self, BuiltinAgentId};
use crate::{provider::ProviderId, storage::preferences};

/// Write authority requested by a definition before intersecting it with the parent's scope.
#[derive(Clone, Copy, Debug, Default, Deserialize, Eq, PartialEq)]
#[serde(rename_all = "snake_case")]
pub enum AgentProfileAccess {
    /// Use the parent's existing write scope.
    Inherit,
    /// Remove write access.
    #[default]
    Read,
    /// Require write access already permitted by the parent.
    Write,
}

/// Choose which conversation a new child receives.
#[derive(Clone, Copy, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum ProfileHistory {
    #[default]
    Fork,
    Fresh,
}

/// Settings resolved for a single provider before model capability validation.
pub struct AgentProfile {
    /// Prompt delivered as the child's standing instructions.
    pub instructions: String,
    /// Select built-in prompt preparation for each assignment when required.
    pub(super) builtin: Option<BuiltinAgentId>,
    /// Provider selected for this child independently of its parent.
    pub provider: ProviderId,
    /// Requested history before provider capabilities are applied.
    pub history: ProfileHistory,
    /// Copy the parent's provider, model, effort, context tier, and service tier.
    ///
    /// When set, the model fields below are unused and the provider is the parent's.
    pub inherit_model: bool,
    /// Configured model, or `default` for the provider's default model.
    pub model: String,
    /// Configured reasoning effort, or `default` for the model's default.
    pub reasoning_effort: String,
    /// Explicit context tier, if the source or picker selected one.
    pub context_window: Option<String>,
    /// Configured service tier, or `default` for standard processing.
    pub service_tier: String,
    /// Write scope required by the definition.
    pub write_access: AgentProfileAccess,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Metadata {
    name: String,
    description: String,
    developer_instructions: String,
    model: Option<String>,
    #[serde(alias = "model_reasoning_effort", alias = "reasoning_effort")]
    effort: Option<String>,
    service_tier: Option<String>,
    sandbox_mode: Option<String>,
    #[serde(rename = "disallowedTools")]
    disallowed_tools: Vec<String>,
    tools: Option<serde_yaml_ng::Value>,
    subagent: Option<bool>,
    enabled: Option<bool>,
}

/// Native defaults or individually saved changes for a new assignment.
#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub struct ModelSettings {
    pub model: Option<String>,
    pub effort: Option<String>,
    pub context_window: Option<String>,
    pub service_tier: Option<String>,
}

impl ModelSettings {
    fn overlay(&self, saved: Option<&Self>) -> Self {
        let Some(saved) = saved else {
            return self.clone();
        };
        Self {
            model: saved.model.clone().or_else(|| self.model.clone()),
            effort: saved.effort.clone().or_else(|| self.effort.clone()),
            service_tier: saved.service_tier.clone().or_else(|| self.service_tier.clone()),
            context_window: self.context_window.clone(),
        }
    }
}

#[derive(Clone, Copy, Debug, Deserialize, Serialize, Eq, PartialEq)]
#[serde(rename_all = "snake_case")]
pub enum Scope {
    User,
    Workspace,
}

#[derive(Debug, Deserialize, Serialize)]
pub struct AgentCapabilities {
    pub discovery: bool,
    pub enablement: bool,
    pub model: bool,
    pub effort: bool,
    pub service_tier: bool,
}

/// Editor preferences and the settings a new assignment would request.
/// Running children report their own execution settings separately.
#[derive(Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct Source {
    pub id: String,
    pub name: String,
    pub path: PathBuf,
    pub scope: Scope,
    pub description: String,
    pub enabled: bool,
    pub native_enabled: bool,
    pub enabled_override: Option<bool>,
    pub provider: ProviderId,
    pub defaults: ModelSettings,
    pub model_override: Option<ModelSettings>,
    pub effective: ModelSettings,
}

struct Definition {
    source: Source,
    content: ProfileContent,
}

struct ProfileContent {
    metadata: Metadata,
    instructions: String,
}

#[derive(Debug, Deserialize, Serialize)]
pub struct ProfileDocument {
    pub default_profile: Option<String>,
    pub profiles: BTreeMap<String, ProfileSummary>,
}

#[derive(Debug, Deserialize, Serialize)]
pub struct ProfileSummary {
    pub enabled: bool,
    pub description: String,
}

#[derive(Debug, Deserialize, Serialize)]
pub struct AgentProfileSnapshot {
    pub capabilities: AgentCapabilities,
    pub sources: Vec<Source>,
    pub document: ProfileDocument,
    pub error: Option<String>,
}

/// Discover definitions from the current provider and overlay per-source settings.
pub struct AgentProfileStore {
    providers: ProviderCatalog,
    data_root: PathBuf,
    workspace: PathBuf,
    root_provider: ProviderId,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(untagged, deny_unknown_fields)]
pub enum SaveProfile {
    Enable { id: String, enabled: bool },
    ResetEnabled { id: String, reset_enabled: bool },
    Model { id: String, model_override: ModelSettings },
    ResetModel { id: String, reset_model: bool },
}

impl forge_protocol::RpcRequest for SaveProfile {
    const METHOD: &'static str = "agent.profile.save";
    type Response = AgentProfileSnapshot;
}

impl AgentProfileStore {
    pub fn new(
        providers: ProviderCatalog,
        data_root: PathBuf,
        workspace: PathBuf,
        root_provider: ProviderId,
    ) -> Self {
        Self {
            providers,
            data_root,
            workspace,
            root_provider,
        }
    }

    fn capabilities(&self) -> Result<AgentCapabilities> {
        let capability = self.providers.resolve(&self.root_provider)?.capability;
        let discovery = self.providers
            .native_sources(self.root_provider.as_str(), &self.workspace, None)
            .agent_format.is_some();
        Ok(AgentCapabilities {
            discovery,
            enablement: discovery,
            model: capability.model_selection,
            effort: capability.effort_selection,
            service_tier: capability.fast_mode || capability.ultrafast_mode,
        })
    }

    fn definitions(&self) -> Result<(Vec<Definition>, Option<String>)> {
        let settings = preferences::open(&self.data_root)?;
        let sources = self.providers.native_sources(
            self.root_provider.as_str(),
            &self.workspace,
            preferences::catalog_root(&settings)?.as_deref(),
        );
        let mut definitions = BTreeMap::new();
        let mut errors = Vec::new();
        for (path, scope) in sources.agent_definition_list()? {
            let scope = if scope == crate::provider::ResourceScope::Global {
                Scope::User
            } else {
                Scope::Workspace
            };
            match self.definition(&settings, &path, scope) {
                Ok(Some(definition)) => {
                    let key = (scope == Scope::Workspace, definition.source.name.clone());
                    // Later native roots take precedence. Within a single directory
                    // the provider supplies no order for duplicate declarations.
                    let directory = path.parent().map(Path::to_owned);
                    if let Some((previous, _)) = definitions.get(&key)
                        && *previous == directory
                    {
                        errors.push(format!(
                            "duplicate agent name {} at {}",
                            definition.source.name,
                            path.display()
                        ));
                        definitions.insert(key, (directory, None));
                    } else {
                        definitions.insert(key, (directory, Some(definition)));
                    }
                }
                Ok(None) => {}
                Err(error) => errors.push(format!("{}: {error:#}", path.display())),
            }
        }
        Ok((
            definitions.into_values().filter_map(|(_, entry)| entry).collect(),
            (!errors.is_empty()).then(|| errors.join("\n")),
        ))
    }

    fn definition(
        &self,
        settings: &rusqlite::Connection,
        path: &Path,
        scope: Scope,
    ) -> Result<Option<Definition>> {
        let content = ProfileContent::parse(&fs::read_to_string(path)?, Some(path))?;
        let metadata = &content.metadata;
        if metadata.subagent == Some(false) {
            return Ok(None);
        }
        let path = dunce::canonicalize(path)?;
        let identity = path.to_string_lossy().replace('\\', "/");
        let identity = if cfg!(windows) {
            identity.to_lowercase()
        } else {
            identity
        };
        let id = hex::encode(Sha256::digest(format!(
            "{}:{scope:?}:{identity}:{}", self.root_provider, metadata.name
        )));
        let enabled_override = preferences::host_get_on(settings, &format!("native-agent:{id}:enabled"))?;
        let model_override = preferences::host_get_on(settings, &format!("native-agent:{id}:model"))?;
        let defaults = content.defaults();
        let effective = defaults.overlay(model_override.as_ref());
        Ok(Some(Definition {
            source: Source {
                id,
                name: metadata.name.clone(),
                path,
                scope,
                description: metadata.description.clone(),
                enabled: enabled_override.or(metadata.enabled).unwrap_or(true),
                native_enabled: metadata.enabled.unwrap_or(true),
                enabled_override,
                provider: self.root_provider.clone(),
                defaults,
                effective,
                model_override,
            },
            content,
        }))
    }

    /// List sources for the picker and enabled names for spawn.
    pub fn snapshot(&self) -> Result<AgentProfileSnapshot> {
        let (definitions, error) = self.definitions()?;
        let mut profiles = BTreeMap::new();
        for definition in &definitions {
            let source = &definition.source;
            if !source.enabled && profiles.contains_key(&source.name) {
                continue;
            }
            profiles.insert(
                source.name.clone(),
                ProfileSummary {
                    enabled: source.enabled,
                    description: source.description.clone(),
                },
            );
        }
        let default_profile = default_profile(&definitions);
        Ok(AgentProfileSnapshot {
            capabilities: self.capabilities()?,
            sources: definitions
                .into_iter()
                .map(|definition| definition.source)
                .collect(),
            document: ProfileDocument {
                default_profile,
                profiles,
            },
            error,
        })
    }

    /// Find the enabled definition for a name, preferring the workspace source.
    fn enabled_definition(&self, name: Option<&str>) -> Result<Definition> {
        let (definitions, error) = self.definitions()?;
        let default;
        let name = if let Some(name) = name {
            name
        } else {
            default = default_profile(&definitions);
            default
                .as_deref()
                .with_context(|| error.unwrap_or_else(|| "no enabled native agents".into()))?
        };
        definitions
            .into_iter()
            .rev()
            .find(|definition| definition.source.name == name && definition.source.enabled)
            .with_context(|| format!("subagent profile is missing or disabled: {name}"))
    }

    /// Recheck the current authority without changing the captured model or history.
    pub(super) fn enabled_access(&self, name: &str) -> Result<AgentProfileAccess> {
        Ok(self
            .enabled_definition(Some(name))?
            .content
            .access())
    }

    /// Resolve the selected definition and its provider defaults for a new child.
    pub(super) fn resolve(&self, name: Option<&str>) -> Result<(String, AgentProfile)> {
        let definition = self.enabled_definition(name)?;
        let source = definition.source;
        let profile = definition.content.resolve(source.provider, source.effective);
        Ok((source.name, profile))
    }

    /// Check current availability without re-resolving an existing child's model.
    pub fn require_enabled(&self, name: &str) -> Result<()> {
        self.enabled_access(name).map(|_| ())
    }

    pub fn save(&self, change: SaveProfile) -> Result<AgentProfileSnapshot> {
        let id = match &change {
            SaveProfile::Enable { id, .. }
            | SaveProfile::ResetEnabled { id, .. }
            | SaveProfile::Model { id, .. }
            | SaveProfile::ResetModel { id, .. } => id,
        };
        let snapshot = self.snapshot()?;
        ensure!(snapshot.sources.iter().any(|source| source.id == *id), "agent definition is no longer available");
        let controls = snapshot.capabilities;
        let enabled_key = format!("native-agent:{id}:enabled");
        let model_key = format!("native-agent:{id}:model");
        match change {
            SaveProfile::Enable { enabled, .. } if controls.enablement => {
                preferences::host_set(&self.data_root, &enabled_key, &enabled)?;
            }
            SaveProfile::ResetEnabled { reset_enabled: true, .. } => {
                preferences::host_remove(&self.data_root, &enabled_key)?;
            }
            SaveProfile::ResetModel { reset_model: true, .. } => {
                preferences::host_remove(&self.data_root, &model_key)?;
            }
            SaveProfile::Model { model_override: model, .. } => {
                ensure!(model.model.is_none() || controls.model, "agent model selection unavailable");
                ensure!(model.effort.is_none() || controls.effort, "agent reasoning selection unavailable");
                ensure!(model.service_tier.is_none() || controls.service_tier, "agent service tier unavailable");
                ensure!(model.context_window.is_none(), "agent context override unavailable");
                for field in [&model.model, &model.effort].into_iter().flatten() {
                    ensure!(!field.trim().is_empty() && field != "inherit", "omit inherited agent settings");
                }
                if let Some(tier) = &model.service_tier {
                    super::selection::service_tier(tier)?.validate(&self.providers.resolve(&self.root_provider)?.capability)?;
                }
                if model == ModelSettings::default() {
                    preferences::host_remove(&self.data_root, &model_key)?;
                } else {
                    preferences::host_set(&self.data_root, &model_key, &model)?;
                }
            }
            _ => crate::error::bail!("unsupported agent setting"),
        }
        self.snapshot()
    }
}

/// Workspace profiles loaded from Markdown without discovering files or opening preferences.
#[derive(Default)]
pub struct AgentProfiles {
    profiles: BTreeMap<String, ProfileContent>,
}

impl AgentProfiles {
    /// Treat supplied definitions as a single scope. Reject ambiguous names at registration.
    pub fn from_markdown(sources: impl IntoIterator<Item = String>) -> Result<Self> {
        let mut profiles = BTreeMap::new();
        for markdown in sources {
            let profile = ProfileContent::parse(&markdown, None)?;
            let name = profile.metadata.name.clone();
            ensure!(
                profiles.insert(name.clone(), profile).is_none(),
                "duplicate subagent name {name}"
            );
        }
        Ok(Self { profiles })
    }

    /// Resolve a named child or the default workspace profile for the current root provider.
    pub fn resolve(
        &self,
        providers: ProviderCatalog,
        root_provider: &ProviderId,
        name: Option<&str>,
    ) -> Result<(String, AgentProfile)> {
        providers.resolve(root_provider)?;
        let name = name
            .or_else(|| default_name(self.profiles.keys().map(String::as_str)))
            .context("no enabled native agents")?;
        let content = self.profiles.get(name).with_context(|| format!("agent definition is missing: {name}"))?;
        Ok((
            name.to_owned(),
            content.resolve(root_provider.clone(), content.defaults()),
        ))
    }
}

impl ProfileContent {
    fn parse(document: &str, path: Option<&Path>) -> Result<Self> {
        let (mut metadata, instructions) = if path.and_then(Path::extension).is_some_and(|ext| ext == "toml") {
            let mut metadata: Metadata = toml::from_str(document).map_err(|_| {
                crate::error::HarnessError::Rejected("invalid native agent TOML".into())
            })?;
            let instructions = std::mem::take(&mut metadata.developer_instructions);
            (metadata, instructions)
        } else {
            let text = document.replace("\r\n", "\n");
            let text = text.strip_prefix("---\n").context("missing agent frontmatter")?;
            let (header, instructions) = text.split_once("\n---\n")
                .or_else(|| text.strip_suffix("\n---").map(|header| (header, "")))
                .context("missing closing frontmatter delimiter")?;
            (serde_yaml_ng::from_str(header)?, instructions.to_owned())
        };
        if metadata.name.is_empty() && let Some(stem) = path.and_then(Path::file_stem).and_then(|stem| stem.to_str()) {
            metadata.name = stem.strip_suffix(".agent").unwrap_or(stem).to_owned();
        }
        let name = &metadata.name;
        ensure!(
            !name.is_empty()
                && name.bytes().all(|ch| ch.is_ascii_alphanumeric() || matches!(ch, b'-' | b'_' | b'.'))
                && !matches!(name.as_str(), "root" | "Main" | "primary" | "." | ".."),
            "invalid agent name: {name}"
        );
        Ok(Self { metadata, instructions })
    }

    fn defaults(&self) -> ModelSettings {
        ModelSettings {
            model: self.metadata.model.clone().filter(|name| name != "inherit"),
            effort: self.metadata.effort.clone().filter(|value| value != "inherit"),
            service_tier: self.metadata.service_tier.clone().filter(|value| value != "inherit"),
            context_window: None,
        }
    }

    fn access(&self) -> AgentProfileAccess {
        let denies_write = self.metadata.disallowed_tools.iter().any(|name| {
            matches!(name.as_str(), "Edit" | "Write" | "Bash")
        });
        // A native tool allowlist cannot safely grant every Harness write operation.
        if self.metadata.sandbox_mode.as_deref() == Some("read-only")
            || denies_write
            || self.metadata.tools.is_some()
        {
            AgentProfileAccess::Read
        } else {
            AgentProfileAccess::Inherit
        }
    }

    fn resolve(&self, provider: ProviderId, settings: ModelSettings) -> AgentProfile {
        let fallback = if settings.model.is_none() { "inherit" } else { "default" };
        AgentProfile {
            instructions: self.instructions.clone(),
            builtin: builtin::builtin_id(&self.metadata.name),
            provider,
            history: ProfileHistory::Fork,
            inherit_model: settings == ModelSettings::default(),
            model: settings.model.unwrap_or_else(|| "inherit".into()),
            reasoning_effort: settings.effort.unwrap_or_else(|| fallback.into()),
            context_window: settings.context_window,
            service_tier: settings.service_tier.unwrap_or_else(|| fallback.into()),
            write_access: self.access(),
        }
    }
}

fn default_profile(definitions: &[Definition]) -> Option<String> {
    default_name(
        definitions
            .iter()
            .filter(|definition| definition.source.enabled)
            .map(|definition| definition.source.name.as_str()),
    )
    .map(str::to_owned)
}

fn default_name<'a>(names: impl Iterator<Item = &'a str>) -> Option<&'a str> {
    names.min_by_key(|name| (*name != "explore", *name))
}
