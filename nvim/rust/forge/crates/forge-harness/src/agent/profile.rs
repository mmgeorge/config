use std::{
    collections::BTreeMap,
    fs,
    path::{Path, PathBuf},
};

use crate::error::{Context, Result, ensure};
use forge_provider_api::registry::ProviderCatalog;
use serde::{Deserialize, Serialize};
use sha2::{Digest, Sha256};

use super::builtin::{self, BuiltinAgentId, BuiltinProfile};
use crate::{provider::ProviderId, settings::ResourceCatalog, storage::preferences};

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
struct Metadata {
    name: String,
    #[serde(default)]
    description: String,
    #[serde(default)]
    targets: Vec<String>,
    #[serde(default)]
    forge: ForgeDefaults,
    #[serde(flatten)]
    providers: BTreeMap<String, serde_yaml_ng::Value>,
}

#[derive(Default, Deserialize)]
#[serde(deny_unknown_fields)]
struct ForgeDefaults {
    #[serde(default)]
    history: ProfileHistory,
    #[serde(default)]
    write_access: AgentProfileAccess,
}

/// Model settings scoped to one definition and provider.
#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub struct ModelSettings {
    pub model: Option<String>,
    #[serde(alias = "model_reasoning_effort", alias = "reasoning_effort")]
    pub effort: Option<String>,
    pub context_window: Option<String>,
    pub service_tier: Option<String>,
}

/// Identify where a profile was discovered.
#[derive(Clone, Copy, Debug, Deserialize, Serialize, Eq, PartialEq)]
#[serde(rename_all = "snake_case")]
pub enum Scope {
    Builtin,
    User,
    Workspace,
}

/// Picker row with source identity and the selected provider's saved model override.
#[derive(Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct Source {
    pub id: String,
    pub name: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub path: Option<PathBuf>,
    pub scope: Scope,
    pub description: String,
    pub enabled: bool,
    /// `inherit`, `default`, or a specific provider ID.
    pub provider: String,
    pub provider_choices: Vec<String>,
    pub effective_provider: ProviderId,
    pub history: ProfileHistory,
    pub history_overridden: bool,
    /// Provider that `default` selects for a Markdown definition.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub default_provider: Option<String>,
    /// Saved model override, present only while a specific provider is selected.
    pub model_override: Option<ModelSettings>,
}

/// Provider choice that copies the parent's provider and its model settings.
const INHERIT: &str = "inherit";
/// Provider choice that applies a Markdown definition's provider and model settings.
const DEFAULT: &str = "default";

struct Definition {
    source: Source,
    content: ProfileContent,
}

struct ProfileContent {
    metadata: Metadata,
    instructions: String,
    builtin: Option<BuiltinAgentId>,
}

/// The available names used by completion, spawn, and the tool schema.
#[derive(Debug, Deserialize, Serialize)]
pub struct ProfileDocument {
    pub default_profile: Option<String>,
    pub profiles: BTreeMap<String, ProfileSummary>,
}

/// Describe whether a named profile can be used for a new child.
#[derive(Debug, Deserialize, Serialize)]
pub struct ProfileSummary {
    pub enabled: bool,
    pub description: String,
}

/// Publish source rows separately from the effective catalog of names.
#[derive(Debug, Deserialize, Serialize)]
pub struct AgentProfileSnapshot {
    pub mode: ProfileMode,
    pub sources: Vec<Source>,
    pub document: ProfileDocument,
    pub error: Option<String>,
}

const PROFILE_MODE_KEY: &str = "subagent-profile-mode";

#[derive(Clone, Copy, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum ProfileMode {
    #[default]
    Global,
    Provider,
}

/// Discover Rulesync Markdown definitions and overlay per-source settings.
pub struct AgentProfileStore {
    providers: ProviderCatalog,
    data_root: PathBuf,
    workspace: PathBuf,
    root_provider: ProviderId,
}

/// Save one setting in the scope the picker observed. History changes must supply
/// the scope explicitly and cannot be combined with other fields, even null ones.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(untagged, deny_unknown_fields)]
pub enum SaveProfile {
    /// Change the scope used by the picker and by child admission.
    Mode { set_mode: ProfileMode },
    /// Select the initial history for assignments on this source.
    History {
        id: String,
        mode: ProfileMode,
        history: ProfileHistory,
    },
    /// Remove the history override and restore the source default.
    ResetHistory {
        id: String,
        mode: ProfileMode,
        reset_history: bool,
    },
    /// Apply an enablement, provider or model change.
    Override(ProfileOverride),
}

impl forge_protocol::RpcRequest for SaveProfile {
    const METHOD: &'static str = "agent.profile.save";
    type Response = AgentProfileSnapshot;
}

/// Preserve the original global default for settings authored without a picker scope.
#[derive(Clone, Debug, Default, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct ProfileOverride {
    /// Identify the selected source, including its origin.
    pub id: String,
    /// Choose shared or provider-specific preferences.
    #[serde(default)]
    pub mode: ProfileMode,
    /// Control whether a definition can spawn children.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub enabled: Option<bool>,
    /// Select a provider, inherit the root, or restore the definition default.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub provider: Option<String>,
    /// Guard a model change against concurrent provider selection.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub model_provider: Option<String>,
    /// Clear the selected provider's override when no model is supplied.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub model_override: Option<ModelSettings>,
}

/// Property suffixes used by both global and root-provider profile preferences.
enum ProfilePreference<'a> {
    Provider,
    History,
    Disabled,
    ModelOverride(&'a str),
}

impl AgentProfileStore {
    /// Bind catalog discovery to a workspace and its current root provider.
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

    fn key(&self, mode: ProfileMode, id: &str, preference: ProfilePreference<'_>) -> String {
        let field = match preference {
            ProfilePreference::Provider => "provider",
            ProfilePreference::History => "history",
            ProfilePreference::Disabled => "disabled",
            ProfilePreference::ModelOverride(provider) => provider,
        };
        match mode {
            ProfileMode::Global => format!("subagent:{id}:{field}"),
            ProfileMode::Provider => {
                format!(
                    "subagent-provider:{}:{id}:{field}",
                    self.root_provider.as_str()
                )
            }
        }
    }

    fn definitions(&self) -> Result<(Vec<Definition>, Option<String>, ProfileMode)> {
        let settings = preferences::open(&self.data_root)?;
        let mode = preferences::host_get_on(&settings, PROFILE_MODE_KEY)?.unwrap_or_default();
        let roots = ResourceCatalog::rulesync_roots(
            preferences::catalog_root(&settings)?.as_deref(),
            &self.workspace,
        );
        let mut definitions = Vec::new();
        let mut errors = Vec::new();
        let mut names = BTreeMap::new();
        for (root, scope) in roots {
            let scope = if scope == crate::provider::ResourceScope::Global {
                Scope::User
            } else {
                Scope::Workspace
            };
            let directory = root.join("subagents");
            if !directory.is_dir() {
                continue;
            }
            let mut paths = fs::read_dir(&directory)?
                .map(|entry| entry.map(|entry| entry.path()))
                .collect::<std::io::Result<Vec<_>>>()?;
            paths.sort();
            names.clear();
            for path in paths {
                if path.extension().and_then(|value| value.to_str()) != Some("md")
                    || !path.is_file()
                {
                    continue;
                }
                match self.definition(&settings, mode, &path, scope) {
                    Ok(definition) => {
                        if let Some(previous) =
                            names.insert(definition.source.name.clone(), definitions.len())
                        {
                            errors.push(format!(
                                "duplicate subagent name {} in {}",
                                definition.source.name,
                                directory.display()
                            ));
                            definitions[previous] = None;
                            definitions.push(None);
                        } else {
                            definitions.push(Some(definition));
                        }
                    }
                    Err(error) => errors.push(format!("{}: {error:#}", path.display())),
                }
            }
        }
        for profile in builtin::CATALOG {
            let definition = profile.definition();
            let source = self.configured_source(
                &settings,
                mode,
                Source {
                    id: format!("builtin:{}", definition.name),
                    name: definition.name.into(),
                    path: None,
                    scope: Scope::Builtin,
                    description: definition.description.into(),
                    enabled: true,
                    provider: INHERIT.into(),
                    effective_provider: self.root_provider.clone(),
                    history: ProfileHistory::Fork,
                    history_overridden: false,
                    provider_choices: std::iter::once(INHERIT.into())
                        .chain(
                            self.providers
                                .descriptors()
                                .into_iter()
                                .filter(|registration| registration.selectable)
                                .map(|registration| registration.id.to_string()),
                        )
                        .collect(),
                    default_provider: None,
                    model_override: None,
                },
            )?;
            definitions.push(Some(Definition {
                source,
                content: ProfileContent::builtin(profile),
            }));
        }
        Ok((
            definitions.into_iter().flatten().collect(),
            (!errors.is_empty()).then(|| errors.join("\n")),
            mode,
        ))
    }

    fn definition(
        &self,
        settings: &rusqlite::Connection,
        mode: ProfileMode,
        path: &Path,
        scope: Scope,
    ) -> Result<Definition> {
        let content = ProfileContent::parse(&fs::read_to_string(path)?)?;
        let metadata = &content.metadata;
        let path = dunce::canonicalize(path)?;
        let identity = path.to_string_lossy().replace('\\', "/");
        let identity = if cfg!(windows) {
            identity.to_lowercase()
        } else {
            identity
        };
        let id = hex::encode(Sha256::digest(format!(
            "{}:{identity}",
            scope == Scope::User
        )));
        let default_provider = content.default_provider(self.providers, &self.root_provider)?;
        let provider_choices = [DEFAULT.into(), INHERIT.into()]
            .into_iter()
            .chain(
                self.providers
                    .descriptors()
                    .into_iter()
                    .filter(|registration| registration.selectable)
                    .map(|registration| registration.id.to_string()),
            )
            .collect();
        Ok(Definition {
            source: self.configured_source(
                settings,
                mode,
                Source {
                    id,
                    name: metadata.name.clone(),
                    path: Some(path),
                    scope,
                    description: metadata.description.clone(),
                    enabled: true,
                    provider: DEFAULT.into(),
                    effective_provider: self.root_provider.clone(),
                    history: metadata.forge.history,
                    history_overridden: false,
                    provider_choices,
                    default_provider: Some(default_provider.to_string()),
                    model_override: None,
                },
            )?,
            content,
        })
    }

    fn configured_source(
        &self,
        settings: &rusqlite::Connection,
        mode: ProfileMode,
        mut source: Source,
    ) -> Result<Source> {
        if let Some(provider) = preferences::host_get_on::<String>(
            settings,
            &self.key(mode, &source.id, ProfilePreference::Provider),
        )?
        .filter(|provider| source.provider_choices.contains(provider))
        {
            source.provider = provider;
        }
        source.effective_provider = match source.provider.as_str() {
            INHERIT => self.root_provider.clone(),
            DEFAULT => match &source.default_provider {
                Some(provider) => self.providers.select(provider)?,
                None => self.root_provider.clone(),
            },
            provider => self.providers.select(provider)?,
        };
        if let Some(history) = preferences::host_get_on(
            settings,
            &self.key(mode, &source.id, ProfilePreference::History),
        )? {
            source.history = history;
            source.history_overridden = true;
        }
        source.model_override = if is_specific(&source.provider) {
            preferences::host_get_on(
                settings,
                &self.key(
                    mode,
                    &source.id,
                    ProfilePreference::ModelOverride(&source.provider),
                ),
            )?
        } else {
            None
        };
        source.enabled = !preferences::host_get_on::<bool>(
            settings,
            &self.key(mode, &source.id, ProfilePreference::Disabled),
        )?
        .unwrap_or(false);
        Ok(source)
    }

    /// List sources for the picker and enabled names for spawn.
    pub fn snapshot(&self) -> Result<AgentProfileSnapshot> {
        let (definitions, error, mode) = self.definitions()?;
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
            mode,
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
        let (definitions, error, _) = self.definitions()?;
        let default;
        let name = if let Some(name) = name {
            name
        } else {
            default = default_profile(&definitions);
            default
                .as_deref()
                .with_context(|| error.unwrap_or_else(|| "no enabled Rulesync subagents".into()))?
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
            .metadata
            .forge
            .write_access)
    }

    /// Resolve the selected definition and its provider defaults for a new child.
    pub(super) fn resolve(&self, name: Option<&str>) -> Result<(String, AgentProfile)> {
        let definition = self.enabled_definition(name)?;
        let source = definition.source;
        let profile = definition.content.resolve(
            self.providers,
            source.effective_provider,
            source.provider == INHERIT,
            source.history,
            source.model_override,
        )?;
        Ok((source.name, profile))
    }

    /// Check current availability without re-resolving an existing child's model.
    pub fn require_enabled(&self, name: &str) -> Result<()> {
        self.enabled_access(name).map(|_| ())
    }

    /// Save the active mode or one profile override without editing its source file.
    pub fn save(&self, change: SaveProfile) -> Result<AgentProfileSnapshot> {
        let (id, mode) = match &change {
            SaveProfile::Mode { set_mode } => {
                preferences::host_set(&self.data_root, PROFILE_MODE_KEY, set_mode)?;
                return self.snapshot();
            }
            SaveProfile::History { id, mode, .. }
            | SaveProfile::ResetHistory { id, mode, .. }
            | SaveProfile::Override(ProfileOverride { id, mode, .. }) => (id.clone(), *mode),
        };
        let snapshot = self.snapshot()?;
        ensure!(
            snapshot.mode == mode,
            "the subagent profile scope changed before the setting was saved"
        );
        let source = snapshot
            .sources
            .into_iter()
            .find(|source| source.id == id)
            .context("subagent definition is no longer available")?;
        match change {
            SaveProfile::History { history, .. } => {
                preferences::host_set(
                    &self.data_root,
                    &self.key(mode, &id, ProfilePreference::History),
                    &history,
                )?;
            }
            SaveProfile::ResetHistory {
                reset_history: true,
                ..
            } => {
                preferences::host_remove(
                    &self.data_root,
                    &self.key(mode, &id, ProfilePreference::History),
                )?;
            }
            SaveProfile::Override(ProfileOverride {
                enabled: Some(enabled),
                provider: None,
                model_provider: None,
                model_override: None,
                ..
            }) => {
                let key = self.key(mode, &id, ProfilePreference::Disabled);
                if enabled {
                    preferences::host_remove(&self.data_root, &key)?;
                } else {
                    preferences::host_set(&self.data_root, &key, &true)?;
                }
            }
            SaveProfile::Override(ProfileOverride {
                enabled: None,
                provider: Some(provider),
                model_provider: None,
                model_override: None,
                ..
            }) => {
                ensure!(
                    source.provider_choices.contains(&provider),
                    "provider is not available for this agent"
                );
                let key = self.key(mode, &id, ProfilePreference::Provider);
                if provider == DEFAULT {
                    preferences::host_remove(&self.data_root, &key)?;
                } else {
                    preferences::host_set(&self.data_root, &key, &provider)?;
                }
            }
            SaveProfile::Override(ProfileOverride {
                enabled: None,
                provider: None,
                model_provider: Some(provider),
                model_override: model,
                ..
            }) => {
                ensure!(
                    is_specific(&source.provider),
                    "model overrides require a specific provider, not {}",
                    source.provider
                );
                let provider = self.providers.select(&provider)?;
                ensure!(
                    provider.as_str() == source.provider,
                    "the agent provider changed before the model was saved"
                );
                let key = self.key(
                    mode,
                    &id,
                    ProfilePreference::ModelOverride(&source.provider),
                );
                if let Some(model) = model {
                    ensure!(
                        model
                            .model
                            .as_ref()
                            .is_some_and(|value| !value.trim().is_empty() && value != "inherit"),
                        "a model override requires an explicit model"
                    );
                    ensure!(
                        model.effort.as_deref() != Some("inherit")
                            && model.context_window.as_deref() != Some("inherit"),
                        "a model override cannot inherit individual fields"
                    );
                    if let Some(tier) = &model.service_tier {
                        super::selection::service_tier(tier)?;
                    }
                    preferences::host_set(&self.data_root, &key, &model)?;
                } else {
                    preferences::host_remove(&self.data_root, &key)?;
                }
            }
            _ => crate::error::bail!("save exactly one subagent setting"),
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
            let profile = ProfileContent::parse(&markdown)?;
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
            .context("no enabled Rulesync subagents")?;
        let profile = if let Some(content) = self.profiles.get(name) {
            let provider = content.default_provider(providers, root_provider)?;
            content.resolve(
                providers,
                provider,
                false,
                content.metadata.forge.history,
                None,
            )?
        } else {
            let builtin = builtin::CATALOG
                .iter()
                .find(|profile| profile.definition().name == name)
                .with_context(|| format!("subagent profile is missing or disabled: {name}"))?;
            ProfileContent::builtin(builtin).resolve(
                providers,
                root_provider.clone(),
                true,
                ProfileHistory::Fork,
                None,
            )?
        };
        Ok((name.to_owned(), profile))
    }
}

impl ProfileContent {
    fn parse(markdown: &str) -> Result<Self> {
        let text = markdown.replace("\r\n", "\n");
        let text = text
            .strip_prefix("---\n")
            .context("missing subagent frontmatter")?;
        let (header, instructions) = text
            .split_once("\n---\n")
            .or_else(|| text.strip_suffix("\n---").map(|header| (header, "")))
            .context("missing closing frontmatter delimiter")?;
        let metadata: Metadata = serde_yaml_ng::from_str(header)?;
        let name = &metadata.name;
        ensure!(
            !name.is_empty()
                && name.len() <= 64
                && name
                    .bytes()
                    .all(|ch| ch.is_ascii_alphanumeric() || matches!(ch, b'-' | b'_'))
                && !matches!(name.as_str(), "root" | "Main" | "primary"),
            "invalid subagent name: {name}"
        );
        ensure!(
            !builtin::CATALOG
                .iter()
                .any(|profile| profile.definition().name == name),
            "subagent name is reserved for a Forge built-in: {name}"
        );

        Ok(Self {
            metadata,
            instructions: instructions.to_owned(),
            builtin: None,
        })
    }

    fn builtin(profile: &BuiltinProfile) -> Self {
        let (instructions, builtin) = match profile {
            BuiltinProfile::Standing(_, prompt) => ((*prompt).into(), None),
            BuiltinProfile::Assignment(id, _) => (String::new(), Some(*id)),
        };
        Self {
            metadata: Metadata {
                forge: ForgeDefaults {
                    write_access: profile.definition().default_access,
                    history: ProfileHistory::Fork,
                },
                ..Metadata::default()
            },
            instructions,
            builtin,
        }
    }

    fn default_provider(
        &self,
        providers: ProviderCatalog,
        root_provider: &ProviderId,
    ) -> Result<ProviderId> {
        if !matches_target(providers, &self.metadata, root_provider)? {
            for registration in providers.descriptors() {
                if registration.selectable
                    && matches_target(providers, &self.metadata, &registration.id)?
                {
                    return Ok(registration.id);
                }
            }
        }
        Ok(root_provider.clone())
    }

    fn resolve(
        &self,
        providers: ProviderCatalog,
        provider: ProviderId,
        inherit_model: bool,
        history: ProfileHistory,
        model_override: Option<ModelSettings>,
    ) -> Result<AgentProfile> {
        let settings = match model_override {
            _ if inherit_model => ModelSettings::default(),
            Some(settings) => settings,
            None => {
                let target = providers
                    .resolve(&provider)?
                    .capability
                    .integration
                    .resource_target;
                target
                    .as_deref()
                    .and_then(|target| {
                        self.metadata.providers.get(target).or_else(|| {
                            (target == "antigravity-cli")
                                .then(|| self.metadata.providers.get("antigravity"))
                                .flatten()
                        })
                    })
                    .map(parse_model_defaults)
                    .transpose()?
                    .unwrap_or_default()
            }
        };
        let ModelSettings {
            model,
            effort,
            context_window,
            service_tier,
        } = settings;
        Ok(AgentProfile {
            instructions: self.instructions.clone(),
            builtin: self.builtin,
            provider,
            history,
            inherit_model,
            model: model.unwrap_or_else(|| DEFAULT.into()),
            reasoning_effort: effort.unwrap_or_else(|| DEFAULT.into()),
            context_window,
            service_tier: service_tier.unwrap_or_else(|| DEFAULT.into()),
            write_access: self.metadata.forge.write_access,
        })
    }
}

/// Whether a provider choice names a provider rather than `inherit` or `default`.
fn is_specific(provider: &str) -> bool {
    provider != INHERIT && provider != DEFAULT
}

fn matches_target(
    providers: ProviderCatalog,
    metadata: &Metadata,
    provider: &ProviderId,
) -> Result<bool> {
    let target = providers
        .resolve(provider)?
        .capability
        .integration
        .resource_target;
    Ok(ResourceCatalog::supports_target(
        &metadata.targets,
        target.as_deref().unwrap_or(provider.as_str()),
    ))
}

fn parse_model_defaults(value: &serde_yaml_ng::Value) -> Result<ModelSettings> {
    #[derive(Deserialize)]
    struct Defaults {
        model: Option<String>,
        #[serde(alias = "model_reasoning_effort", alias = "reasoning_effort")]
        effort: Option<String>,
        context_window: Option<String>,
        service_tier: Option<String>,
    }
    let Defaults {
        model,
        effort,
        context_window,
        service_tier,
    } = serde_yaml_ng::from_value(value.clone())?;
    Ok(ModelSettings {
        model,
        effort,
        context_window,
        service_tier,
    })
}

fn default_profile(definitions: &[Definition]) -> Option<String> {
    default_name(
        definitions
            .iter()
            .filter(|definition| {
                definition.source.enabled && definition.source.scope != Scope::Builtin
            })
            .map(|definition| definition.source.name.as_str()),
    )
    .map(str::to_owned)
}

fn default_name<'a>(names: impl Iterator<Item = &'a str>) -> Option<&'a str> {
    names.min_by_key(|name| (*name != "explore", *name))
}
