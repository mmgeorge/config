use std::{
    collections::BTreeMap,
    fs,
    path::{Path, PathBuf},
};

use anyhow::{Context, Result, ensure};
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
pub(crate) enum ProfileHistory {
    #[default]
    Fork,
    Fresh,
}

/// Settings resolved for a single provider before model capability validation.
pub(super) struct AgentProfile {
    /// Prompt delivered as the child's standing instructions.
    pub(super) instructions: String,
    /// Select built-in prompt preparation for each assignment when required.
    pub(super) builtin: Option<BuiltinAgentId>,
    /// Provider selected for this child independently of its parent.
    pub(super) provider: ProviderId,
    /// Requested history before provider capabilities are applied.
    pub(super) history: ProfileHistory,
    /// Copy the parent's provider, model, effort, context tier, and service tier.
    ///
    /// When set, the model fields below are unused and the provider is the parent's.
    pub(super) inherit_model: bool,
    /// Configured model, or `default` for the provider's default model.
    pub(super) model: String,
    /// Configured reasoning effort, or `default` for the model's default.
    pub(super) reasoning_effort: String,
    /// Explicit context tier, if the source or picker selected one.
    pub(super) context_window: Option<String>,
    /// Configured service tier, or `default` for standard processing.
    pub(super) service_tier: String,
    /// Write scope required by the definition.
    pub(super) write_access: AgentProfileAccess,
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
#[derive(Clone, Default, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
struct ModelSettings {
    model: Option<String>,
    #[serde(alias = "model_reasoning_effort", alias = "reasoning_effort")]
    effort: Option<String>,
    context_window: Option<String>,
    service_tier: Option<String>,
}

#[derive(Clone, Copy, Serialize, Eq, PartialEq)]
#[serde(rename_all = "snake_case")]
enum Scope {
    Builtin,
    User,
    Workspace,
}

/// Picker row with source identity and the selected provider's saved model override.
#[derive(Serialize)]
pub(super) struct Source {
    id: String,
    name: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    path: Option<PathBuf>,
    scope: Scope,
    description: String,
    enabled: bool,
    /// `inherit`, `default`, or a specific provider ID.
    provider: String,
    provider_choices: Vec<String>,
    effective_provider: ProviderId,
    history: ProfileHistory,
    history_overridden: bool,
    /// Provider that `default` selects for a Markdown definition.
    #[serde(skip_serializing_if = "Option::is_none")]
    default_provider: Option<String>,
    /// Saved model override, present only while a specific provider is selected.
    model_override: Option<ModelSettings>,
}

/// Provider choice that copies the parent's provider and its model settings.
const INHERIT: &str = "inherit";
/// Provider choice that applies a Markdown definition's provider and model settings.
const DEFAULT: &str = "default";

struct Definition {
    source: Source,
    metadata: Metadata,
    instructions: String,
    builtin: Option<BuiltinAgentId>,
}

/// The available names used by completion, spawn, and the tool schema.
#[derive(Serialize)]
pub(super) struct ProfileDocument {
    pub default_profile: Option<String>,
    pub profiles: BTreeMap<String, ProfileSummary>,
}

/// Describe whether a named profile can be used for a new child.
#[derive(Serialize)]
pub(super) struct ProfileSummary {
    pub enabled: bool,
    pub description: String,
}

/// Publish source rows separately from the effective catalog of names.
#[derive(Serialize)]
pub struct AgentProfileSnapshot {
    mode: ProfileMode,
    sources: Vec<Source>,
    pub(super) document: ProfileDocument,
    pub(crate) error: Option<String>,
}

const PROFILE_MODE_KEY: &str = "subagent-profile-mode";

#[derive(Clone, Copy, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
enum ProfileMode {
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

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Update {
    id: String,
    #[serde(default)]
    mode: ProfileMode,
    enabled: Option<bool>,
    history: Option<ProfileHistory>,
    reset_history: Option<bool>,
    provider: Option<String>,
    model_provider: Option<String>,
    model_override: Option<ModelSettings>,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ModeUpdate {
    set_mode: ProfileMode,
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

    fn key(&self, mode: ProfileMode, id: &str, field: &str) -> String {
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
            let (instructions, builtin) = match profile {
                BuiltinProfile::Standing(_, prompt) => ((*prompt).into(), None),
                BuiltinProfile::Assignment(id, _) => (String::new(), Some(*id)),
            };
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
                metadata: Metadata {
                    forge: ForgeDefaults {
                        write_access: definition.default_access,
                        history: ProfileHistory::Fork,
                    },
                    ..Metadata::default()
                },
                instructions,
                builtin,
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
        let text = fs::read_to_string(path)?.replace("\r\n", "\n");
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
        let mut provider_choices = vec![DEFAULT.into(), INHERIT.into()];
        let mut default_provider = matches_target(self.providers, &metadata, &self.root_provider)?
            .then(|| self.root_provider.to_string());
        for registration in self.providers.descriptors() {
            if !registration.selectable {
                continue;
            }
            if default_provider.is_none()
                && matches_target(self.providers, &metadata, &registration.id)?
            {
                default_provider = Some(registration.id.to_string());
            }
            provider_choices.push(registration.id.to_string());
        }
        Ok(Definition {
            source: self.configured_source(
                settings,
                mode,
                Source {
                    id,
                    name: name.clone(),
                    path: Some(path),
                    scope,
                    description: metadata.description.clone(),
                    enabled: true,
                    provider: DEFAULT.into(),
                    effective_provider: self.root_provider.clone(),
                    history: metadata.forge.history,
                    history_overridden: false,
                    provider_choices,
                    default_provider: Some(
                        default_provider.unwrap_or_else(|| self.root_provider.to_string()),
                    ),
                    model_override: None,
                },
            )?,
            metadata,
            instructions: instructions.to_owned(),
            builtin: None,
        })
    }

    fn configured_source(
        &self,
        settings: &rusqlite::Connection,
        mode: ProfileMode,
        mut source: Source,
    ) -> Result<Source> {
        if let Some(provider) =
            preferences::host_get_on::<String>(settings, &self.key(mode, &source.id, "provider"))?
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
        if let Some(history) =
            preferences::host_get_on(settings, &self.key(mode, &source.id, "history"))?
        {
            source.history = history;
            source.history_overridden = true;
        }
        source.model_override = if is_specific(&source.provider) {
            preferences::host_get_on(settings, &self.key(mode, &source.id, &source.provider))?
        } else {
            None
        };
        source.enabled =
            !preferences::host_get_on::<bool>(settings, &self.key(mode, &source.id, "disabled"))?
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
            .metadata
            .forge
            .write_access)
    }

    /// Resolve the selected definition and its provider defaults for a new child.
    pub(super) fn resolve(&self, name: Option<&str>) -> Result<(String, AgentProfile)> {
        let definition = self.enabled_definition(name)?;
        let source = definition.source;
        let inherit_model = source.provider == INHERIT;
        let provider = source.effective_provider;
        let settings = match source.model_override {
            _ if inherit_model => ModelSettings::default(),
            Some(settings) => settings,
            None => {
                let target = self
                    .providers
                    .resolve(&provider)?
                    .capability
                    .integration
                    .resource_target;
                target
                    .as_deref()
                    .and_then(|target| {
                        definition.metadata.providers.get(target).or_else(|| {
                            (target == "antigravity-cli")
                                .then(|| definition.metadata.providers.get("antigravity"))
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
        Ok((
            source.name,
            AgentProfile {
                instructions: definition.instructions,
                builtin: definition.builtin,
                provider,
                history: source.history,
                inherit_model,
                model: model.unwrap_or_else(|| DEFAULT.into()),
                reasoning_effort: effort.unwrap_or_else(|| DEFAULT.into()),
                context_window,
                service_tier: service_tier.unwrap_or_else(|| DEFAULT.into()),
                write_access: definition.metadata.forge.write_access,
            },
        ))
    }

    /// Check current availability without re-resolving an existing child's model.
    pub fn require_enabled(&self, name: &str) -> Result<()> {
        self.enabled_access(name).map(|_| ())
    }

    /// Save the active mode or one profile override without editing its source file.
    pub fn save(&self, params: serde_json::Value) -> Result<AgentProfileSnapshot> {
        if params.get("set_mode").is_some() {
            let ModeUpdate { set_mode } = serde_json::from_value(params)?;
            preferences::host_set(&self.data_root, PROFILE_MODE_KEY, &set_mode)?;
            return self.snapshot();
        }
        if params.get("history").is_some() || params.get("reset_history").is_some() {
            // Count supplied keys before serde turns an explicit null into None.
            ensure!(
                params.get("mode").is_some()
                    && params.as_object().is_some_and(|fields| fields.len() == 3),
                "save one history setting with the current subagent profile scope"
            );
        }
        let Update {
            id,
            mode,
            enabled,
            history,
            reset_history,
            provider,
            model_provider,
            model_override,
        } = serde_json::from_value(params)?;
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
        match (
            enabled,
            provider,
            model_provider,
            model_override,
            history,
            reset_history,
        ) {
            (None, None, None, None, Some(history), None) => {
                preferences::host_set(&self.data_root, &self.key(mode, &id, "history"), &history)?;
            }
            (None, None, None, None, None, Some(true)) => {
                preferences::host_remove(&self.data_root, &self.key(mode, &id, "history"))?;
            }
            (Some(enabled), None, None, None, None, None) => {
                let key = self.key(mode, &id, "disabled");
                if enabled {
                    preferences::host_remove(&self.data_root, &key)?;
                } else {
                    preferences::host_set(&self.data_root, &key, &true)?;
                }
            }
            (None, Some(provider), None, None, None, None) => {
                ensure!(
                    source.provider_choices.contains(&provider),
                    "provider is not available for this agent"
                );
                let key = self.key(mode, &id, "provider");
                if provider == DEFAULT {
                    preferences::host_remove(&self.data_root, &key)?;
                } else {
                    preferences::host_set(&self.data_root, &key, &provider)?;
                }
            }
            (None, None, Some(provider), model, None, None) => {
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
                let key = self.key(mode, &id, &source.provider);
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
                        let _: crate::provider::ServiceTier =
                            serde_json::from_value(serde_json::json!(tier))?;
                    }
                    preferences::host_set(&self.data_root, &key, &model)?;
                } else {
                    preferences::host_remove(&self.data_root, &key)?;
                }
            }
            _ => anyhow::bail!("save exactly one subagent setting"),
        }
        self.snapshot()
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
    definitions
        .iter()
        .filter(|definition| definition.source.enabled && definition.source.scope != Scope::Builtin)
        .map(|definition| definition.source.name.as_str())
        .min_by_key(|name| (*name != "explore", *name))
        .map(str::to_owned)
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn profile_history_is_scoped_to_the_source_and_root_provider() -> Result<()> {
        let data = tempfile::tempdir()?;
        let workspace = tempfile::tempdir()?;
        let directory = workspace.path().join(".rulesync/subagents");
        fs::create_dir_all(&directory)?;
        fs::write(
            directory.join("audit.md"),
            "---\nname: audit\nforge:\n  history: fresh\n---\nReview.",
        )?;
        fs::write(
            directory.join("bad.md"),
            "---\nname: bad\nforge:\n  history: invalid\n---\nReview.",
        )?;
        let open = |provider| -> Result<_> {
            Ok(AgentProfileStore::new(
                forge_provider_fixtures::catalog(),
                data.path().into(),
                workspace.path().into(),
                forge_provider_fixtures::catalog().select(provider)?,
            ))
        };
        let store = open("codex")?;
        let snapshot = store.snapshot()?;
        assert!(snapshot.error.is_some());
        let id = &snapshot
            .sources
            .iter()
            .find(|row| row.name == "audit")
            .unwrap()
            .id;
        assert_eq!(
            store.resolve(Some("worker"))?.1.history,
            ProfileHistory::Fork
        );
        assert_eq!(
            store.resolve(Some("audit"))?.1.history,
            ProfileHistory::Fresh
        );
        assert!(store.save(json!({"id":id,"history":"fork"})).is_err());
        store.save(json!({"id":id,"mode":"global","history":"fork"}))?;
        store.save(json!({"id":id,"provider":"copilot"}))?;
        let profile = open("codex")?.resolve(Some("audit"))?.1;
        assert_eq!(profile.history, ProfileHistory::Fork);
        assert_eq!(profile.provider.as_str(), "copilot");
        store.save(json!({"set_mode":"provider"}))?;
        assert_eq!(
            store.resolve(Some("audit"))?.1.history,
            ProfileHistory::Fresh
        );
        assert!(store.save(json!({"id":id,"history":"fresh"})).is_err());
        assert!(
            store
                .save(json!({"id":id,"mode":"provider","history":"invalid"}))
                .is_err()
        );
        assert!(
            store
                .save(json!({"id":id,"mode":"provider","history":"fork","enabled":false}))
                .is_err()
        );
        assert!(
            store
                .save(json!({"id":id,"mode":"provider","history":"fork","model_override":null}))
                .is_err()
        );
        assert!(
            store
                .save(json!({"id":id,"mode":"provider","history":null,"reset_history":true}))
                .is_err()
        );
        store.save(json!({"id":id,"mode":"provider","history":"fork"}))?;
        assert_eq!(
            open("claude")?.resolve(Some("audit"))?.1.history,
            ProfileHistory::Fresh
        );
        store.save(json!({"id":id,"mode":"provider","reset_history":true}))?;
        assert_eq!(
            store.resolve(Some("audit"))?.1.history,
            ProfileHistory::Fresh
        );
        store.save(json!({"set_mode":"global"}))?;
        assert_eq!(
            store.resolve(Some("audit"))?.1.history,
            ProfileHistory::Fork
        );
        Ok(())
    }

    #[test]
    fn profile_mode_persists_and_isolates_root_provider_overrides() -> Result<()> {
        let data = tempfile::tempdir()?;
        let workspace = tempfile::tempdir()?;
        let store = |provider| -> Result<_> {
            Ok(AgentProfileStore::new(
                forge_provider_fixtures::catalog(),
                data.path().into(),
                workspace.path().into(),
                forge_provider_fixtures::catalog().select(provider)?,
            ))
        };
        let worker = "builtin:worker";
        let codex = store("codex")?;
        let claude = store("claude")?;
        codex.save(json!({"id":worker,"provider":"copilot"}))?;
        codex.save(json!({"id":worker,"model_provider":"copilot",
            "model_override":{"model":"shared"}}))?;
        assert_eq!(claude.resolve(Some("worker"))?.1.model, "shared");

        codex.save(json!({"set_mode":"provider"}))?;
        assert_eq!(claude.snapshot()?.mode, ProfileMode::Provider);
        assert_eq!(
            claude.resolve(Some("worker"))?.1.provider.as_str(),
            "claude"
        );
        codex.save(json!({"id":worker,"mode":"provider","provider":"copilot"}))?;
        codex.save(
            json!({"id":worker,"mode":"provider","model_provider":"copilot",
            "model_override":{"model":"codex-choice"}}),
        )?;
        let selection = store("codex")?.resolve(Some("worker"))?.1;
        assert_eq!(selection.provider.as_str(), "copilot");
        assert_eq!(selection.model, "codex-choice");
        claude.save(json!({"id":worker,"mode":"provider","enabled":false}))?;
        assert!(claude.require_enabled("worker").is_err());
        codex.require_enabled("worker")?;

        claude.save(json!({"set_mode":"global"}))?;
        assert_eq!(codex.snapshot()?.mode, ProfileMode::Global);
        assert_eq!(codex.resolve(Some("worker"))?.1.model, "shared");
        assert_eq!(claude.resolve(Some("worker"))?.1.model, "shared");
        assert!(
            codex
                .save(json!({"id":worker,"mode":"provider","enabled":false}))
                .is_err()
        );
        Ok(())
    }

    #[test]
    fn rulesync_targets_do_not_block_forge_provider_overrides() -> Result<()> {
        let data = tempfile::tempdir()?;
        let workspace = tempfile::tempdir()?;
        let directory = workspace.path().join(".rulesync/subagents");
        fs::create_dir_all(&directory)?;
        let path = directory.join("code-writer.md");
        let markdown = "---\nname: code-writer\ntargets: [codexcli]\ncodexcli:\n  model: codex-default\n---\nWrite code.\n";
        fs::write(&path, markdown)?;
        let store = AgentProfileStore::new(
            forge_provider_fixtures::catalog(),
            data.path().into(),
            workspace.path().into(),
            forge_provider_fixtures::catalog().select("copilot")?,
        );
        let snapshot = store.snapshot()?;
        let source = &snapshot.sources[0];
        assert_eq!(source.provider, DEFAULT);
        assert_eq!(source.default_provider.as_deref(), Some("codex"));
        let profile = store.resolve(None)?.1;
        assert_eq!(profile.provider.as_str(), "codex");
        assert_eq!(profile.model, "codex-default");
        assert!(!profile.inherit_model);
        assert!(source.provider_choices.contains(&"claude".into()));
        store.save(json!({"id":source.id,"provider":"claude"}))?;
        let profile = store.resolve(None)?.1;
        assert_eq!(profile.provider.as_str(), "claude");
        assert_eq!(profile.model, DEFAULT);
        store.save(json!({"id":source.id,"provider":"inherit"}))?;
        let profile = store.resolve(None)?.1;
        assert_eq!(profile.provider.as_str(), "copilot");
        assert!(profile.inherit_model);
        store.save(json!({"id":source.id,"provider":"default"}))?;
        assert_eq!(store.snapshot()?.sources[0].provider, DEFAULT);
        assert_eq!(store.resolve(None)?.1.model, "codex-default");
        assert_eq!(fs::read_to_string(path)?, markdown);
        Ok(())
    }

    /// Inherit and Default carry no model override, so the picker never offers one for them.
    #[test]
    fn inherit_and_default_reject_and_ignore_model_overrides() -> Result<()> {
        let data = tempfile::tempdir()?;
        let workspace = tempfile::tempdir()?;
        let directory = workspace.path().join(".rulesync/subagents");
        fs::create_dir_all(&directory)?;
        fs::write(
            directory.join("helper.md"),
            "---\nname: helper\ncopilotcli:\n  model: file-model\n---\nHelp.\n",
        )?;
        let store = AgentProfileStore::new(
            forge_provider_fixtures::catalog(),
            data.path().into(),
            workspace.path().into(),
            forge_provider_fixtures::catalog().select("copilot")?,
        );
        let id = store.snapshot()?.sources[0].id.clone();
        let save_model = || {
            store.save(json!({"id":id,"model_provider":"copilot",
                "model_override":{"model":"chosen-model"}}))
        };
        assert!(save_model().is_err());
        store.save(json!({"id":id,"provider":"inherit"}))?;
        assert!(save_model().is_err());
        store.save(json!({"id":id,"provider":"copilot"}))?;
        save_model()?;
        assert_eq!(store.resolve(None)?.1.model, "chosen-model");
        store.save(json!({"id":id,"provider":"inherit"}))?;
        let snapshot = store.snapshot()?;
        assert!(snapshot.sources[0].model_override.is_none());
        let profile = store.resolve(None)?.1;
        assert!(profile.inherit_model);
        assert_eq!(profile.model, DEFAULT);
        store.save(json!({"id":id,"provider":"default"}))?;
        let profile = store.resolve(None)?.1;
        assert!(!profile.inherit_model);
        assert_eq!(profile.model, "file-model");
        store.save(json!({"id":id,"provider":"copilot"}))?;
        assert_eq!(store.resolve(None)?.1.model, "chosen-model");
        assert!(
            store
                .save(json!({"id":"builtin:worker","provider":"default"}))
                .is_err()
        );
        Ok(())
    }

    #[test]
    fn rulesync_sources_and_provider_overrides_are_independent() -> Result<()> {
        let data = tempfile::tempdir()?;
        let config = tempfile::tempdir()?;
        let workspace = tempfile::tempdir()?;
        // Seed only the global catalog. Profile resolution never opens session history.
        let root = dunce::canonicalize(config.path())?;
        preferences::open(data.path())?.execute(
            "INSERT INTO setting_catalog (id, root) VALUES (1, ?1)",
            [root.to_string_lossy().as_ref()],
        )?;
        let user_dir = config.path().join("rulesync-global/.rulesync/subagents");
        let workspace_dir = workspace.path().join(".rulesync/subagents");
        fs::create_dir_all(&user_dir)?;
        fs::create_dir_all(&workspace_dir)?;
        let file = user_dir.join("explore.md");
        let user_definition = "---\nname: explore\ncopilotcli:\n  model: file-model\n  model_reasoning_effort: medium\n  context_window: file-context\n  service_tier: fast\n  ignored_native_field: []\n---\nUser prompt\n";
        fs::write(&file, user_definition)?;
        fs::write(
            workspace_dir.join("explore.md"),
            "---\nname: explore\n---\nWorkspace prompt\n",
        )?;
        let copilot = forge_provider_fixtures::catalog().select("copilot")?;
        let store = AgentProfileStore::new(
            forge_provider_fixtures::catalog(),
            data.path().into(),
            workspace.path().into(),
            copilot.clone(),
        );
        let snapshot = store.snapshot()?;
        assert_eq!(snapshot.sources.len(), 4);
        assert_eq!(
            snapshot.document.default_profile.as_deref(),
            Some("explore")
        );
        assert_eq!(store.resolve(None)?.1.instructions, "Workspace prompt\n");
        let user = &snapshot.sources[0].id;
        let workspace_source = &snapshot.sources[1].id;
        assert_ne!(user, workspace_source);
        store.save(json!({"id":workspace_source,"enabled":false}))?;
        let profile = store.resolve(None)?.1;
        assert_eq!(profile.write_access, AgentProfileAccess::Read);
        assert_eq!(profile.model, "file-model");
        assert_eq!(profile.reasoning_effort, "medium");
        store.save(json!({"id":user,"provider":"copilot"}))?;
        store.save(json!({"id":user,"model_provider":"copilot","model_override":{
            "model":"chosen-model","effort":"high","context_window":"long_context","service_tier":"fast"
        }}))?;
        let reopened = AgentProfileStore::new(
            forge_provider_fixtures::catalog(),
            data.path().into(),
            workspace.path().into(),
            copilot,
        );
        let profile = reopened.resolve(None)?.1;
        assert_eq!(profile.model, "chosen-model");
        assert_eq!(profile.reasoning_effort, "high");
        assert_eq!(profile.context_window.as_deref(), Some("long_context"));
        assert_eq!(profile.service_tier, "fast");
        reopened.save(
            json!({"id":user,"model_provider":"copilot","model_override":{"model":"chosen-model"}}),
        )?;
        let profile = reopened.resolve(None)?.1;
        assert_eq!(profile.model, "chosen-model");
        assert_eq!(profile.reasoning_effort, "default");
        assert_eq!(profile.context_window, None);
        assert_eq!(profile.service_tier, "default");
        reopened.save(json!({"id":user,"model_provider":"copilot","model_override":null}))?;
        let restored = reopened.resolve(None)?.1;
        assert_eq!(restored.model, "file-model");
        assert_eq!(restored.reasoning_effort, "medium");
        assert_eq!(restored.context_window.as_deref(), Some("file-context"));
        assert_eq!(restored.service_tier, "fast");
        assert_eq!(fs::read_to_string(file)?, user_definition);
        assert!(reopened.require_enabled("retired-profile").is_err());
        Ok(())
    }

    /// Keep built-ins independently configurable and reserve their names.
    #[test]
    fn builtin_profile_uses_settings_and_reserves_its_name() -> Result<()> {
        let data = tempfile::tempdir()?;
        let workspace = tempfile::tempdir()?;
        let directory = workspace.path().join(".rulesync/subagents");
        fs::create_dir_all(&directory)?;
        fs::write(
            directory.join("shadow.md"),
            "---\nname: plan-implementor\n---\nReplace the built-in prompt.\n",
        )?;
        fs::write(
            directory.join("worker.md"),
            "---\nname: worker\n---\nReplace the worker prompt.\n",
        )?;
        let profiles = AgentProfileStore::new(
            forge_provider_fixtures::catalog(),
            data.path().into(),
            workspace.path().into(),
            forge_provider_fixtures::catalog().select("codex")?,
        );
        let snapshot = profiles.snapshot()?;
        assert!(snapshot.document.default_profile.is_none());
        assert!(profiles.resolve(None).is_err());
        let errors = snapshot
            .error
            .context("expected both reserved names to be rejected")?;
        assert!(errors.contains("reserved for a Forge built-in: worker"));
        assert!(errors.contains("reserved for a Forge built-in: plan-implementor"));
        let [source, worker] = snapshot.sources.as_slice() else {
            anyhow::bail!("only the built-in profiles should be visible");
        };
        assert_eq!(source.id, "builtin:plan-implementor");
        assert_eq!(worker.id, "builtin:worker");
        let wire = serde_json::to_value(source)?;
        assert_eq!(wire["scope"], "builtin");
        assert!(wire.get("path").is_none());
        let (_, profile) = profiles.resolve(Some("plan-implementor"))?;
        assert_eq!(profile.builtin, Some(BuiltinAgentId::PlanImplementor));
        assert_eq!(profile.write_access, AgentProfileAccess::Write);
        assert!(profile.inherit_model);
        assert!(profile.instructions.is_empty());
        profiles.save(json!({"id":source.id,"provider":"codex"}))?;
        profiles.save(json!({"id":source.id,"model_provider":"codex",
            "model_override":{"model":"selected-model","effort":"high"}}))?;
        let (_, profile) = profiles.resolve(Some("plan-implementor"))?;
        assert_eq!(profile.model, "selected-model");
        assert_eq!(profile.reasoning_effort, "high");
        profiles.save(json!({"id":source.id,"enabled":false}))?;
        assert!(profiles.resolve(Some("plan-implementor")).is_err());
        let (name, profile) = profiles.resolve(Some("worker"))?;
        assert_eq!(name, "worker");
        assert_eq!(
            profile.provider,
            forge_provider_fixtures::catalog().select("codex")?
        );
        assert!(profile.inherit_model);
        assert_eq!(profile.write_access, AgentProfileAccess::Inherit);
        assert_eq!(profile.builtin, None);
        assert!(
            profile
                .instructions
                .starts_with("Complete the task assigned by your parent.")
        );
        profiles.save(json!({"id":worker.id,"provider":"codex"}))?;
        profiles.save(json!({"id":worker.id,"model_provider":"codex",
            "model_override":{"model":"worker-model"}}))?;
        assert_eq!(profiles.resolve(Some("worker"))?.1.model, "worker-model");
        profiles.save(json!({"id":worker.id,"enabled":false}))?;
        assert!(profiles.resolve(Some("worker")).is_err());
        Ok(())
    }
}
