use std::{
    collections::BTreeMap,
    fs,
    path::{Path, PathBuf},
};

use anyhow::{Context, Result, ensure};
use forge_providers::registry;
use serde::{Deserialize, Serialize};
use sha2::{Digest, Sha256};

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

/// Settings resolved for a single provider before model capability validation.
pub(super) struct AgentProfile {
    /// Markdown body delivered as the child's standing instructions.
    pub(super) instructions: String,
    /// Provider selected for this child independently of its parent.
    pub(super) provider: ProviderId,
    /// Configured model, or `inherit` when unset.
    pub(super) model: String,
    /// Configured reasoning effort, or `inherit` when unset.
    pub(super) reasoning_effort: String,
    /// Explicit context tier, if the source or picker selected one.
    pub(super) context_window: Option<String>,
    /// Whether an absent context tier can use the parent's tier.
    pub(super) inherit_context: bool,
    /// Configured service tier, or `inherit` when unset.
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
    User,
    Workspace,
}

/// Picker row with source identity and the selected provider's saved model override.
#[derive(Serialize)]
pub(super) struct Source {
    id: String,
    name: String,
    path: PathBuf,
    scope: Scope,
    description: String,
    enabled: bool,
    provider: String,
    provider_choices: Vec<String>,
    model_override: Option<ModelSettings>,
}

struct Definition {
    source: Source,
    metadata: Metadata,
    instructions: String,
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
    sources: Vec<Source>,
    pub(super) document: ProfileDocument,
    pub(crate) error: Option<String>,
}

/// Discover Rulesync Markdown definitions and overlay per-source settings.
pub struct AgentProfileStore {
    data_root: PathBuf,
    workspace: PathBuf,
    root_provider: ProviderId,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Update {
    id: String,
    enabled: Option<bool>,
    provider: Option<String>,
    model_provider: Option<String>,
    model_override: Option<ModelSettings>,
}

impl AgentProfileStore {
    /// Bind catalog discovery to a workspace and its current root provider.
    pub fn new(data_root: PathBuf, workspace: PathBuf, root_provider: ProviderId) -> Self {
        Self {
            data_root,
            workspace,
            root_provider,
        }
    }

    fn key(id: &str, field: &str) -> String {
        format!("subagent:{id}:{field}")
    }

    fn definitions(&self) -> Result<(Vec<Definition>, Option<String>)> {
        let settings = preferences::open(&self.data_root)?;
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
                match self.definition(&settings, &path, scope) {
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
        Ok((
            definitions.into_iter().flatten().collect(),
            (!errors.is_empty()).then(|| errors.join("\n")),
        ))
    }

    fn definition(
        &self,
        settings: &rusqlite::Connection,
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
        let mut provider_choices = vec!["inherit".into()];
        let mut default_provider =
            matches_target(&metadata, &self.root_provider)?.then(|| "inherit".to_owned());
        for registration in registry::descriptors() {
            if !registration.selectable {
                continue;
            }
            if default_provider.is_none() && matches_target(&metadata, &registration.id)? {
                default_provider = Some(registration.id.to_string());
            }
            provider_choices.push(registration.id.to_string());
        }
        let provider = preferences::host_get_on::<String>(settings, &Self::key(&id, "provider"))?
            .filter(|provider| provider_choices.contains(provider))
            .or(default_provider)
            .unwrap_or_else(|| "inherit".into());
        let actual_provider = if provider == "inherit" {
            self.root_provider.as_str()
        } else {
            &provider
        };
        let model_override = preferences::host_get_on(settings, &Self::key(&id, actual_provider))?;
        let enabled = !preferences::host_get_on::<bool>(settings, &Self::key(&id, "disabled"))?
            .unwrap_or(false);
        Ok(Definition {
            source: Source {
                id,
                name: name.clone(),
                path,
                scope,
                description: metadata.description.clone(),
                enabled,
                provider,
                provider_choices,
                model_override,
            },
            metadata,
            instructions: instructions.to_owned(),
        })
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
        let default_profile = default_profile(
            profiles
                .iter()
                .filter(|(_, profile)| profile.enabled)
                .map(|(name, _)| name.as_str()),
        );
        Ok(AgentProfileSnapshot {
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
    pub(super) fn resolve(&self, name: Option<&str>) -> Result<(String, AgentProfile)> {
        let (definitions, error) = self.definitions()?;
        let default;
        let name = if let Some(name) = name {
            name
        } else {
            default = default_profile(
                definitions
                    .iter()
                    .filter(|definition| definition.source.enabled)
                    .map(|definition| definition.source.name.as_str()),
            );
            default
                .as_deref()
                .with_context(|| error.unwrap_or_else(|| "no enabled Rulesync subagents".into()))?
        };
        let definition = definitions
            .into_iter()
            .rev()
            .find(|definition| definition.source.name == name && definition.source.enabled)
            .with_context(|| format!("subagent profile is missing or disabled: {name}"))?;
        let source = definition.source;
        let provider = if source.provider == "inherit" {
            self.root_provider.clone()
        } else {
            registry::select(&source.provider)?
        };
        let inherit_context = source.model_override.is_none();
        let fallback = if inherit_context {
            "inherit"
        } else {
            "default"
        };
        let settings = match source.model_override {
            Some(settings) => settings,
            None => {
                let target = registry::resolve(&provider)?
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
            name.to_owned(),
            AgentProfile {
                instructions: definition.instructions,
                provider,
                model: model.unwrap_or_else(|| fallback.into()),
                reasoning_effort: effort.unwrap_or_else(|| fallback.into()),
                context_window,
                inherit_context,
                service_tier: service_tier.unwrap_or_else(|| fallback.into()),
                write_access: definition.metadata.forge.write_access,
            },
        ))
    }

    /// Check current availability without re-resolving an existing child's model.
    pub fn require_enabled(&self, name: &str) -> Result<()> {
        let snapshot = self.snapshot()?;
        ensure!(
            snapshot
                .document
                .profiles
                .get(name)
                .is_some_and(|profile| profile.enabled),
            "subagent profile is missing or disabled: {name}"
        );
        Ok(())
    }

    /// Save one setting for a discovered source without editing its file.
    pub fn save(&self, params: serde_json::Value) -> Result<AgentProfileSnapshot> {
        let Update {
            id,
            enabled,
            provider,
            model_provider,
            model_override,
        } = serde_json::from_value(params)?;
        let source = self
            .snapshot()?
            .sources
            .into_iter()
            .find(|source| source.id == id)
            .context("subagent definition is no longer available")?;
        match (enabled, provider, model_provider, model_override) {
            (Some(enabled), None, None, None) => {
                let key = Self::key(&id, "disabled");
                if enabled {
                    preferences::host_remove(&self.data_root, &key)?;
                } else {
                    preferences::host_set(&self.data_root, &key, &true)?;
                }
            }
            (None, Some(provider), None, None) => {
                ensure!(
                    source.provider_choices.contains(&provider),
                    "provider is not available for this agent"
                );
                preferences::host_set(&self.data_root, &Self::key(&id, "provider"), &provider)?;
            }
            (None, None, Some(provider), model) => {
                let provider = registry::select(&provider)?;
                let actual = if source.provider == "inherit" {
                    self.root_provider.as_str()
                } else {
                    &source.provider
                };
                ensure!(
                    provider.as_str() == actual,
                    "the agent provider changed before the model was saved"
                );
                let key = Self::key(&id, actual);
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

fn matches_target(metadata: &Metadata, provider: &ProviderId) -> Result<bool> {
    let target = registry::resolve(provider)?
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

fn default_profile<'a>(names: impl Iterator<Item = &'a str>) -> Option<String> {
    names
        .min_by_key(|name| (*name != "explore", *name))
        .map(str::to_owned)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::settings::SettingsStore;
    use serde_json::json;

    #[test]
    fn rulesync_default_prefers_explore_over_other_enabled_profiles() {
        assert_eq!(
            default_profile(["code-writer", "explore", "review"].into_iter()).as_deref(),
            Some("explore")
        );
        assert_eq!(
            default_profile(["review", "code-writer"].into_iter()).as_deref(),
            Some("code-writer")
        );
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
            data.path().into(),
            workspace.path().into(),
            registry::select("copilot")?,
        );
        let snapshot = store.snapshot()?;
        let source = &snapshot.sources[0];
        assert_eq!(source.provider, "codex");
        assert_eq!(store.resolve(None)?.1.model, "codex-default");
        assert!(source.provider_choices.contains(&"claude".into()));
        store.save(json!({"id":source.id,"provider":"claude"}))?;
        let profile = store.resolve(None)?.1;
        assert_eq!(profile.provider.as_str(), "claude");
        assert_eq!(profile.model, "inherit");
        store.save(json!({"id":source.id,"provider":"inherit"}))?;
        assert_eq!(store.resolve(None)?.1.provider.as_str(), "copilot");
        assert_eq!(fs::read_to_string(path)?, markdown);
        Ok(())
    }

    #[test]
    fn rulesync_sources_and_provider_overrides_are_independent() -> Result<()> {
        let data = tempfile::tempdir()?;
        let config = tempfile::tempdir()?;
        let workspace = tempfile::tempdir()?;
        SettingsStore::open(data.path())?.configure_catalog(config.path())?;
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
        let copilot = registry::select("copilot")?;
        let store =
            AgentProfileStore::new(data.path().into(), workspace.path().into(), copilot.clone());
        let snapshot = store.snapshot()?;
        assert_eq!(snapshot.sources.len(), 2);
        assert_eq!(store.resolve(None)?.1.instructions, "Workspace prompt\n");
        let user = &snapshot.sources[0].id;
        let workspace_source = &snapshot.sources[1].id;
        assert_ne!(user, workspace_source);
        store.save(json!({"id":workspace_source,"enabled":false}))?;
        let profile = store.resolve(None)?.1;
        assert_eq!(profile.write_access, AgentProfileAccess::Read);
        assert_eq!(profile.model, "file-model");
        assert_eq!(profile.reasoning_effort, "medium");
        store.save(json!({"id":user,"model_provider":"copilot","model_override":{
            "model":"chosen-model","effort":"high","context_window":"long_context","service_tier":"fast"
        }}))?;
        let reopened = AgentProfileStore::new(data.path().into(), workspace.path().into(), copilot);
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
        assert!(!profile.inherit_context);
        assert_eq!(profile.service_tier, "default");
        let codex = AgentProfileStore::new(
            data.path().into(),
            workspace.path().into(),
            registry::select("codex")?,
        );
        assert_eq!(codex.resolve(None)?.1.model, "inherit");
        reopened.save(json!({"id":user,"model_provider":"copilot","model_override":null}))?;
        let restored = reopened.resolve(None)?.1;
        assert_eq!(restored.model, "file-model");
        assert_eq!(restored.reasoning_effort, "medium");
        assert_eq!(restored.context_window.as_deref(), Some("file-context"));
        assert!(restored.inherit_context);
        assert_eq!(restored.service_tier, "fast");
        assert_eq!(fs::read_to_string(file)?, user_definition);
        assert!(reopened.require_enabled("retired-profile").is_err());
        Ok(())
    }
}
