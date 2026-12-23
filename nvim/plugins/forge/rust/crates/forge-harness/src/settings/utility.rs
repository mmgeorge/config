use std::path::PathBuf;

use forge_provider_api::registry::ProviderCatalog;

use crate::error::{Context, Result, ensure};
use crate::settings::{BackgroundPreferences as Preferences, SettingScope, SettingsStore};
use serde::{Deserialize, Serialize};

/// Select independently saved model settings for persistent or isolated generation.
#[derive(Clone, Copy, Default, Deserialize)]
#[serde(rename_all = "snake_case")]
enum Purpose {
    #[default]
    Background,
    Commit,
}

impl Purpose {
    fn key(self) -> &'static str {
        match self {
            Self::Background => "background",
            Self::Commit => "commit",
        }
    }
}

/// Keep Commit preferences editable for every registered provider; Background needs a durable runner.
fn validate_provider(providers: ProviderCatalog, provider: &str, purpose: Purpose) -> Result<()> {
    let kind = providers
        .select(provider)
        .map_err(crate::HarnessError::from)?;
    let integration = providers
        .resolve(&kind)
        .map_err(crate::HarnessError::from)?
        .capability
        .integration;
    ensure!(
        match purpose {
            Purpose::Background => integration.background_generation,
            Purpose::Commit => true,
        },
        "{provider} does not support {}",
        match purpose {
            Purpose::Background => "Background sessions",
            Purpose::Commit => "isolated generation",
        }
    );
    Ok(())
}

fn validate(providers: ProviderCatalog, settings: &Preferences, purpose: Purpose) -> Result<()> {
    settings.auto_compaction.validate(None)?;
    if let Some(provider) = &settings.provider {
        validate_provider(providers, provider, purpose)?;
    }
    for (provider, choice) in &settings.models {
        ensure!(
            !provider.trim().is_empty() && !choice.model.trim().is_empty(),
            "Background model cannot be empty"
        );
        validate_provider(providers, provider, purpose)?;
        if let Some(thinking) = &choice.thinking {
            ensure!(
                !thinking.trim().is_empty(),
                "Background thinking setting cannot be empty"
            );
        }
    }
    Ok(())
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
pub struct SettingsRequest {
    #[serde(default)]
    purpose: Purpose,
    data_root: PathBuf,
    global_config_dir: Option<PathBuf>,
    workspace: Option<PathBuf>,
    scope: Option<SettingScope>,
    defaults: Preferences,
    expected_revision: Option<u64>,
    settings: Option<Preferences>,
}

#[derive(Debug, Serialize)]
pub struct SettingsSnapshot {
    revision: u64,
    settings: Preferences,
}

fn apply(providers: ProviderCatalog, request: SettingsRequest) -> Result<SettingsSnapshot> {
    use crate::workspace::{WorkspaceKind, resolve};
    validate(providers, &request.defaults, request.purpose)?;
    let mut store = SettingsStore::open(&request.data_root)?;
    if let Some(directory) = &request.global_config_dir {
        crate::settings::register_config_directory(&request.data_root, directory)?;
    }
    let workspace = match request.workspace {
        Some(path) => match resolve(&path)? {
            WorkspaceKind::Git(root) | WorkspaceKind::Untracked(root) => root,
        },
        None => PathBuf::new(),
    };
    let workspace = workspace.to_string_lossy();
    let scope = request.scope.unwrap_or(SettingScope::Workspace);
    let mut snapshot = store.through_scope(&workspace, scope, request.purpose.key())?;
    let mut settings = request.defaults;
    let mut provider = snapshot.provider;
    if provider.is_none() && matches!(request.purpose, Purpose::Commit) {
        provider = snapshot.desired.provider_settings.remove("background");
    }
    if let Some(provider) = provider {
        provider.apply_background(&mut settings)?;
        validate(providers, &settings, request.purpose)?;
    }
    if settings.provider.is_none() {
        settings.provider = providers
            .background_default_id()
            .map(|provider| provider.as_str().to_owned());
    }
    let revision = if let Some(selected) = request.settings {
        validate(providers, &selected, request.purpose)?;
        let scope = request.scope.unwrap_or(SettingScope::Global);
        ensure!(
            scope != SettingScope::Session
                && (scope != SettingScope::Workspace || !workspace.is_empty()),
            "utility settings require a configuration file scope"
        );
        let patch = crate::settings::ProviderPreferences::background(
            selected.clone(),
            request.scope.map(|_| &settings),
        );
        patch.clone().apply_background(&mut settings)?;
        store.save_scoped_provider(
            request
                .expected_revision
                .context("Background settings require an expected revision")?,
            scope,
            &workspace,
            request.purpose.key(),
            &patch,
        )?
    } else {
        snapshot.revision
    };
    Ok(SettingsSnapshot { revision, settings })
}

/// Read effective or save scoped utility model preferences.
pub async fn dispatch(
    providers: ProviderCatalog,
    request: SettingsRequest,
) -> Result<SettingsSnapshot> {
    tokio::task::spawn_blocking(move || apply(providers, request)).await?
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{session::AutoCompaction, settings::BackgroundModel as ModelChoice};
    use std::collections::BTreeMap;

    fn request(
        data_root: &std::path::Path,
        defaults: Preferences,
        settings: Option<Preferences>,
        expected_revision: Option<u64>,
    ) -> SettingsRequest {
        SettingsRequest {
            purpose: Purpose::Background,
            data_root: data_root.to_owned(),
            global_config_dir: None,
            workspace: None,
            scope: None,
            defaults,
            settings,
            expected_revision,
        }
    }

    fn choice(model: &str, thinking: Option<&str>) -> ModelChoice {
        ModelChoice {
            model: model.into(),
            thinking: thinking.map(str::to_owned),
            service_tier: Default::default(),
        }
    }

    fn defaults() -> Preferences {
        Preferences {
            auto_compaction: AutoCompaction {
                enabled: true,
                threshold_tokens: 128000,
            },
            provider: None,
            models: BTreeMap::from([("codex".into(), choice("gpt-6-luna", Some("low")))]),
        }
    }

    #[test]
    fn utility_changes_only_override_the_selected_fields() {
        let directory = tempfile::tempdir().unwrap();
        let mut chosen = defaults();
        chosen.auto_compaction.enabled = false;
        let mut edit = request(directory.path(), defaults(), Some(chosen), Some(0));
        edit.scope = Some(SettingScope::User);
        apply(forge_provider_fixtures::catalog(), edit).unwrap();
        let mut global = defaults();
        global.models.get_mut("codex").unwrap().model = "orchard".into();
        apply(
            forge_provider_fixtures::catalog(),
            request(directory.path(), defaults(), Some(global), Some(1)),
        )
        .unwrap();
        let mut read = request(directory.path(), defaults(), None, None);
        let user = apply(
            forge_provider_fixtures::catalog(),
            request(directory.path(), defaults(), None, None),
        )
        .unwrap();
        assert_eq!(user.settings.models["codex"].model, "orchard");
        assert!(!user.settings.auto_compaction.enabled);
        read.scope = Some(SettingScope::Global);
        assert!(
            apply(forge_provider_fixtures::catalog(), read)
                .unwrap()
                .settings
                .auto_compaction
                .enabled
        );
    }

    /// Commit selections seed from earlier preferences and then save independently.
    #[test]
    fn commit_preferences_are_independent() {
        let directory = tempfile::tempdir().unwrap();
        let original = apply(
            forge_provider_fixtures::catalog(),
            request(directory.path(), defaults(), Some(defaults()), Some(0)),
        )
        .unwrap();
        let mut commit = request(directory.path(), defaults(), None, None);
        commit.purpose = Purpose::Commit;
        let seeded = apply(forge_provider_fixtures::catalog(), commit).unwrap();
        assert_eq!(
            seeded.settings.models["codex"].model,
            original.settings.models["codex"].model
        );
        let mut selected = seeded.settings.clone();
        selected.models.get_mut("codex").unwrap().model = "another-model".into();
        let mut commit = request(
            directory.path(),
            defaults(),
            Some(selected),
            Some(seeded.revision),
        );
        commit.purpose = Purpose::Commit;
        apply(forge_provider_fixtures::catalog(), commit).unwrap();
        let background = apply(
            forge_provider_fixtures::catalog(),
            request(directory.path(), defaults(), None, None),
        )
        .unwrap();
        assert_eq!(
            background.settings.models["codex"].model,
            original.settings.models["codex"].model
        );
        let mut commit = request(directory.path(), defaults(), None, None);
        commit.purpose = Purpose::Commit;
        assert_eq!(
            apply(forge_provider_fixtures::catalog(), commit)
                .unwrap()
                .settings
                .models["codex"]
                .model,
            "another-model"
        );
    }

    /// Mixed-provider defaults cannot disable the picker, and every registered choice persists.
    #[test]
    fn commit_preferences_accept_every_provider() {
        let directory = tempfile::tempdir().unwrap();
        let mut baseline = defaults();
        baseline
            .models
            .insert("claude".into(), choice("haiku", None));
        baseline
            .models
            .insert("antigravity".into(), choice("default", None));
        let mut read = request(directory.path(), baseline.clone(), None, None);
        read.purpose = Purpose::Commit;
        let mut snapshot = apply(forge_provider_fixtures::catalog(), read).unwrap();
        for provider in ["claude", "antigravity", "codex", "copilot"] {
            let mut selected = snapshot.settings.clone();
            selected.provider = Some(provider.into());
            let mut save = request(
                directory.path(),
                baseline.clone(),
                Some(selected),
                Some(snapshot.revision),
            );
            save.purpose = Purpose::Commit;
            apply(forge_provider_fixtures::catalog(), save).unwrap();
            let mut read = request(directory.path(), baseline.clone(), None, None);
            read.purpose = Purpose::Commit;
            snapshot = apply(forge_provider_fixtures::catalog(), read).unwrap();
            assert_eq!(snapshot.settings.provider.as_deref(), Some(provider));
        }
    }

    /// Settings saved before the provider field existed still load and take the registry default.
    #[test]
    fn saved_settings_without_provider_resolve_the_registry_default() {
        let directory = tempfile::tempdir().unwrap();
        let legacy = Preferences {
            auto_compaction: AutoCompaction {
                enabled: false,
                threshold_tokens: 64000,
            },
            models: BTreeMap::new(),
            provider: None,
        };
        apply(
            forge_provider_fixtures::catalog(),
            request(directory.path(), defaults(), Some(legacy), Some(0)),
        )
        .unwrap();
        let result = apply(
            forge_provider_fixtures::catalog(),
            request(directory.path(), defaults(), None, None),
        )
        .unwrap();
        assert_eq!(result.settings.provider.as_deref(), Some("codex"));
        assert!(!result.settings.auto_compaction.enabled);
    }

    /// A chosen Background provider survives later saves that change other preferences.
    #[test]
    fn saved_provider_survives_later_saves() {
        let directory = tempfile::tempdir().unwrap();
        let mut chosen = defaults();
        chosen.provider = Some("copilot".into());
        let saved = apply(
            forge_provider_fixtures::catalog(),
            request(directory.path(), defaults(), Some(chosen), Some(0)),
        )
        .unwrap();
        let mut changed = saved.settings.clone();
        changed.auto_compaction.enabled = false;
        changed.provider = None;
        let revision = Some(saved.revision);
        let result = apply(
            forge_provider_fixtures::catalog(),
            request(directory.path(), defaults(), Some(changed), revision),
        )
        .unwrap();
        assert_eq!(result.settings.provider.as_deref(), Some("copilot"));
    }

    /// A provider that cannot run Background sessions fails loudly instead of being reset.
    #[test]
    fn unsupported_provider_is_rejected() {
        let directory = tempfile::tempdir().unwrap();
        let mut chosen = defaults();
        chosen.provider = Some("antigravity".into());
        let error = apply(
            forge_provider_fixtures::catalog(),
            request(directory.path(), defaults(), Some(chosen), Some(0)),
        )
        .expect_err("antigravity cannot run Background sessions");
        assert!(
            error
                .to_string()
                .contains("does not support Background sessions")
        );
    }
}
