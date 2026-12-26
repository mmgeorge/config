use std::path::PathBuf;

use forge_provider_api::registry::ProviderCatalog;

use crate::error::{Context, Result, ensure};
use crate::settings::{SettingScope, SettingsStore, UtilityPreferences};
use serde::{Deserialize, Serialize};

/// `provider_settings` entry that holds these choices. Users see it in their settings file.
const PROVIDER_SETTINGS_KEY: &str = "commit";

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
pub struct SettingsRequest {
    data_root: PathBuf,
    global_config_dir: Option<PathBuf>,
    workspace: Option<PathBuf>,
    scope: Option<SettingScope>,
    defaults: UtilityPreferences,
    expected_revision: Option<u64>,
    settings: Option<UtilityPreferences>,
}

#[derive(Debug, Serialize)]
pub struct SettingsSnapshot {
    revision: u64,
    settings: UtilityPreferences,
}

fn apply(providers: ProviderCatalog, request: SettingsRequest) -> Result<SettingsSnapshot> {
    use crate::workspace::{WorkspaceKind, resolve};
    validate(providers, &request.defaults)?;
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
    let snapshot = store.through_scope(&workspace, scope, PROVIDER_SETTINGS_KEY)?;
    let mut settings = request.defaults;
    if let Some(saved) = snapshot.provider {
        saved.apply_utility(&mut settings)?;
        validate(providers, &settings)?;
    }
    settings
        .provider
        .get_or_insert_with(|| providers.default_id().as_str().to_owned());
    let revision = if let Some(selected) = request.settings {
        validate(providers, &selected)?;
        let scope = request.scope.unwrap_or(SettingScope::Global);
        ensure!(
            scope != SettingScope::Session
                && (scope != SettingScope::Workspace || !workspace.is_empty()),
            "utility settings require a configuration file scope"
        );
        let patch = crate::settings::ProviderPreferences::utility(
            selected.clone(),
            request.scope.map(|_| &settings),
        );
        patch.clone().apply_utility(&mut settings)?;
        store.save_scoped_provider(
            request
                .expected_revision
                .context("utility settings require an expected revision")?,
            scope,
            &workspace,
            PROVIDER_SETTINGS_KEY,
            &patch,
        )?
    } else {
        snapshot.revision
    };
    Ok(SettingsSnapshot { revision, settings })
}

/// Read effective or save scoped utility model preferences.
pub async fn apply_async(
    providers: ProviderCatalog,
    request: SettingsRequest,
) -> Result<SettingsSnapshot> {
    tokio::task::spawn_blocking(move || apply(providers, request)).await?
}

fn validate(providers: ProviderCatalog, settings: &UtilityPreferences) -> Result<()> {
    if let Some(provider) = &settings.provider {
        providers.select(provider)?;
    }
    for (provider, choice) in &settings.models {
        ensure!(
            !choice.model.trim().is_empty(),
            "utility model cannot be empty"
        );
        providers.select(provider)?;
        if let Some(thinking) = &choice.thinking {
            ensure!(
                !thinking.trim().is_empty(),
                "utility thinking setting cannot be empty"
            );
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::settings::store::UtilityModel;
    use std::collections::BTreeMap;

    fn request(
        data_root: &std::path::Path,
        defaults: UtilityPreferences,
        settings: Option<UtilityPreferences>,
        expected_revision: Option<u64>,
    ) -> SettingsRequest {
        SettingsRequest {
            data_root: data_root.to_owned(),
            global_config_dir: None,
            workspace: None,
            scope: None,
            defaults,
            settings,
            expected_revision,
        }
    }

    fn choice(model: &str, thinking: Option<&str>) -> UtilityModel {
        UtilityModel {
            model: model.into(),
            thinking: thinking.map(str::to_owned),
            service_tier: Default::default(),
        }
    }

    fn defaults() -> UtilityPreferences {
        UtilityPreferences {
            provider: None,
            models: BTreeMap::from([("codex".into(), choice("gpt-6-luna", Some("low")))]),
        }
    }

    #[test]
    fn utility_changes_only_override_the_selected_fields() {
        let directory = tempfile::tempdir().unwrap();
        let mut chosen = defaults();
        chosen.provider = Some("copilot".into());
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
        assert_eq!(user.settings.provider.as_deref(), Some("copilot"));
        read.scope = Some(SettingScope::Global);
        let global = apply(forge_provider_fixtures::catalog(), read).unwrap();
        assert_eq!(global.settings.provider.as_deref(), Some("codex"));
    }

    /// Mixed-provider defaults cannot disable the picker, and every registered choice persists.
    #[test]
    fn every_provider_can_be_saved() {
        let directory = tempfile::tempdir().unwrap();
        let mut baseline = defaults();
        baseline
            .models
            .insert("claude".into(), choice("haiku", None));
        baseline
            .models
            .insert("antigravity".into(), choice("default", None));
        let read = request(directory.path(), baseline.clone(), None, None);
        let mut snapshot = apply(forge_provider_fixtures::catalog(), read).unwrap();
        for provider in ["claude", "antigravity", "codex", "copilot"] {
            let mut selected = snapshot.settings.clone();
            selected.provider = Some(provider.into());
            let save = request(
                directory.path(),
                baseline.clone(),
                Some(selected),
                Some(snapshot.revision),
            );
            apply(forge_provider_fixtures::catalog(), save).unwrap();
            let read = request(directory.path(), baseline.clone(), None, None);
            snapshot = apply(forge_provider_fixtures::catalog(), read).unwrap();
            assert_eq!(snapshot.settings.provider.as_deref(), Some(provider));
        }
    }

    /// A chosen provider survives later saves that change other preferences.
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
        changed
            .models
            .insert("codex".into(), choice("orchard", None));
        changed.provider = None;
        let revision = Some(saved.revision);
        let result = apply(
            forge_provider_fixtures::catalog(),
            request(directory.path(), defaults(), Some(changed), revision),
        )
        .unwrap();
        assert_eq!(result.settings.provider.as_deref(), Some("copilot"));
    }
}
