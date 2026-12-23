use crate::protocol::settings::{self, ContextWindow, FeatureValue};
use forge_provider_api::{
    registration::{LaunchSetting, ProviderFeature},
    registry::ProviderCatalog,
};
use std::collections::BTreeMap;
use std::path::Path;

/// Capture native launch settings once per host, including for adapters created lazily.
#[derive(Default)]
pub(crate) struct ProviderFeatures {
    switches: BTreeMap<String, BTreeMap<String, bool>>,
    windows: BTreeMap<String, ContextWindow>,
}

impl ProviderFeatures {
    /// Resolve launch settings for the workspace before starting its provider.
    pub(crate) fn read_workspace(
        root: &Path,
        workspace: &str,
    ) -> crate::error::Result<(u64, Self)> {
        use forge_history::preferences::Records;
        let mut features = Self::default();
        for (scope, identity) in [("global", ""), ("user", ""), ("workspace", workspace)] {
            let layer = super::store::read_layer(root, scope, identity)?;
            for (provider, settings) in layer.provider_settings {
                if let Some(window) = settings.model_context_window {
                    features.windows.insert(provider.clone(), window);
                }
                if let Some(switches) = settings.features.flatten() {
                    features
                        .switches
                        .entry(provider)
                        .or_default()
                        .extend(switches);
                }
            }
        }
        Ok((Records::load(root)?.revision, features))
    }

    /// Append only the arguments owned by the selected adapter.
    pub(crate) fn apply(
        &self,
        providers: ProviderCatalog,
        launch: &mut crate::session::provider::ProviderLaunch,
    ) {
        if launch.command.is_empty() {
            return;
        }
        let id = launch.kind.as_str();
        for feature in providers.features(id) {
            match feature.setting {
                LaunchSetting::Managed(_) => {}
                LaunchSetting::Switch { enabled, configure } => {
                    configure(
                        &mut launch.command,
                        feature.id,
                        self.enabled(id, feature.id, enabled),
                    );
                }
                LaunchSetting::ContextWindow(configure) => {
                    if let Some(&ContextWindow::Tokens(tokens)) = self.windows.get(id) {
                        configure(&mut launch.command, tokens);
                    }
                }
            }
        }
    }

    /// Project saved choices alongside the startup values for the settings picker.
    pub(crate) fn rows(
        &self,
        providers: ProviderCatalog,
        running: &Self,
    ) -> Vec<settings::ProviderFeature> {
        let mut rows = Vec::new();
        let defaults = Self::default();
        for provider in providers.descriptors() {
            let id = provider.id.as_str();
            for feature in providers.features(id) {
                rows.push(settings::ProviderFeature {
                    provider: id.to_owned(),
                    section: provider.label.to_string(),
                    feature: settings::Feature {
                        id: feature.id.to_owned(),
                        label: feature.label.to_owned(),
                        description: feature.description.to_owned(),
                        editable: !matches!(feature.setting, LaunchSetting::Managed(_)),
                    },
                    default: defaults.value(id, feature),
                    saved: self.value(id, feature),
                    running: running.value(id, feature),
                });
            }
        }
        rows
    }

    fn value(&self, provider: &str, feature: &ProviderFeature) -> FeatureValue {
        match feature.setting {
            LaunchSetting::Managed(enabled) => FeatureValue::Switch(enabled),
            LaunchSetting::Switch { enabled, .. } => {
                FeatureValue::Switch(self.enabled(provider, feature.id, enabled))
            }
            LaunchSetting::ContextWindow(_) => {
                FeatureValue::ContextWindow(self.windows.get(provider).copied().unwrap_or_default())
            }
        }
    }

    fn enabled(&self, provider: &str, key: &str, default: bool) -> bool {
        self.switches
            .get(provider)
            .and_then(|values| values.get(key))
            .copied()
            .unwrap_or(default)
    }
}
