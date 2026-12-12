use forge_providers::registry;
use serde::Deserialize;
use serde_json::{Value, json};
use std::collections::BTreeMap;

/// Capture native switches once per host, including for adapters created lazily.
#[derive(Deserialize)]
pub(crate) struct ProviderFeatures(BTreeMap<String, BTreeMap<String, bool>>);

impl ProviderFeatures {
    fn enabled(&self, provider: &str, feature: &registry::ProviderFeature) -> bool {
        self.0
            .get(provider)
            .filter(|_| feature.configure.is_some())
            .and_then(|values| values.get(feature.id))
            .copied()
            .unwrap_or(feature.enabled)
    }

    pub(crate) fn apply(&self, launch: &mut crate::provider::ProviderLaunch) {
        if launch.command.is_empty() {
            return;
        }
        let id = launch.kind.as_str();
        for feature in registry::features(id) {
            if let Some(configure) = feature.configure {
                configure(&mut launch.command, feature.id, self.enabled(id, feature));
            }
        }
    }

    /// Project saved choices alongside the startup values for the settings picker.
    pub(crate) fn rows(&self, running: &Self) -> Vec<Value> {
        let mut rows = Vec::new();
        for provider in registry::descriptors() {
            let id = provider.id.as_str();
            for feature in registry::features(id) {
                rows.push(json!({
                    "provider": id,
                    "section": provider.label,
                    "feature": {
                        "id": feature.id,
                        "label": feature.label,
                        "description": feature.description,
                        "editable": feature.configure.is_some(),
                    },
                    "saved": self.enabled(id, feature),
                    "running": running.enabled(id, feature),
                }));
            }
        }
        rows
    }
}
