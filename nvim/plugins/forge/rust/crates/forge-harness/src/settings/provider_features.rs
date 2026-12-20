use crate::protocol::settings;
use forge_provider_api::{registration::ProviderFeature, registry::ProviderCatalog};
use serde::Deserialize;
use std::collections::BTreeMap;

/// Capture native switches once per host, including for adapters created lazily.
#[derive(Default, Deserialize)]
pub(crate) struct ProviderFeatures(BTreeMap<String, BTreeMap<String, bool>>);

impl ProviderFeatures {
    /// Read one committed process-switch snapshot from an attached or standalone preferences handle.
    pub(crate) fn read(connection: &rusqlite::Connection) -> crate::error::Result<(u64, Self)> {
        use crate::error::Context;
        let (revision, payload) = connection.query_row(
            "SELECT revision,
                (SELECT json_group_object(identity, json_extract(payload, '$.features'))
                 FROM persistent_setting_layer WHERE scope='provider' AND json_type(payload, '$.features') IS NOT NULL)
             FROM setting_revision WHERE id=1",
            [],
            |row| Ok((row.get::<_, u64>(0)?, row.get::<_, String>(1)?)),
        )?;
        Ok((
            revision,
            serde_json::from_str(&payload).context("decode provider features")?,
        ))
    }

    fn enabled(&self, provider: &str, feature: &ProviderFeature) -> bool {
        self.0
            .get(provider)
            .filter(|_| feature.configure.is_some())
            .and_then(|values| values.get(feature.id))
            .copied()
            .unwrap_or(feature.enabled)
    }

    pub(crate) fn apply(
        &self,
        providers: ProviderCatalog,
        launch: &mut crate::provider::ProviderLaunch,
    ) {
        if launch.command.is_empty() {
            return;
        }
        let id = launch.kind.as_str();
        for feature in providers.features(id) {
            if let Some(configure) = feature.configure {
                configure(&mut launch.command, feature.id, self.enabled(id, feature));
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
                        editable: feature.configure.is_some(),
                    },
                    saved: self.enabled(id, feature),
                    running: running.enabled(id, feature),
                });
            }
        }
        rows
    }
}
