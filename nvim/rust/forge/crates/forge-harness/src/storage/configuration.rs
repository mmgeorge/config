use super::*;
use crate::broker::{Clock, SystemClock};

pub(crate) mod event_settings {
    pub(crate) use super::super::event_store::configuration::{
        application, begin_application, confirm_application, patch_overrides,
    };
    pub(crate) use super::super::event_store::session::{
        set_settings_overrides, settings_overrides,
    };
}

const INTENT_KIND: &str = "configuration_intent_v1";

/// Retain the exact settings mutation paired with a committed session configuration.
#[derive(Clone, Deserialize, Serialize)]
pub(crate) struct ConfigurationIntent {
    pub(crate) id: String,
    pub(crate) session: String,
    pub(crate) workspace: String,
    pub(crate) provider: String,
    pub(crate) revision: u64,
    pub(crate) scope: crate::settings::SettingScope,
    pub(crate) portable: Option<crate::settings::PortableSettings>,
    pub(crate) provider_setting: Option<serde_json::Value>,
}

/// Retain the settings request and preference write in the same session transaction.
#[derive(Deserialize, Serialize)]
struct PendingConfiguration<Intent, Preference> {
    intent: Intent,
    preference: Option<Preference>,
}

impl SqliteStore {
    /// Open a settings reader bound to this history handle's session layer.
    pub(crate) fn open_settings_for_history(&self) -> Result<crate::settings::SettingsStore> {
        let connection = database::HistoryConnection::read_only(&self.data_root)?;
        crate::settings::SettingsStore::with_layer_view(connection)
    }

    /// Replay only an unacknowledged settings mutation from an owned host commit.
    pub(crate) fn recover_configuration_intent(
        &mut self,
        data_root: &Path,
        session: &str,
    ) -> Result<bool> {
        return self.recover_owned_event_configuration(session);
    }
    /// Atomically retain the settings and preference intent with the owned session.
    pub(crate) fn commit_configuration_intent(
        &mut self,
        session: &HarnessSession,
        client: &str,
        preference: Option<&HarnessPreference>,
        intent: &ConfigurationIntent,
    ) -> Result<()> {
        self.event_session_configure(session, client, intent.clone(), preference.cloned())?;
        return self.publish_admission(&session.id);
    }

    pub(crate) fn pending_configuration_intent(
        &self,
        session: &str,
    ) -> Result<Option<ConfigurationIntent>> {
        return self.event_session_pending_configuration(session);
    }

    pub(crate) fn clear_configuration_intent(
        &mut self,
        intent: &ConfigurationIntent,
    ) -> Result<()> {
        let pending = self
            .event_session_pending_configuration(&intent.session)?
            .context("configuration intent disappeared before completion")?;
        anyhow::ensure!(
            pending.id == intent.id,
            "configuration intent changed before completion"
        );
        anyhow::ensure!(
            self.recover_owned_event_configuration(&intent.session)?,
            "configuration intent disappeared before completion"
        );
        return Ok(());
    }

    fn recover_owned_event_configuration(&self, session: &str) -> Result<bool> {
        let owner = self
            .session_lock
            .get(session)
            .context("configuration recovery requires a session owner")?;
        self.event_session_recover_configuration(session, &owner.client_id, SystemClock.now_ms())
    }
}
