use super::*;

pub(crate) mod event_settings {
    pub(crate) use super::super::event_store::configuration::{
        application, begin_application, confirm_application, patch_overrides,
    };
    pub(crate) use super::super::event_store::session::{
        set_settings_overrides, settings_overrides,
    };
}

/// Retain the exact settings mutation paired with a committed session configuration.
#[derive(Clone, Deserialize, Serialize, PartialEq)]
pub(crate) struct ConfigurationIntent {
    pub(crate) id: String,
    pub(crate) session: String,
    pub(crate) workspace: String,
    pub(crate) provider: String,
    pub(crate) revision: u64,
    pub(crate) scope: crate::settings::SettingScope,
    pub(crate) portable: Option<crate::settings::PortableSettings>,
    pub(crate) provider_setting: Option<crate::settings::ProviderPreferences>,
}

impl SqliteStore {
    /// Open a settings reader bound to this history handle's session layer.
    #[expect(
        clippy::disallowed_methods,
        reason = "the settings layer needs a separate owned read-only attachment"
    )]
    pub(crate) fn open_settings_for_history(&self) -> Result<crate::settings::SettingsStore> {
        let connection = database::HistoryConnection::read_only(&self.data_root)?;
        crate::settings::SettingsStore::with_layer_view(connection)
    }

    /// Replay only an unacknowledged settings mutation from an owned host commit.
    pub(crate) fn recover_configuration_intent(&mut self, session: &str) -> Result<bool> {
        self.recover_owned_event_configuration(session)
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
        self.publish_admission(&session.id)
    }

    pub(crate) fn pending_configuration_intent(
        &self,
        session: &str,
    ) -> Result<Option<ConfigurationIntent>> {
        self.event_session_pending_configuration(session)
    }

    pub(crate) fn clear_configuration_intent(
        &mut self,
        intent: &ConfigurationIntent,
    ) -> Result<()> {
        let pending = self
            .event_session_pending_configuration(&intent.session)?
            .context("configuration intent disappeared before completion")?;
        crate::error::ensure!(
            pending.id == intent.id,
            "configuration intent changed before completion"
        );
        crate::error::ensure!(
            self.recover_owned_event_configuration(&intent.session)?,
            "configuration intent disappeared before completion"
        );
        Ok(())
    }

    fn recover_owned_event_configuration(&self, session: &str) -> Result<bool> {
        let owner = self
            .session_lock
            .get(session)
            .context("configuration recovery requires a session owner")?;
        self.event_session_recover_configuration(session, &owner.client_id)
    }
}
