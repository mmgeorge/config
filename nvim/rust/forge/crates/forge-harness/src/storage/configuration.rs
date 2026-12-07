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
        if !self.uses_event_history() {
            return crate::settings::SettingsStore::open(&self.data_root);
        }
        let connection = database::HistoryConnection::read_only_schema(
            &self.data_root,
            event_store::HISTORY_SCHEMA,
        )?;
        crate::settings::SettingsStore::with_layer_view(connection)
    }

    pub(super) fn ensure_no_configuration_intent(
        connection: &Connection,
        session: &str,
    ) -> Result<()> {
        let pending: bool = connection.query_row(
            "SELECT EXISTS(SELECT 1 FROM command_receipt WHERE session_id=?1 AND result=?2)",
            params![session, INTENT_KIND],
            |row| row.get(0),
        )?;
        anyhow::ensure!(!pending, "session configuration requires durable recovery");
        Ok(())
    }
    /// Replay only an unacknowledged settings mutation from an owned host commit.
    pub(crate) fn recover_configuration_intent(
        &mut self,
        data_root: &Path,
        session: &str,
    ) -> Result<bool> {
        if self.uses_event_history() {
            return self.recover_owned_event_configuration(session);
        }
        let Some(intent) = self.pending_configuration_intent(session)? else {
            return Ok(false);
        };
        crate::settings::SettingsStore::open(data_root)?
            .recover_configuration(&intent)
            .context("configuration recovery could not apply the captured settings")?;
        self.clear_configuration_intent(&intent)?;
        Ok(true)
    }
    /// Atomically retain the settings and preference intent with the owned session.
    pub(crate) fn commit_configuration_intent(
        &mut self,
        session: &HarnessSession,
        client: &str,
        preference: Option<&HarnessPreference>,
        intent: &ConfigurationIntent,
    ) -> Result<()> {
        if self.uses_event_history() {
            self.event_session_configure(session, client, intent.clone(), preference.cloned())?;
            return self.publish_admission(&session.id);
        }
        self.session_owner(&session.id, client)?;
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let payload: String = transaction.query_row(
            "SELECT payload FROM session_record WHERE id=?1",
            [&session.id],
            |row| row.get(0),
        )?;
        let current =
            decode_current_session(&payload)?.context("configuration session is missing")?;
        anyhow::ensure!(
            current.lease_owner.as_deref() == Some(client),
            "Harness session lease ownership changed"
        );
        anyhow::ensure!(
            intent.session == session.id
                && intent.workspace == session.workspace
                && intent.provider == session.provider,
            "configuration intent owner mismatch"
        );
        let pending: bool = transaction.query_row(
            "SELECT EXISTS(SELECT 1 FROM command_receipt WHERE session_id=?1 AND result=?2)",
            params![session.id, INTENT_KIND],
            |row| row.get(0),
        )?;
        anyhow::ensure!(!pending, "a configuration intent requires recovery");
        transaction.execute(
            "UPDATE session_record SET workspace=?2, updated_at_ms=?3,
                payload=json_set(?4,'$.session.name',json_extract(payload,'$.session.name'),
                                    '$.session.active_task',json_extract(payload,'$.session.active_task'),
                                    '$.session.lease_owner',?5) WHERE id=?1",
            params![session.id, session.workspace, session.updated_at_ms, encode_session(session)?, client],
        )?;
        let pending = PendingConfiguration { intent, preference };
        transaction.execute(
            "INSERT INTO command_receipt(session_id,id,request,result) VALUES(?1,?2,?3,?4)",
            params![session.id, intent.id, encode(&pending)?, INTENT_KIND],
        )?;
        transaction.commit()?;
        self.publish_admission(&session.id)
    }

    pub(crate) fn pending_configuration_intent(
        &self,
        session: &str,
    ) -> Result<Option<ConfigurationIntent>> {
        if self.uses_event_history() {
            return self.event_session_pending_configuration(session);
        }
        let mut statement = self
            .connection
            .prepare("SELECT request FROM command_receipt WHERE session_id=?1 AND result=?2")?;
        let mut rows = statement.query(params![session, INTENT_KIND])?;
        let Some(row) = rows.next()? else {
            return Ok(None);
        };
        let pending: PendingConfiguration<ConfigurationIntent, HarnessPreference> =
            decode(&row.get::<_, String>(0)?)?;
        let intent = pending.intent;
        anyhow::ensure!(
            rows.next()?.is_none() && intent.session == session,
            "ambiguous configuration intents"
        );
        Ok(Some(intent))
    }

    pub(crate) fn clear_configuration_intent(
        &mut self,
        intent: &ConfigurationIntent,
    ) -> Result<()> {
        if self.uses_event_history() {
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
        let payload: String = self.connection.query_row(
            "SELECT request FROM command_receipt WHERE session_id=?1 AND id=?2 AND result=?3",
            params![intent.session, intent.id, INTENT_KIND],
            |row| row.get(0),
        )?;
        let pending: PendingConfiguration<ConfigurationIntent, HarnessPreference> =
            decode(&payload)?;
        if let Some(preference) = pending.preference {
            super::preferences::apply_configuration(&self.data_root, intent, &preference)?;
        }
        let deleted = self.connection.execute(
            "DELETE FROM command_receipt WHERE session_id=?1 AND id=?2 AND result=?3",
            params![intent.session, intent.id, INTENT_KIND],
        )?;
        anyhow::ensure!(
            deleted == 1,
            "configuration intent disappeared before completion"
        );
        Ok(())
    }

    fn recover_owned_event_configuration(&self, session: &str) -> Result<bool> {
        let owner = self
            .session_lock
            .get(session)
            .context("configuration recovery requires a session owner")?;
        self.event_session_recover_configuration(session, &owner.client_id, SystemClock.now_ms())
    }
}
