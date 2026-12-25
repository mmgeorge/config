use std::path::Path;

use crate::error::{Context, Result, ensure};
use forge_history::session::configuration as stored;
use rusqlite::{Connection, Transaction, TransactionBehavior};
use serde::{Deserialize, Serialize};

use crate::{
    history::{HistoryStore, preferences},
    session_info::{HarnessPreference, SessionInfo},
    settings::{PortableSettings, SettingsApplication, SettingsStore},
};

use super::session;
pub(crate) use super::session::{set_settings_overrides, settings_overrides};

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

impl HistoryStore {
    /// Save settings and their preference update while the client holds the session lease.
    pub(crate) fn commit_configuration_intent(
        &mut self,
        session: &SessionInfo,
        client_id: &str,
        preference: Option<&HarnessPreference>,
        intent: &ConfigurationIntent,
    ) -> Result<()> {
        self.session_lease(&session.id, client_id)?;
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        save_settings(&transaction, session, intent.clone(), preference.cloned())?;
        transaction.commit()?;
        self.refresh_session_cache(&session.id)
    }

    /// Load the current settings intent from the session's history connection.
    pub(crate) fn pending_configuration_intent(
        &self,
        session: &str,
    ) -> Result<Option<ConfigurationIntent>> {
        Ok(pending_settings(&self.connection, session)?.map(|settings| settings.intent))
    }

    pub(crate) fn clear_configuration_intent(
        &mut self,
        intent: &ConfigurationIntent,
    ) -> Result<()> {
        let pending = self
            .pending_configuration_intent(&intent.session)?
            .context("configuration intent disappeared before it was saved")?;
        crate::error::ensure!(
            pending.id == intent.id,
            "configuration intent changed before it was saved"
        );
        crate::error::ensure!(
            self.recover_configuration_intent(&intent.session)?,
            "configuration intent disappeared before it was saved"
        );
        Ok(())
    }

    /// Apply any pending configuration after reopening its session.
    #[expect(
        clippy::disallowed_methods,
        reason = "recovery uses one history connection for SettingsStore replay and the subsequent intent acknowledgement"
    )]
    pub(crate) fn recover_configuration_intent(&self, session: &str) -> Result<bool> {
        ensure!(
            self.session_leases.contains_key(session),
            "configuration recovery requires an open session"
        );
        if self.pending_configuration_intent(session)?.is_none() {
            return Ok(false);
        }
        let mut connection = crate::history::database::HistoryConnection::open(&self.data_root)?;
        recover_settings(&mut connection, &self.data_root, session)
    }
}

/// Keep the information required to replay configuration changes across stores.
#[derive(Clone, Deserialize, Serialize)]
struct PendingSettings {
    intent: ConfigurationIntent,
    preference: Option<HarnessPreference>,
}

/// Load the latest application, retaining a distinct state for an unverified session.
pub(crate) fn application(connection: &Connection, id: &str) -> Result<SettingsApplication> {
    Ok(session::settings_application(connection, id)?
        .unwrap_or_else(SettingsApplication::unverified))
}

/// Apply only explicit overrides in the settings writer's existing transaction.
pub(crate) fn patch_overrides(
    transaction: &Transaction<'_>,
    id: &str,
    patch: &PortableSettings,
) -> Result<()> {
    let previous = session::settings_overrides(transaction, id)?.unwrap_or_default();
    let layer = crate::settings::SessionOverrides::patch(previous, patch);
    layer.validate_layer()?;
    session::set_settings_overrides(transaction, id, &layer).map_err(crate::HarnessError::from)
}

/// Record an accepted configuration with its application status.
pub(crate) fn begin_application(
    transaction: &Transaction<'_>,
    id: &str,
    operation: &str,
    revision: u64,
) -> Result<()> {
    ensure!(
        !operation.is_empty(),
        "configuration operation identity is empty"
    );
    let mut application = application(transaction, id)?;
    application.begin(operation, revision);
    session::set_settings_application(transaction, id, &application)
        .map_err(crate::HarnessError::from)
}

/// Confirm only the current operation and its desired revision.
pub(crate) fn confirm_application(
    transaction: &Transaction<'_>,
    id: &str,
    operation: &str,
    revision: u64,
    effective: PortableSettings,
) -> Result<()> {
    let mut application = application(transaction, id)?;
    application.confirm(operation, revision, effective)?;
    session::set_settings_application(transaction, id, &application)
        .map_err(crate::HarnessError::from)
}

/// Save applied provider settings and replay evidence in the caller's owned history transaction.
///
/// The caller rolls back on error and releases the history transaction before entering the
/// settings writer. Only one settings change may be pending per session.
pub(super) fn save_settings(
    transaction: &Connection,
    configured: &SessionInfo,
    intent: ConfigurationIntent,
    preference: Option<HarnessPreference>,
) -> Result<()> {
    ensure!(
        !transaction.is_autocommit(),
        "configuration changes require a write transaction"
    );
    let row = session::get(transaction, &configured.id)?
        .context("configuration session is unavailable")?;
    ensure!(
        intent.session == row.id
            && crate::workspace::same(&intent.workspace, &row.workspace_path)
            && intent.provider == row.provider
            && crate::workspace::same(&configured.workspace, &row.workspace_path)
            && configured.provider == row.provider
            && !intent.id.is_empty(),
        "configuration intent owner mismatch"
    );

    stored::stage(transaction, &row.id, &PendingSettings { intent, preference })?;
    session::set_settings(
        transaction,
        &row.id,
        &session::SessionSettings::from(configured),
        configured.provider_session_id.as_deref(),
        configured.updated_at_ms,
    )
    .map_err(crate::HarnessError::from)
}

/// Apply the pending change through the writable attached settings connection, then acknowledge it.
///
/// The caller holds session authority and enters with no open history transaction. Replay is
/// idempotent across an interrupted settings write, preference write, or acknowledgement.
pub(super) fn recover_settings(
    connection: &mut Connection,
    data_root: &Path,
    id: &str,
) -> Result<bool> {
    ensure!(
        connection.is_autocommit(),
        "configuration recovery requires an idle connection"
    );
    let Some(settings) = pending_settings(connection, id)? else {
        return Ok(false);
    };
    ensure!(
        session::get(connection, id)?.is_some(),
        "configuration session is unavailable"
    );
    SettingsStore::apply_configuration(connection, data_root, &settings.intent)?;
    if let Some(preference) = settings.preference {
        preferences::apply_configuration(data_root, &settings.intent, &preference)?;
    }

    stored::acknowledge(connection, id, &settings.intent.id)?;
    Ok(true)
}

/// Reject an independent provider write while the last configuration still has unsaved settings.
pub(super) fn ensure_no_pending_settings(connection: &Connection, id: &str) -> Result<()> {
    ensure!(
        pending_settings(connection, id)?.is_none(),
        "a configuration intent requires recovery"
    );
    Ok(())
}

fn pending_settings(connection: &Connection, id: &str) -> Result<Option<PendingSettings>> {
    let Some(settings) = stored::pending::<PendingSettings>(connection, id)? else {
        return Ok(None);
    };
    ensure!(
        settings.intent.session == id && !settings.intent.id.is_empty(),
        "configuration identity mismatch",
    );
    Ok(Some(settings))
}

#[cfg(test)]
mod tests;
