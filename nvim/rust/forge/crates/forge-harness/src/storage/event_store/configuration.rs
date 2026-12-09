use std::path::Path;

use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, Transaction, TransactionBehavior, params};
use serde::{Deserialize, Serialize};

use crate::{
    session::{HarnessPreference, HarnessSession},
    settings::{PortableSettings, SettingsApplication, SettingsStore},
    storage::{configuration::ConfigurationIntent, preferences},
};

use super::session;

/// Keep the information required to replay configuration effects across stores.
#[derive(Clone, Deserialize, Serialize)]
struct PendingEffect {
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
    let mut layer = session::settings_overrides(transaction, id)?.unwrap_or_default();
    layer.inherit(patch.clone());
    layer.validate_layer()?;
    session::set_settings_overrides(transaction, id, &layer)
}

/// Record an accepted configuration with its application projection.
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
}

/// Save applied provider settings and replay evidence in the caller's owned history transaction.
///
/// The caller rolls back on error and releases the history transaction before entering the
/// settings writer. Only one effect can remain unresolved for a session.
pub(super) fn commit_effect(
    transaction: &Connection,
    configured: &HarnessSession,
    intent: ConfigurationIntent,
    preference: Option<HarnessPreference>,
) -> Result<()> {
    ensure!(
        !transaction.is_autocommit(),
        "configuration effects require a write transaction"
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
    let effect = serde_json::to_string(&PendingEffect { intent, preference })?;
    let changed = transaction.execute(
        "UPDATE session SET configuration_operation_json = ?2
         WHERE id = ?1 AND deleted = 0 AND configuration_operation_json IS NULL",
        params![row.id, effect],
    )?;
    ensure!(changed == 1, "a configuration intent requires recovery");
    session::set_settings(
        transaction,
        &row.id,
        &session::SessionSettings::from(configured),
        configured.provider_session_id.as_deref(),
        configured.updated_at_ms,
    )
}

/// Apply the pending effect through the writable attached settings connection, then acknowledge it.
///
/// The caller holds session authority and enters with no open history transaction. Replay is
/// idempotent across an interrupted settings write, preference write, or acknowledgement.
pub(super) fn recover_effect(
    connection: &mut Connection,
    data_root: &Path,
    id: &str,
) -> Result<bool> {
    ensure!(
        connection.is_autocommit(),
        "configuration recovery requires an idle connection"
    );
    let Some(effect) = pending_effect(connection, id)? else {
        return Ok(false);
    };
    ensure!(
        session::get(connection, id)?.is_some(),
        "configuration session is unavailable"
    );
    SettingsStore::recover_configuration_with_session_layer(
        connection,
        &effect.intent,
        Some(patch_overrides),
    )?;
    if let Some(preference) = effect.preference {
        preferences::apply_configuration(data_root, &effect.intent, &preference)?;
    }
    let transaction = connection.transaction_with_behavior(TransactionBehavior::Immediate)?;
    let changed = transaction.execute(
        "UPDATE session SET configuration_operation_json = NULL WHERE id = ?1 AND deleted = 0
         AND json_extract(configuration_operation_json, '$.intent.id') = ?2",
        params![id, effect.intent.id],
    )?;
    ensure!(
        changed == 1,
        "configuration intent changed before acknowledgement"
    );
    transaction.commit()?;
    Ok(true)
}

/// Reject an independent provider write while the last configuration still has pending effects.
pub(super) fn ensure_no_pending_effect(connection: &Connection, id: &str) -> Result<()> {
    ensure!(
        pending_effect(connection, id)?.is_none(),
        "a configuration intent requires recovery"
    );
    Ok(())
}

/// Read the committed configuration intent if its cross-store effects still need recovery.
pub(super) fn pending_intent(
    connection: &Connection,
    id: &str,
) -> Result<Option<ConfigurationIntent>> {
    Ok(pending_effect(connection, id)?.map(|effect| effect.intent))
}

fn pending_effect(connection: &Connection, id: &str) -> Result<Option<PendingEffect>> {
    let payload = connection
        .query_row(
            "SELECT configuration_operation_json FROM session WHERE id = ?1 AND deleted = 0",
            [id],
            |row| row.get::<_, Option<String>>(0),
        )
        .optional()?
        .flatten();
    let Some(payload) = payload else {
        return Ok(None);
    };
    let effect: PendingEffect =
        serde_json::from_str(&payload).context("decode pending configuration effect")?;
    ensure!(
        effect.intent.session == id && !effect.intent.id.is_empty(),
        "configuration effect identity mismatch",
    );
    Ok(Some(effect))
}

#[cfg(test)]
mod tests;
