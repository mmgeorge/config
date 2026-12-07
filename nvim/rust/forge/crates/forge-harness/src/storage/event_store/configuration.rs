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

#[derive(Serialize)]
struct ApplicationEvidence {
    revision: u64,
}

enum ConfigurationEvent {
    Accepted,
    Applied,
    EffectPending,
    EffectCompleted,
}

impl ConfigurationEvent {
    fn kind(self) -> &'static str {
        match self {
            Self::Accepted => "configuration_accepted",
            Self::Applied => "configuration_applied",
            Self::EffectPending => "configuration_effect_pending",
            Self::EffectCompleted => "configuration_effect_completed",
        }
    }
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
    now_ms: i64,
) -> Result<()> {
    ensure!(
        !operation.is_empty(),
        "configuration operation identity is empty"
    );
    let mut application = application(transaction, id)?;
    application.begin(operation, revision);
    session::set_settings_application(transaction, id, &application)?;
    append(
        transaction,
        id,
        operation,
        ConfigurationEvent::Accepted,
        now_ms,
        &ApplicationEvidence { revision },
    )
}

/// Confirm only the current operation and its desired revision.
pub(crate) fn confirm_application(
    transaction: &Transaction<'_>,
    id: &str,
    operation: &str,
    revision: u64,
    effective: PortableSettings,
    now_ms: i64,
) -> Result<()> {
    let mut application = application(transaction, id)?;
    application.confirm(operation, revision, effective)?;
    session::set_settings_application(transaction, id, &application)?;
    append(
        transaction,
        id,
        operation,
        ConfigurationEvent::Applied,
        now_ms,
        &ApplicationEvidence { revision },
    )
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
    ensure_no_pending_effect(transaction, &row.id)?;
    let used: bool = transaction.query_row(
        "SELECT EXISTS(SELECT 1 FROM session_event
         WHERE session_id = ?1 AND item_id = ?2 AND kind = 'configuration_effect_pending')",
        params![row.id, intent.id],
        |row| row.get(0),
    )?;
    ensure!(!used, "configuration intent identity was already committed");
    session::set_settings(
        transaction,
        &row.id,
        &session::SessionSettings::from(configured),
        configured.provider_session_id.as_deref(),
        configured.updated_at_ms,
    )?;
    let effect = PendingEffect { intent, preference };
    append(
        transaction,
        &row.id,
        &effect.intent.id,
        ConfigurationEvent::EffectPending,
        configured.updated_at_ms,
        &effect,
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
    now_ms: i64,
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
    ensure!(
        pending_effect(&transaction, id)?
            .is_some_and(|pending| pending.intent.id == effect.intent.id),
        "configuration intent changed before acknowledgement",
    );
    append(
        &transaction,
        id,
        &effect.intent.id,
        ConfigurationEvent::EffectCompleted,
        now_ms,
        &ApplicationEvidence {
            revision: effect.intent.revision,
        },
    )?;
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
    let latest: Option<(String, String, String)> = connection
        .query_row(
            "SELECT kind, item_id, details FROM session_event
         WHERE session_id = ?1
           AND kind IN ('configuration_effect_pending', 'configuration_effect_completed')
         ORDER BY event_id DESC LIMIT 1",
            [id],
            |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?)),
        )
        .optional()?;
    let Some((kind, operation, details)) = latest else {
        return Ok(None);
    };
    if kind == "configuration_effect_completed" {
        return Ok(None);
    }
    let effect: PendingEffect =
        serde_json::from_str(&details).context("decode pending configuration effect")?;
    ensure!(
        effect.intent.session == id && effect.intent.id == operation,
        "configuration effect identity mismatch",
    );
    Ok(Some(effect))
}

fn append(
    transaction: &Connection,
    id: &str,
    operation: &str,
    event: ConfigurationEvent,
    now_ms: i64,
    details: &impl Serialize,
) -> Result<()> {
    transaction.execute(
        "INSERT INTO session_event (session_id, item_id, kind, occurred_at_ms, details)
         VALUES (?1, ?2, ?3, ?4, ?5)",
        params![
            id,
            operation,
            event.kind(),
            now_ms,
            serde_json::to_string(details)?
        ],
    )?;
    Ok(())
}

#[cfg(test)]
mod tests;
