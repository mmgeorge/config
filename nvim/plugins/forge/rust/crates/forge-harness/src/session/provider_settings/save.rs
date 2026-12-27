use crate::history::session::repository as session_history;
use std::sync::{Arc, atomic::Ordering};

use crate::error::{Context, Result};
use crate::history::database::retry_while_busy;
use crate::session::provider::{ProviderError, ThreadIdentity, ThreadSettings};
use crate::session::{ApprovalMode, Session, SessionInfo, preference_for_session};
use crate::settings::{ProviderPreferences, SettingScope, SettingsStore};

use super::{ProviderSettingsWrite, ResourceSelection, ValidatedSettings};

/// Save validated settings after any required provider write.
///
/// The session transaction is the commit point. A failure before it leaves the session
/// unchanged. Dropping an unconfirmed provider write then fences the provider, because it
/// already runs with settings the session never saved.
pub(crate) fn save_settings(
    session: &mut Session,
    mut validated: Box<ValidatedSettings>,
) -> Result<SessionInfo> {
    crate::error::ensure!(
        !validated.resources_changed() || validated.provider_write.is_some(),
        "configuration provider reconciliation has not completed"
    );
    let previous_approval = session.info.approval_mode;
    let write = validated.provider_write.take();
    let tasks = Arc::clone(&session.tasks);
    let committed =
        tasks.with_task_snapshot(|_| commit_settings(session, &mut validated, write.as_ref()));
    match write {
        Some(write) => {
            committed.map_err(|error| error.context(ProviderError::MutationUnconfirmed))?;
            if let Some(change) = write.confirm_saved() {
                session.last_settings_change = Some(change);
            }
        }
        None => committed?,
    }
    apply_saved_settings(session, &validated, previous_approval)?;
    session.session_view()
}

/// Write the global defaults, the remembered model and finally the session row.
fn commit_settings(
    session: &mut Session,
    validated: &mut ValidatedSettings,
    write: Option<&ProviderSettingsWrite>,
) -> Result<()> {
    validated.baseline.validate(session)?;
    validated.rebase(&session.info);
    if let Some(write) = write {
        super::native::validate_thread_settings(session, &validated.baseline, &write.settings)?;
        if let ThreadSettings::Applied(change) = &write.settings {
            validated.configured.provider_session_id =
                change.after_history().map(|id| id.as_str().to_owned());
        }
    }
    let mut configured = validated.configured.as_ref().clone();
    configured.acquire_lease(&session.client_id)?;
    configured.updated_at_ms = session.clock.now_ms();

    // Applying a saved revision writes no defaults or preferences of its own.
    let edits_defaults = validated.params.settings_revision.is_none();
    let patch = validated.portable_patch();
    let session_scope = validated.change.scope() == SettingScope::Session;
    let choices = validated
        .question_model
        .clone()
        .filter(|_| edits_defaults)
        .map(ProviderPreferences::question);
    if patch.is_some() || choices.is_some() {
        SettingsStore::open(&session.view.data_root)?.patch_global(
            &configured.provider,
            patch.as_ref().filter(|_| !session_scope),
            choices,
        )?;
    }
    if edits_defaults && validated.update_model_preference {
        let prior = session
            .store
            .load_preference(&configured.workspace, &configured.provider)?;
        let preference = preference_for_session(&configured, prior);
        session.store
            .save_preference(&configured.workspace, &configured.provider, &preference)?;
    }

    retry_while_busy(validated.commit_deadline, || {
        session_history::save_configured_session(
            &mut session.store,
            &configured,
            &session.client_id,
            patch.as_ref().filter(|_| session_scope),
        )
    })?;
    session.info = configured;
    Ok(())
}

/// Bring the live controls in line with the settings the session now records.
fn apply_saved_settings(
    session: &mut Session,
    validated: &ValidatedSettings,
    previous_approval: ApprovalMode,
) -> Result<()> {
    if let Some(revision) = validated.params.settings_revision {
        session.applied_settings_revision = Some(revision);
    }
    let approvals = &session.view.approvals;
    approvals.configure_timeout(&session.info.id, session.info.approval_timeout)?;
    approvals.apply_write_scope(&session.info.id, session.info.access.write_access);
    if session.info.approval_mode != previous_approval {
        approvals.apply_approval_mode(
            &ThreadIdentity::root(&session.info.id),
            session.info.approval_mode,
        )?;
    }
    if let Some(settings) = &validated.defaults {
        if validated.resources_changed() {
            session.resource_selection = ResourceSelection::from(settings);
        }
        session.view
            .subagent_tools
            .store(settings.subagent_tools.unwrap_or(true), Ordering::Relaxed);
        session.runtime
            .lsp
            .set_enabled(&session.info.id, settings.lsp_tools.unwrap_or(true));
    }
    if let Some(enabled) = validated.params.status_thoughts {
        session.view.status_thoughts.store(enabled, Ordering::Relaxed);
    }
    session.view
        .record_context_usage(&session.info.id, session.info.context_usage.as_ref())?;
    session.info.name = session
        .store
        .load_session(&session.info.id)?
        .context("owned session is missing")?
        .name;
    Ok(())
}
