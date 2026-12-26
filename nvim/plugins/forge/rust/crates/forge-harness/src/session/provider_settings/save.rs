use std::sync::{Arc, atomic::Ordering};

use crate::error::{Context, Result};
use crate::history::database::retry_while_busy;
use crate::session::provider::{ProviderError, ThreadIdentity, ThreadSettings};
use crate::session::{ApprovalMode, Session, SessionInfo, preference_for_session};
use crate::settings::{ProviderPreferences, SettingScope, SettingsStore};

use super::{ProviderSettingsWrite, ResourceSelection, ValidatedSettings};

impl Session {
    /// Save validated settings after any required provider write.
    ///
    /// The session transaction is the commit point. A failure before it leaves the session
    /// unchanged. Dropping an unconfirmed provider write then fences the provider, because it
    /// already runs with settings the session never saved.
    pub(crate) fn save_settings(
        &mut self,
        mut validated: Box<ValidatedSettings>,
    ) -> Result<SessionInfo> {
        crate::error::ensure!(
            !validated.resources_changed() || validated.provider_write.is_some(),
            "configuration provider reconciliation has not completed"
        );
        let previous_approval = self.info.approval_mode;
        let write = validated.provider_write.take();
        let tasks = Arc::clone(&self.tasks);
        let committed =
            tasks.with_task_snapshot(|_| self.commit_settings(&mut validated, write.as_ref()));
        match write {
            Some(write) => {
                committed.map_err(|error| error.context(ProviderError::MutationUnconfirmed))?;
                if let Some(change) = write.confirm_saved() {
                    self.last_settings_change = Some(change);
                }
            }
            None => committed?,
        }
        self.apply_saved_settings(&validated, previous_approval)?;
        self.session_view()
    }

    /// Write the global defaults, the remembered model and finally the session row.
    fn commit_settings(
        &mut self,
        validated: &mut ValidatedSettings,
        write: Option<&ProviderSettingsWrite>,
    ) -> Result<()> {
        validated.baseline.validate(self)?;
        validated.rebase(&self.info);
        if let Some(write) = write {
            self.validate_thread_settings(&validated.baseline, &write.settings)?;
            if let ThreadSettings::Applied(change) = &write.settings {
                validated.configured.provider_session_id =
                    change.after_history().map(|id| id.as_str().to_owned());
            }
        }
        let mut session = validated.configured.as_ref().clone();
        session.acquire_lease(&self.client_id)?;
        session.updated_at_ms = self.clock.now_ms();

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
            SettingsStore::open(&self.view.data_root)?.patch_global(
                &session.provider,
                patch.as_ref().filter(|_| !session_scope),
                choices,
            )?;
        }
        if edits_defaults && validated.update_model_preference {
            let prior = self
                .store
                .load_preference(&session.workspace, &session.provider)?;
            let preference = preference_for_session(&session, prior);
            self.store
                .save_preference(&session.workspace, &session.provider, &preference)?;
        }

        retry_while_busy(validated.commit_deadline, || {
            self.store.save_configured_session(
                &session,
                &self.client_id,
                patch.as_ref().filter(|_| session_scope),
            )
        })?;
        self.info = session;
        Ok(())
    }

    /// Bring the live controls in line with the settings the session now records.
    fn apply_saved_settings(
        &mut self,
        validated: &ValidatedSettings,
        previous_approval: ApprovalMode,
    ) -> Result<()> {
        if let Some(revision) = validated.params.settings_revision {
            self.applied_settings_revision = Some(revision);
        }
        let approvals = &self.view.approvals;
        approvals.configure_timeout(&self.info.id, self.info.approval_timeout)?;
        approvals.apply_write_scope(&self.info.id, self.info.access.write_access);
        if self.info.approval_mode != previous_approval {
            approvals.apply_approval_mode(
                &ThreadIdentity::root(&self.info.id),
                self.info.approval_mode,
            )?;
        }
        if let Some(settings) = &validated.defaults {
            if validated.resources_changed() {
                self.resource_selection = ResourceSelection::from(settings);
            }
            self.view
                .subagent_tools
                .store(settings.subagent_tools.unwrap_or(true), Ordering::Relaxed);
            self.runtime
                .lsp
                .set_enabled(&self.info.id, settings.lsp_tools.unwrap_or(true));
        }
        if let Some(enabled) = validated.params.status_thoughts {
            self.view.status_thoughts.store(enabled, Ordering::Relaxed);
        }
        self.view
            .record_context_usage(&self.info.id, self.info.context_usage.as_ref())?;
        self.info.name = self
            .store
            .load_session(&self.info.id)?
            .context("owned session is missing")?
            .name;
        Ok(())
    }
}
