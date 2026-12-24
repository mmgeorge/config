use std::sync::{Arc, atomic::Ordering};

use crate::error::{Context, Result};
use crate::history::{configuration::ConfigurationIntent, database::retry_while_busy};
use crate::session::command::SettingsFields;
use crate::session::provider::{ProviderError, ThreadIdentity, ThreadSettings};
use crate::session::{Session, SessionInfo, preference_for_session};
use crate::settings::{ProviderPreferences, SettingsStore};

use super::{ResourceSelection, ValidatedSettings};

impl Session {
    /// Save validated settings after any required provider write.
    pub(crate) fn save_settings(
        &mut self,
        mut validated: Box<ValidatedSettings>,
    ) -> Result<SessionInfo> {
        crate::error::ensure!(
            !validated.resources_changed() || validated.provider_write.is_some(),
            "configuration provider reconciliation has not completed"
        );
        validated
            .baseline
            .validate(self)
            .map_err(|error| {
                if validated.provider_write.is_some() {
                    error.context(ProviderError::MutationUnconfirmed)
                } else {
                    error
                }
            })?;
        let write = validated.provider_write.take();
        validated.rebase(&self.info);
        if let Some(write) = &write {
            self.validate_thread_settings(&validated.baseline, &write.settings)?;
            if let ThreadSettings::Applied(change) = &write.settings {
                validated.configured.provider_session_id =
                    change.after_history().map(|id| id.as_str().to_owned());
            }
        }
        let resource_selection = validated
            .defaults
            .as_ref()
            .filter(|_| validated.resources_changed())
            .map(ResourceSelection::from);
        let mut settings = SettingsStore::open(&self.observer.data_root)?;
        let intent = settings_intent(&validated, &settings)?;
        let result = self.save_session_and_settings(*validated, &intent, &mut settings);
        let value = match result {
            Ok(value) => value,
            Err(error) if self.store.pending_configuration_intent(&intent.session)?.is_some() => {
                return Err(self.fence_settings_save(write, error));
            }
            Err(error) => return Err(error),
        };
        if let Err(error) = self.store.clear_configuration_intent(&intent) {
            return Err(self.fence_settings_save(write, error));
        }
        if let Some(change) = write.and_then(super::ProviderSettingsWrite::confirm_saved) {
            self.last_settings_change = Some(change);
        }
        if let Some(selection) = resource_selection {
            self.resource_selection = selection;
        }
        self.observer.approvals
            .apply_write_scope(&intent.session, self.info.access.write_access);
        Ok(value)
    }

    fn save_session_and_settings(
        &mut self,
        validated: ValidatedSettings,
        intent: &ConfigurationIntent,
        settings: &mut SettingsStore,
    ) -> Result<SessionInfo> {
        let tasks = Arc::clone(&self.tasks);
        let deadline = validated.commit_deadline;
        tasks.with_task_snapshot(|current| {
            crate::error::ensure!(
                crate::session::tasks::Task::matches_snapshot(
                    current.as_ref(),
                    validated.baseline.task.as_ref(),
                ),
                "session task changed before the settings transaction"
            );
            if let Some(revision) = validated.baseline.required_revision {
                settings.validate_revision(revision)?;
            }
            let session = self.save_configured_session(validated, intent)?;
            // The saved intent makes retries safe after the session transaction commits.
            retry_while_busy(deadline, || settings.apply_saved_configuration(intent))?;
            Ok(session)
        })
    }

    fn save_configured_session(
        &mut self,
        validated: ValidatedSettings,
        intent: &ConfigurationIntent,
    ) -> Result<SessionInfo> {
        let previous_approval = validated.baseline.session.approval_mode;
        let remember_model =
            validated.params.settings_revision.is_none() && validated.update_model_preference;
        let mut session = *validated.configured;
        if let Err(error) = self.persist_configured_session(
            &mut session,
            intent,
            validated.commit_deadline,
            remember_model,
        ) {
            self.observer.approvals
                .configure_timeout(&self.info.id, self.info.approval_timeout)?;
            return Err(error);
        }
        self.info = session;
        self.refresh_configured_session(
            previous_approval,
            validated.defaults.as_ref(),
            &validated.params,
        )?;
        self.session_view()
    }

    fn persist_configured_session(
        &mut self,
        session: &mut SessionInfo,
        intent: &ConfigurationIntent,
        deadline: Option<std::time::Instant>,
        remember_model: bool,
    ) -> Result<()> {
        self.observer
            .approvals
            .configure_timeout(&session.id, session.approval_timeout)?;
        session.approval_timeout = self.observer.approvals.approval_timeout(&session.id)?;
        session.acquire_lease(&self.client_id)?;
        session.updated_at_ms = self.clock.now_ms();
        let preference = if remember_model && !session.background {
            let prior = self
                .store
                .load_preference(&session.workspace, &session.provider)?;
            Some(preference_for_session(session, prior))
        } else {
            None
        };
        retry_while_busy(deadline, || {
            self.store.commit_configuration_intent(
                session,
                &self.client_id,
                preference.as_ref(),
                intent,
            )
        })
    }

    fn refresh_configured_session(
        &mut self,
        previous_approval: crate::session::ApprovalMode,
        defaults: Option<&crate::settings::PortableSettings>,
        fields: &SettingsFields,
    ) -> Result<()> {
        self.observer
            .record_context_usage(&self.info.id, self.info.context_usage.as_ref())?;
        self.info.name = self
            .store
            .load_session(&self.info.id)?
            .context("owned session is missing")?
            .name;
        if self.info.approval_mode != previous_approval {
            self.observer.approvals.apply_approval_mode(
                &ThreadIdentity::root(&self.info.id),
                self.info.approval_mode,
            )?;
        }
        if let Some(settings) = defaults {
            self.observer.subagent_tools
                .store(settings.subagent_tools.unwrap_or(true), Ordering::Relaxed);
            self.runtime.lsp.set_enabled(&self.info.id, settings.lsp_tools.unwrap_or(true));
        }
        if let Some(enabled) = fields.status_thoughts {
            self.observer.status_thoughts.store(enabled, Ordering::Relaxed);
        }
        Ok(())
    }

    /// Complete a durable configuration before replacing a fenced provider generation.
    pub(crate) fn recover_pending_configuration(&mut self) -> Result<bool> {
        let tasks = self.tasks.clone();
        tasks.with_task_snapshot(|_| {
            if !self.store.recover_configuration_intent(&self.info.id)? {
                return Ok(false);
            }
            self.info = self
                .store
                .load_session(&self.info.id)?
                .context("recovered configuration session is missing")?;
            self.info.active_task = None;
            self.observer.record_context_usage(&self.info.id, None)?;
            self.context_growth.invalidate();
            self.observer.approvals
                .configure_timeout(&self.info.id, self.info.approval_timeout)?;
            let snapshot = crate::settings::SettingsStore::read_only(&self.observer.data_root)?.get(
                &self.info.workspace,
                &self.info.id,
                &self.info.provider,
            )?;
            self.runtime.lsp
                .set_enabled(&self.info.id, snapshot.desired.lsp_tools.unwrap_or(true));
            self.observer.status_thoughts.store(
                snapshot.desired.status_thoughts.unwrap_or(true),
                Ordering::Relaxed,
            );
            Ok(true)
        })
    }
}

fn settings_intent(
    validated: &ValidatedSettings,
    settings: &SettingsStore,
) -> Result<ConfigurationIntent> {
    let session = &validated.configured;
    let revision = match validated.baseline.required_revision {
        Some(revision) => revision,
        None => {
            settings
                .get(&session.workspace, &session.id, &session.provider)?
                .revision
        }
    };
    let provider_setting = validated
        .question_model
        .as_ref()
        .filter(|_| validated.params.settings_revision.is_none())
        .cloned()
        .map(ProviderPreferences::question);
    Ok(ConfigurationIntent {
        id: format!("configuration:{}", uuid::Uuid::new_v4()),
        session: session.id.clone(),
        workspace: session.workspace.clone(),
        provider: session.provider.clone(),
        revision,
        scope: validated.change.scope(),
        portable: validated.portable_patch(),
        provider_setting,
    })
}
