mod application;
mod catalog;
mod model;
mod native;
mod permissions;
mod save;
mod validation;

pub(super) use application::{ResourceSelection, delegation_requires_startup};
pub(crate) use catalog::ConfigurationCatalogResult;
pub(crate) use catalog::InheritedModelCatalog;
pub(crate) use catalog::ModelCatalogResult;
pub(crate) use catalog::SettingsModelQuery;
pub(crate) use native::ProviderSettingsUpdate;
pub(crate) use native::ProviderSettingsWrite;
pub(crate) use permissions::PolicyBaseline;
pub(crate) use validation::SettingsActivation;
pub(crate) use validation::SettingsDraft;
pub(crate) use validation::ValidatedSettings;

use std::sync::Arc;

use crate::error::Result;
use crate::session::EditorUpdate;
use crate::session::command::ConfigurationError;
use crate::session::provider::Provider;
use crate::session::updates::SessionUpdate;
use crate::session::{LiveSessionSnapshot, Session, SessionInfo};

struct SettingsBaseline {
    /// Keep startup catalog corrections paused while this edit is active.
    _catalog_guard: tokio::sync::watch::Receiver<()>,
    session: SessionInfo,
    task: Option<crate::task::Task>,
    provider: Arc<Provider>,
    /// The settings revision a `settings_revision` application command must still apply.
    ///
    /// Ordinary patches carry explicit fields that commit merges at the current revision, so
    /// another editor's settings change must not invalidate them while the provider works.
    required_revision: Option<u64>,
}

impl SettingsBaseline {
    fn capture(session: &Session, required_revision: Option<u64>) -> Result<Arc<Self>> {
        Ok(Arc::new(Self {
            _catalog_guard: session.configuration_readers.subscribe(),
            session: session.info.clone(),
            task: session.tasks.current()?,
            provider: Arc::clone(&session.provider_runtime.provider),
            required_revision,
        }))
    }

    fn validate(&self, session: &Session) -> Result<()> {
        let expected = &self.session;
        let current = &session.info;
        crate::error::ensure!(
            current.id == expected.id
                && Arc::ptr_eq(&session.provider_runtime.provider, &self.provider)
                && current.workspace == expected.workspace
                && current.provider == expected.provider
                && current.model == expected.model
                && current.effort == expected.effort
                && current.context_window == expected.context_window
                && current.service_tier == expected.service_tier
                && current.access == expected.access
                && current.approval_mode == expected.approval_mode
                && current.plan_executor == expected.plan_executor
                && current.shell == expected.shell
                && current.approval_timeout == expected.approval_timeout
                && current.tool_timeout == expected.tool_timeout
                && crate::task::Task::matches_snapshot(
                    session.tasks.current()?.as_ref(),
                    self.task.as_ref()
                ),
            "session settings changed during provider work"
        );
        if let Some(expected) = self.required_revision {
            let revision = crate::settings::SettingsStore::read_only(&session.view.data_root)?
                .get(&current.workspace, &current.id, &current.provider)?
                .revision;
            crate::error::ensure!(revision == expected, ConfigurationError::SettingsChanged);
        }
        Ok(())
    }
}

impl Session {
    /// Append committed settings changes and get input to resume the selected exchange, if eligible.
    pub(crate) fn finish_configuration(
        &mut self,
        command: Option<&crate::session::command::CommandId>,
        target: Option<&crate::session::provider::ExchangeId>,
        policy_baseline: Option<&PolicyBaseline>,
        updates: &mut Vec<SessionUpdate>,
    ) -> Result<Option<String>> {
        // Resume input also carries the stopped call's original request. The notice explains
        // what changed and keeps the provider from repeating completed work.
        let resume = match target {
            Some(target) if self.can_resume_exchange(target)? => Some(policy_baseline.map_or_else(
                || "Continue the interrupted request using the committed session configuration and completed tool results. Do not repeat completed actions.".to_owned(),
                |baseline| baseline.resume_notice(self.info.access.abbreviation(), self.info.approval_mode),
            )),
            Some(_) | None => None,
        };
        let snapshot = self.snapshot()?;
        let thought_patch = {
            let display = forge_transcript::heading::HeadingDisplay::from_settings(
                snapshot.show_token_usage,
                snapshot.show_context_growth,
            );
            let mut timeline = crate::session::timeline::SessionTimeline::lock_for_display(
                &self.view.timeline,
                display,
                None,
            )?;
            timeline.set_status_thoughts(
                self.view
                    .status_thoughts
                    .load(std::sync::atomic::Ordering::Relaxed),
            )?
        };
        let mut configuration_updates = vec![
            SessionUpdate::DocumentChanged(thought_patch),
            SessionUpdate::Configuration {
                snapshot: Box::new(snapshot),
                operation_id: command.map(|command| command.as_str().to_owned()),
                catalog: Box::new(self.provider_session_settings()?),
            },
        ];
        self.accept_updates(&mut configuration_updates);
        updates.append(&mut configuration_updates);
        Ok(resume)
    }

    /// Encode the committed settings snapshot for publication.
    pub(super) fn configuration_event(
        &self,
        snapshot: LiveSessionSnapshot,
    ) -> Result<EditorUpdate> {
        let update = SessionUpdate::Configuration {
            snapshot: Box::new(snapshot),
            operation_id: None,
            catalog: Box::new(self.provider_session_settings()?),
        };
        Ok(update.editor_update(&self.info.id)?)
    }
}

#[cfg(test)]
mod tests;
