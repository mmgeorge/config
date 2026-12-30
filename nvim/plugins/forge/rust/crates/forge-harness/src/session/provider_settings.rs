mod application;
mod catalog;
mod model;
mod native;
mod permissions;
mod save;
mod validation;

use {
  crate::{
    error::Result,
    session::{
      EffectiveSettings, Execution, command::ConfigurationError, provider::Provider,
      updates::SessionUpdate,
    },
  },
  std::sync::Arc,
};
pub(crate) use {
  application::retry_patch,
  catalog::{
    ConfigurationCatalogResult, InheritedModelCatalog, ModelCatalogResult, StartupCatalog,
    apply_inherited_model_settings, apply_startup_catalog, configuration_catalog,
    inherited_model_catalog, validate_configuration_catalog,
  },
  native::{
    ProviderSettingsUpdate, ProviderSettingsWrite, provider_settings_update,
    record_provider_settings,
  },
  permissions::{
    PolicyBaseline, commit_permission_configuration, permission_baseline,
    permission_settings_patch, prepare_permission_configuration, set_check_editing,
  },
  save::save_settings,
  validation::{
    SettingsActivation, SettingsDraft, ValidatedSettings, draft_settings, validate_settings,
  },
};
pub(super) use {
  application::{ResourceSelection, delegation_requires_startup},
  catalog::prepare_model_catalog,
  native::retain_session_identity,
};

struct SettingsBaseline {
  /// Keep startup catalog corrections paused while this edit is active.
  _catalog_guard: tokio::sync::watch::Receiver<()>,
  settings: EffectiveSettings,
  session_id: String,
  workspace: String,
  provider_name: String,
  provider_session_id: Option<String>,
  task: Option<crate::task::Task>,
  provider: Arc<Provider>,
  /// The settings revision a `settings_revision` application command must still
  /// apply.
  ///
  /// Ordinary patches carry explicit fields that commit merges at the current
  /// revision, so another editor's settings change must not invalidate them
  /// while the provider works.
  required_revision: Option<u64>,
}

impl SettingsBaseline {
  fn capture(session: &Execution, required_revision: Option<u64>) -> Result<Arc<Self>> {
    Ok(Arc::new(Self {
      _catalog_guard: session.configuration_readers.subscribe(),
      settings: session.info.settings.clone(),
      session_id: session.info.id.clone(),
      workspace: session.info.workspace.clone(),
      provider_name: session.info.provider.clone(),
      provider_session_id: session.info.provider_session_id.clone(),
      task: session.state.committed.task()?,
      provider: session.provider_handle(),
      required_revision,
    }))
  }

  fn validate(&self, session: &Execution) -> Result<()> {
    let expected = &self.settings;
    let current = &session.info;
    let settings = &current.settings;
    crate::error::ensure!(
      current.id == self.session_id
        && Arc::ptr_eq(&session.provider_handle(), &self.provider)
        && current.workspace == self.workspace
        && current.provider == self.provider_name
        && settings.model == expected.model
        && settings.effort == expected.effort
        && settings.context_window == expected.context_window
        && settings.service_tier == expected.service_tier
        && settings.access == expected.access
        && settings.approval_mode == expected.approval_mode
        && settings.plan_executor == expected.plan_executor
        && settings.shell == expected.shell
        && settings.approval_timeout == expected.approval_timeout
        && settings.tool_timeout == expected.tool_timeout
        && crate::task::Task::matches_snapshot(
          session.state.committed.task()?.as_ref(),
          self.task.as_ref()
        ),
      "session settings changed during provider work"
    );
    if let Some(expected) = self.required_revision {
      let revision = crate::settings::SettingsStore::read_only(&session.state.data_root)?
        .get(&current.workspace, &current.id, &current.provider)?
        .revision;
      crate::error::ensure!(revision == expected, ConfigurationError::SettingsChanged);
    }
    Ok(())
  }
}

/// Append committed settings changes and get input to resume the selected
/// exchange, if eligible.
pub(crate) fn finish_configuration(
  session: &mut Execution,
  command: Option<&crate::session::command::CommandId>,
  target: Option<&crate::session::provider::ExchangeId>,
  policy_baseline: Option<&PolicyBaseline>,
  updates: &mut Vec<SessionUpdate>,
) -> Result<Option<String>> {
  // Resume input also carries the stopped call's original request. The notice
  // explains what changed and keeps the provider from repeating completed work.
  let resume = match target {
        Some(target) if super::exchange::open_exchange::can_resume_exchange(session, target)? => Some(policy_baseline.map_or_else(
            || "Continue the interrupted request using the committed session configuration and completed tool results. Do not repeat completed actions.".to_owned(),
            |baseline| baseline.resume_notice(session.info.settings.access.abbreviation(), session.info.settings.approval_mode),
        )),
        Some(_) | None => None,
    };
  let snapshot = session.snapshot()?;
  let thought_patch = {
    let display = forge_transcript::heading::HeadingDisplay::from_settings(
      snapshot.show_token_usage,
      snapshot.show_context_growth,
    );
    session.state.timeline.with_display(display, None, |timeline| {
      timeline.set_status_thoughts(
        session
          .state
          .status_thoughts
          .load(std::sync::atomic::Ordering::Relaxed),
      )
    })?
  };
  let mut configuration_updates = vec![
    SessionUpdate::DocumentChanged(thought_patch),
    SessionUpdate::Configuration {
      snapshot: Box::new(snapshot),
      operation_id: command.map(|command| command.as_str().to_owned()),
      catalog: Box::new(session.provider_session_settings()?),
    },
  ];
  super::pending_updates::accept_updates(session, &mut configuration_updates);
  updates.append(&mut configuration_updates);
  Ok(resume)
}

#[cfg(test)]
mod tests;
