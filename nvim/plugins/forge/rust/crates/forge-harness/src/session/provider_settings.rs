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
      Session, SessionInfo, command::ConfigurationError, provider::Provider, timeline::SharedTimeline,
      updates::SessionUpdate,
    },
  },
  std::sync::Arc,
};
pub(crate) use {
  application::retry_patch,
  catalog::{
    ConfigurationCatalogResult, InheritedModelCatalog, ModelCatalogResult,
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
  session: SessionInfo,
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
  fn capture(session: &Session, required_revision: Option<u64>) -> Result<Arc<Self>> {
    Ok(Arc::new(Self {
      _catalog_guard: session.configuration_readers.subscribe(),
      session: session.info.clone(),
      task: session.view.get::<crate::session::tasks::SessionTasks>().current()?,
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
          session.view.get::<crate::session::tasks::SessionTasks>().current()?.as_ref(),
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

/// Append committed settings changes and get input to resume the selected
/// exchange, if eligible.
pub(crate) fn finish_configuration(
  session: &mut Session,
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
            |baseline| baseline.resume_notice(session.info.access.abbreviation(), session.info.approval_mode),
        )),
        Some(_) | None => None,
    };
  let snapshot = session.snapshot()?;
  let thought_patch = {
    let display = forge_transcript::heading::HeadingDisplay::from_settings(
      snapshot.show_token_usage,
      snapshot.show_context_growth,
    );
    session.view.get::<SharedTimeline>().with_display(display, None, |timeline| {
      timeline.set_status_thoughts(
        session
          .view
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
