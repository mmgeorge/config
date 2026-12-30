use {
  super::SettingsBaseline,
  crate::{
    error::{Context, Result},
    history::session::repository as session_history,
    session::{
      EffectiveSettings, Execution, OutputUpdate,
      provider::{Provider, ProviderModel, ProviderSessionSettings},
      updates::SessionUpdate,
    },
  },
  std::sync::Arc,
  tokio::sync::watch,
};

/// Capture provider catalog work without retaining the session state across
/// I/O.
pub(crate) struct SettingsModelQuery {
  deadline: Option<tokio::time::Instant>,
  request: ProviderSessionSettings,
  baseline: Arc<SettingsBaseline>,
}

/// Carry the provider model list and the settings it was requested under.
pub(crate) struct ConfigurationCatalogResult {
  baseline: Arc<SettingsBaseline>,
  models: Vec<crate::session::provider::ProviderModel>,
}

impl SettingsModelQuery {
  /// Restrict discovery to its enclosing configuration command's original
  /// deadline.
  pub(crate) fn restrict_deadline(&mut self, deadline: tokio::time::Instant) {
    self.deadline = Some(
      self
        .deadline
        .map_or(deadline, |current| current.min(deadline)),
    );
  }

  /// Read the provider catalog within the configuration command deadline.
  pub(crate) async fn run(self) -> Result<ConfigurationCatalogResult> {
    let provider = &self.baseline.provider;
    let context = provider.query_context(&self.request).await?;
    let models = provider.model_list_before(context, self.deadline).await?;
    Ok(ConfigurationCatalogResult {
      baseline: self.baseline,
      models,
    })
  }
}

/// Identify the tuning a session inherited, so a late catalog corrects only
/// values that no configuration has replaced meanwhile.
#[derive(Clone, Debug, Eq, PartialEq)]
pub(crate) struct InheritedModelSettings {
  model: String,
  effort: String,
  context_window: Option<String>,
  service_tier: crate::session::provider::ServiceTier,
}

impl InheritedModelSettings {
  fn of(session: &EffectiveSettings) -> Self {
    Self {
      model: session.model.clone(),
      effort: session.effort.clone(),
      context_window: session.context_window.clone(),
      service_tier: session.service_tier,
    }
  }
}

/// Capture the inherited-tuning catalog query without retaining the session
/// state across discovery.
pub(crate) struct InheritedModelCatalog {
  provider: Arc<Provider>,
  request: ProviderSessionSettings,
  inherited: InheritedModelSettings,
}

/// Pair discovery with the selection it observed so late replies cannot replace
/// edits.
pub(crate) struct ModelCatalogResult {
  pub(crate) inherited: InheritedModelSettings,
  pub(crate) models: Option<Vec<ProviderModel>>,
}

/// A catalog either produces a change or waits for the current edit to finish.
pub(crate) enum StartupCatalog {
  Deferred {
    catalog: ModelCatalogResult,
    readers: watch::Sender<()>,
  },
  Applied(Option<OutputUpdate>),
}

impl InheritedModelCatalog {
  /// Distinguish unsupported discovery from an advertised catalog with no
  /// concrete models.
  pub(crate) async fn run(self) -> Result<ModelCatalogResult> {
    let context = self.provider.query_context(&self.request).await?;
    let models = match self.provider.model_list(context).await {
      Ok(models) => Some(models),
      Err(crate::session::provider::ProviderError::Unsupported(_)) => None,
      Err(error) => return Err(error.into()),
    };
    Ok(ModelCatalogResult {
      inherited: self.inherited,
      models,
    })
  }
}

/// Capture the settings to use for the catalog query.
pub(crate) fn configuration_catalog(session: &Execution) -> Result<SettingsModelQuery> {
  Ok(SettingsModelQuery {
    deadline: None,
    request: session.provider_session_settings()?,
    baseline: SettingsBaseline::capture(session, None)?,
  })
}

/// Reject a catalog result if its session, provider, task, or selected model
/// changed.
pub(crate) fn validate_configuration_catalog(
  session: &Execution,
  result: ConfigurationCatalogResult,
) -> Result<Vec<crate::session::provider::ProviderModel>> {
  result.baseline.validate(session)?;
  Ok(result.models)
}

/// Capture the catalog query that validates inherited tuning, so discovery runs
/// without the session state: a provider whose model list answers late must not
/// hold the session's open.
pub(crate) fn inherited_model_catalog(session: &Execution) -> Result<Option<InheritedModelCatalog>> {
  if session.new_session_model_verified {
    return Ok(None);
  }
  prepare_model_catalog(session).map(Some)
}

/// Capture a model catalog read for request admission or startup.
pub(in crate::session) fn prepare_model_catalog(
  session: &Execution,
) -> Result<InheritedModelCatalog> {
  Ok(InheritedModelCatalog {
    provider: session.provider_handle(),
    request: session.provider_session_settings()?,
    inherited: InheritedModelSettings::of(&session.info.settings),
  })
}

/// Correct the inherited model once configuration edits have released their
/// snapshots. Retry through the session loop if an edit is still in flight.
pub(crate) fn apply_startup_catalog(
  live: &mut Execution,
  catalog: ModelCatalogResult,
) -> Result<StartupCatalog> {
  if !live.configuration_readers.is_closed() {
    return Ok(StartupCatalog::Deferred {
      catalog,
      readers: live.configuration_readers.clone(),
    });
  }
  apply_inherited_model_settings(live, &catalog.inherited, catalog.models.as_deref())
    .map(StartupCatalog::Applied)
}

/// Correct inherited tuning that `models` does not offer, unless a
/// configuration has replaced the inherited values since the catalog query
/// began. Returns the event that publishes a correction, or none when the
/// settings stand.
pub(crate) fn apply_inherited_model_settings(
  session: &mut Execution,
  inherited: &InheritedModelSettings,
  models: Option<&[ProviderModel]>,
) -> Result<Option<OutputUpdate>> {
  if session.new_session_model_verified || InheritedModelSettings::of(&session.info.settings) != *inherited {
    return Ok(None);
  }
  let Some(models) = models
  else {
    session.new_session_model_verified = true;
    return Ok(None);
  };
  let model = ProviderModel::resolve_model(models, &session.info.settings.model)
    .or_else(|| ProviderModel::default_model(models))
    .context("provider offers no concrete model")?;
  let mut selected = session.info.clone();
  if selected.settings.model != model.id {
    selected.settings.select_model(model.id.clone(), model.label.clone());
    selected.context_usage = None;
  }
  else {
    selected.settings.refresh_model_label(models);
  }
  if selected.settings.effort == "default" || !model.reasoning.contains(&selected.settings.effort) {
    selected.settings.effort = model.default_effort().unwrap_or("default").to_owned();
  }
  if selected.settings.context_window.as_ref().is_some_and(|choice| {
    !model
      .context_window
      .iter()
      .any(|window| &window.id == choice)
  }) {
    selected.settings.context_window = model
      .default_context_window
      .as_ref()
      .filter(|choice| {
        model
          .context_window
          .iter()
          .any(|window| &window.id == *choice)
      })
      .cloned();
  }
  if selected.settings.service_tier.validate(&session.capability).is_err()
    || selected.settings.service_tier.validate_model(model).is_err()
  {
    selected.settings.service_tier = crate::session::provider::ServiceTier::Standard;
  }
  if selected.settings.model == session.info.settings.model
    && selected.settings.model_label == session.info.settings.model_label
    && selected.settings.effort == session.info.settings.effort
    && selected.settings.context_window == session.info.settings.context_window
    && selected.settings.service_tier == session.info.settings.service_tier
  {
    session.new_session_model_verified = true;
    return Ok(None);
  }
  if selected.settings.context_window != session.info.settings.context_window {
    selected.context_usage = None;
  }
  // Correct a remembered choice only if it still matches the model we tried to
  // open.
  if selected.purpose == crate::session::SessionPurpose::Chat
    && (selected.settings.model != inherited.model || selected.settings.effort != inherited.effort)
    && let Some(mut preference) = session
      .store
      .load_preference(&selected.workspace, &selected.provider)?
    && preference.model == inherited.model
    && preference.effort == inherited.effort
  {
    preference.model.clone_from(&selected.settings.model);
    preference.effort.clone_from(&selected.settings.effort);
    let setting = preference
      .model_setting
      .entry(selected.settings.model.clone())
      .or_default();
    setting.reasoning = (selected.settings.effort != "default").then(|| selected.settings.effort.clone());
    setting.label.clone_from(&selected.settings.model_label);
    session
      .store
      .save_preference(&selected.workspace, &selected.provider, &preference)?;
  }
  selected.name =
    session_history::save_configured_session(&mut session.store, &selected, &session.client_id, None)?;
  session.new_session_model_verified = true;
  session.info = selected;
  session
    .state
    .record_context_usage(&session.info.id, session.info.context_usage.as_ref())?;
  let update = SessionUpdate::Configuration {
    snapshot: Box::new(session.live_snapshot()?),
    operation_id: None,
    catalog: Box::new(session.provider_session_settings()?),
  };
  Ok(Some(update.output_update(&session.info.id)?))
}

#[cfg(test)]
mod tests {
  use {
    super::{
      super::{draft_settings, save_settings, tests::effort_catalog, validate_settings},
      InheritedModelSettings, ModelCatalogResult, Result, StartupCatalog, apply_startup_catalog,
    },
    crate::session::command::SettingsFields,
  };

  #[tokio::test]
  async fn startup_model_correction_waits_for_an_unrelated_session_edit() -> Result<()> {
    let workspace = crate::session::test::repository();
    let data = tempfile::tempdir()?;
    let mut live = crate::session::test::fixture_state(workspace.path(), data.path());
    live.new_session_model_verified = false;
    live.info.settings.model = "retired".into();
    let catalog = ModelCatalogResult {
      inherited: InheritedModelSettings::of(&live.info.settings),
      models: Some(effort_catalog()),
    };
    let draft = draft_settings(&live, SettingsFields {
      show_sticky_prompt: Some(false),
      ..Default::default()
    })?;
    let validated = validate_settings(&live, draft, &[])?;
    let StartupCatalog::Deferred { catalog, readers } = apply_startup_catalog(&mut live, catalog)?
    else {
      panic!("catalog correction must wait for the validated edit");
    };
    let mut correction_ready = std::pin::pin!(readers.closed());
    assert!(futures_util::poll!(correction_ready.as_mut()).is_pending());
    save_settings(&mut live, validated)?;
    assert!(futures_util::poll!(correction_ready.as_mut()).is_ready());
    assert!(matches!(
      apply_startup_catalog(&mut live, catalog)?,
      StartupCatalog::Applied(Some(_))
    ));
    assert_eq!(live.info.settings.model, "mock-model");
    Ok(())
  }
}
