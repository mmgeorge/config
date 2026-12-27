use crate::history::session::repository as session_history;
use std::sync::Arc;

use crate::error::{Context, Result};
use crate::session::EditorUpdate;
use crate::session::provider::{Provider, ProviderModel, ProviderSessionSettings};
use crate::session::updates::SessionUpdate;
use crate::session::{Session, SessionInfo};

use super::SettingsBaseline;

/// Capture provider catalog work without retaining the session state across I/O.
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
    /// Restrict discovery to its enclosing configuration command's original deadline.
    pub(crate) fn restrict_deadline(&mut self, deadline: tokio::time::Instant) {
        self.deadline = Some(
            self.deadline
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

/// Identify the tuning a session inherited, so a late catalog corrects only values that no
/// configuration has replaced meanwhile.
#[derive(Clone, Debug, Eq, PartialEq)]
pub(crate) struct InheritedModelSettings {
    model: String,
    effort: String,
    context_window: Option<String>,
    service_tier: crate::session::provider::ServiceTier,
}

impl InheritedModelSettings {
    fn of(session: &SessionInfo) -> Self {
        Self {
            model: session.model.clone(),
            effort: session.effort.clone(),
            context_window: session.context_window.clone(),
            service_tier: session.service_tier,
        }
    }
}

/// Capture the inherited-tuning catalog query without retaining the session state across discovery.
pub(crate) struct InheritedModelCatalog {
    provider: Arc<Provider>,
    request: ProviderSessionSettings,
    inherited: InheritedModelSettings,
}

/// Pair discovery with the selection it observed so late replies cannot replace edits.
pub(crate) struct ModelCatalogResult {
    pub(crate) inherited: InheritedModelSettings,
    pub(crate) models: Option<Vec<ProviderModel>>,
}

impl InheritedModelCatalog {
    /// Distinguish unsupported discovery from an advertised catalog with no concrete models.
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
pub(crate) fn configuration_catalog(session: &Session) -> Result<SettingsModelQuery> {
    Ok(SettingsModelQuery {
        deadline: None,
        request: session.provider_session_settings()?,
        baseline: SettingsBaseline::capture(session, None)?,
    })
}

/// Reject a catalog result if its session, provider, task, or selected model changed.
pub(crate) fn validate_configuration_catalog(
    session: &Session,
    result: ConfigurationCatalogResult,
) -> Result<Vec<crate::session::provider::ProviderModel>> {
    result.baseline.validate(session)?;
    Ok(result.models)
}

/// Capture the catalog query that validates inherited tuning, so discovery runs without the
/// session state: a provider whose model list answers late must not hold the session's open.
pub(crate) fn inherited_model_catalog(session: &Session) -> Result<Option<InheritedModelCatalog>> {
    if session.new_session_model_verified {
        return Ok(None);
    }
    prepare_model_catalog(session).map(Some)
}

/// Capture a model catalog read for request admission or startup.
pub(in crate::session) fn prepare_model_catalog(session: &Session) -> Result<InheritedModelCatalog> {
    Ok(InheritedModelCatalog {
        provider: Arc::clone(&session.provider_runtime.provider),
        request: session.provider_session_settings()?,
        inherited: InheritedModelSettings::of(&session.info),
    })
}

/// Let an in-flight edit finish before correcting its model. Recheck under the
/// session state lock because another edit can start while the catalog task wakes.
pub(crate) async fn apply_startup_catalog(
    live: &tokio::sync::Mutex<Session>,
    catalog: ModelCatalogResult,
) -> Result<Option<EditorUpdate>> {
    loop {
        let readers = {
            let mut live = live.lock().await;
            if live.configuration_readers.is_closed() {
                return apply_inherited_model_settings(&mut live,
                    &catalog.inherited,
                    catalog.models.as_deref(),
                );
            }
            live.configuration_readers.clone()
        };
        readers.closed().await;
    }
}

/// Correct inherited tuning that `models` does not offer, unless a configuration has replaced
/// the inherited values since the catalog query began. Returns the event that publishes a
/// correction, or none when the settings stand.
pub(crate) fn apply_inherited_model_settings(
    session: &mut Session,
    inherited: &InheritedModelSettings,
    models: Option<&[ProviderModel]>,
) -> Result<Option<EditorUpdate>> {
    if session.new_session_model_verified || InheritedModelSettings::of(&session.info) != *inherited {
        return Ok(None);
    }
    let Some(models) = models else {
        session.new_session_model_verified = true;
        return Ok(None);
    };
    let model = ProviderModel::resolve_model(models, &session.info.model)
        .or_else(|| ProviderModel::default_model(models))
        .context("provider offers no concrete model")?;
    let mut selected = session.info.clone();
    if selected.model != model.id {
        selected.select_model(model.id.clone(), model.label.clone());
        selected.context_usage = None;
    } else {
        selected.refresh_model_label(models);
    }
    if selected.effort == "default" || !model.reasoning.contains(&selected.effort) {
        selected.effort = model.default_effort().unwrap_or("default").to_owned();
    }
    if selected.context_window.as_ref().is_some_and(|choice| {
        !model
            .context_window
            .iter()
            .any(|window| &window.id == choice)
    }) {
        selected.context_window = model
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
    if selected.service_tier.validate(&session.capability).is_err()
        || selected.service_tier.validate_model(model).is_err()
    {
        selected.service_tier = crate::session::provider::ServiceTier::Standard;
    }
    if selected.model == session.info.model
        && selected.model_label == session.info.model_label
        && selected.effort == session.info.effort
        && selected.context_window == session.info.context_window
        && selected.service_tier == session.info.service_tier
    {
        session.new_session_model_verified = true;
        return Ok(None);
    }
    if selected.context_window != session.info.context_window {
        selected.context_usage = None;
    }
    // Correct a remembered choice only if it still matches the model we tried to open.
    if selected.purpose == crate::session::SessionPurpose::Chat
        && (selected.model != inherited.model || selected.effort != inherited.effort)
        && let Some(mut preference) = session
            .store
            .load_preference(&selected.workspace, &selected.provider)?
        && preference.model == inherited.model
        && preference.effort == inherited.effort
    {
        preference.model.clone_from(&selected.model);
        preference.effort.clone_from(&selected.effort);
        let setting = preference
            .model_setting
            .entry(selected.model.clone())
            .or_default();
        setting.reasoning = (selected.effort != "default").then(|| selected.effort.clone());
        setting.label.clone_from(&selected.model_label);
        session.store
            .save_preference(&selected.workspace, &selected.provider, &preference)?;
    }
    session_history::save_leased_session(&mut session.store, &selected, &session.client_id)?;
    session.new_session_model_verified = true;
    session.info = selected;
    session.view
        .record_context_usage(&session.info.id, session.info.context_usage.as_ref())?;
    let update = SessionUpdate::Configuration {
        snapshot: Box::new(session.live_snapshot()?),
        operation_id: None,
        catalog: Box::new(session.provider_session_settings()?),
    };
    Ok(Some(update.editor_update(&session.info.id)?))
}

#[cfg(test)]
mod tests {
    use crate::session::command::SettingsFields;

    use super::super::{draft_settings, save_settings, tests::effort_catalog, validate_settings};
    use super::{InheritedModelSettings, ModelCatalogResult, Result, apply_startup_catalog};

    #[tokio::test]
    async fn startup_model_correction_waits_for_an_unrelated_session_edit() -> Result<()> {
        let workspace = crate::session::test::repository();
        let data = tempfile::tempdir()?;
        let mut live = crate::session::test::fixture_state(workspace.path(), data.path());
        live.new_session_model_verified = false;
        live.info.model = "retired".into();
        let catalog = ModelCatalogResult {
            inherited: InheritedModelSettings::of(&live.info),
            models: Some(effort_catalog()),
        };
        let draft = draft_settings(&live, SettingsFields {
            show_sticky_prompt: Some(false),
            ..Default::default()
        })?;
        let validated = validate_settings(&live, draft, &[])?;
        let live = tokio::sync::Mutex::new(live);
        let mut correction = std::pin::pin!(apply_startup_catalog(&live, catalog));
        assert!(futures_util::poll!(correction.as_mut()).is_pending());
        save_settings(&mut *live.lock().await, validated)?;
        assert!(correction.await?.is_some());
        assert_eq!(live.lock().await.info.model, "mock-model");
        Ok(())
    }
}
