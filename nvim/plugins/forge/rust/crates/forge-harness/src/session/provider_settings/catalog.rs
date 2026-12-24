use std::sync::Arc;

use crate::error::{Context, Result};
use crate::session::provider::{Provider, ProviderModel, ProviderSessionSettings};
use crate::session::{Session, SessionInfo};
use forge_protocol::message::SessionEvent;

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

impl Session {
    /// Capture the settings to use for the catalog query.
    pub(crate) fn configuration_catalog(&self) -> Result<SettingsModelQuery> {
        Ok(SettingsModelQuery {
            deadline: None,
            request: self.provider_session_settings()?,
            baseline: SettingsBaseline::capture(self, None)?,
        })
    }

    /// Reject a catalog result if its session, provider, task, or selected model changed.
    pub(crate) fn validate_configuration_catalog(
        &self,
        result: ConfigurationCatalogResult,
    ) -> Result<Vec<crate::session::provider::ProviderModel>> {
        result.baseline.validate(self)?;
        Ok(result.models)
    }


    /// Validate and commit explicit Background model controls before creating its input exchange.
    pub(crate) async fn configure_background_model(
        &mut self,
        config: &crate::settings::TextGenerationConfig,
    ) -> Result<crate::settings::ValidatedModelSelection> {
        crate::error::ensure!(
            self.info.background,
            "Background request requires a Background session"
        );
        let context = self
            .provider_runtime
            .provider
            .query_context(&self.provider_session_settings()?)
            .await?;
        let catalog = self.provider_runtime.provider.model_list(context).await?;
        let selection = crate::settings::ValidatedModelSelection::background(
            config,
            &self.capability,
            &catalog,
        )?;
        let mut selected = self.info.clone();
        selection.apply(&mut selected);
        self.store.save_leased_session(&selected, &self.client_id)?;
        self.info = selected;
        self.observer
            .record_context_usage(&self.info.id, self.info.context_usage.as_ref())?;
        Ok(selection)
    }

    /// Capture the catalog query that validates inherited tuning, so discovery runs without the
    /// session state: a provider whose model list answers late must not hold the session's open.
    pub(crate) fn inherited_model_catalog(&self) -> Result<Option<InheritedModelCatalog>> {
        if self.new_session_model_verified {
            return Ok(None);
        }
        self.prepare_model_catalog().map(Some)
    }

    /// Capture a model catalog read for foreground admission or startup.
    pub(in crate::session) fn prepare_model_catalog(&self) -> Result<InheritedModelCatalog> {
        Ok(InheritedModelCatalog {
            provider: Arc::clone(&self.provider_runtime.provider),
            request: self.provider_session_settings()?,
            inherited: InheritedModelSettings::of(&self.info),
        })
    }

    /// Let an in-flight edit finish before correcting its model. Recheck under the
    /// session state lock because another edit can start while the catalog task wakes.
    pub(crate) async fn apply_startup_catalog(
        live: &tokio::sync::Mutex<Self>,
        catalog: ModelCatalogResult,
    ) -> Result<Option<SessionEvent>> {
        loop {
            let readers = {
                let mut live = live.lock().await;
                if live.configuration_readers.is_closed() {
                    return live.apply_inherited_model_settings(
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
        &mut self,
        inherited: &InheritedModelSettings,
        models: Option<&[ProviderModel]>,
    ) -> Result<Option<SessionEvent>> {
        if self.new_session_model_verified
            || InheritedModelSettings::of(&self.info) != *inherited
        {
            return Ok(None);
        }
        let Some(models) = models else {
            self.new_session_model_verified = true;
            return Ok(None);
        };
        let model = ProviderModel::resolve_model(models, &self.info.model)
            .or_else(|| ProviderModel::default_model(models))
            .context("provider offers no concrete model")?;
        let mut selected = self.info.clone();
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
        if selected.service_tier.validate(&self.capability).is_err()
            || selected.service_tier.validate_model(model).is_err()
        {
            selected.service_tier = crate::session::provider::ServiceTier::Standard;
        }
        if selected.model == self.info.model
            && selected.model_label == self.info.model_label
            && selected.effort == self.info.effort
            && selected.context_window == self.info.context_window
            && selected.service_tier == self.info.service_tier
        {
            self.new_session_model_verified = true;
            return Ok(None);
        }
        if selected.context_window != self.info.context_window {
            selected.context_usage = None;
        }
        // Correct a remembered choice only if it still matches the model we tried to open.
        if !selected.background
            && selected.purpose == crate::session::SessionPurpose::Chat
            && (selected.model != inherited.model || selected.effort != inherited.effort)
            && let Some(mut preference) = self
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
            self.store
                .save_preference(&selected.workspace, &selected.provider, &preference)?;
        }
        self.store.save_leased_session(&selected, &self.client_id)?;
        self.new_session_model_verified = true;
        self.info = selected;
        self.observer
            .record_context_usage(&self.info.id, self.info.context_usage.as_ref())?;
        self.configuration_event(self.observer.publish_live(self)?)
            .map(Some)
    }

}

#[cfg(test)]
mod tests {
    use crate::session::command::SettingsFields;

    use super::{InheritedModelSettings, ModelCatalogResult, Result, Session};
    use super::super::tests::effort_catalog;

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
        let draft = live.draft_settings(SettingsFields {
            show_sticky_prompt: Some(false),
            ..Default::default()
        })?;
        let validated = live.validate_settings(draft, &[])?;
        let live = tokio::sync::Mutex::new(live);
        let mut correction =
            std::pin::pin!(Session::apply_startup_catalog(&live, catalog));
        assert!(futures_util::poll!(correction.as_mut()).is_pending());
        live.lock().await.save_settings(validated)?;
        assert!(correction.await?.is_some());
        assert_eq!(live.lock().await.info.model, "mock-model");
        Ok(())
    }
}
