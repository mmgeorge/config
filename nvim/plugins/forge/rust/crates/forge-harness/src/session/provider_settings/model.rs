use crate::error::{Context, Result};
use crate::session::command::{ConfigurationError, SelectionChange, SettingsFields};
use crate::session::provider::{ProviderModel, ServiceTier};
use crate::session::{PlanExecutor, Session, SessionInfo};

impl Session {
    /// Check provider support before resolving model selections against the catalog.
    pub(super) fn check_model_capabilities(&self, params: &SettingsFields) -> Result<()> {
        if let Some(tier) = params.service_tier {
            tier.validate(&self.capability)
                .context(ConfigurationError::ServiceTierUnavailable)?;
        }
        crate::error::ensure!(
            !params
                .model
                .as_ref()
                .is_some_and(|model| model.0.as_str() != self.info.model)
                || self.capability.model_selection,
            ConfigurationError::ModelUnavailable,
        );
        crate::error::ensure!(
            !params
                .effort
                .as_ref()
                .is_some_and(|effort| effort.0.as_str() != "default"
                    && effort.0.as_str() != self.info.effort)
                || self.capability.effort_selection,
            ConfigurationError::EffortUnavailable,
        );
        Ok(())
    }

    /// Apply catalog-validated model tuning and report whether the edit changes remembered tuning.
    pub(super) fn validate_primary_model(
        &self,
        configured: &mut SessionInfo,
        params: &SettingsFields,
        models: &[ProviderModel],
    ) -> Result<bool> {
        let requested_service_tier = params.service_tier;
        let requested_model = params.model.as_ref().map(|model| model.0.as_str());
        let requested_effort = params.effort.as_ref().map(|effort| effort.0.as_str());
        let requested_context_window = match &params.context_window {
            SelectionChange::Set(window) => Some(window.0.as_str()),
            SelectionChange::Clear | SelectionChange::Keep => None,
        };
        let context_changed = !matches!(params.context_window, SelectionChange::Keep);
        let mut selected_tier = requested_service_tier.unwrap_or(self.info.service_tier);
        let validate_tier = selected_tier != ServiceTier::Standard
            && (requested_service_tier.is_some() || requested_model.is_some());
        if requested_model.is_some()
            || validate_tier
            || requested_effort.is_some()
            || requested_context_window.is_some()
        {
            let selected_model = requested_model.unwrap_or(&self.info.model);
            let model = ProviderModel::resolve_model(models, selected_model)
                .context(ConfigurationError::ModelUnavailable)?;
            if model.id != configured.model {
                configured.select_model(model.id.clone(), model.label.clone());
                if requested_effort.is_none() {
                    let preference = self
                        .store
                        .load_preference(&self.info.workspace, &self.info.provider)?;
                    configured.effort = preference
                        .as_ref()
                        .and_then(|saved| saved.model_setting.get(&model.id))
                        .and_then(|setting| setting.reasoning.as_ref())
                        .filter(|level| {
                            level.as_str() != "default" && model.reasoning.contains(level)
                        })
                        .cloned()
                        .unwrap_or_else(|| model.default_effort().unwrap_or("default").to_owned());
                }
                if !context_changed {
                    configured.context_window = model.default_context_window.clone();
                }
                if requested_service_tier.is_none() && selected_tier.validate_model(model).is_err()
                {
                    selected_tier = ServiceTier::Standard;
                    configured.service_tier = selected_tier;
                }
            }
            if validate_tier {
                selected_tier
                    .validate_model(model)
                    .context(ConfigurationError::ServiceTierUnavailable)?;
            }
            if let Some(effort) = requested_effort {
                crate::error::ensure!(
                    effort == "default"
                        || model.reasoning.iter().any(|candidate| candidate == effort),
                    ConfigurationError::EffortUnavailable
                );
                configured.effort = if effort == "default" {
                    model.default_effort().unwrap_or("default").to_owned()
                } else {
                    effort.to_owned()
                };
            }
            if let Some(context_window) = requested_context_window {
                crate::error::ensure!(
                    model
                        .context_window
                        .iter()
                        .any(|candidate| candidate.id == context_window),
                    ConfigurationError::ContextWindowUnavailable
                );
            }
        }
        configured.refresh_model_label(models);
        if context_changed {
            configured.context_window = requested_context_window.map(str::to_owned);
        }
        if let Some(service_tier) = requested_service_tier {
            configured.service_tier = service_tier;
        }
        Ok(requested_model.is_some()
            || requested_effort.is_some()
            || context_changed
            || params.service_tier.is_some())
    }

    /// Validate the plan executor selection independently of the primary model edit.
    pub(super) fn resolve_executor(
        &self,
        params: &SettingsFields,
        models: &[ProviderModel],
    ) -> Result<PlanExecutor> {
        let mut plan_executor = self.info.plan_executor.clone();
        if let Some(enabled) = params.plan_executor_enabled {
            if enabled {
                crate::error::ensure!(
                    self.capability.model_selection,
                    ConfigurationError::PlanExecutorUnavailable
                );
                if plan_executor.model.is_none() {
                    plan_executor.model = Some(self.info.model.clone());
                    plan_executor.effort = Some(self.info.effort.clone());
                }
            }
            plan_executor.enabled = enabled;
        }
        if let Some(model) = params
            .plan_executor_model
            .as_ref()
            .map(|model| model.0.as_str())
        {
            crate::error::ensure!(
                !model.trim().is_empty(),
                "plan executor model cannot be empty"
            );
            plan_executor.model = Some(model.to_owned());
        }
        if let Some(effort) = params
            .plan_executor_effort
            .as_ref()
            .map(|effort| effort.0.as_str())
        {
            crate::error::ensure!(
                !effort.trim().is_empty(),
                "plan executor thinking cannot be empty"
            );
            plan_executor.effort = Some(effort.to_owned());
        }
        if params.plan_executor_model.is_some()
            || params.plan_executor_effort.is_some()
            || params.plan_executor_enabled == Some(true)
        {
            self.validate_configuration_executor(&mut plan_executor, models)?;
        }
        Ok(plan_executor)
    }

    /// Validate an explicit utility model or clear its override.
    pub(super) fn resolve_question_model(
        &self,
        configured: &SessionInfo,
        params: &SettingsFields,
        models: &[ProviderModel],
    ) -> Result<Option<crate::settings::AskModel>> {
        let mut question_model = match &params.ask_model {
            SelectionChange::Keep => None,
            SelectionChange::Clear => Some(crate::settings::AskModel::default()),
            SelectionChange::Set(selection) => Some(selection.ask_model()),
        };
        if let Some(selection) = &mut question_model {
            if selection.model.is_some() {
                crate::error::ensure!(
                    self.capability.model_selection,
                    ConfigurationError::ModelUnavailable
                );
            }
            let resolved = selection
                .resolve(configured, models)
                .map_err(|error| match error {
                    crate::settings::AskModelError::ModelRequired
                    | crate::settings::AskModelError::ModelUnavailable => {
                        ConfigurationError::ModelUnavailable
                    }
                    crate::settings::AskModelError::EffortUnavailable => {
                        ConfigurationError::EffortUnavailable
                    }
                    crate::settings::AskModelError::ServiceTier(_) => {
                        ConfigurationError::ServiceTierUnavailable
                    }
                })?;
            if selection.model.is_some() {
                *selection = resolved;
            }
        }
        Ok(question_model)
    }

    fn validate_configuration_executor(
        &self,
        executor: &mut PlanExecutor,
        model_list: &[crate::session::provider::ProviderModel],
    ) -> Result<()> {
        crate::error::ensure!(
            self.capability.model_selection,
            ConfigurationError::PlanExecutorUnavailable
        );
        let model = executor
            .model
            .as_deref()
            .context(ConfigurationError::PlanExecutorUnavailable)?;
        let effort = executor
            .effort
            .as_deref()
            .context(ConfigurationError::PlanExecutorUnavailable)?;
        let selected = ProviderModel::resolve_model(model_list, model)
            .context(ConfigurationError::PlanExecutorUnavailable)?;
        crate::error::ensure!(
            effort == "default"
                || selected
                    .reasoning
                    .iter()
                    .any(|candidate| candidate == effort),
            ConfigurationError::PlanExecutorUnavailable
        );
        if effort == "default" {
            executor.effort = Some(selected.default_effort().unwrap_or("default").to_owned());
        }
        executor.model = Some(selected.id.clone());
        Ok(())
    }
}
