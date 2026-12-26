use crate::error::Context;
use serde::{Deserialize, Serialize};

use crate::session::SessionInfo;
use crate::session::provider::{ProviderModel, ServiceTier};

/// Overrides the planning model only for forked Plan Review answers.
#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub struct AskModel {
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) model: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) effort: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) service_tier: Option<ServiceTier>,
}

impl AskModel {
    /// Resolve an override against the current provider without changing the source session.
    pub(crate) fn resolve(
        &self,
        source: &SessionInfo,
        catalog: &[ProviderModel],
    ) -> Result<Self, AskModelError> {
        if self.model.is_none() {
            if self.effort.is_some() || self.service_tier.is_some() {
                return Err(AskModelError::ModelRequired);
            }
            return Ok(Self {
                model: Some(source.model.clone()),
                effort: Some(source.effort.clone()),
                service_tier: Some(source.service_tier),
            });
        }
        self.resolve_override(catalog)
    }

    /// Validate a provider-local override without attaching a planning session.
    pub(crate) fn resolve_override(
        &self,
        catalog: &[ProviderModel],
    ) -> Result<Self, AskModelError> {
        let model = self.model.as_deref().ok_or(AskModelError::ModelRequired)?;
        let selected =
            ProviderModel::resolve_model(catalog, model).ok_or(AskModelError::ModelUnavailable)?;
        let effort = self
            .effort
            .clone()
            .filter(|level| level != "default")
            .or_else(|| selected.default_effort().map(str::to_owned));
        if let Some(effort) = &effort
            && !selected.reasoning.contains(effort)
        {
            return Err(AskModelError::EffortUnavailable);
        }
        let service_tier = self.service_tier.unwrap_or_default();
        service_tier.validate_model(selected)?;
        Ok(Self {
            model: Some(selected.id.clone()),
            effort,
            service_tier: Some(service_tier),
        })
    }
}

/// Distinguish normalized question-model validation failures without retaining native messages.
#[derive(Debug, thiserror::Error)]
pub(crate) enum AskModelError {
    /// An override must identify its model before selecting model-specific tuning.
    #[error("question-model tuning requires an explicit model")]
    ModelRequired,
    /// The normalized catalog does not contain the selected model.
    #[error("the selected question model is unavailable")]
    ModelUnavailable,
    /// The selected model does not support the requested reasoning choice.
    #[error("the selected question-model effort is unavailable")]
    EffortUnavailable,
    /// The selected model does not support the requested processing tier.
    #[error(transparent)]
    ServiceTier(#[from] forge_provider_api::service_tier::ServiceTierError),
}

impl super::SettingsSnapshot {
    /// Read provider-local Ask settings, defaulting to the planning model.
    pub(crate) fn ask_model(&self) -> crate::error::Result<AskModel> {
        self.provider
            .as_ref()
            .and_then(|provider| provider.ask_model.clone())
            .unwrap_or_else(|| Some(AskModel::default()))
            .context("read Ask model settings")
    }
}
