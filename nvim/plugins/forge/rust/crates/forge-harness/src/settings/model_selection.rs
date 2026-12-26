//! Validate executable model settings before a workflow can commit or dispatch them.

use crate::session::provider::{ProviderCapability, ProviderModel, ServiceTier};
use crate::session::{PlanExecutor, SessionInfo};

/// Retain a complete catalog-validated selection for an executor invocation.
pub(crate) struct ValidatedModelSelection {
    model: String,
    model_label: Option<String>,
    effort: String,
    service_tier: ServiceTier,
}

/// Distinguish unsupported requested settings from unavailable model catalog entries.
#[derive(Debug, thiserror::Error)]
pub(crate) enum ModelSelectionError {
    /// An executor must select its model explicitly.
    #[error("executor model is not configured")]
    ModelRequired,
    /// An executor must select its reasoning policy explicitly.
    #[error("executor thinking is not configured")]
    EffortRequired,
    /// Explicit model selection requires an advertised capability.
    #[error("this provider does not support model selection")]
    ModelSelectionUnsupported,
    /// The model is absent from the current normalized catalog.
    #[error("the selected model is unavailable")]
    ModelUnavailable,
    /// The model or provider cannot enforce the explicit reasoning choice.
    #[error("the selected reasoning effort is unavailable")]
    EffortUnavailable,
}

crate::error::external_sources!(ModelSelectionError);

impl ValidatedModelSelection {
    /// Validate executor tuning and retain the source tier only when the target supports it.
    pub(crate) fn executor(
        executor: &PlanExecutor,
        source_tier: ServiceTier,
        capability: &ProviderCapability,
        catalog: &[ProviderModel],
    ) -> Result<Self, ModelSelectionError> {
        let model = executor
            .model
            .as_deref()
            .ok_or(ModelSelectionError::ModelRequired)?;
        let effort = executor
            .effort
            .as_deref()
            .ok_or(ModelSelectionError::EffortRequired)?;
        if model != "default" && !capability.model_selection {
            return Err(ModelSelectionError::ModelSelectionUnsupported);
        }
        let selected = ProviderModel::resolve_model(catalog, model)
            .ok_or(ModelSelectionError::ModelUnavailable)?;
        if effort != "default"
            && (!capability.effort_selection
                || !selected.reasoning.iter().any(|choice| choice == effort))
        {
            return Err(ModelSelectionError::EffortUnavailable);
        }
        let keeps_tier = source_tier.validate(capability).is_ok()
            && source_tier.validate_model(selected).is_ok();
        Ok(Self {
            model: selected.id.clone(),
            model_label: selected.label.clone(),
            effort: if effort == "default" && capability.effort_selection {
                selected.default_effort().unwrap_or("default").into()
            } else {
                effort.into()
            },
            service_tier: if keeps_tier {
                source_tier
            } else {
                ServiceTier::Standard
            },
        })
    }

    /// Commit a validated selection and remove observations tied to the previous model controls.
    pub(crate) fn apply(&self, session: &mut SessionInfo) {
        if session.model != self.model
            || session.effort != self.effort
            || session.service_tier != self.service_tier
            || session.context_window.is_some()
        {
            session.context_usage = None;
        }
        session.select_model(self.model.clone(), self.model_label.clone());
        session.effort = self.effort.clone();
        session.context_window = None;
        session.service_tier = self.service_tier;
    }
}
