use serde::{Deserialize, Serialize};

/// Retain the host owner's published session defaults for resource preparation and UI reads.
/// Native discovery receives an explicit workspace or binding context instead of this snapshot.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct ProviderSessionSettings {
    /// Identify the independent agent owner while preserving the visible settings scope.
    pub execution_owner: Option<super::ThreadOwner>,
    /// Identify the host session whose owner publishes these defaults.
    pub harness_session_id: String,
    /// Select the settings and resource workspace.
    pub workspace: String,
    /// Retain confirmed host filesystem policy.
    pub access: crate::session::AccessPolicy,
    /// Retain confirmed host approval policy.
    pub approval_mode: crate::session::ApprovalMode,
    /// Identify durable history without granting authority to open a second binding.
    pub provider_session_id: Option<forge_provider_api::ProviderSessionId>,
}

impl ProviderSessionSettings {
    /// Get the runtime key owned by the published session snapshot.
    pub fn runtime_key(&self) -> Result<String, crate::session::provider::ThreadOwnerError> {
        Ok(self.owner()?.runtime_key())
    }

    /// Resolve the exact host owner without changing the visible preference scope.
    pub fn owner(&self) -> Result<super::ThreadOwner, crate::session::provider::ThreadOwnerError> {
        super::ThreadOwner::resolve(&self.execution_owner, &self.harness_session_id)
    }

    /// Capture the validated owner for an asynchronous capability inspection.
    pub(crate) fn inspection_owner(&self) -> Result<super::ThreadOwner, super::ProviderError> {
        self.owner().map_err(|_| {
            use forge_provider_api::error::{
                ProviderFailure, ProviderFailureKind, ProviderOperation,
            };
            super::ProviderError::from(ProviderFailure::new(
                ProviderOperation::Inspect,
                ProviderFailureKind::Rejected,
            ))
        })
    }
}

/// Borrow the workspace and visible session that select the saved resource settings.
pub(crate) struct ResourceCatalogScope<'request> {
    /// Workspace whose settings and executable lookup apply.
    pub(crate) workspace: &'request str,
    /// Visible session whose settings override workspace defaults.
    pub(crate) session_id: &'request str,
}

impl<'request> From<&'request ProviderSessionSettings> for ResourceCatalogScope<'request> {
    fn from(request: &'request ProviderSessionSettings) -> Self {
        Self {
            workspace: &request.workspace,
            session_id: &request.harness_session_id,
        }
    }
}

impl<'request> From<&'request super::ProviderRequest> for ResourceCatalogScope<'request> {
    fn from(request: &'request super::ProviderRequest) -> Self {
        Self {
            workspace: &request.workspace,
            session_id: &request.harness_session_id,
        }
    }
}

/// Applies saved model controls while retaining provider defaults for unset values.
pub(crate) fn select_model_settings(
    model_list: &mut Vec<super::ProviderModel>,
    preference: Option<&crate::session::HarnessPreference>,
) {
    model_list.retain(super::ProviderModel::is_concrete);
    for model in model_list {
        model
            .reasoning
            .retain(|level| level != "default" && !level.trim().is_empty());
        model.default_reasoning = model.default_effort().map(str::to_owned);
        let setting = preference.and_then(|preference| preference.model_setting.get(&model.id));
        model.selected_reasoning = setting
            .and_then(|setting| setting.reasoning.clone())
            .filter(|choice| model.reasoning.contains(choice))
            .or_else(|| model.default_reasoning.clone());
        model.selected_context_window = setting
            .and_then(|setting| setting.context_window.clone())
            .filter(|choice| {
                model
                    .context_window
                    .iter()
                    .any(|window| &window.id == choice)
            })
            .or_else(|| model.default_context_window.clone());
    }
}

pub use forge_exchange::input::ProviderInput;
pub(crate) use forge_exchange::input::parse_user_input;
pub use forge_provider_api::catalog::*;
