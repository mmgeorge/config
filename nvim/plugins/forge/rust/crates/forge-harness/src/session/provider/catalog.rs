use {
  crate::{error, session::record::SessionDetails},
  serde::{Deserialize, Serialize},
};

/// Retain the published session defaults for resource preparation and UI reads.
/// Native discovery receives an explicit workspace or binding context instead
/// of this snapshot.
#[derive(Clone, Debug, Deserialize)]
pub(crate) struct ProviderSessionSettings {
  /// Identify the session that publishes these defaults.
  pub(crate) harness_session_id: String,
  /// Select the settings and resource workspace.
  pub(crate) workspace: String,
  /// Retain confirmed host filesystem policy.
  pub(crate) access: crate::session::AccessPolicy,
  /// Retain confirmed host approval policy.
  pub(crate) approval_mode: crate::session::ApprovalMode,
  /// Identify durable history without granting authority to open a second
  /// binding.
  pub(crate) provider_session_id: Option<forge_provider_api::ProviderSessionId>,
}

impl ProviderSessionSettings {
  /// Capture the published provider defaults from session metadata.
  pub(crate) fn from_session(session: &SessionDetails) -> error::Result<Self> {
    Ok(Self {
      harness_session_id: session.id.clone(),
      workspace: session.workspace.clone(),
      access: session.settings.access.clone(),
      approval_mode: session.settings.approval_mode,
      provider_session_id: session.provider_session_id.clone().map(TryInto::try_into).transpose()?,
    })
  }

  /// Resolve the provider's root thread for this session.
  pub(crate) fn thread(
    &self,
  ) -> Result<super::ThreadIdentity, crate::session::provider::ThreadIdentityError> {
    super::ThreadIdentity::try_root(&self.harness_session_id)
  }

  /// Capture the validated owner for an asynchronous capability inspection.
  pub(crate) fn inspection_thread(&self) -> Result<super::ThreadIdentity, super::ProviderError> {
    self.thread().map_err(|_| {
      use forge_provider_api::error::{
        ProviderErrorKind, ProviderOperation, ProviderOperationError,
      };
      super::ProviderError::from(ProviderOperationError::new(
        ProviderOperation::Inspect,
        ProviderErrorKind::Rejected,
      ))
    })
  }
}

impl Serialize for ProviderSessionSettings {
  fn serialize<S: serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
    use serde::ser::SerializeStruct;

    let mut fields = serializer.serialize_struct("ProviderSessionSettings", 6)?;
    // Existing snapshots used null for a session's root thread.
    fields.serialize_field("execution_owner", &None::<()>)?;
    fields.serialize_field("harness_session_id", &self.harness_session_id)?;
    fields.serialize_field("workspace", &self.workspace)?;
    fields.serialize_field("access", &self.access)?;
    fields.serialize_field("approval_mode", &self.approval_mode)?;
    fields.serialize_field("provider_session_id", &self.provider_session_id)?;
    fields.end()
  }
}

/// Borrow the workspace and visible session that select the saved resource
/// settings.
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

/// Applies saved model controls while retaining provider defaults for unset
/// values.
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

pub(crate) use forge_exchange::input::parse_user_input;
pub use {forge_exchange::input::ProviderInput, forge_provider_api::catalog::*};
