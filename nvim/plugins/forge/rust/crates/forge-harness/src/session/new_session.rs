use {
  crate::{
    error::{Context, Result, ensure},
    protocol::session::NewSessionRequest,
    session::{
      ApprovalMode, SessionDetails,
      provider::{Provider, ProviderModel, ServiceTier},
    },
  },
  forge_provider_api::{QueryContext, WorkspaceContext},
  std::{sync::Arc, time::Duration},
  uuid::Uuid,
};

/// Model settings verified against the destination provider before creating a
/// conversation.
pub(crate) struct NewSessionModel {
  id: String,
  label: Option<String>,
  effort: String,
}

impl NewSessionModel {
  /// Validate the exact requested model and optional thinking level using
  /// workspace discovery.
  ///
  /// An omitted model keeps the existing defaults and skips discovery. An
  /// explicit model with omitted effort selects that model's advertised default
  /// or first supported level.
  pub(crate) async fn resolve(
    provider: impl FnOnce() -> Result<Arc<Provider>>,
    workspace: &str,
    params: &NewSessionRequest,
  ) -> Result<Option<Self>> {
    let effort = params.reasoning_effort.as_deref();
    let Some(id) = params.model.as_deref()
    else {
      ensure!(effort.is_none(), "reasoning_effort requires a model");
      return Ok(None);
    };
    ensure!(!id.trim().is_empty(), "model must be a nonempty model ID");
    let provider = provider()?;
    let deadline = tokio::time::Instant::now() + Duration::from_secs(30);
    let models = tokio::time::timeout_at(
      deadline,
      provider.model_list_before(
        QueryContext::Workspace(WorkspaceContext {
          workspace: workspace.to_owned(),
        }),
        Some(deadline),
      ),
    )
    .await
    .context("new session model catalog exceeded 30 seconds")?
    .context("could not validate the new session model against the provider catalog")?;
    ensure!(
      ProviderModel::default_model(&models).is_some(),
      "provider offers no concrete model"
    );
    let model = ProviderModel::resolve_model(&models, id)
      .with_context(|| format!("provider does not offer model {id:?}"))?;
    let effort = effort.filter(|choice| *choice != "default");
    if let Some(effort) = effort {
      ensure!(
        model.reasoning.iter().any(|level| level == effort),
        "model {id:?} does not offer reasoning effort {effort:?}"
      );
    }
    Ok(Some(Self {
      id: model.id.clone(),
      label: model.label.clone(),
      effort: effort
        .or_else(|| model.default_effort())
        .unwrap_or("default")
        .to_owned(),
    }))
  }

  /// Apply the verified selection after inheriting defaults, without saving it
  /// as a preference.
  pub(super) fn apply(self, session: &mut SessionDetails) {
    // Inherited context and speed can name controls from another model.
    session.settings.context_window = None;
    session.settings.service_tier = ServiceTier::Standard;
    session.settings.select_model(self.id, self.label);
    session.settings.effort = self.effort;
  }
}

/// Create the independent conversation from the already selected source and
/// workspace policy.
pub(super) fn from_source(
  source: SessionDetails,
  preference: Option<&crate::session::HarnessPreference>,
  client_id: &str,
  name: Option<&str>,
  now_ms: i64,
  native_compact: bool,
) -> SessionDetails {
  let inherited_model =
    preference.map_or_else(|| source.settings.model.clone(), |value| value.model.clone());
  let same_model = inherited_model == source.settings.model;
  let model_setting = preference.and_then(|value| value.model_setting.get(&inherited_model));
  let context_window = model_setting
    .map(|setting| setting.context_window.clone())
    .unwrap_or_else(|| same_model.then(|| source.settings.context_window.clone()).flatten());
  let model_label = model_setting
    .and_then(|setting| setting.label.clone())
    .or_else(|| same_model.then(|| source.settings.model_label.clone()).flatten());
  let session_id = Uuid::new_v4().to_string();
  SessionDetails {
    aside: None,
    purpose: crate::session::SessionPurpose::Chat,
    primary_agent_id: forge_provider_api::identity::primary_agent_id(&session_id),
    id: session_id,
    name: name
      .map(str::trim)
      .filter(|name| !name.is_empty())
      .unwrap_or_default()
      .to_owned(),
    workspace: source.workspace,
    provider: source.provider,
    provider_session_id: None,
    provider_checkpoint_id: None,
    settings: crate::session::EffectiveSettings {
      git_checkpoints_disabled: false,
      model: inherited_model,
      model_label,
      provider_label: source.settings.provider_label,
      resolved_model: None,
      effort: preference.map_or_else(|| source.settings.effort.clone(), |value| value.effort.clone()),
      plan_executor: preference.map_or(source.settings.plan_executor, |value| value.plan_executor.clone()),
      approval_timeout: source.settings.approval_timeout,
      tool_timeout: source.settings.tool_timeout,
      context_window,
      service_tier: if same_model {
        source.settings.service_tier
      }
      else {
        Default::default()
      },
      access: Default::default(),
      shell: preference.map_or(source.settings.shell, |value| value.shell),
      approval_mode: ApprovalMode::Ask,
      native_fork: false,
      native_compact,
    },
    created_at_ms: now_ms,
    updated_at_ms: now_ms,
    lease_owner: Some(client_id.to_owned()),
    context_usage: None,
  }
}
