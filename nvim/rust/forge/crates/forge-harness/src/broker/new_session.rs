use crate::error::{Context, Result, ensure};
use crate::protocol::session::NewSessionRequest;
use crate::provider::{Provider, ProviderModel, ServiceTier};
use crate::session::{ApprovalMode, HarnessSession, SessionStore};
use forge_provider_api::{QueryContext, WorkspaceContext};
use std::path::Path;
use std::sync::Arc;
use std::time::Duration;
use uuid::Uuid;

/// Model settings verified against the destination provider before creating a conversation.
pub(crate) struct NewSessionModel {
    id: String,
    label: Option<String>,
    effort: String,
}

impl NewSessionModel {
    /// Validate the exact requested model and optional thinking level using workspace discovery.
    ///
    /// An omitted model keeps the existing defaults and skips discovery. An explicit model with
    /// omitted effort selects that model's advertised default or first supported level.
    pub(crate) async fn resolve(
        provider: impl FnOnce() -> Result<Arc<Provider>>,
        workspace: &str,
        params: &NewSessionRequest,
    ) -> Result<Option<Self>> {
        let effort = params.reasoning_effort.as_deref();
        let Some(id) = params.model.as_deref() else {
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

    /// Apply the verified selection after inheriting defaults, without saving it as a preference.
    pub(super) fn apply(self, session: &mut HarnessSession) {
        // Inherited context and speed can name controls from another model.
        session.context_window = None;
        session.service_tier = ServiceTier::Standard;
        session.select_model(self.id, self.label);
        session.effort = self.effort;
    }
}

/// Persist a provider-empty child without entering the source session's serialized controller.
#[expect(
    clippy::too_many_arguments,
    reason = "provider definitions accompany the source session and its validated launch settings"
)]
pub fn prepare_new_session(
    providers: forge_provider_api::registry::ProviderCatalog,
    data_root: &Path,
    client_id: &str,
    configured_provider: &str,
    native_compact: bool,
    source_session_id: &str,
    name: Option<&str>,
    now_ms: i64,
) -> Result<HarnessSession> {
    prepare_new_session_with_model(
        providers,
        data_root,
        client_id,
        configured_provider,
        native_compact,
        source_session_id,
        name,
        now_ms,
        None,
    )
}

/// Persist a provider-empty child with an optional selection verified for its provider.
#[expect(
    clippy::too_many_arguments,
    reason = "the optional verified selection augments the existing write inputs"
)]
pub(crate) fn prepare_new_session_with_model(
    providers: forge_provider_api::registry::ProviderCatalog,
    data_root: &Path,
    client_id: &str,
    configured_provider: &str,
    native_compact: bool,
    source_session_id: &str,
    name: Option<&str>,
    now_ms: i64,
    model: Option<NewSessionModel>,
) -> Result<HarnessSession> {
    let mut store = crate::storage::writer::HistoryWriter::lease_for(data_root)?;
    let source = store
        .load_session(source_session_id)?
        .context("source session not found")?;
    crate::error::ensure!(
        source.provider == configured_provider,
        "source session uses a different configured provider"
    );
    let preference = store.load_preference(&source.workspace, &source.provider)?;
    let mut child = from_source(
        source,
        preference.as_ref(),
        client_id,
        name,
        now_ms,
        native_compact,
    );
    let shared = crate::settings::SettingsStore::open(data_root)?.get(
        &child.workspace,
        &child.id,
        &child.provider,
    )?;
    shared
        .desired
        .apply(providers, &mut child, native_compact)?;
    shared.apply_provider_defaults(&mut child, preference.as_ref())?;
    if let Some(model) = model {
        model.apply(&mut child);
    }
    store.save_session(&child)?;
    Ok(child)
}

/// Create the independent conversation from the already selected source and workspace policy.
pub(super) fn from_source(
    source: HarnessSession,
    preference: Option<&crate::session::HarnessPreference>,
    client_id: &str,
    name: Option<&str>,
    now_ms: i64,
    native_compact: bool,
) -> HarnessSession {
    let inherited_model =
        preference.map_or_else(|| source.model.clone(), |value| value.model.clone());
    let same_model = inherited_model == source.model;
    let model_setting = preference.and_then(|value| value.model_setting.get(&inherited_model));
    let context_window = model_setting
        .map(|setting| setting.context_window.clone())
        .unwrap_or_else(|| same_model.then(|| source.context_window.clone()).flatten());
    let model_label = model_setting
        .and_then(|setting| setting.label.clone())
        .or_else(|| same_model.then(|| source.model_label.clone()).flatten());
    let session_id = Uuid::new_v4().to_string();
    HarnessSession {
        aside: None,
        git_checkpoints_disabled: false,
        purpose: crate::session::SessionPurpose::Conversation,
        primary_agent_id: forge_thread_identity::primary_agent_id(&session_id),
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
        model: inherited_model,
        model_label,
        provider_label: source.provider_label,
        resolved_model: None,
        effort: preference.map_or_else(|| source.effort.clone(), |value| value.effort.clone()),
        plan_executor: preference.map_or(source.plan_executor, |value| value.plan_executor.clone()),
        plan_compact: preference.map_or(source.plan_compact, |value| value.plan_compact),
        approval_timeout: source.approval_timeout,
        tool_timeout: source.tool_timeout,
        context_window,
        service_tier: if same_model {
            source.service_tier
        } else {
            Default::default()
        },
        access: preference.map_or_else(|| source.access.clone(), |value| value.access.clone()),
        shell: preference.map_or(source.shell, |value| value.shell),
        approval_mode: ApprovalMode::Ask,
        active_task: None,
        created_at_ms: now_ms,
        updated_at_ms: now_ms,
        lease_owner: Some(client_id.to_owned()),
        native_fork: false,
        native_compact,
        context_usage: None,
        background: false,
        auto_compaction: Default::default(),
        last_compaction_turn: None,
    }
}
