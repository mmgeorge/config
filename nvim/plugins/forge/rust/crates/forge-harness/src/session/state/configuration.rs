use super::*;
use crate::session::ShellCommand;
use crate::session::command::{ConfigurationRejection, SelectionChange, SettingsFields};
use crate::session::provider::ProviderModel;
use forge_provider_api::capability::{CapabilityApplication, CapabilityId};

pub(super) fn delegation_requires_startup(
    capability: &ProviderCapability,
    manifest: Option<&forge_provider_api::CapabilityManifest>,
) -> bool {
    let id = CapabilityId::NativeAgentSuppression;
    manifest.map_or_else(
        || capability.integration.requires_startup(id),
        |view| view.requires_startup(id),
    )
}

/// Select affected execution from the effective candidate, never request labels or provider names.
///
/// The provider's capability manifest declares how each changed capability applies, so this
/// effect follows the adapter's declaration rather than per-field rules. Running children are
/// never changed: they keep the settings they were spawned with.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) enum ConfigurationEffect {
    /// Commit Harness-owned policy without a native call or collection.
    Local,
    /// Drain host tool callbacks and resume the root on its existing native binding.
    WriteScope,
    /// Reconcile the native binding using the provider's declared timing.
    Native(CapabilityApplication),
}

/// Remember the portable selections sampled for the existing binding.
#[derive(PartialEq)]
pub(super) struct ResourceSelection {
    native_agents: bool,
    skill: std::collections::BTreeMap<String, bool>,
    mcp: std::collections::BTreeMap<String, bool>,
}

impl From<&crate::settings::PortableSettings> for ResourceSelection {
    fn from(settings: &crate::settings::PortableSettings) -> Self {
        Self {
            native_agents: settings.subagent_tools.unwrap_or(true),
            skill: settings.skill.clone(),
            mcp: settings.mcp.clone(),
        }
    }
}

impl ResourceSelection {
    fn changes(
        &self,
        provider: &str,
        desired: &crate::settings::PortableSettings,
        fields: &[String],
    ) -> Vec<CapabilityId> {
        let mut changed = crate::settings::mcp_changes(
            provider,
            &self.mcp,
            &desired.mcp,
            fields.iter().any(|field| field == "mcp_definition"),
        );
        if self.native_agents != desired.subagent_tools.unwrap_or(true) {
            changed.push(CapabilityId::NativeAgentSuppression);
        }
        if self.skill != desired.skill || fields.iter().any(|field| field == "skill_definition") {
            changed.push(CapabilityId::SkillMutation);
        }
        changed
    }
}

/// Resolve a retained configuration intent without launching work or replacing a live child.
pub(crate) enum PendingConfigurationRetry {
    /// Discard an intent whose newest desired revision is already confirmed applied.
    Obsolete,
    /// Rebuild a fresh owned command from the exact raw patch or newest desired revision.
    Ready(Box<crate::session::command::SessionConfigurationPatch>),
}

/// Retain the exact permission authority selected before a short host commit.
pub(crate) struct PermissionConfiguration {
    session_id: String,
    provider: String,
    provider_session_id: Option<String>,
    expected_access: crate::session::AccessPolicy,
    expected_approval: crate::session::ApprovalMode,
    expected_task: Option<crate::session::tasks::Task>,
    selected_access: Option<crate::session::AccessPolicy>,
    selected_approval: crate::session::ApprovalMode,
    operation_id: Option<String>,
}

/// Execution policy committed before a permission change, kept to describe that change on resume.
#[derive(Clone, Debug)]
pub(crate) struct PolicyBaseline {
    access: String,
    approval: crate::session::ApprovalMode,
}

impl PolicyBaseline {
    /// Tell the resumed model exactly which policy changed so it re-plans interrupted operations.
    pub(crate) fn resume_notice(
        &self,
        current_access: &str,
        current_approval: crate::session::ApprovalMode,
    ) -> String {
        format!(
            "The user changed filesystem access from {} to {} and approval mode from {} to {}. \
             Continue the interrupted work under the updated policy. Saved approval rules still apply. \
             Preserve completed work. Before retrying an interrupted operation, inspect its recorded \
             outcome and any affected files.",
            self.access,
            current_access,
            self.approval.label(),
            current_approval.label()
        )
    }
}

/// Return a committed permission change's presentation and session snapshot to its caller.
pub(crate) struct CommittedPermission {
    pub(crate) delivery: PendingProviderDelivery,
    pub(crate) value: BrokerSnapshot,
}

/// Return owned presentation and any continuation prompt to the service driver.
pub(crate) struct PermissionConfigurationResult {
    pub(crate) delivery: PendingProviderDelivery,
    pub(crate) resume: Option<String>,
}

/// Capture provider catalog work without retaining the broker across I/O.
pub(crate) struct ConfigurationCatalogJob {
    deadline: Option<tokio::time::Instant>,
    provider: Arc<Provider>,
    request: ProviderSessionSettings,
    authority: Box<ConfigurationAuthority>,
}

pub(crate) struct ConfigurationCatalogResult {
    authority: Box<ConfigurationAuthority>,
    models: Vec<crate::session::provider::ProviderModel>,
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
    fn of(session: &crate::session::HarnessSession) -> Self {
        Self {
            model: session.model.clone(),
            effort: session.effort.clone(),
            context_window: session.context_window.clone(),
            service_tier: session.service_tier,
        }
    }
}

/// Capture the inherited-tuning catalog query without retaining the broker across discovery.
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

/// Own a provider settings reconciliation independently of the broker lock.
pub(crate) struct ConfigurationReconcileJob {
    deadline: Option<tokio::time::Instant>,
    provider: Arc<Provider>,
    request: ProviderRequest,
    selection: crate::settings::PortableSettings,
    authority: Box<ConfigurationAuthority>,
    completed: Option<Arc<std::sync::atomic::AtomicBool>>,
    registry: Arc<crate::session::provider::session_execution::ThreadRegistry>,
    owner: crate::session::provider::ThreadOwner,
    controller: Arc<crate::session::tasks::SessionTaskController>,
}

pub(crate) struct ConfigurationReconcileResult {
    authority: Box<ConfigurationAuthority>,
    completed: Option<Arc<std::sync::atomic::AtomicBool>>,
    uncertainty: Option<ConfigurationWriteGuard>,
    receipt: crate::session::provider::ConfigureReceipt,
}

/// Fence an owner if an in-flight provider settings write loses its completion.
struct ConfigurationWriteGuard {
    registry: Arc<crate::session::provider::session_execution::ThreadRegistry>,
    owner: crate::session::provider::ThreadOwner,
    controller: Arc<crate::session::tasks::SessionTaskController>,
    armed: bool,
}

impl Drop for ConfigurationWriteGuard {
    fn drop(&mut self) {
        if !self.armed {
            return;
        }
        self.controller.mark_configuration_uncertain();
        let registry = Arc::clone(&self.registry);
        let owner = self.owner.clone();
        if let Err(error) = self.registry.retain_cleanup(
            crate::session::provider::session_execution::CleanupWorkKind::OwnerFence,
            async move {
                registry.fence(&owner).await.map_err(
                    crate::session::provider::session_execution::CleanupWorkFailure::Provider,
                )
            },
        ) {
            self.registry.record_cleanup_failure(error);
        }
    }
}

pub(super) struct ConfigurationAuthority {
    _model_guard: tokio::sync::watch::Receiver<()>,
    session: crate::session::HarnessSession,
    pub(super) task: Option<crate::session::tasks::Task>,
    provider: Arc<Provider>,
    /// The settings revision a `settings_revision` application command must still apply.
    ///
    /// Ordinary patches carry explicit fields that commit merges at the current revision, so
    /// another editor's settings change must not invalidate them while the provider works.
    settings_revision: Option<u64>,
}

/// The validated host configuration held across provider reconciliation.
pub(crate) struct ConfigurationCandidate {
    authority: Box<ConfigurationAuthority>,
    params: SettingsFields,
    configured: Box<crate::session::HarnessSession>,
    access: Option<crate::session::AccessPolicy>,
    change: ConfigurationChange,
    question_model: Option<crate::settings::AskModel>,
    pub(crate) effect: ConfigurationEffect,
    update_model_preference: bool,
    defaults: Option<crate::settings::PortableSettings>,
    resources_changed: bool,
    reconciled: Arc<std::sync::atomic::AtomicBool>,
    uncertainty: Option<ConfigurationWriteGuard>,
    receipt: Option<crate::session::provider::ConfigureReceipt>,
    /// The enclosing command's deadline, until which a busy settings or history write retries.
    commit_deadline: Option<std::time::Instant>,
}

/// Capture the edit target before expanding inherited values into runtime settings.
#[derive(Clone, Copy, PartialEq)]
enum ConfigurationChange {
    Session,
    Defaults,
    ApplyRevision,
}

impl ConfigurationChange {
    fn resolve(fields: &SettingsFields) -> Result<Self> {
        if fields.settings_revision.is_some() {
            return Ok(Self::ApplyRevision);
        }
        if fields.session_policy {
            return Ok(Self::Session);
        }
        let session = fields.auto_compaction.is_some()
            || fields.sandbox_override.is_some()
            || fields.access.is_some()
            || fields.show_transcript_guides.is_some()
            || fields.show_exchange_timestamps.is_some()
            || fields.show_sticky_prompt.is_some()
            || fields.auto_scroll_timeline.is_some();
        if !session {
            return Ok(Self::Defaults);
        }
        crate::error::ensure!(
            fields.shell.is_none()
                && fields.check_timing.is_none()
                && fields.automatic_checks.is_none()
                && fields.plan_compact.is_none()
                && fields.status_thoughts.is_none()
                && fields.show_token_usage.is_none()
                && fields.show_context_growth.is_none()
                && matches!(fields.ask_model, SelectionChange::Keep),
            "Choose session_policy or send defaults separately from session edits"
        );
        Ok(Self::Session)
    }

    fn scope(self) -> crate::settings::SettingScope {
        use crate::settings::SettingScope;
        match self {
            Self::Session | Self::ApplyRevision => SettingScope::Session,
            Self::Defaults => SettingScope::Global,
        }
    }
}

pub(crate) struct ConfigurationPreparation {
    change: ConfigurationChange,
    changed_resources: Vec<CapabilityId>,
    authority: Box<ConfigurationAuthority>,
    params: SettingsFields,
    defaults: Option<crate::settings::PortableSettings>,
}

impl ConfigurationCandidate {
    fn portable_patch(&self) -> Option<crate::settings::PortableSettings> {
        use crate::settings::PortableSettings;
        if self.change == ConfigurationChange::ApplyRevision {
            return None;
        }
        let fields = &self.params;
        let mut patch = PortableSettings {
            shell: fields.shell,
            check_timing: fields.check_timing,
            automatic_checks: fields.automatic_checks,
            auto_compaction: fields.auto_compaction.clone(),
            plan_compact: fields.plan_compact.map(|_| self.configured.plan_compact),
            status_thoughts: fields.status_thoughts,
            show_token_usage: fields.show_token_usage,
            show_context_growth: fields.show_context_growth,
            show_transcript_guides: fields.show_transcript_guides,
            show_exchange_timestamps: fields.show_exchange_timestamps,
            show_sticky_prompt: fields.show_sticky_prompt,
            auto_scroll_timeline: fields.auto_scroll_timeline,
            ..Default::default()
        };
        // Scopes live in the session record. Persisting the full policy would pin inherited directories.
        patch.sandbox_override = self
            .access
            .as_ref()
            .map(|access| access.sandbox)
            .filter(|value| *value != self.authority.session.access.sandbox);
        if let Some(selection) = fields.sandbox_override {
            patch.sandbox_override = selection.value;
            patch.clear_sandbox_override = selection.value.is_none();
        }
        (patch != PortableSettings::default()).then_some(patch)
    }

    /// Retry storage contention during commit until the enclosing command's deadline.
    pub(crate) fn retry_commit_until(&mut self, deadline: std::time::Instant) {
        self.commit_deadline = Some(deadline);
    }

    /// Report whether this candidate applies a resource selection that needs fresh launch notices.
    pub(crate) fn has_resource_selection(&self) -> bool {
        self.resources_changed
    }

    /// Preserve observations committed after preparation while applying only configuration fields.
    fn rebase(&mut self, current: &crate::session::HarnessSession) {
        let mut rebased = current.clone();
        let selected = self.configured.as_ref();
        rebased.model = selected.model.clone();
        rebased.model_label = selected.model_label.clone();
        rebased.resolved_model = if selected.model == self.authority.session.model {
            current.resolved_model.clone()
        } else {
            selected.resolved_model.clone()
        };
        rebased.effort = selected.effort.clone();
        rebased.context_window = selected.context_window.clone();
        if rebased.model != current.model
            || rebased.resolved_model != current.resolved_model
            || rebased.context_window != current.context_window
        {
            rebased.context_usage = None;
        }
        rebased.service_tier = selected.service_tier;
        rebased.access = selected.access.clone();
        rebased.approval_mode = selected.approval_mode;
        rebased.auto_compaction = selected.auto_compaction.clone();
        rebased.plan_executor = selected.plan_executor.clone();
        rebased.plan_compact = selected.plan_compact;
        rebased.shell = selected.shell;
        rebased.approval_timeout = selected.approval_timeout;
        rebased.tool_timeout = selected.tool_timeout;
        *self.configured = rebased;
    }
}

/// Choose the strictest timing among the settings that actually changed.
fn configuration_effect(
    previous: &HarnessSession,
    selected: &HarnessSession,
    mut changed: Vec<CapabilityId>,
    manifest: &forge_provider_api::CapabilityManifest,
) -> ConfigurationEffect {
    model_changes(previous, selected, &mut changed);
    access_changes(&previous.access, &selected.access, &mut changed);
    if !changed.is_empty() {
        return ConfigurationEffect::Native(manifest.plan_configuration(&changed));
    }
    if previous.access.write_access != selected.access.write_access {
        return ConfigurationEffect::WriteScope;
    }
    ConfigurationEffect::Local
}

fn model_changes(
    previous: &HarnessSession,
    selected: &HarnessSession,
    changed: &mut Vec<CapabilityId>,
) {
    use crate::session::provider::ServiceTier;
    if selected.model != previous.model
        || selected.resolved_model != previous.resolved_model
        || selected.context_window != previous.context_window
    {
        changed.push(CapabilityId::ModelSelection);
    }
    if selected.effort != previous.effort {
        changed.push(CapabilityId::EffortSelection);
    }
    if selected.service_tier != previous.service_tier {
        for tier in [previous.service_tier, selected.service_tier] {
            match tier {
                ServiceTier::Fast => changed.push(CapabilityId::FastMode),
                ServiceTier::Ultrafast => changed.push(CapabilityId::UltrafastMode),
                ServiceTier::Standard => {}
            }
        }
    }
}

fn access_changes(
    before: &crate::session::AccessPolicy,
    after: &crate::session::AccessPolicy,
    changed: &mut Vec<CapabilityId>,
) {
    if before.isolation_mode != after.isolation_mode {
        changed.push(CapabilityId::IsolationMode);
    }
    if before.sandbox != after.sandbox {
        changed.push(CapabilityId::OsSandbox);
    }
    if before.read_access != after.read_access
        || before.readable_directory != after.readable_directory
        || before.writable_directory != after.writable_directory
    {
        changed.push(CapabilityId::FilesystemAccess);
    }
}

pub(crate) struct ConfigurationMcpNotices {
    pub(crate) deliveries: Vec<PendingProviderDelivery>,
    authority: Box<ConfigurationAuthority>,
    notices: std::collections::HashMap<String, String>,
}

impl ConfigurationCatalogJob {
    /// Restrict discovery to its enclosing configuration command's original deadline.
    pub(crate) fn restrict_deadline(&mut self, deadline: tokio::time::Instant) {
        self.deadline = Some(
            self.deadline
                .map_or(deadline, |current| current.min(deadline)),
        );
    }

    pub(crate) async fn run(self) -> Result<ConfigurationCatalogResult> {
        let context = self.provider.query_context(&self.request).await?;
        let models = self
            .provider
            .model_list_before(context, self.deadline)
            .await?;
        Ok(ConfigurationCatalogResult {
            authority: self.authority,
            models,
        })
    }
}

impl ConfigurationReconcileJob {
    /// Recognize authoritative native rejection without treating independent cleanup uncertainty as unchanged.
    pub(crate) fn unchanged_failure(error: &crate::session::provider::ProviderError) -> bool {
        use crate::session::provider::ProviderError;
        match error {
            ProviderError::Failure { failure, .. } => {
                failure.operation() == forge_provider_api::ProviderOperation::ThreadConfigure
                    && failure.disposition() == forge_provider_api::FailureDisposition::Unchanged
            }
            ProviderError::Combined { primary, secondary } => {
                Self::unchanged_failure(primary) && secondary.iter().all(Self::unchanged_failure)
            }
            ProviderError::PreparationFailed(cause)
            | ProviderError::WithSource { error: cause, .. } => Self::unchanged_failure(cause),
            ProviderError::Unsupported(_) => true,
            ProviderError::Contract(_)
            | ProviderError::Cleanup(_)
            | ProviderError::Execution(_)
            | ProviderError::RuntimeVersion(_)
            | ProviderError::RuntimeLaunch { .. }
            | ProviderError::PreparationCleanup { .. }
            | ProviderError::NotConsumed
            | ProviderError::MutationUnconfirmed
            | ProviderError::Cancelled
            | ProviderError::Interrupted
            | ProviderError::Retryable(_)
            | ProviderError::Delivery(_) => false,
        }
    }

    /// Restrict native mutation to the original command budget before its worker starts.
    pub(crate) fn restrict_deadline(&mut self, deadline: tokio::time::Instant) {
        self.deadline = Some(
            self.deadline
                .map_or(deadline, |current| current.min(deadline)),
        );
    }

    pub(crate) async fn run(self) -> Result<ConfigurationReconcileResult> {
        let lane = self.controller.configuration_lane().lock_owned().await;
        self.controller.ensure_configuration_certain()?;
        let mut guard = ConfigurationWriteGuard {
            registry: self.registry,
            owner: self.owner,
            controller: self.controller,
            armed: true,
        };
        // The spawned worker retains the transport lane even if its caller is
        // cancelled, so generation recovery cannot race a late provider write.
        let receipt = Arc::new(std::sync::Mutex::new(None));
        let retained_receipt = receipt.clone();
        let worker = guard.registry.retain_cleanup(
            crate::session::provider::session_execution::CleanupWorkKind::ConfigurationWrite,
            async move {
                let _lane = lane;
                let configured = self
                    .provider
                    .thread_configure(self.request, &self.selection, self.deadline)
                    .await;
                // A completed native rejection is a result, not failed task collection.
                // Keep it outside the cleanup ledger so it cannot poison later commands.
                *retained_receipt.lock().map_err(|_| {
                    crate::session::provider::session_execution::CleanupWorkFailure::Provider(
                        crate::session::provider::ProviderError::MutationUnconfirmed,
                    )
                })? = Some(configured);
                Ok(())
            },
        )?;
        worker
            .await
            .map_err(|error| {
                crate::error::HarnessError::from(error)
                    .context(crate::session::provider::ProviderError::MutationUnconfirmed)
            })?
            .map_err(|error| {
                crate::error::HarnessError::from(error)
                    .context(crate::session::provider::ProviderError::MutationUnconfirmed)
            })?;
        guard.registry.collect_cleanup().await.map_err(|error| {
            crate::error::HarnessError::from(error)
                .context(crate::session::provider::ProviderError::MutationUnconfirmed)
        })?;
        let receipt = receipt
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("configuration receipt lock poisoned"))?
            .take()
            .context("configuration worker did not retain its binding receipt")?;
        let receipt = match receipt {
            Ok(receipt) => receipt,
            Err(error) => {
                if Self::unchanged_failure(&error) {
                    guard.armed = false;
                }
                return Err(error.into());
            }
        };
        Ok(ConfigurationReconcileResult {
            authority: self.authority,
            completed: self.completed,
            uncertainty: Some(guard),
            receipt,
        })
    }
}

/// Preserve the owner-selected paused exchange and its postprocessing during continuation.
pub(crate) enum SelectedContinuation {
    NoWork,
    Staged {
        interaction: Box<execution::admission::StagedInteraction>,
        clarification: Option<execution::admission::ClarificationContext>,
        planning: Option<execution::admission::PlanningContext>,
    },
}

impl ConfigurationPreparation {
    pub(crate) fn needs_catalog(&self) -> bool {
        let fields = &self.params;
        fields.plan_executor_model.is_some()
            || fields.model.is_some()
            || fields.effort.is_some()
            || matches!(fields.context_window, SelectionChange::Set(_))
            || matches!(&fields.ask_model,SelectionChange::Set(selection) if selection.to_legacy().model.is_some())
            || fields.plan_executor_effort.is_some()
            || fields.plan_executor_enabled == Some(true)
            || fields
                .service_tier
                .is_some_and(|tier| tier != crate::session::provider::ServiceTier::Standard)
    }
}

impl HarnessBroker {
    /// Validate and commit explicit Background model controls before creating its input exchange.
    pub(crate) async fn configure_background_model(
        &mut self,
        config: &crate::generation::TextGenerationConfig,
    ) -> Result<crate::settings::ValidatedModelSelection> {
        crate::error::ensure!(
            self.session.background,
            "Background request requires a Background session"
        );
        let context = self
            .provider
            .query_context(&self.provider_session_settings()?)
            .await?;
        let catalog = self.provider.model_list(context).await?;
        let selection = crate::settings::ValidatedModelSelection::background(
            config,
            &self.capability,
            &catalog,
        )?;
        let mut selected = self.session.clone();
        selection.apply(&mut selected);
        self.store.save_owned_session(&selected, &self.client_id)?;
        self.session = selected;
        self.observer
            .record_context_usage(&self.session.id, self.session.context_usage.as_ref())?;
        self.context_usage_fresh &= self.session.context_usage.is_some();
        Ok(selection)
    }

    /// Capture the catalog query that validates inherited tuning, so discovery runs without the
    /// broker: a provider whose model list answers late must not hold the session's open.
    pub(crate) fn inherited_model_catalog(&self) -> Result<Option<InheritedModelCatalog>> {
        if self.new_session_model_verified {
            return Ok(None);
        }
        self.prepare_model_catalog().map(Some)
    }

    /// Capture a model catalog read for foreground admission or startup.
    pub(super) fn prepare_model_catalog(&self) -> Result<InheritedModelCatalog> {
        Ok(InheritedModelCatalog {
            provider: Arc::clone(&self.provider),
            request: self.provider_session_settings()?,
            inherited: InheritedModelSettings::of(&self.session),
        })
    }

    /// Let an in-flight edit finish before correcting its model. Recheck under the
    /// broker lock because another edit can start while the catalog task wakes.
    pub(crate) async fn apply_startup_catalog(
        broker: &tokio::sync::Mutex<Self>,
        catalog: ModelCatalogResult,
    ) -> Result<Option<SessionEvent>> {
        loop {
            let readers = {
                let mut broker = broker.lock().await;
                if broker.configuration_readers.is_closed() {
                    return broker.apply_inherited_model_settings(
                        &catalog.inherited,
                        catalog.models.as_deref(),
                    );
                }
                broker.configuration_readers.clone()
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
            || InheritedModelSettings::of(&self.session) != *inherited
        {
            return Ok(None);
        }
        let Some(models) = models else {
            self.new_session_model_verified = true;
            return Ok(None);
        };
        let model = ProviderModel::resolve_model(models, &self.session.model)
            .or_else(|| ProviderModel::default_model(models))
            .context("provider offers no concrete model")?;
        let mut selected = self.session.clone();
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
        if selected.model == self.session.model
            && selected.model_label == self.session.model_label
            && selected.effort == self.session.effort
            && selected.context_window == self.session.context_window
            && selected.service_tier == self.session.service_tier
        {
            self.new_session_model_verified = true;
            return Ok(None);
        }
        if selected.context_window != self.session.context_window {
            selected.context_usage = None;
        }
        // Correct a remembered choice only if it still matches the model we tried to open.
        if !selected.background
            && selected.purpose == crate::session::SessionPurpose::Conversation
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
        self.store.save_owned_session(&selected, &self.client_id)?;
        self.new_session_model_verified = true;
        self.session = selected;
        self.observer
            .record_context_usage(&self.session.id, self.session.context_usage.as_ref())?;
        self.configuration_event(self.observer.publish_resident(self)?)
            .map(Some)
    }

    /// Encode the committed snapshot through the same contract as owner configuration.
    pub(super) fn configuration_event(&self, snapshot: BrokerSnapshot) -> Result<SessionEvent> {
        let update = SessionUpdate::Configuration {
            snapshot: Box::new(snapshot),
            operation_id: None,
            catalog: Box::new(self.provider_session_settings()?),
        };
        Ok(publication::encode_session_event(
            &self.session.id,
            &update,
        )?)
    }

    /// Complete a durable configuration before replacing a fenced provider generation.
    pub(crate) fn recover_pending_configuration(&mut self) -> Result<bool> {
        let controller = self.task_controller.clone();
        controller.with_task_snapshot(|_| {
            if !self.store.recover_configuration_intent(&self.session.id)? {
                return Ok(false);
            }
            self.session = self
                .store
                .load_session(&self.session.id)?
                .context("recovered configuration session is missing")?;
            self.observer.record_context_usage(&self.session.id, None)?;
            self.context_usage_fresh = false;
            self.context_growth.invalidate();
            self.permission_coordinator
                .configure_timeout(&self.session.id, self.session.approval_timeout)?;
            let snapshot = crate::settings::SettingsStore::read_only(&self.data_root)?.get(
                &self.session.workspace,
                &self.session.id,
                &self.session.provider,
            )?;
            self.lsp
                .set_enabled(&self.session.id, snapshot.desired.lsp_tools.unwrap_or(true));
            self.observer.status_thoughts.store(
                snapshot.desired.status_thoughts.unwrap_or(true),
                Ordering::Relaxed,
            );
            Ok(true)
        })
    }
    /// Revalidate a retained configuration intent against the current applied revision.
    pub(crate) fn pending_configuration_retry(
        &self,
        captured: &crate::session::command::SessionConfigurationPatch,
    ) -> Result<PendingConfigurationRetry> {
        if captured.application_revision().is_none() {
            return Ok(PendingConfigurationRetry::Ready(Box::new(captured.clone())));
        }
        let store = crate::settings::SettingsStore::read_only(&self.data_root)?;
        let snapshot = store.get(
            &self.session.workspace,
            &self.session.id,
            &self.session.provider,
        )?;
        if store.application(&self.session.id)?.applied_revision == Some(snapshot.revision) {
            return Ok(PendingConfigurationRetry::Obsolete);
        }
        Ok(PendingConfigurationRetry::Ready(Box::new(
            crate::session::command::SessionConfigurationPatch::application(snapshot.revision),
        )))
    }

    /// Confirm only the settings revision that this operation actually applied.
    pub(crate) fn confirm_configuration_application(
        &mut self,
        operation: &str,
        revision: u64,
        immutable_resources: Option<&crate::settings::SessionResources>,
    ) -> Result<()> {
        let settings = crate::settings::SettingsStore::open(&self.data_root)?;
        let snapshot = settings.get(
            &self.session.workspace,
            &self.session.id,
            &self.session.provider,
        )?;
        crate::error::ensure!(
            snapshot.revision == revision,
            "settings changed before application confirmation"
        );
        let mut effective = snapshot.desired;
        if delegation_requires_startup(&self.capability, self.latest_manifest.as_ref()) {
            effective.subagent_tools = Some(self.resource_selection.native_agents);
        }
        if let Some(resources) = immutable_resources {
            effective.skill = resources
                .skill
                .iter()
                .filter_map(|entry| Some((entry.resource_id.clone()?, entry.enabled)))
                .collect();
            effective.mcp = resources
                .mcp
                .iter()
                .filter_map(|entry| Some((entry.resource_id.clone()?, entry.enabled)))
                .collect();
            let key = |name: &str| format!("native:{}:{name}", self.session.provider);
            effective.skill.extend(
                resources
                    .native_skills
                    .iter()
                    .map(|(name, enabled)| (key(name), *enabled)),
            );
            effective.mcp.extend(
                resources
                    .native_servers
                    .iter()
                    .map(|(name, enabled)| (key(name), *enabled)),
            );
        }
        effective.access = Some(self.session.access.clone());
        effective.shell = Some(self.session.shell);
        effective.plan_compact = Some(self.session.plan_compact);
        effective.approval_timeout = Some(self.session.approval_timeout);
        effective.tool_timeout = Some(self.session.tool_timeout);
        settings.confirm_application(&self.session.id, operation, revision, effective)
    }

    /// Present a resource selection warning on the root binding.
    pub(super) fn resource_warning(&self, message: String) -> SessionUpdate {
        SessionUpdate::Diagnostic {
            diagnostic: super::publication::DiagnosticView {
                kind: forge_provider_api::ProviderFailureKind::Unknown,
                message: forge_provider_api::SanitizedMessage::new(message)
                    .expect("host diagnostic is nonempty"),
                severity: super::publication::DiagnosticSeverity::Warning,
                scope: crate::session::provider::EventScope::Binding {
                    thread_id: forge_provider_api::ThreadId::from(
                        crate::session::provider::ThreadOwner::root(&self.session.id),
                    ),
                },
                native_scope: forge_provider_api::WarningScope::Provider,
            },
        }
    }

    /// Stage diagnostics for unavailable MCP resources in their original order.
    pub(crate) fn prepare_configuration_mcp_notices(
        &mut self,
        resources: &crate::settings::SessionResources,
    ) -> Result<ConfigurationMcpNotices> {
        let mut deliveries = Vec::new();
        for (id, message) in &resources.launch_notice {
            if self.mcp_notice.get(id) == Some(message) {
                continue;
            }
            deliveries.push(self.prepare_provider_delivery(AppliedProviderEvent::Update(
                self.resource_warning(message.clone()),
            ))?);
        }
        Ok(ConfigurationMcpNotices {
            deliveries,
            authority: self.capture_configuration_authority()?,
            notices: resources.launch_notice.clone(),
        })
    }

    pub(crate) fn commit_configuration_mcp_notices(
        &mut self,
        notices: ConfigurationMcpNotices,
    ) -> Result<()> {
        self.validate_configuration_authority(&notices.authority)?;
        self.mcp_notice = notices.notices;
        Ok(())
    }

    /// Resolve an inherited permission before classifying its effect on native execution.
    fn resolve_sandbox_override(&self, params: &mut SettingsFields) -> Result<()> {
        let Some(selection) = params.sandbox_override else {
            return Ok(());
        };
        crate::error::ensure!(
            params.settings_revision.is_none(),
            "permission overrides require a session edit"
        );
        crate::error::ensure!(
            self.capability.supports_sandbox(),
            "Sandbox unavailable for this provider"
        );
        let enabled = match selection.value {
            Some(value) => value,
            None => {
                crate::settings::SettingsStore::read_only(&self.data_root)?
                    .through_scope(
                        &self.session.workspace,
                        crate::settings::SettingScope::Workspace,
                        &self.session.provider,
                    )?
                    .desired
                    .initial_permissions()
                    .access
                    .sandbox
            }
        };
        params
            .access
            .get_or_insert_with(|| self.session.access.clone())
            .sandbox = enabled;
        Ok(())
    }

    pub(crate) fn prepare_configuration(
        &self,
        mut params: SettingsFields,
    ) -> Result<Box<ConfigurationPreparation>> {
        crate::error::ensure!(
            self.store
                .pending_configuration_intent(&self.session.id)?
                .is_none(),
            "session configuration requires durable recovery"
        );
        let change = ConfigurationChange::resolve(&params)?;
        if let Some(access) = &params.access {
            let current = &self.session.access;
            crate::error::ensure!(
                access.readable_directory == current.readable_directory
                    && access.writable_directory == current.writable_directory
                    && access.isolation_mode == current.isolation_mode,
                "change extra directories and isolation mode through /config"
            );
        }
        self.resolve_sandbox_override(&mut params)?;
        let desired = self.configuration_defaults(&mut params)?;
        let changed_resources = desired.as_ref().map_or_else(Vec::new, |settings| {
            self.resource_selection.changes(
                &self.session.provider,
                settings,
                params.setting_fields.as_deref().unwrap_or_default(),
            )
        });
        let mut authority = self.capture_configuration_authority()?;
        authority.settings_revision = params.settings_revision;
        Ok(Box::new(ConfigurationPreparation {
            change,
            changed_resources,
            authority,
            params,
            defaults: desired,
        }))
    }

    fn configuration_defaults(
        &self,
        params: &mut SettingsFields,
    ) -> Result<Option<crate::settings::PortableSettings>> {
        let Some(revision) = params.settings_revision else {
            return Ok(None);
        };
        let settings = crate::settings::SettingsStore::read_only(&self.data_root)?.get(
            &self.session.workspace,
            &self.session.id,
            &self.session.provider,
        )?;
        crate::error::ensure!(
            revision == settings.revision,
            ConfigurationRejection::SettingsChanged
        );
        let mut desired = settings.desired;
        if delegation_requires_startup(&self.capability, self.latest_manifest.as_ref()) {
            desired.subagent_tools = Some(self.resource_selection.native_agents);
        }
        params.apply_defaults(&desired, self.capability.native_compact);
        params.access = Some(
            self.capability
                .resolve_access(desired.session_access(&self.session)),
        );
        Ok(Some(desired))
    }

    pub(crate) fn build_configuration_candidate(
        &self,
        preparation: Box<ConfigurationPreparation>,
        models: &[crate::session::provider::ProviderModel],
    ) -> Result<Box<ConfigurationCandidate>> {
        self.validate_configuration_authority(&preparation.authority)?;
        let ConfigurationPreparation {
            change,
            changed_resources,
            authority,
            params,
            defaults,
        } = *preparation;
        let mut configured = Box::new(self.session.clone());
        if let Some(policy) = params.auto_compaction.clone() {
            policy
                .validate(configured.context_usage.as_ref())
                .context(ConfigurationRejection::CompactionPolicyInvalid)?;
            crate::error::ensure!(
                !policy.enabled || self.capability.native_compact,
                ConfigurationRejection::CompactionUnavailable
            );
            configured.auto_compaction = policy;
        }
        configured.approval_timeout = self
            .permission_coordinator
            .approval_timeout(&self.session.id)?;
        let access = params
            .access
            .clone()
            .map(crate::session::AccessPolicy::validate)
            .transpose()
            .context(ConfigurationRejection::AccessPolicyInvalid)?;
        if let Some(shell) = params.shell {
            configured.shell = shell;
            configured
                .shell
                .executable()
                .context(ConfigurationRejection::ShellUnavailable)?;
        }
        if let Some(mode) = params.approval_mode {
            configured.approval_mode = mode;
        }
        if let Some(settings) = &defaults {
            configured.approval_timeout =
                settings.approval_timeout.unwrap_or_default().validate()?;
            configured.tool_timeout = settings.tool_timeout.unwrap_or_default().require_expiry()?;
        }
        let resources_changed = !changed_resources.is_empty();
        let requested_service_tier = params.service_tier;
        if let Some(tier) = requested_service_tier {
            tier.validate(&self.capability)
                .context(ConfigurationRejection::ServiceTierUnavailable)?;
        }
        let requested_model = params.model.as_ref().map(|model| model.0.as_str());
        let requested_effort = params.effort.as_ref().map(|effort| effort.0.as_str());
        let requested_context_window = match &params.context_window {
            SelectionChange::Set(window) => Some(window.0.as_str()),
            SelectionChange::Clear | SelectionChange::Keep => None,
        };
        let context_changed = !matches!(params.context_window, SelectionChange::Keep);
        crate::error::ensure!(
            !requested_model.is_some_and(|model| model != self.session.model)
                || self.capability.model_selection,
            ConfigurationRejection::ModelUnavailable,
        );
        crate::error::ensure!(
            !requested_effort
                .is_some_and(|effort| effort != "default" && effort != self.session.effort)
                || self.capability.effort_selection,
            ConfigurationRejection::EffortUnavailable,
        );
        let mut plan_executor = self.session.plan_executor.clone();
        let mut plan_compact = self.session.plan_compact;
        if let Some(enabled) = params.plan_compact {
            if enabled {
                crate::error::ensure!(
                    self.capability.native_compact,
                    ConfigurationRejection::CompactionUnavailable
                );
            }
            plan_compact = enabled;
        }
        if let Some(enabled) = params.plan_executor_enabled {
            if enabled {
                crate::error::ensure!(
                    self.capability.model_selection,
                    ConfigurationRejection::PlanExecutorUnavailable
                );
                if plan_executor.model.is_none() {
                    plan_executor.model = Some(self.session.model.clone());
                    plan_executor.effort = Some(self.session.effort.clone());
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
        let mut selected_tier = requested_service_tier.unwrap_or(self.session.service_tier);
        let validate_tier = selected_tier != crate::session::provider::ServiceTier::Standard
            && (requested_service_tier.is_some() || requested_model.is_some());
        if requested_model.is_some()
            || validate_tier
            || requested_effort.is_some()
            || requested_context_window.is_some()
        {
            let selected_model = requested_model.unwrap_or(&self.session.model);
            let model = ProviderModel::resolve_model(models, selected_model)
                .context(ConfigurationRejection::ModelUnavailable)?;
            if model.id != configured.model {
                configured.select_model(model.id.clone(), model.label.clone());
                if requested_effort.is_none() {
                    let preference = self
                        .store
                        .load_preference(&self.session.workspace, &self.session.provider)?;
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
                    selected_tier = crate::session::provider::ServiceTier::Standard;
                    configured.service_tier = selected_tier;
                }
            }
            if validate_tier {
                selected_tier
                    .validate_model(model)
                    .context(ConfigurationRejection::ServiceTierUnavailable)?;
            }
            if let Some(effort) = requested_effort {
                crate::error::ensure!(
                    effort == "default"
                        || model.reasoning.iter().any(|candidate| candidate == effort),
                    ConfigurationRejection::EffortUnavailable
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
                    ConfigurationRejection::ContextWindowUnavailable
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
        configured.plan_executor = plan_executor;
        configured.plan_compact = plan_compact;
        let mut question_model = match &params.ask_model {
            SelectionChange::Keep => None,
            SelectionChange::Clear => Some(crate::settings::AskModel::default()),
            SelectionChange::Set(selection) => Some(selection.to_legacy()),
        };
        if let Some(selection) = &mut question_model {
            if selection.model.is_some() {
                crate::error::ensure!(
                    self.capability.model_selection,
                    ConfigurationRejection::ModelUnavailable
                );
            }
            let resolved = selection
                .resolve(&configured, models)
                .map_err(|error| match error {
                    crate::settings::AskModelError::ModelRequired
                    | crate::settings::AskModelError::ModelUnavailable => {
                        ConfigurationRejection::ModelUnavailable
                    }
                    crate::settings::AskModelError::EffortUnavailable => {
                        ConfigurationRejection::EffortUnavailable
                    }
                    crate::settings::AskModelError::ServiceTier(_) => {
                        ConfigurationRejection::ServiceTierUnavailable
                    }
                })?;
            if selection.model.is_some() {
                *selection = resolved;
            }
        }
        // The candidate persists the requested policy as the saved preference, while the session
        // runs with the subset this provider can enforce, so an unsupported sandbox stays selected.
        // Isolation modes come only from the provider's advertised list, so an unknown mode is a
        // malformed request rather than a preference and still rejects before commit.
        if let Some(access) = &access {
            self.capability
                .validate_access(&crate::session::AccessPolicy {
                    sandbox: false,
                    ..access.clone()
                })
                .context(ConfigurationRejection::AccessPolicyInvalid)?;
            configured.access = self.capability.resolve_access(access.clone());
        }
        let update_model_preference = requested_model.is_some()
            || requested_effort.is_some()
            || context_changed
            || params.service_tier.is_some();
        let reconciled = Arc::new(std::sync::atomic::AtomicBool::new(!resources_changed));
        let baseline;
        let manifest = match &self.latest_manifest {
            Some(manifest) => manifest,
            None => {
                baseline = forge_provider_api::CapabilityManifest::from_descriptor(
                    self.provider.descriptor().clone(),
                );
                &baseline
            }
        };
        let effect =
            configuration_effect(&authority.session, &configured, changed_resources, manifest);
        crate::error::ensure!(
            !matches!(
                effect,
                ConfigurationEffect::Native(CapabilityApplication::Unsupported)
            ),
            "Provider does not support this configuration change"
        );
        crate::error::ensure!(
            !matches!(
                effect,
                ConfigurationEffect::Native(CapabilityApplication::RestartHost)
            ),
            "This change requires restarting the host"
        );
        Ok(Box::new(ConfigurationCandidate {
            effect,
            update_model_preference,
            authority,
            params,
            configured,
            access,
            change,
            question_model,
            defaults,
            resources_changed,
            reconciled,
            uncertainty: None,
            receipt: None,
            commit_deadline: None,
        }))
    }

    pub(crate) fn prepare_candidate_reconcile(
        &self,
        candidate: &ConfigurationCandidate,
    ) -> Result<Option<ConfigurationReconcileJob>> {
        self.validate_configuration_authority(&candidate.authority)?;
        if matches!(
            candidate.effect,
            ConfigurationEffect::Local | ConfigurationEffect::WriteScope
        ) {
            return Ok(None);
        }
        self.validate_native_configuration_authority(&candidate.authority)?;
        let configured = &candidate.configured;
        let selection = match &candidate.defaults {
            Some(selection) => selection.clone(),
            None => {
                crate::settings::SettingsStore::open(&self.data_root)?
                    .get(&configured.workspace, &configured.id, &configured.provider)?
                    .desired
            }
        };
        let request = ProviderRequest {
            dispatch: Default::default(),
            execution_owner: None,
            harness_session_id: configured.id.clone(),
            workspace: configured.workspace.clone(),
            input: ProviderInput::from_user_text(""),
            mode: if configured.background {
                PromptMode::Background
            } else {
                PromptMode::Chat
            },
            model: configured.model.clone(),
            effort: configured.effort.clone(),
            context_window: configured.context_window.clone(),
            service_tier: configured.service_tier,
            access: configured.access.clone(),
            approval_mode: configured.approval_mode,
            provider_session_id: configured
                .provider_session_id
                .clone()
                .map(TryInto::try_into)
                .transpose()?,
            submission: None,
            pending_inputs: Default::default(),
            pending_message_ids: Vec::new(),
            control_context: None,
        };
        let mut job = self.prepare_configuration_reconcile(request, selection)?;
        job.completed = Some(Arc::clone(&candidate.reconciled));
        Ok(Some(job))
    }

    pub(crate) fn commit_configuration_candidate(
        &mut self,
        mut candidate: Box<ConfigurationCandidate>,
    ) -> Result<HarnessSession> {
        crate::error::ensure!(
            candidate.reconciled.load(Ordering::Acquire),
            "configuration provider reconciliation has not completed"
        );
        if let Err(error) = self.validate_configuration_authority(&candidate.authority) {
            if candidate.uncertainty.is_some() {
                return Err(
                    error.context(crate::session::provider::ProviderError::MutationUnconfirmed)
                );
            }
            return Err(error);
        }
        if candidate.uncertainty.is_some() {
            self.validate_reconciled_configuration_authority(
                &candidate.authority,
                candidate
                    .receipt
                    .as_ref()
                    .context("configuration has no binding receipt")?,
            )?;
        }
        if candidate.params.auto_compaction.is_some() {
            candidate
                .configured
                .auto_compaction
                .validate(self.session.context_usage.as_ref())?;
        }
        candidate.rebase(&self.session);
        if let Some(crate::session::provider::ConfigureReceipt::Applied(receipt)) =
            &candidate.receipt
        {
            candidate.configured.provider_session_id =
                receipt.after_history().map(|id| id.as_str().to_owned());
        }
        let identity_receipt = candidate
            .receipt
            .as_ref()
            .and_then(|receipt| match receipt {
                crate::session::provider::ConfigureReceipt::Applied(receipt) => {
                    Some(receipt.clone())
                }
                crate::session::provider::ConfigureReceipt::Deferred => None,
            });
        let refresh_check_policy = candidate.params.automatic_checks.is_some()
            || candidate.authority.settings_revision.is_some();
        let resource_selection = candidate
            .defaults
            .as_ref()
            .filter(|_| candidate.resources_changed)
            .map(ResourceSelection::from);
        let mut uncertainty = candidate.uncertainty.take();
        let commit_deadline = candidate.commit_deadline;
        let previous_approval = candidate.authority.session.approval_mode;
        let expected_task = candidate.authority.task.clone();
        let controller = self.task_controller.clone();
        let expected_revision = candidate.authority.settings_revision;
        let workspace = candidate.configured.workspace.clone();
        let session_id = candidate.configured.id.clone();
        let provider_id = candidate.configured.provider.clone();
        let scope = candidate.change.scope();
        let portable = candidate.portable_patch();
        // Remember deliberate main model choices independently of configuration edits.
        let remember_model =
            candidate.params.settings_revision.is_none() && candidate.update_model_preference;
        let provider_setting = if candidate.params.settings_revision.is_none() {
            candidate
                .question_model
                .clone()
                .map(crate::settings::ProviderPreferences::question)
        } else {
            None
        };
        let mut settings = crate::settings::SettingsStore::open(&self.data_root)?;
        let intent_revision = match expected_revision {
            Some(revision) => revision,
            None => {
                settings
                    .get(&workspace, &session_id, &provider_id)?
                    .revision
            }
        };
        let target = crate::settings::SettingTarget {
            scope,
            workspace: &workspace,
            session: &session_id,
        };
        let intent = crate::history::configuration::ConfigurationIntent {
            id: format!("configuration:{}", uuid::Uuid::new_v4()),
            session: session_id.clone(),
            workspace: workspace.clone(),
            provider: provider_id.clone(),
            revision: intent_revision,
            scope,
            portable,
            provider_setting: provider_setting.clone(),
        };
        let committed = controller.with_task_snapshot(|current| {
            crate::error::ensure!(
                execution::failure::same_retraction_task(current.as_ref(), expected_task.as_ref()),
                "configuration task authority changed before commit"
            );
            settings.commit_configuration(
                expected_revision,
                target,
                intent.portable.as_ref(),
                provider_setting
                    .as_ref()
                    .map(|value| (provider_id.as_str(), value)),
                Some(crate::settings::IntentCommit {
                    intent: &intent,
                    retry_until: commit_deadline,
                }),
                || {
                    let ConfigurationCandidate {
                        configured,
                        defaults,
                        params:
                            SettingsFields {
                                status_thoughts, ..
                            },
                        ..
                    } = *candidate;
                    // Prepare and persist the configured session before it replaces the owned one, so a
                    // failure in any step leaves memory equal to the last durable session.
                    let mut session = *configured;
                    let persisted = (|| -> Result<()> {
                        self.permission_coordinator
                            .configure_timeout(&session.id, session.approval_timeout)?;
                        session.approval_timeout =
                            self.permission_coordinator.approval_timeout(&session.id)?;
                        session.acquire_lease(&self.client_id)?;
                        session.updated_at_ms = self.clock.now_ms();
                        let preference = if remember_model && !session.background {
                            let prior_preference = self
                                .store
                                .load_preference(&session.workspace, &session.provider)?;
                            Some(preference_for_session(&session, prior_preference))
                        } else {
                            None
                        };
                        crate::history::database::retry_while_busy(commit_deadline, || {
                            self.store.commit_configuration_intent(
                                &session,
                                &self.client_id,
                                preference.as_ref(),
                                &intent,
                            )
                        })
                    })();
                    if let Err(error) = persisted {
                        self.permission_coordinator
                            .configure_timeout(&self.session.id, self.session.approval_timeout)?;
                        return Err(error);
                    }
                    self.session = session;
                    self.observer.record_context_usage(
                        &self.session.id,
                        self.session.context_usage.as_ref(),
                    )?;
                    self.session.name = self
                        .store
                        .load_session(&self.session.id)?
                        .context("owned session is missing")?
                        .name;
                    if self.session.approval_mode != previous_approval {
                        self.permission_coordinator.apply_approval_mode(
                            &crate::session::provider::ThreadOwner::root(&self.session.id),
                            self.session.approval_mode,
                        )?;
                    }
                    if let Some(settings) = defaults {
                        self.observer
                            .subagent_tools
                            .store(settings.subagent_tools.unwrap_or(true), Ordering::Relaxed);
                        self.lsp
                            .set_enabled(&self.session.id, settings.lsp_tools.unwrap_or(true));
                    }
                    if let Some(enabled) = status_thoughts {
                        self.observer
                            .status_thoughts
                            .store(enabled, Ordering::Relaxed);
                    }
                    self.session_view()
                },
            )
        });
        let value = match committed {
            Ok(value) => value,
            Err(error) => {
                if self
                    .store
                    .pending_configuration_intent(&session_id)?
                    .is_some()
                {
                    self.task_controller.mark_configuration_uncertain();
                    let registry = self.provider_runtime.execution.clone();
                    let owner = crate::session::provider::ThreadOwner::root(&session_id);
                    if let Err(cleanup) = self.provider_runtime.execution.retain_cleanup(
                        crate::session::provider::session_execution::CleanupWorkKind::OwnerFence,
                        async move {
                            registry.fence(&owner).await.map_err(
                                crate::session::provider::session_execution::CleanupWorkFailure::Provider,
                            )
                        },
                    ) {
                        self.provider_runtime.execution.record_cleanup_failure(cleanup);
                    }
                    return Err(
                        error.context(crate::session::provider::ProviderError::MutationUnconfirmed)
                    );
                }
                return Err(error);
            }
        };
        if let Err(error) = self.store.clear_configuration_intent(&intent) {
            self.task_controller.mark_configuration_uncertain();
            let registry = self.provider_runtime.execution.clone();
            let owner = crate::session::provider::ThreadOwner::root(&session_id);
            if let Err(cleanup) = self.provider_runtime.execution.retain_cleanup(
                crate::session::provider::session_execution::CleanupWorkKind::OwnerFence,
                async move {
                    registry.fence(&owner).await.map_err(
                        crate::session::provider::session_execution::CleanupWorkFailure::Provider,
                    )
                },
            ) {
                self.provider_runtime
                    .execution
                    .record_cleanup_failure(cleanup);
            }
            return Err(error.context(crate::session::provider::ProviderError::MutationUnconfirmed));
        }
        if refresh_check_policy
            && !settings
                .get(&workspace, &session_id, &provider_id)?
                .desired
                .automatic_checks_enabled()
        {
            self.observer.completion_queue.finish()?;
        }
        if let Some(guard) = uncertainty.as_mut() {
            guard.armed = false;
        }
        if let Some(receipt) = identity_receipt {
            self.configuration_identity = Some(receipt);
        }
        if let Some(selection) = resource_selection {
            self.resource_selection = selection;
        }
        self.permission_coordinator
            .apply_write_scope(&session_id, self.session.access.write_access);
        Ok(value)
    }

    fn validate_configuration_executor(
        &self,
        executor: &mut PlanExecutor,
        model_list: &[crate::session::provider::ProviderModel],
    ) -> Result<()> {
        crate::error::ensure!(
            self.capability.model_selection,
            ConfigurationRejection::PlanExecutorUnavailable
        );
        let model = executor
            .model
            .as_deref()
            .context(ConfigurationRejection::PlanExecutorUnavailable)?;
        let effort = executor
            .effort
            .as_deref()
            .context(ConfigurationRejection::PlanExecutorUnavailable)?;
        let selected = ProviderModel::resolve_model(model_list, model)
            .context(ConfigurationRejection::PlanExecutorUnavailable)?;
        crate::error::ensure!(
            effort == "default"
                || selected
                    .reasoning
                    .iter()
                    .any(|candidate| candidate == effort),
            ConfigurationRejection::PlanExecutorUnavailable
        );
        if effort == "default" {
            executor.effort = Some(selected.default_effort().unwrap_or("default").to_owned());
        }
        executor.model = Some(selected.id.clone());
        Ok(())
    }
}

impl HarnessBroker {
    /// Capture catalog work and the authority that must still own its result.
    pub(crate) fn prepare_configuration_catalog(&self) -> Result<ConfigurationCatalogJob> {
        Ok(ConfigurationCatalogJob {
            deadline: None,
            provider: Arc::clone(&self.provider),
            request: self.provider_session_settings()?,
            authority: self.capture_configuration_authority()?,
        })
    }

    /// Reject a catalog result if its session, provider, task, or selected model changed.
    pub(crate) fn commit_configuration_catalog(
        &self,
        result: ConfigurationCatalogResult,
    ) -> Result<Vec<crate::session::provider::ProviderModel>> {
        self.validate_configuration_authority(&result.authority)?;
        Ok(result.models)
    }

    pub(crate) fn prepare_configuration_reconcile(
        &self,
        request: ProviderRequest,
        selection: crate::settings::PortableSettings,
    ) -> Result<ConfigurationReconcileJob> {
        self.task_controller.ensure_configuration_certain()?;
        Ok(ConfigurationReconcileJob {
            deadline: None,
            provider: Arc::clone(&self.provider),
            request,
            selection,
            authority: self.capture_configuration_authority()?,
            completed: None,
            registry: Arc::clone(&self.provider_runtime.execution),
            owner: crate::session::provider::ThreadOwner::root(&self.session.id),
            controller: Arc::clone(&self.task_controller),
        })
    }

    /// Hold a successful provider write fenced until the corresponding host commit succeeds.
    pub(crate) fn certify_candidate_reconcile(
        &self,
        candidate: &mut ConfigurationCandidate,
        mut result: ConfigurationReconcileResult,
    ) -> Result<()> {
        if let Err(error) =
            self.validate_reconciled_configuration_authority(&result.authority, &result.receipt)
        {
            return Err(error.context(crate::session::provider::ProviderError::MutationUnconfirmed));
        }
        self.validate_reconciled_configuration_authority(&candidate.authority, &result.receipt)
            .map_err(|error| {
                error.context(crate::session::provider::ProviderError::MutationUnconfirmed)
            })?;
        crate::error::ensure!(
            result.uncertainty.is_some(),
            "configuration reconciliation has no write guard"
        );
        let completed = result
            .completed
            .take()
            .context("configuration reconciliation has no candidate receipt")?;
        crate::error::ensure!(
            Arc::ptr_eq(&completed, &candidate.reconciled),
            "configuration reconciliation belongs to another candidate"
        );
        completed.store(true, Ordering::Release);
        candidate.uncertainty = result.uncertainty.take();
        candidate.receipt = Some(result.receipt);
        Ok(())
    }

    pub(super) fn capture_configuration_authority(&self) -> Result<Box<ConfigurationAuthority>> {
        Ok(Box::new(ConfigurationAuthority {
            _model_guard: self.configuration_readers.subscribe(),
            session: self.session.clone(),
            task: self.task_controller.current()?,
            provider: Arc::clone(&self.provider),
            settings_revision: None,
        }))
    }

    pub(super) fn validate_configuration_authority(
        &self,
        authority: &ConfigurationAuthority,
    ) -> Result<()> {
        let expected = &authority.session;
        let current = &self.session;
        crate::error::ensure!(
            current.id == expected.id
                && Arc::ptr_eq(&self.provider, &authority.provider)
                && current.workspace == expected.workspace
                && current.provider == expected.provider
                && current.model == expected.model
                && current.effort == expected.effort
                && current.context_window == expected.context_window
                && current.service_tier == expected.service_tier
                && current.access == expected.access
                && current.approval_mode == expected.approval_mode
                && current.plan_executor == expected.plan_executor
                && current.plan_compact == expected.plan_compact
                && current.auto_compaction == expected.auto_compaction
                && current.shell == expected.shell
                && current.approval_timeout == expected.approval_timeout
                && current.tool_timeout == expected.tool_timeout
                && execution::failure::same_retraction_task(
                    self.task_controller.current()?.as_ref(),
                    authority.task.as_ref()
                ),
            "configuration authority changed during provider work"
        );
        if let Some(expected) = authority.settings_revision {
            let revision = crate::settings::SettingsStore::read_only(&self.data_root)?
                .get(&current.workspace, &current.id, &current.provider)?
                .revision;
            crate::error::ensure!(
                revision == expected,
                ConfigurationRejection::SettingsChanged
            );
        }
        Ok(())
    }

    /// Require the captured native conversation as well as host authority for provider writes and collection.
    fn validate_native_configuration_authority(
        &self,
        authority: &ConfigurationAuthority,
    ) -> Result<()> {
        self.validate_configuration_authority(authority)?;
        crate::error::ensure!(
            self.session.provider_session_id == authority.session.provider_session_id,
            "native configuration binding changed during provider work"
        );
        Ok(())
    }

    /// Admit an ordered history change only through this exact live binding's configuration receipt.
    fn validate_reconciled_configuration_authority(
        &self,
        authority: &ConfigurationAuthority,
        receipt: &crate::session::provider::ConfigureReceipt,
    ) -> Result<()> {
        self.validate_configuration_authority(authority)?;
        let crate::session::provider::ConfigureReceipt::Applied(receipt) = receipt else {
            return self.validate_native_configuration_authority(authority);
        };
        receipt.validate(&crate::session::provider::ThreadOwner::root(
            &self.session.id,
        ))?;
        let before = receipt.before_history().map(|id| id.as_str());
        let after = receipt.after_history().map(|id| id.as_str());
        let captured = authority.session.provider_session_id.as_deref();
        let current = self.session.provider_session_id.as_deref();
        crate::error::ensure!(
            captured.is_none() || captured == before,
            "configuration receipt belongs to another native history"
        );
        crate::error::ensure!(
            current == captured || current == after || captured.is_none() && current == before,
            "native history changed outside the configured binding receipt"
        );
        Ok(())
    }

    /// Persist only the latest consumed identity while a configured binding's weak proof remains live.
    pub(super) fn retain_session_identity(
        &mut self,
        owner: &crate::session::provider::ThreadOwner,
        identity: &forge_provider_api::ProviderSessionId,
    ) -> Result<()> {
        crate::error::ensure!(
            owner == &crate::session::provider::ThreadOwner::root(&self.session.id),
            "session identity crosses root ownership"
        );
        if let Some(receipt) = &self.configuration_identity {
            match receipt.observed_history(owner) {
                Ok(current) if current.as_ref() != Some(identity) => return Ok(()),
                Ok(_) => {}
                Err(_) => self.configuration_identity = None,
            }
        }
        if self.is_provisional() {
            self.session.provider_session_id = Some(identity.as_str().to_owned());
            return Ok(());
        }
        let previous = self.session.provider_session_id.as_deref();
        if previous == Some(identity.as_str()) {
            return Ok(());
        }
        let now_ms = self.clock.now_ms();
        if previous.is_some() {
            // A provisional identity can change only until the first native turn establishes it.
            let mut updated = self.session.clone();
            updated.provider_session_id = Some(identity.as_str().to_owned());
            updated.updated_at_ms = now_ms;
            self.store.save_owned_session(&updated, &self.client_id)?;
        } else {
            self.store.bind_initial_native_session(
                &self.session.id,
                &self.client_id,
                identity,
                now_ms,
            )?;
        }
        self.session.provider_session_id = Some(identity.as_str().to_owned());
        self.session.updated_at_ms = now_ms;
        Ok(())
    }
    /// Capture a permission change without mutating provider or session state.
    pub(crate) fn prepare_permission_configuration(
        &self,
        change: crate::session::tasks::PermissionChange,
        selection: Option<crate::session::tasks::PermissionSelection>,
        operation_id: Option<String>,
    ) -> Result<PermissionConfiguration> {
        crate::error::ensure!(
            self.store
                .pending_configuration_intent(&self.session.id)?
                .is_none(),
            "session configuration requires durable recovery"
        );
        let mut access = self.session.access.clone();
        let mut approval = self.session.approval_mode;
        if let Some(selection) = selection {
            access.sandbox = selection.sandbox;
            access.read_access = selection.read_access;
            access.write_access = selection.write_access;
            approval = selection.approval_mode;
        } else {
            change.apply(
                &mut access,
                &mut approval,
                self.providers
                    .resolve(&self.providers.select(&self.session.provider)?)?
                    .capability
                    .supports_sandbox(),
            );
        }
        let selected_access = if matches!(
            change,
            crate::session::tasks::PermissionChange::SetApproval { .. }
        ) {
            None
        } else {
            let access = access.validate()?;
            if selection.is_some() {
                self.capability
                    .validate_access(&access)
                    .context(ConfigurationRejection::AccessPolicyInvalid)?;
                Some(access)
            } else {
                Some(self.capability.resolve_access(access))
            }
        };
        Ok(PermissionConfiguration {
            session_id: self.session.id.clone(),
            provider: self.session.provider.clone(),
            provider_session_id: self.session.provider_session_id.clone(),
            expected_access: self.session.access.clone(),
            expected_approval: self.session.approval_mode,
            expected_task: self.task_controller.current()?,
            selected_access,
            selected_approval: approval,
            operation_id: operation_id.or_else(|| self.active_operation_id.clone()),
        })
    }

    /// Capture the committed execution policy before a permission change replaces it.
    pub(crate) fn owner_policy_baseline(&self) -> PolicyBaseline {
        PolicyBaseline {
            access: self.session.access.abbreviation().to_owned(),
            approval: self.session.approval_mode,
        }
    }

    /// Persist check editing before the next invocation captures its tools.
    pub(crate) fn set_check_editing(&self, enabled: bool) -> Result<()> {
        let mut settings = crate::settings::SettingsStore::open(&self.data_root)?;
        settings.patch(
            crate::settings::SettingTarget {
                scope: crate::settings::SettingScope::Session,
                workspace: &self.session.workspace,
                session: &self.session.id,
            },
            &crate::settings::PortableSettings {
                check_editing: Some(enabled),
                ..Default::default()
            },
        )?;
        self.observer
            .check_editing
            .store(enabled, Ordering::Release);
        Ok(())
    }

    /// Resolve caller policy intent inside the owner before choosing affected execution.
    pub(crate) fn owner_permission_patch(
        &self,
        change: crate::session::tasks::PermissionChange,
    ) -> Result<crate::session::command::SessionConfigurationPatch> {
        let captured = self.prepare_permission_configuration(change, None, None)?;
        Ok(
            crate::session::command::SessionConfigurationPatch::execution_policy(
                captured.selected_access,
                captured.selected_approval,
            ),
        )
    }

    /// Commit the captured permission change under the still-current task authority.
    pub(crate) fn commit_permission_configuration(
        &mut self,
        captured: PermissionConfiguration,
    ) -> Result<CommittedPermission> {
        let controller = self.task_controller.clone();
        controller.with_task_snapshot(|current| {
            crate::error::ensure!(
                execution::failure::same_retraction_task(
                    current.as_ref(),
                    captured.expected_task.as_ref()
                ) && self.session.id == captured.session_id
                    && self.session.provider == captured.provider
                    && self.session.provider_session_id == captured.provider_session_id
                    && self.session.access == captured.expected_access
                    && self.session.approval_mode == captured.expected_approval,
                "permission authority changed before configuration commit"
            );
            let previous = self.session.clone();
            let mut configured = previous.clone();
            configured.approval_mode = captured.selected_approval;
            configured.approval_timeout = self
                .permission_coordinator
                .approval_timeout(&configured.id)?;
            if let Some(access) = &captured.selected_access {
                configured.access = access.clone();
            }
            self.session = configured;
            self.permission_coordinator
                .configure_timeout(&self.session.id, self.session.approval_timeout)?;
            if let Err(error) = self.save_session() {
                self.permission_coordinator
                    .configure_timeout(&previous.id, previous.approval_timeout)?;
                self.session = previous;
                return Err(error);
            }
            if self.session.approval_mode != previous.approval_mode {
                self.permission_coordinator.apply_approval_mode(
                    &crate::session::provider::ThreadOwner::root(&self.session.id),
                    self.session.approval_mode,
                )?;
            }
            if let Some(access) = &captured.selected_access
                && access.sandbox != previous.access.sandbox
            {
                let mut settings = crate::settings::SettingsStore::open(&self.data_root)?;
                let portable = crate::settings::PortableSettings {
                    sandbox_override: Some(access.sandbox),
                    ..Default::default()
                };
                settings.patch(
                    crate::settings::SettingTarget {
                        scope: crate::settings::SettingScope::Session,
                        workspace: &self.session.workspace,
                        session: &self.session.id,
                    },
                    &portable,
                )?;
            }
            if captured.selected_access.is_some() {
                self.permission_coordinator
                    .apply_write_scope(&self.session.id, self.session.access.write_access);
            }
            let update = SessionUpdate::Configuration {
                snapshot: Box::new(self.snapshot()?),
                operation_id: captured.operation_id,
                catalog: Box::new(self.provider_session_settings()?),
            };
            let delivery = self.prepare_provider_delivery(AppliedProviderEvent::Update(update))?;
            let value = self.snapshot()?;
            Ok(CommittedPermission { delivery, value })
        })
    }

    /// Stage the existing paused exchange without polling provider work under the broker.
    pub(crate) fn prepare_selected_continuation(
        &mut self,
        selected: &crate::session::provider::ExchangeId,
        text: String,
        steering: Option<&[crate::session::command::InputId]>,
    ) -> Result<SelectedContinuation> {
        crate::error::ensure!(
            self.owner_resume_selected(selected)?,
            "selected exchange no longer requires resumption"
        );
        let interaction = self
            .owner_live_exchange(selected.as_str())?
            .context("no Harness interaction is available to resume")?;
        crate::error::ensure!(
            interaction.is_waiting(),
            "the selected Harness exchange is not paused for resumption"
        );
        let pending_plan = if self.active_plan_awaits_input()? {
            Some(self.active_elicitation_plan()?)
        } else {
            None
        };
        let elicitation = pending_plan
            .as_ref()
            .and_then(|plan| plan.elicitation.as_ref())
            .or(interaction.elicitation());
        if let Some(elicitation) = elicitation {
            if !elicitation.clarification_active {
                return Ok(SelectedContinuation::NoWork);
            }
            let clarification = interaction
                .node_list
                .iter()
                .rev()
                .find_map(|node| match node {
                    ExchangeNode::ExchangeInput { prompt }
                        if prompt.intent == crate::session::InputIntent::Clarification
                            && prompt.question.as_ref().is_some_and(|target| {
                                target.set_id == elicitation.question_set.id
                            }) =>
                    {
                        Some(prompt)
                    }
                    _ => None,
                })
                .context("interrupted clarification has no recorded question input")?;
            // Both are the user's words: the recorded clarification and the resumed reply.
            let follow_up = format!("{}\n\n{text}", clarification.text);
            let user = forge_provider_api::PromptInput::Text(follow_up.clone());
            let prompt = if pending_plan.is_some() {
                PlanPrompt::clarification(elicitation, user)
            } else {
                PlanPrompt::question_follow_up(elicitation, user)
            };
            let mode = self.task_prompt_mode()?;
            let staged = self.stage_selected_foreground_interaction(
                &follow_up,
                mode,
                None,
                self.with_restart_steering(&interaction, ProviderInput::new(prompt), steering)?,
                Some(selected),
            )?;
            let clarification = Some(match pending_plan {
                Some(plan) => execution::admission::ClarificationContext::Plan { plan_id: plan.id },
                None => execution::admission::ClarificationContext::Interaction,
            });
            return Ok(SelectedContinuation::Staged {
                interaction: Box::new(staged),
                clarification,
                planning: None,
            });
        }
        crate::error::ensure!(
            !interaction.awaiting_input(),
            "the selected Harness exchange is awaiting a user decision"
        );
        let mode = self.task_prompt_mode()?;
        let planning = match self.task_controller.current()? {
            Some(task) => self.planning_context(&task, mode)?,
            None if matches!(mode, PromptMode::Plan | PromptMode::PlanDiscussion) => {
                crate::error::bail!("planning requires an active task")
            }
            None => None,
        };
        let input = self.restarted_turn_input(&interaction, text.clone(), steering)?;
        let staged =
            self.stage_selected_foreground_interaction(&text, mode, None, input, Some(selected))?;
        Ok(SelectedContinuation::Staged {
            interaction: Box::new(staged),
            clarification: None,
            planning,
        })
    }
}

#[cfg(test)]
mod owned_tests {
    use super::*;

    /// Offer the session's model with two reasoning levels, so an effort change reaches the
    /// provider. Toolset toggles are Harness-owned and commit without native reconciliation.
    fn effort_catalog() -> Vec<crate::session::provider::ProviderModel> {
        vec![crate::session::provider::ProviderModel {
            id: "mock-model".into(),
            label: None,
            service_tiers: vec![crate::session::provider::ServiceTier::Standard],
            reasoning: vec!["low".into(), "high".into()],
            default_reasoning: Some("low".into()),
            selected_reasoning: None,
            context_window: Vec::new(),
            default_context_window: None,
            selected_context_window: None,
            vision: false,
            description: None,
            is_default: true,
        }]
    }

    #[tokio::test]
    async fn configuration_keeps_startup_delegation_until_relaunch() -> Result<()> {
        use forge_provider_api::capability::{CapabilityRestriction, FeatureLimitation, Support};
        let workspace = super::super::test::repository();
        let data = tempfile::tempdir()?;
        let mut broker = super::super::test::fixture_broker(workspace.path(), data.path());
        let integration = &mut broker.capability.integration;
        integration.native_delegation = true;
        integration.native_agent_suppression = true;
        integration.limitations.push(FeatureLimitation {
            id: CapabilityId::NativeAgentSuppression,
            support: Support::Limited {
                restrictions: vec![CapabilityRestriction::StartupOnly],
            },
        });
        let mut settings = crate::settings::SettingsStore::open(data.path())?;
        let session = &broker.session;
        let current = settings.get(&session.workspace, &session.id, &session.provider)?;
        let revision = settings.update(
            current.revision,
            crate::settings::SettingScope::Global,
            &session.workspace,
            &session.id,
            &crate::settings::PortableSettings {
                subagent_tools: Some(false),
                ..Default::default()
            },
        )?;
        let prepared = broker.prepare_configuration(SettingsFields {
            settings_revision: Some(revision),
            ..Default::default()
        })?;
        assert!(
            !prepared
                .changed_resources
                .contains(&CapabilityId::NativeAgentSuppression)
        );
        let candidate = broker.build_configuration_candidate(prepared, &[])?;
        broker.commit_configuration_candidate(candidate)?;
        let status = broker.snapshot()?.permission_state.subagent_tools;
        assert!(status.running && !status.saved);
        assert!(status.pending_restart.is_some() && status.disabled_reason.is_some());

        Ok(())
    }

    #[tokio::test]
    async fn startup_model_correction_waits_for_an_unrelated_session_edit() -> Result<()> {
        let workspace = super::super::test::repository();
        let data = tempfile::tempdir()?;
        let mut broker = super::super::test::fixture_broker(workspace.path(), data.path());
        broker.new_session_model_verified = false;
        broker.session.model = "retired".into();
        let catalog = ModelCatalogResult {
            inherited: InheritedModelSettings::of(&broker.session),
            models: Some(effort_catalog()),
        };
        let preparation = broker.prepare_configuration(SettingsFields {
            show_sticky_prompt: Some(false),
            ..Default::default()
        })?;
        let candidate = broker.build_configuration_candidate(preparation, &[])?;
        let broker = tokio::sync::Mutex::new(broker);
        let mut correction = std::pin::pin!(HarnessBroker::apply_startup_catalog(&broker, catalog));
        assert!(futures_util::poll!(correction.as_mut()).is_pending());
        broker
            .lock()
            .await
            .commit_configuration_candidate(candidate)?;
        assert!(correction.await?.is_some());
        assert_eq!(broker.lock().await.session.model, "mock-model");
        Ok(())
    }

    #[tokio::test]
    async fn configuration_collects_only_for_changed_restart_settings() -> Result<()> {
        let workspace = super::super::test::repository();
        let data = tempfile::tempdir()?;
        let broker = super::super::test::fixture_broker(workspace.path(), data.path());
        let mut descriptor = broker.provider.descriptor().clone();
        descriptor.capability.catalog.mcp = true;
        descriptor.capability.catalog.skill = true;
        descriptor.capability.integration.applications = vec![(
            CapabilityId::McpDefinition,
            CapabilityApplication::RestartProcess,
        )];
        let manifest = forge_provider_api::CapabilityManifest::from_descriptor(descriptor);
        let defaults = crate::settings::PortableSettings::default();
        let resources = ResourceSelection::from(&defaults);
        let effect = |fields: &[String]| {
            configuration_effect(
                &broker.session,
                &broker.session,
                resources.changes(&broker.session.provider, &defaults, fields),
                &manifest,
            )
        };
        assert_eq!(effect(&[]), ConfigurationEffect::Local);
        assert_eq!(
            effect(&["skill_definition".into()]),
            ConfigurationEffect::Native(CapabilityApplication::Idle)
        );
        assert_eq!(
            effect(&["skill_definition".into(), "mcp_definition".into()]),
            ConfigurationEffect::Native(CapabilityApplication::RestartProcess)
        );
        Ok(())
    }

    #[test]
    fn mixed_server_edits_plan_native_overrides_and_launches_independently() {
        let defaults = crate::settings::PortableSettings::default();
        let mut desired = defaults.clone();
        let native = "native:sample:orchard".to_owned();
        desired.mcp.insert(native.clone(), false);
        let resources = ResourceSelection::from(&defaults);
        assert_eq!(
            resources.changes("sample", &desired, &[]),
            [CapabilityId::McpMutation]
        );
        let selected = ResourceSelection::from(&desired);
        desired.mcp.insert("greenhouse".to_owned(), true);
        assert_eq!(
            selected.changes("sample", &desired, &[]),
            [CapabilityId::McpDefinition]
        );
        let mixed = [CapabilityId::McpMutation, CapabilityId::McpDefinition];
        assert_eq!(resources.changes("sample", &desired, &[]), mixed);
        assert_eq!(selected.changes("sample", &defaults, &[]), mixed);
    }

    /// Persist ordered identity before inbox delivery.
    #[tokio::test]
    async fn configuration_identity_receipt_preserves_ordered_history() -> Result<()> {
        let workspace = super::super::test::repository();
        let data = tempfile::tempdir()?;
        let mut broker = super::super::test::fixture_broker(workspace.path(), data.path());
        let owner = crate::session::provider::ThreadOwner::root(&broker.session.id);
        let descriptor = forge_test::provider::catalog()
            .descriptor(&forge_test::provider::catalog().nonselectable_id().unwrap())
            .unwrap();
        let native = crate::session::provider::test_support::EventFixtureProvider::new(
            descriptor,
            |_, _, _, _| async {
                panic!("configuration-only fixture must not dispatch a native prompt")
            },
        );
        native.with_session_configure({
            let native = Arc::downgrade(&native);
            let owner = owner.clone();
            let configured = Arc::new(std::sync::atomic::AtomicUsize::new(0));
            move |_, _| {
                let native = native
                    .upgrade()
                    .expect("configuration keeps its adapter alive");
                let owner = owner.clone();
                let history = format!(
                    "configured-history-{}",
                    configured.fetch_add(1, Ordering::AcqRel)
                );
                async move {
                    native
                        .event_sink(&owner)
                        .await?
                        .send_wait(forge_provider_api::AdapterActivity::Thread {
                            thread_id: owner.thread_id(),
                            event: forge_provider_api::ThreadEvent::IdentityResolved(
                                history.try_into().unwrap(),
                            ),
                        })
                        .await?;
                    Ok(())
                }
            }
        });
        let fixture =
            crate::session::provider::test_support::ProviderTestSession::from_native(native)?;
        broker.set_provider_for_test(fixture.provider_handle());
        let registry = broker.execution_registry();
        let engine = registry.owner(owner.clone()).await?;
        broker
            .provider
            .thread_open(
                broker.provider_request(ProviderInput::from_user_text(""), PromptMode::Chat)?,
            )
            .await?;
        let models = effort_catalog();
        let preparation = broker.prepare_configuration(
            crate::protocol::configuration::ConfigureSession::default()
                .effort("high")?
                .into_patch()?
                .1
                .fields(),
        )?;
        let mut candidate = broker.build_configuration_candidate(preparation, &models)?;
        let result = broker
            .prepare_candidate_reconcile(&candidate)?
            .context("effort change has no native reconciliation")?
            .run()
            .await?;
        assert!(
            broker.session.provider_session_id.is_none(),
            "fixture consumed its inbox before receipt certification"
        );
        broker.certify_candidate_reconcile(&mut candidate, result)?;
        broker.commit_configuration_candidate(candidate)?;
        assert_eq!(
            broker.session.provider_session_id.as_deref(),
            Some("configured-history-0")
        );
        let preparation = broker.prepare_configuration(
            crate::protocol::configuration::ConfigureSession::default()
                .effort("low")?
                .into_patch()?
                .1
                .fields(),
        )?;
        let mut candidate = broker.build_configuration_candidate(preparation, &models)?;
        let result = broker
            .prepare_candidate_reconcile(&candidate)?
            .context("second effort change has no reconciliation")?
            .run()
            .await?;
        broker.certify_candidate_reconcile(&mut candidate, result)?;
        broker.commit_configuration_candidate(candidate)?;
        assert_eq!(
            broker.session.provider_session_id.as_deref(),
            Some("configured-history-1")
        );
        let first_identity: forge_provider_api::ProviderSessionId =
            "configured-history-0".to_owned().try_into()?;
        let second_identity: forge_provider_api::ProviderSessionId =
            "configured-history-1".to_owned().try_into()?;
        let is_identity =
            |observation: &crate::session::provider::session_execution::QueueItem,
             expected: &forge_provider_api::ProviderSessionId| {
                if let crate::session::provider::session_execution::QueueItem::Event(
                    HarnessEvent::Native { event, .. },
                ) = observation
                {
                    matches!(event.as_ref(), ProviderEvent::Thread { event: forge_provider_api::ThreadEvent::IdentityResolved(id), .. } if id == expected)
                } else {
                    false
                }
            };
        let mut retained = Vec::new();
        async {
            loop {
                retained.extend(broker.observer.session_events().drain()?);
                if [&first_identity, &second_identity]
                    .iter()
                    .all(|expected| retained.iter().any(|event| is_identity(event, expected)))
                {
                    break;
                }
                tokio::task::yield_now().await;
            }
            Ok::<_, crate::error::HarnessError>(())
        }
        .await?;
        let prior_identity = retained
            .iter()
            .find(|event| is_identity(event, &first_identity))
            .context("original identity frame missing")?
            .clone();
        let current_identity = retained
            .iter()
            .find(|event| is_identity(event, &second_identity))
            .context("current identity frame missing")?
            .clone();
        broker.observe_session_event(prior_identity)?;
        assert_eq!(
            broker.session.provider_session_id.as_deref(),
            Some("configured-history-1")
        );
        assert_eq!(
            broker
                .store
                .load_session(&broker.session.id)?
                .unwrap()
                .provider_session_id
                .as_deref(),
            Some("configured-history-1")
        );
        broker.drain_session_events()?;
        assert_eq!(
            broker.session.provider_session_id.as_deref(),
            Some("configured-history-1")
        );
        broker.observe_session_event(current_identity)?;
        let (mut exchange, _, _) = broker
            .test_stage_interaction_for_turn("Preserve configured identity", true, 100)
            .await?;
        for identity in [
            None,
            Some("configured-history-0"),
            Some("configured-history-1"),
        ] {
            let completion = crate::session::provider::ProviderCompletion {
                native: forge_provider_api::completion::ProviderCompletion {
                    provider_session_id: identity.map(|id| id.to_owned().try_into().unwrap()),
                    capability: broker.capability.clone(),
                    ..Default::default()
                },
                ..Default::default()
            };
            broker.stage_host_completion(&mut exchange, completion, PromptMode::Chat)?;
            assert_eq!(
                broker.session.provider_session_id.as_deref(),
                Some("configured-history-1"),
                "terminal identity {identity:?} replaced the current configured history"
            );
            assert_eq!(
                broker
                    .store
                    .load_session(&broker.session.id)?
                    .unwrap()
                    .provider_session_id
                    .as_deref(),
                Some("configured-history-1")
            );
        }
        assert_eq!(
            broker.session.provider_session_id.as_deref(),
            Some("configured-history-1")
        );
        assert!(!broker.task_controller.configuration_is_uncertain());
        registry.collect_cleanup().await?;
        engine.close().await?;
        fixture.provider_handle().shutdown().await?;
        Ok(())
    }

    /// A failed settings file write retains the host intent and replays it exactly once.
    #[tokio::test]
    async fn configuration_commit_failure_recovers_after_host_write() -> Result<()> {
        let workspace = super::super::test::repository();
        let data = tempfile::tempdir()?;
        let mut broker = super::super::test::fixture_broker(workspace.path(), data.path());
        let settings = crate::settings::SettingsStore::open(data.path())?;
        let lock = data.path().join("config.toml.lock");
        std::fs::create_dir(&lock)?;
        let preparation = broker.prepare_configuration(SettingsFields {
            approval_mode: Some(crate::session::ApprovalMode::Allow),
            show_context_growth: Some(true),
            ..Default::default()
        })?;
        let candidate = broker.build_configuration_candidate(preparation, &[])?;
        assert!(broker.commit_configuration_candidate(candidate).is_err());
        assert_eq!(
            broker
                .store
                .load_session(&broker.session.id)?
                .unwrap()
                .approval_mode,
            crate::session::ApprovalMode::Allow
        );
        assert!(
            broker
                .store
                .pending_configuration_intent(&broker.session.id)?
                .is_some()
        );
        assert!(broker.task_controller.configuration_is_uncertain());
        assert!(
            broker
                .store
                .save_owned_session(&broker.session, &broker.client_id)
                .is_err()
        );
        std::fs::remove_dir(lock)?;
        assert!(broker.recover_pending_configuration()?);
        let snapshot = settings.get(
            &broker.session.workspace,
            &broker.session.id,
            &broker.session.provider,
        )?;
        assert_eq!(snapshot.desired.show_context_growth, Some(true));
        assert!(
            broker
                .store
                .pending_configuration_intent(&broker.session.id)?
                .is_none()
        );
        assert!(!broker.recover_pending_configuration()?);
        assert_eq!(
            settings
                .get(
                    &broker.session.workspace,
                    &broker.session.id,
                    &broker.session.provider
                )?
                .revision,
            snapshot.revision
        );
        Ok(())
    }
}
