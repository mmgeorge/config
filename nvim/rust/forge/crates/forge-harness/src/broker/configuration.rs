use super::*;
use crate::exchange::command::ConfigurationRejection;
use crate::session::ShellCommand;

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
    /// Configure the idle root binding: stop and replay a running root turn, keep children and
    /// checks, and wait for the root turn to end instead while children are running.
    Settled,
    /// Configure a change that replaces the native process or session: stop the root turn, its
    /// children, and its checks first.
    Restart,
}

/// Remember the portable selections sampled for the existing binding.
#[derive(PartialEq)]
pub(super) struct ResourceSelection {
    skill: std::collections::BTreeMap<String, bool>,
    mcp: std::collections::BTreeMap<String, bool>,
}

impl From<&crate::settings::PortableSettings> for ResourceSelection {
    fn from(settings: &crate::settings::PortableSettings) -> Self {
        Self {
            skill: settings.skill.clone(),
            mcp: settings.mcp.clone(),
        }
    }
}

/// Resolve a retained configuration intent without launching work or replacing a live child.
pub(crate) enum PendingConfigurationRetry {
    /// Discard an intent whose newest desired revision is already confirmed applied.
    Obsolete,
    /// Rebuild a fresh owned command from the exact raw patch or newest desired revision.
    Ready(Box<crate::exchange::command::SessionConfigurationPatch>),
}

/// Retain the exact permission authority selected before a short host commit.
pub(crate) struct PermissionConfiguration {
    session_id: String,
    provider: String,
    provider_session_id: Option<String>,
    expected_access: crate::session::AccessPolicy,
    expected_approval: crate::session::ApprovalMode,
    expected_task: Option<crate::task::Task>,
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
    pub(crate) value: Value,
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
    request: ProviderCatalogRequest,
    authority: Box<ConfigurationAuthority>,
}

pub(crate) struct ConfigurationCatalogResult {
    authority: Box<ConfigurationAuthority>,
    models: Vec<crate::provider::ProviderModel>,
}

/// Identify the tuning a session inherited, so a late catalog corrects only values that no
/// configuration has replaced meanwhile.
#[derive(Clone, Debug, Eq, PartialEq)]
pub(crate) struct InheritedModelSettings {
    model: String,
    effort: String,
    context_window: Option<String>,
    service_tier: crate::provider::ServiceTier,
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
    request: ProviderCatalogRequest,
    inherited: InheritedModelSettings,
}

impl InheritedModelCatalog {
    /// Read the open binding's catalog or discover models for a failed open. Unsupported
    /// discovery yields an empty catalog and leaves the inherited settings as saved.
    pub(crate) async fn run(
        self,
    ) -> Result<(InheritedModelSettings, Vec<crate::provider::ProviderModel>)> {
        let context = self.provider.query_context(&self.request).await?;
        match self.provider.model_list(context).await {
            Ok(models) => Ok((self.inherited, models)),
            Err(crate::provider::ProviderError::Unsupported(_)) => Ok((self.inherited, Vec::new())),
            Err(error) => Err(error.into()),
        }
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
    registry: Arc<crate::provider::session_execution::SessionExecutionRegistry>,
    owner: crate::provider::ThreadOwner,
    controller: Arc<crate::task::SessionTaskController>,
}

pub(crate) struct ConfigurationReconcileResult {
    authority: Box<ConfigurationAuthority>,
    completed: Option<Arc<std::sync::atomic::AtomicBool>>,
    uncertainty: Option<ConfigurationWriteGuard>,
    receipt: crate::provider::ConfigureReceipt,
}

/// Fence an owner if an in-flight provider settings write loses its completion.
struct ConfigurationWriteGuard {
    registry: Arc<crate::provider::session_execution::SessionExecutionRegistry>,
    owner: crate::provider::ThreadOwner,
    controller: Arc<crate::task::SessionTaskController>,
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
            crate::provider::session_execution::CleanupWorkKind::OwnerFence,
            async move {
                registry
                    .fence(&owner)
                    .await
                    .map_err(crate::provider::session_execution::CleanupWorkFailure::Provider)
            },
        ) {
            self.registry.record_cleanup_failure(error);
        }
    }
}

pub(super) struct ConfigurationAuthority {
    session: crate::session::HarnessSession,
    pub(super) task: Option<crate::task::Task>,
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
    params: Value,
    configured: Box<crate::session::HarnessSession>,
    access: Option<crate::session::AccessPolicy>,
    check_timing: Option<crate::checks::CheckTiming>,
    automatic_checks: Option<bool>,
    subagent_tools: Option<bool>,
    subagent_limit: Option<crate::agent::SubagentLimit>,
    lsp_tools: Option<bool>,
    session_tools: Option<bool>,
    status_thoughts: Option<bool>,
    question_model: Option<crate::settings::AskModel>,
    /// The binding's effective capability manifest, which declares how each change applies.
    manifest: forge_provider_api::CapabilityManifest,
    update_model_preference: bool,
    resource_selection: Option<crate::settings::PortableSettings>,
    reconciled: Arc<std::sync::atomic::AtomicBool>,
    uncertainty: Option<ConfigurationWriteGuard>,
    receipt: Option<crate::provider::ConfigureReceipt>,
    /// The enclosing command's deadline, until which a busy settings or history write retries.
    commit_deadline: Option<std::time::Instant>,
}

pub(crate) struct ConfigurationPreparation {
    authority: Box<ConfigurationAuthority>,
    params: Value,
    resource_selection: Option<crate::settings::PortableSettings>,
}

impl ConfigurationCandidate {
    /// Retry storage contention during commit until the enclosing command's deadline.
    pub(crate) fn retry_commit_until(&mut self, deadline: std::time::Instant) {
        self.commit_deadline = Some(deadline);
    }

    /// Report whether this candidate applies a resource selection that needs fresh launch notices.
    pub(crate) fn has_resource_selection(&self) -> bool {
        self.resource_selection.is_some()
    }

    /// Get the provider capabilities whose native configuration this change alters.
    ///
    /// Shell, approval mode, toolsets, timeouts, and check policy are Harness-owned: Harness
    /// enforces them itself, so they touch no provider capability.
    fn changed_capabilities(&self) -> Vec<forge_provider_api::capability::CapabilityId> {
        use forge_provider_api::capability::CapabilityId;
        let previous = &self.authority.session;
        let selected = &self.configured;
        let mut changed = Vec::new();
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
            changed.push(CapabilityId::FastMode);
        }
        if self.resource_selection.is_some() {
            changed.extend([CapabilityId::SkillMutation, CapabilityId::McpMutation]);
        }
        let mut previous_access = previous.access.clone();
        previous_access.write_access = selected.access.write_access;
        if selected.access != previous_access {
            changed.push(CapabilityId::FilesystemAccess);
            if selected.access.sandbox != previous.access.sandbox {
                changed.push(CapabilityId::OsSandbox);
            }
        }
        changed
    }

    /// Get the execution scope affected by this validated effective change.
    ///
    /// The strictest application the binding's manifest declares among the changed capabilities
    /// decides the effect. A capability without a declared application is treated as settled,
    /// because Harness reconciles native configuration only on an idle binding.
    pub(crate) fn effect(&self) -> ConfigurationEffect {
        configuration_effect(
            &self.changed_capabilities(),
            self.configured.access.write_access != self.authority.session.access.write_access,
            &self.manifest,
        )
    }

    /// Preserve observations committed after preparation while applying only configuration fields.
    fn rebase(&mut self, current: &crate::session::HarnessSession) {
        let mut rebased = current.clone();
        let selected = self.configured.as_ref();
        rebased.model = selected.model.clone();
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

/// Select the effect of a change from the provider capabilities it alters.
///
/// A write-scope change alone needs no native call: Harness enforces write scope in its own
/// callbacks, so it drains them and resumes the root.
fn configuration_effect(
    changed: &[forge_provider_api::capability::CapabilityId],
    write_scope_changed: bool,
    manifest: &forge_provider_api::CapabilityManifest,
) -> ConfigurationEffect {
    use forge_provider_api::capability::CapabilityApplication;
    if changed.is_empty() {
        return if write_scope_changed {
            ConfigurationEffect::WriteScope
        } else {
            ConfigurationEffect::Local
        };
    }
    if changed
        .iter()
        .any(|capability| manifest.application(*capability) == Some(CapabilityApplication::Restart))
    {
        ConfigurationEffect::Restart
    } else {
        ConfigurationEffect::Settled
    }
}

#[cfg(test)]
mod effect_tests {
    use super::{ConfigurationEffect, configuration_effect};
    use forge_provider_api::CapabilityManifest;
    use forge_provider_api::capability::{
        CapabilityApplication, CapabilityId, FeatureLimitation, Support,
    };

    fn manifest(restart: &[CapabilityId]) -> CapabilityManifest {
        let mut descriptor = forge_provider_fixtures::catalog()
            .descriptor(
                &forge_provider_fixtures::catalog()
                    .nonselectable_id()
                    .unwrap(),
            )
            .unwrap();
        descriptor.capability.integration.limitations = restart
            .iter()
            .map(|id| FeatureLimitation {
                id: *id,
                support: Support::Supported,
                application: Some(CapabilityApplication::Restart),
            })
            .collect();
        CapabilityManifest::from_descriptor(descriptor)
    }

    #[test]
    fn harness_owned_changes_commit_locally() {
        assert_eq!(
            configuration_effect(&[], false, &manifest(&[])),
            ConfigurationEffect::Local
        );
    }

    #[test]
    fn write_scope_alone_drains_host_callbacks() {
        assert_eq!(
            configuration_effect(&[], true, &manifest(&[])),
            ConfigurationEffect::WriteScope
        );
    }

    #[test]
    fn provider_changes_settle_on_the_existing_process() {
        assert_eq!(
            configuration_effect(
                &[CapabilityId::ModelSelection, CapabilityId::EffortSelection],
                true,
                &manifest(&[]),
            ),
            ConfigurationEffect::Settled
        );
    }

    #[test]
    fn a_declared_restart_wins_over_settled_changes() {
        assert_eq!(
            configuration_effect(
                &[CapabilityId::ModelSelection, CapabilityId::EffortSelection],
                false,
                &manifest(&[CapabilityId::EffortSelection]),
            ),
            ConfigurationEffect::Restart
        );
    }
}

pub(crate) struct ConfigurationCommit {
    pub(crate) value: Value,
    pub(crate) events: Vec<SessionEvent>,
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
    pub(crate) fn unchanged_failure(error: &crate::provider::ProviderError) -> bool {
        use crate::provider::ProviderError;
        match error {
            ProviderError::Failure { failure, .. } => {
                failure.operation() == forge_provider_api::ProviderOperation::ThreadConfigure
                    && failure.disposition() == forge_provider_api::FailureDisposition::Unchanged
            }
            ProviderError::Combined { primary, secondary } => {
                Self::unchanged_failure(primary) && secondary.iter().all(Self::unchanged_failure)
            }
            ProviderError::PreparationFailed(cause) => Self::unchanged_failure(cause),
            ProviderError::Unsupported(_) => true,
            ProviderError::Contract(_)
            | ProviderError::Cleanup(_)
            | ProviderError::Observation(_)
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
            crate::provider::session_execution::CleanupWorkKind::ConfigurationWrite,
            async move {
                let _lane = lane;
                let configured = self
                    .provider
                    .thread_configure(self.request, &self.selection, self.deadline)
                    .await;
                // A completed native rejection is a result, not failed task collection.
                // Keep it outside the cleanup ledger so it cannot poison later commands.
                *retained_receipt.lock().map_err(|_| {
                    crate::provider::session_execution::CleanupWorkFailure::Provider(
                        crate::provider::ProviderError::MutationUnconfirmed,
                    )
                })? = Some(configured);
                Ok(())
            },
        )?;
        worker
            .await
            .map_err(|error| {
                anyhow::Error::new(error)
                    .context(crate::provider::ProviderError::MutationUnconfirmed)
            })?
            .map_err(|error| {
                anyhow::Error::new(error)
                    .context(crate::provider::ProviderError::MutationUnconfirmed)
            })?;
        guard.registry.collect_cleanup().await.map_err(|error| {
            anyhow::Error::new(error).context(crate::provider::ProviderError::MutationUnconfirmed)
        })?;
        let receipt = receipt
            .lock()
            .map_err(|_| anyhow::anyhow!("configuration receipt lock poisoned"))?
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
    pub(crate) fn needs_catalog(&self, broker: &HarnessBroker) -> bool {
        let p = &self.params;
        let selection = p.get("model").and_then(Value::as_str).is_some()
            || p.get("effort").and_then(Value::as_str).is_some()
            || p.get("context_window").and_then(Value::as_str).is_some();
        let tier = p
            .get("service_tier")
            .and_then(|value| {
                serde_json::from_value::<crate::provider::ServiceTier>(value.clone()).ok()
            })
            .unwrap_or(broker.session.service_tier);
        let nonstandard_tier = tier != crate::provider::ServiceTier::Standard;
        p.get("plan_executor_model").is_some()
            || p.get("model").and_then(Value::as_str).is_some()
            || p.pointer("/ask_model/model").is_some()
            || p.get("plan_executor_effort").is_some()
            || p.get("plan_executor_enabled").and_then(Value::as_bool) == Some(true)
            || selection
            || (nonstandard_tier
                && (p.get("service_tier").is_some()
                    || p.get("model").and_then(Value::as_str).is_some()))
    }
}

impl HarnessBroker {
    /// Validate and commit explicit Background model controls before creating its input exchange.
    pub(crate) async fn configure_background_model(
        &mut self,
        config: &crate::generation::TextGenerationConfig,
    ) -> Result<crate::settings::ValidatedModelSelection> {
        anyhow::ensure!(
            self.session.background,
            "Background request requires a Background session"
        );
        let context = self
            .provider
            .query_context(&self.provider_catalog_request()?)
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
        Ok(Some(InheritedModelCatalog {
            provider: Arc::clone(&self.provider),
            request: self.provider_catalog_request()?,
            inherited: InheritedModelSettings::of(&self.session),
        }))
    }

    /// Correct inherited tuning that `models` does not offer, unless a configuration has replaced
    /// the inherited values since the catalog query began. Returns the event that publishes a
    /// correction, or none when the settings stand.
    pub(crate) fn apply_inherited_model_settings(
        &mut self,
        inherited: &InheritedModelSettings,
        models: &[crate::provider::ProviderModel],
    ) -> Result<Option<SessionEvent>> {
        // ACP agents negotiate their model catalog per binding, and an agent without model
        // selection advertises no catalog at all. The binding validates the inherited settings
        // when it opens, so an empty workspace catalog leaves them unchanged.
        if models.is_empty() || InheritedModelSettings::of(&self.session) != *inherited {
            return Ok(None);
        }
        let model = models
            .iter()
            .find(|model| {
                if self.session.model == "default" {
                    model.is_default
                } else {
                    model.id == self.session.model
                }
            })
            .context(ConfigurationRejection::ModelUnavailable)?;
        let mut selected = self.session.clone();
        if selected.effort != "default" && !model.reasoning.contains(&selected.effort) {
            selected.effort = model
                .default_reasoning
                .as_ref()
                .filter(|choice| model.reasoning.contains(choice))
                .cloned()
                .unwrap_or_else(|| "default".into());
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
            selected.service_tier = crate::provider::ServiceTier::Standard;
        }
        if selected.effort == self.session.effort
            && selected.context_window == self.session.context_window
            && selected.service_tier == self.session.service_tier
        {
            return Ok(None);
        }
        if selected.context_window != self.session.context_window {
            selected.context_usage = None;
        }
        self.store.save_owned_session(&selected, &self.client_id)?;
        self.trace.record(
            &selected.id,
            "session.inherited_model_settings_resolved",
            json!({
                "model": selected.model,
                "effort": selected.effort,
                "context_window": selected.context_window,
                "service_tier": selected.service_tier,
            }),
        );
        self.session = selected;
        self.observer
            .record_context_usage(&self.session.id, self.session.context_usage.as_ref())?;
        Ok(Some(self.event(
            "session_configured",
            json!({"session": self.session_view()?,
                "access_abbreviation": self.session.access.abbreviation()}),
        )?))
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
            self.agent_coordinator
                .set_enabled(snapshot.desired.subagent_tools.unwrap_or(false));
            self.agent_coordinator
                .set_subagent_limit(snapshot.desired.subagent_limit.unwrap_or_default());
            self.lsp.set_enabled(
                &self.session.id,
                snapshot.desired.lsp_tools.unwrap_or(false),
            );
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
        captured: &crate::exchange::command::SessionConfigurationPatch,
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
        Ok(PendingConfigurationRetry::Ready(serde_json::from_value(
            json!({"settings_revision":snapshot.revision}),
        )?))
    }

    /// Confirm only the settings revision that this operation actually applied.
    pub(crate) fn confirm_configuration_application(
        &mut self,
        action: &Value,
        immutable_resources: Option<&crate::settings::SessionResources>,
    ) -> Result<()> {
        let Some(revision) = action
            .pointer("/config/settings_revision")
            .and_then(Value::as_u64)
        else {
            return Ok(());
        };
        let Some(operation) = action
            .get("operation_id")
            .and_then(Value::as_str)
            .or_else(|| action.pointer("/_command/id").and_then(Value::as_str))
            .or(self.active_operation_id.as_deref())
        else {
            return Ok(());
        };
        let settings = crate::settings::SettingsStore::open(&self.data_root)?;
        let snapshot = settings.get(
            &self.session.workspace,
            &self.session.id,
            &self.session.provider,
        )?;
        anyhow::ensure!(
            snapshot.revision == revision,
            "settings changed before application confirmation"
        );
        let mut effective = snapshot.desired;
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
        }
        effective.access = Some(self.session.access.clone());
        effective.shell = Some(self.session.shell);
        effective.plan_compact = Some(self.session.plan_compact);
        effective.approval_timeout = Some(self.session.approval_timeout);
        effective.tool_timeout = Some(self.session.tool_timeout);
        settings.confirm_application(&self.session.id, operation, revision, effective)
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
            self.trace.record(
                &self.session.id,
                "mcp.start_skipped",
                json!({"resource_id":id,"reason":message}),
            );
            deliveries.push(
                self.prepare_provider_delivery(AppliedProviderEvent::Update(
                    SessionUpdate::Diagnostic {
                        diagnostic: super::publication::DiagnosticView {
                            kind: forge_provider_api::ProviderFailureKind::Unknown,
                            message: forge_provider_api::SanitizedMessage::new(message.clone())
                                .expect("host diagnostic is nonempty"),
                            severity: super::publication::DiagnosticSeverity::Warning,
                            scope: crate::provider::EventScope::Binding {
                                thread_id: forge_provider_api::ThreadId::from(
                                    crate::provider::ThreadOwner::root(&self.session.id),
                                ),
                            },
                            native_scope: forge_provider_api::WarningScope::Provider,
                        },
                    },
                ))?,
            );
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

    pub(crate) fn prepare_configuration(
        &self,
        mut params: Value,
    ) -> Result<Box<ConfigurationPreparation>> {
        anyhow::ensure!(
            self.store
                .pending_configuration_intent(&self.session.id)?
                .is_none(),
            "session configuration requires durable recovery"
        );
        let mut resource_selection = None;
        if params.get("settings_revision").is_some() {
            let store = crate::settings::SettingsStore::open(&self.data_root)?;
            let settings = store.get(
                &self.session.workspace,
                &self.session.id,
                &self.session.provider,
            )?;
            anyhow::ensure!(
                params["settings_revision"].as_u64() == Some(settings.revision),
                ConfigurationRejection::SettingsChanged
            );
            params["shell"] = serde_json::to_value(settings.desired.shell.unwrap_or_default())?;
            params["plan_compact"] = json!(
                settings.desired.plan_compact.unwrap_or(false) && self.capability.native_compact
            );
            params["approval_timeout"] =
                serde_json::to_value(settings.desired.approval_timeout.unwrap_or_default())?;
            params["tool_timeout"] =
                serde_json::to_value(settings.desired.tool_timeout.unwrap_or_default())?;
            params["subagent_limit"] =
                serde_json::to_value(settings.desired.subagent_limit.unwrap_or_default())?;

            let desired = serde_json::to_value(&settings.desired)?;
            for (key, value) in desired.as_object().context("settings must be an object")? {
                if !value.is_null() && key != "skill" && key != "mcp" && key != "plan_compact" {
                    params[key] = value.clone();
                }
            }
            params["access"] = serde_json::to_value(
                self.capability
                    .resolve_access(settings.desired.access.clone().unwrap_or_default()),
            )?;
            let resource_fields_changed =
                params["setting_fields"].as_array().is_some_and(|fields| {
                    fields.iter().any(|field| {
                        matches!(
                            field.as_str(),
                            Some("skill" | "mcp" | "skill_definition" | "mcp_definition")
                        )
                    })
                });
            if resource_fields_changed
                || self.resource_selection != ResourceSelection::from(&settings.desired)
            {
                resource_selection = Some(settings.desired);
            }
        }
        let mut authority = self.capture_configuration_authority()?;
        authority.settings_revision = params.get("settings_revision").and_then(Value::as_u64);
        Ok(Box::new(ConfigurationPreparation {
            authority,
            params,
            resource_selection,
        }))
    }

    pub(crate) fn build_configuration_candidate(
        &self,
        preparation: Box<ConfigurationPreparation>,
        models: &[crate::provider::ProviderModel],
    ) -> Result<Box<ConfigurationCandidate>> {
        self.validate_configuration_authority(&preparation.authority)?;
        let ConfigurationPreparation {
            authority,
            params,
            resource_selection,
        } = *preparation;
        let mut configured = Box::new(self.session.clone());
        let check_timing = params
            .get("check_timing")
            .map(|value| serde_json::from_value::<crate::checks::CheckTiming>(value.clone()))
            .transpose()?;
        let automatic_checks = params
            .get("automatic_checks")
            .map(|value| serde_json::from_value::<bool>(value.clone()))
            .transpose()?;
        if let Some(value) = params.get("auto_compaction") {
            let policy: crate::session::AutoCompaction = serde_json::from_value(value.clone())?;
            policy
                .validate(configured.context_usage.as_ref())
                .context(ConfigurationRejection::CompactionPolicyInvalid)?;
            anyhow::ensure!(
                !policy.enabled || self.capability.native_compact,
                ConfigurationRejection::CompactionUnavailable
            );
            configured.auto_compaction = policy;
        }
        configured.approval_timeout = self
            .permission_coordinator
            .approval_timeout(&self.session.id)?;
        let access = params
            .get("access")
            .map(|value| serde_json::from_value::<crate::session::AccessPolicy>(value.clone()))
            .transpose()?
            .map(crate::session::AccessPolicy::validate)
            .transpose()
            .context(ConfigurationRejection::AccessPolicyInvalid)?;
        if let Some(value) = params.get("shell") {
            configured.shell = serde_json::from_value(value.clone())?;
            configured
                .shell
                .executable()
                .context(ConfigurationRejection::ShellUnavailable)?;
        }
        if let Some(value) = params.get("approval_mode") {
            configured.approval_mode = serde_json::from_value(value.clone())?;
        }
        if let Some(value) = params.get("approval_timeout") {
            configured.approval_timeout =
                serde_json::from_value::<crate::session::InputTimeout>(value.clone())?
                    .validate()?;
        }
        if let Some(value) = params.get("tool_timeout") {
            configured.tool_timeout =
                serde_json::from_value::<crate::session::InputTimeout>(value.clone())?
                    .require_expiry()?;
        }
        let requested_service_tier = params
            .get("service_tier")
            .map(|value| serde_json::from_value::<crate::provider::ServiceTier>(value.clone()))
            .transpose()?;
        if let Some(tier) = requested_service_tier {
            tier.validate(&self.capability)
                .context(ConfigurationRejection::ServiceTierUnavailable)?;
        }
        let requested_model = params.get("model").and_then(Value::as_str);
        let requested_effort = params.get("effort").and_then(Value::as_str);
        let requested_context_window = params.get("context_window").and_then(Value::as_str);
        anyhow::ensure!(
            !requested_model.is_some_and(|model| model != self.session.model)
                || self.capability.model_selection,
            ConfigurationRejection::ModelUnavailable,
        );
        anyhow::ensure!(
            !requested_effort
                .is_some_and(|effort| effort != "default" && effort != self.session.effort)
                || self.capability.effort_selection,
            ConfigurationRejection::EffortUnavailable,
        );
        let mut plan_executor = self.session.plan_executor.clone();
        let mut plan_compact = self.session.plan_compact;
        if let Some(enabled) = params.get("plan_compact").and_then(Value::as_bool) {
            if enabled {
                anyhow::ensure!(
                    self.capability.native_compact,
                    ConfigurationRejection::CompactionUnavailable
                );
            }
            plan_compact = enabled;
        }
        if let Some(enabled) = params.get("plan_executor_enabled").and_then(Value::as_bool) {
            if enabled {
                anyhow::ensure!(
                    self.capability.model_selection,
                    ConfigurationRejection::PlanExecutorUnavailable
                );
                if plan_executor.model.is_none() {
                    let active_model = self
                        .session
                        .resolved_model
                        .clone()
                        .unwrap_or_else(|| self.session.model.clone());
                    let selected_model = if active_model == "default" {
                        models
                            .iter()
                            .find(|candidate| candidate.is_default)
                            .context(ConfigurationRejection::ModelUnavailable)?
                            .id
                            .clone()
                    } else {
                        active_model
                    };
                    plan_executor.model = Some(selected_model);
                    plan_executor.effort = Some(self.session.effort.clone());
                }
            }
            plan_executor.enabled = enabled;
        }
        if let Some(model) = params.get("plan_executor_model").and_then(Value::as_str) {
            anyhow::ensure!(
                !model.trim().is_empty(),
                "plan executor model cannot be empty"
            );
            plan_executor.model = Some(model.to_owned());
        }
        if let Some(effort) = params.get("plan_executor_effort").and_then(Value::as_str) {
            anyhow::ensure!(
                !effort.trim().is_empty(),
                "plan executor thinking cannot be empty"
            );
            plan_executor.effort = Some(effort.to_owned());
        }
        if params.get("plan_executor_model").is_some()
            || params.get("plan_executor_effort").is_some()
            || params.get("plan_executor_enabled").and_then(Value::as_bool) == Some(true)
        {
            self.validate_configuration_executor(&plan_executor, models)?;
        }
        let mut selected_tier = requested_service_tier.unwrap_or(self.session.service_tier);
        let validate_tier = selected_tier != crate::provider::ServiceTier::Standard
            && (requested_service_tier.is_some() || requested_model.is_some());
        if requested_model.is_some()
            || validate_tier
            || requested_effort.is_some()
            || requested_context_window.is_some()
        {
            let model_list = models;
            let selected_model = requested_model.unwrap_or_else(|| {
                self.session
                    .resolved_model
                    .as_deref()
                    .unwrap_or(&self.session.model)
            });
            let target_model = model_list.iter().find(|candidate| {
                if selected_model == "default" {
                    candidate.is_default
                } else {
                    candidate.id == selected_model
                }
            });
            if let Some(model) = requested_model {
                anyhow::ensure!(
                    target_model
                        .is_some_and(|candidate| model == "default" || candidate.id == model),
                    ConfigurationRejection::ModelUnavailable
                );
            }
            if requested_model.is_some_and(|model| model != self.session.model) {
                let model = target_model.context(ConfigurationRejection::ModelUnavailable)?;
                if requested_effort.is_none() {
                    configured.effort = model
                        .default_reasoning
                        .clone()
                        .unwrap_or_else(|| "default".into());
                }
                if params.get("context_window").is_none() {
                    configured.context_window = model.default_context_window.clone();
                }
                if requested_service_tier.is_none() && selected_tier.validate_model(model).is_err()
                {
                    selected_tier = crate::provider::ServiceTier::Standard;
                    configured.service_tier = selected_tier;
                }
            }
            if validate_tier {
                selected_tier
                    .validate_model(target_model.context(ConfigurationRejection::ModelUnavailable)?)
                    .context(ConfigurationRejection::ServiceTierUnavailable)?;
            }
            if let Some(effort) = requested_effort {
                let model = target_model.context(ConfigurationRejection::ModelUnavailable)?;
                anyhow::ensure!(
                    effort == "default"
                        || model.reasoning.iter().any(|candidate| candidate == effort),
                    ConfigurationRejection::EffortUnavailable
                );
            }
            if let Some(context_window) = requested_context_window {
                let model = target_model.context(ConfigurationRejection::ModelUnavailable)?;
                anyhow::ensure!(
                    model
                        .context_window
                        .iter()
                        .any(|candidate| candidate.id == context_window),
                    ConfigurationRejection::ContextWindowUnavailable
                );
            }
        }
        if let Some(model) = params.get("model").and_then(Value::as_str) {
            anyhow::ensure!(!model.trim().is_empty(), "model cannot be empty");
            if model != configured.model {
                configured.select_model(
                    model.to_owned(),
                    crate::session::catalog_model_label(models, model),
                );
            }
        }
        // An alias such as `opus` can name a newer model than the saved label describes.
        configured.refresh_model_label(models);
        if let Some(effort) = params.get("effort").and_then(Value::as_str) {
            anyhow::ensure!(!effort.trim().is_empty(), "effort cannot be empty");
            configured.effort = effort.to_owned();
        }
        if params.get("context_window").is_some() {
            configured.context_window = params
                .get("context_window")
                .and_then(Value::as_str)
                .map(str::to_owned);
        }
        if let Some(service_tier) = requested_service_tier {
            configured.service_tier = service_tier;
        }
        configured.plan_executor = plan_executor;
        configured.plan_compact = plan_compact;
        let question_model = params
            .get("ask_model")
            .map(|value| {
                let selection: crate::settings::AskModel = if value.is_null() {
                    crate::settings::AskModel::default()
                } else {
                    serde_json::from_value(value.clone())?
                };
                if selection.model.is_some() {
                    anyhow::ensure!(
                        self.capability.model_selection,
                        ConfigurationRejection::ModelUnavailable
                    );
                }
                selection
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
                Ok::<_, anyhow::Error>(selection)
            })
            .transpose()?;
        let subagent_tools = params.get("subagent_tools").and_then(Value::as_bool);
        let subagent_limit = params
            .get("subagent_limit")
            .cloned()
            .map(serde_json::from_value)
            .transpose()?;
        let lsp_tools = params.get("lsp_tools").and_then(Value::as_bool);
        let session_tools = params
            .get("session_tools")
            .map(|value| serde_json::from_value::<bool>(value.clone()))
            .transpose()?;
        let status_thoughts = params
            .get("status_thoughts")
            .map(|value| serde_json::from_value::<bool>(value.clone()))
            .transpose()?;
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
            || params.get("context_window").is_some();
        let reconciled = Arc::new(std::sync::atomic::AtomicBool::new(
            resource_selection.is_none(),
        ));
        Ok(Box::new(ConfigurationCandidate {
            authority,
            params,
            configured,
            access,
            check_timing,
            automatic_checks,
            subagent_tools,
            subagent_limit,
            lsp_tools,
            session_tools,
            status_thoughts,
            question_model,
            manifest: self.latest_manifest.clone().unwrap_or_else(|| {
                forge_provider_api::CapabilityManifest::from_descriptor(
                    self.provider.descriptor().clone(),
                )
            }),
            update_model_preference,
            resource_selection,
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
            candidate.effect(),
            ConfigurationEffect::Local | ConfigurationEffect::WriteScope
        ) {
            return Ok(None);
        }
        self.validate_native_configuration_authority(&candidate.authority)?;
        let configured = &candidate.configured;
        let selection = match &candidate.resource_selection {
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
            recovered_input: Default::default(),
            control_context: None,
            child_agent: None,
        };
        let mut job = self.prepare_configuration_reconcile(request, selection)?;
        job.completed = Some(Arc::clone(&candidate.reconciled));
        Ok(Some(job))
    }

    /// Apply a session's own timeout edit to its settings layer, its record, and its deadlines.
    ///
    /// The edit belongs to this session, so the global defaults that other and new sessions read
    /// stay unchanged, and the in-memory session takes the values at once so that a later
    /// configuration, which starts from this session, cannot restore the earlier ones.
    pub(crate) fn owner_configure_input_timeouts(
        &mut self,
        approval_timeout: Option<crate::session::InputTimeout>,
        tool_timeout: Option<crate::session::InputTimeout>,
    ) -> Result<(crate::session::InputTimeout, crate::session::InputTimeout)> {
        let approval_timeout = approval_timeout
            .map(crate::session::InputTimeout::validate)
            .transpose()?;
        let tool_timeout = tool_timeout
            .map(crate::session::InputTimeout::require_expiry)
            .transpose()?;
        crate::settings::SettingsStore::open(&self.data_root)?.patch(
            crate::settings::SettingTarget {
                scope: crate::settings::SettingScope::Session,
                workspace: &self.session.workspace,
                session: &self.session.id,
            },
            &crate::settings::PortableSettings {
                approval_timeout,
                tool_timeout,
                ..Default::default()
            },
        )?;
        let previous = self.session.clone();
        if let Some(timeout) = approval_timeout {
            self.session.approval_timeout = timeout;
        }
        if let Some(timeout) = tool_timeout {
            self.session.tool_timeout = timeout;
        }
        self.permission_coordinator
            .configure_timeout(&self.session.id, self.session.approval_timeout)?;
        if let Err(error) = self.save_session() {
            self.permission_coordinator
                .configure_timeout(&previous.id, previous.approval_timeout)?;
            self.session = previous;
            return Err(error);
        }
        Ok((self.session.approval_timeout, self.session.tool_timeout))
    }

    pub(crate) fn commit_configuration_candidate(
        &mut self,
        mut candidate: Box<ConfigurationCandidate>,
    ) -> Result<ConfigurationCommit> {
        anyhow::ensure!(
            candidate.reconciled.load(Ordering::Acquire),
            "configuration provider reconciliation has not completed"
        );
        if let Err(error) = self.validate_configuration_authority(&candidate.authority) {
            if candidate.uncertainty.is_some() {
                return Err(error.context(crate::provider::ProviderError::MutationUnconfirmed));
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
        if candidate.params.get("auto_compaction").is_some() {
            candidate
                .configured
                .auto_compaction
                .validate(self.session.context_usage.as_ref())?;
        }
        candidate.rebase(&self.session);
        if let Some(crate::provider::ConfigureReceipt::Applied(receipt)) = &candidate.receipt {
            candidate.configured.provider_session_id =
                receipt.after_history().map(|id| id.as_str().to_owned());
        }
        let identity_receipt = candidate
            .receipt
            .as_ref()
            .and_then(|receipt| match receipt {
                crate::provider::ConfigureReceipt::Applied(receipt) => Some(receipt.clone()),
                crate::provider::ConfigureReceipt::Deferred => None,
            });
        let refresh_check_policy =
            candidate.automatic_checks.is_some() || candidate.authority.settings_revision.is_some();
        let resource_selection = candidate
            .resource_selection
            .as_ref()
            .map(ResourceSelection::from);
        let session_tools = candidate.session_tools;
        let mut uncertainty = candidate.uncertainty.take();
        let commit_deadline = candidate.commit_deadline;
        let previous_approval = candidate.authority.session.approval_mode;
        let expected_task = candidate.authority.task.clone();
        let controller = self.task_controller.clone();
        let expected_revision = candidate.authority.settings_revision;
        let workspace = candidate.configured.workspace.clone();
        let session_id = candidate.configured.id.clone();
        let provider_id = candidate.configured.provider.clone();
        // Session policy edits belong to the current session. The standalone defaults editor
        // writes the global layer through `settings.update`.
        let scope = if candidate.params.get("auto_compaction").is_some()
            || candidate.params["session_policy"] == true
            || candidate.params.get("access").is_some()
            || candidate.params.get("approval_timeout").is_some()
            || candidate.params.get("tool_timeout").is_some()
            || candidate.params.get("show_transcript_guides").is_some()
            || candidate.subagent_limit.is_some()
        {
            crate::settings::SettingScope::Session
        } else {
            crate::settings::SettingScope::Global
        };
        let mut portable = crate::settings::PortableSettings::default();
        let mut changed = false;
        if candidate.params.get("settings_revision").is_none() {
            if let Some(access) = &candidate.access {
                portable.access = Some(access.clone());
                changed = true;
            }
            if candidate.params.get("shell").is_some() {
                portable.shell = Some(candidate.configured.shell);
                changed = true;
            }
            if let Some(value) = candidate.check_timing {
                portable.check_timing = Some(value);
                changed = true;
            }
            if let Some(value) = candidate.automatic_checks {
                portable.automatic_checks = Some(value);
                changed = true;
            }
            if candidate.params.get("auto_compaction").is_some() {
                portable.auto_compaction = Some(candidate.configured.auto_compaction.clone());
                changed = true;
            }
            if candidate.params.get("plan_compact").is_some() {
                portable.plan_compact = Some(candidate.configured.plan_compact);
                changed = true;
            }
            if candidate.params.get("approval_timeout").is_some() {
                portable.approval_timeout = Some(candidate.configured.approval_timeout);
                changed = true;
            }
            if candidate.params.get("tool_timeout").is_some() {
                portable.tool_timeout = Some(candidate.configured.tool_timeout);
                changed = true;
            }
            if let Some(enabled) = candidate.subagent_tools {
                portable.subagent_tools = Some(enabled);
                changed = true;
            }
            if let Some(limit) = candidate.subagent_limit {
                portable.subagent_limit = Some(limit);
                changed = true;
            }
            if let Some(enabled) = candidate.lsp_tools {
                portable.lsp_tools = Some(enabled);
                changed = true;
            }
            if let Some(enabled) = candidate.session_tools {
                portable.session_tools = Some(enabled);
                changed = true;
            }
            if let Some(enabled) = candidate.status_thoughts {
                portable.status_thoughts = Some(enabled);
                changed = true;
            }
            if let Some(enabled) = candidate.params["show_token_usage"].as_bool() {
                portable.show_token_usage = Some(enabled);
                changed = true;
            }
            if let Some(enabled) = candidate.params["show_context_growth"].as_bool() {
                portable.show_context_growth = Some(enabled);
                changed = true;
            }
            if let Some(enabled) = candidate.params["show_transcript_guides"].as_bool() {
                portable.show_transcript_guides = Some(enabled);
                changed = true;
            }
        }
        // A session's model, thinking, context, speed, or executor choice is the default of its
        // workspace and provider, recorded in the workspace preference below. The global provider
        // defaults change only through an explicit defaults edit, so a choice made in one
        // workspace never reaches another workspace's new sessions.
        let confirms_model_default = candidate.params.get("settings_revision").is_none()
            && (candidate.update_model_preference
                || candidate.params.get("service_tier").is_some()
                || candidate.params.get("plan_executor_enabled").is_some()
                || candidate.params.get("plan_executor_model").is_some()
                || candidate.params.get("plan_executor_effort").is_some());
        let provider_setting = if candidate.params.get("settings_revision").is_none() {
            let mut fields = serde_json::Map::new();
            if let Some(selection) = &candidate.question_model {
                fields.insert("ask_model".into(), serde_json::to_value(selection)?);
            }
            (!fields.is_empty()).then_some(Value::Object(fields))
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
        let intent = crate::storage::configuration::ConfigurationIntent {
            id: format!("configuration:{}", uuid::Uuid::new_v4()),
            session: session_id.clone(),
            workspace: workspace.clone(),
            provider: provider_id.clone(),
            revision: intent_revision,
            scope,
            portable: changed.then(|| portable.clone()),
            provider_setting: provider_setting.clone(),
        };
        let committed = controller.with_task_snapshot(|current| {
        anyhow::ensure!(execution::failure::same_retraction_task(current.as_ref(), expected_task.as_ref()), "configuration task authority changed before commit");
        settings.commit_configuration(expected_revision, target, changed.then_some(&portable), provider_setting.as_ref().map(|value| (provider_id.as_str(), value)), Some(crate::settings::IntentCommit { intent: &intent, retry_until: commit_deadline }), || {
        let ConfigurationCandidate {
            configured,
            subagent_tools,
            subagent_limit,
            lsp_tools,
            status_thoughts,
            update_model_preference,
            ..
        } = *candidate;
        // Prepare and persist the configured session before it replaces the owned one, so a
        // failure in any step leaves memory equal to the last durable session.
        let mut session = *configured;
        let persisted = (|| -> Result<()> {
            self.permission_coordinator
                .configure_timeout(&session.id, session.approval_timeout)?;
            session.approval_timeout = self.permission_coordinator.approval_timeout(&session.id)?;
            session.acquire_lease(&self.client_id)?;
            session.updated_at_ms = self.clock.now_ms();
            let prior_preference = self.store.load_preference(&session.workspace, &session.provider)?;
            let preference = if session.background {
                None
            } else {
                let mut preference = preference_for_session(
                    &session,
                    prior_preference,
                    update_model_preference,
                );
                if confirms_model_default {
                    preference.confirmed_revision = Some(intent_revision);
                }
                Some(preference)
            };
            crate::storage::database::retry_while_busy(commit_deadline, || {
                self.store.commit_configuration_intent(&session, &self.client_id, preference.as_ref(), &intent)
            })
        })();
        if let Err(error) = persisted {
            self.permission_coordinator
                .configure_timeout(&self.session.id, self.session.approval_timeout)?;
            return Err(error);
        }
        self.session = session;
        self.observer.record_context_usage(&self.session.id, self.session.context_usage.as_ref())?;
        self.session.name = self.store.load_session(&self.session.id)?.context("owned session is missing")?.name;
        if self.session.approval_mode != previous_approval {
            self.permission_coordinator.apply_approval_mode(
                &crate::provider::ThreadOwner::root(&self.session.id),
                self.session.approval_mode,
            )?;
        }
        if let Some(enabled) = subagent_tools {
            self.agent_coordinator.set_enabled(enabled);
        }
        if let Some(limit) = subagent_limit {
            self.agent_coordinator.set_subagent_limit(limit);
        }
        if let Some(enabled) = lsp_tools {
            self.lsp.set_enabled(&self.session.id, enabled);
        }
        if let Some(enabled) = status_thoughts {
            self.observer
                .status_thoughts
                .store(enabled, Ordering::Relaxed);
        }
        Ok((serde_json::to_value(self.session_view()?)?, vec![self.event("session_configured", json!({"session": self.session_view()?, "access_abbreviation": self.session.access.abbreviation()}))?]))
        })
        });
        let (value, events) = match committed {
            Ok(value) => value,
            Err(error) => {
                if self
                    .store
                    .pending_configuration_intent(&session_id)?
                    .is_some()
                {
                    self.task_controller.mark_configuration_uncertain();
                    let registry = self.execution_registry.clone();
                    let owner = crate::provider::ThreadOwner::root(&session_id);
                    if let Err(cleanup) = self.execution_registry.retain_cleanup(
                        crate::provider::session_execution::CleanupWorkKind::OwnerFence,
                        async move {
                            registry.fence(&owner).await.map_err(
                                crate::provider::session_execution::CleanupWorkFailure::Provider,
                            )
                        },
                    ) {
                        self.execution_registry.record_cleanup_failure(cleanup);
                    }
                    return Err(error.context(crate::provider::ProviderError::MutationUnconfirmed));
                }
                return Err(error);
            }
        };
        if let Err(error) = self.store.clear_configuration_intent(&intent) {
            self.task_controller.mark_configuration_uncertain();
            let registry = self.execution_registry.clone();
            let owner = crate::provider::ThreadOwner::root(&session_id);
            if let Err(cleanup) = self.execution_registry.retain_cleanup(
                crate::provider::session_execution::CleanupWorkKind::OwnerFence,
                async move {
                    registry
                        .fence(&owner)
                        .await
                        .map_err(crate::provider::session_execution::CleanupWorkFailure::Provider)
                },
            ) {
                self.execution_registry.record_cleanup_failure(cleanup);
            }
            return Err(error.context(crate::provider::ProviderError::MutationUnconfirmed));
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
        if let Some(enabled) = session_tools {
            self.session_tools_enabled = enabled;
        }
        self.permission_coordinator
            .apply_write_scope(&session_id, self.session.access.write_access);
        Ok(ConfigurationCommit { value, events })
    }

    fn validate_configuration_executor(
        &self,
        executor: &PlanExecutor,
        model_list: &[crate::provider::ProviderModel],
    ) -> Result<()> {
        anyhow::ensure!(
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
        let selected = model_list
            .iter()
            .find(|candidate| candidate.id == model)
            .context(ConfigurationRejection::PlanExecutorUnavailable)?;
        anyhow::ensure!(
            effort == "default"
                || selected
                    .reasoning
                    .iter()
                    .any(|candidate| candidate == effort),
            ConfigurationRejection::PlanExecutorUnavailable
        );
        Ok(())
    }
}

impl HarnessBroker {
    /// Capture catalog work and the authority that must still own its result.
    pub(crate) fn prepare_configuration_catalog(&self) -> Result<ConfigurationCatalogJob> {
        Ok(ConfigurationCatalogJob {
            deadline: None,
            provider: Arc::clone(&self.provider),
            request: self.provider_catalog_request()?,
            authority: self.capture_configuration_authority()?,
        })
    }

    /// Reject a catalog result if its session, provider, task, or selected model changed.
    pub(crate) fn commit_configuration_catalog(
        &self,
        result: ConfigurationCatalogResult,
    ) -> Result<Vec<crate::provider::ProviderModel>> {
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
            registry: Arc::clone(&self.execution_registry),
            owner: crate::provider::ThreadOwner::root(&self.session.id),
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
            return Err(error.context(crate::provider::ProviderError::MutationUnconfirmed));
        }
        self.validate_reconciled_configuration_authority(&candidate.authority, &result.receipt)
            .map_err(|error| error.context(crate::provider::ProviderError::MutationUnconfirmed))?;
        anyhow::ensure!(
            result.uncertainty.is_some(),
            "configuration reconciliation has no write guard"
        );
        let completed = result
            .completed
            .take()
            .context("configuration reconciliation has no candidate receipt")?;
        anyhow::ensure!(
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
        anyhow::ensure!(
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
            anyhow::ensure!(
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
        anyhow::ensure!(
            self.session.provider_session_id == authority.session.provider_session_id,
            "native configuration binding changed during provider work"
        );
        Ok(())
    }

    /// Admit an ordered history change only through this exact live binding's configuration receipt.
    fn validate_reconciled_configuration_authority(
        &self,
        authority: &ConfigurationAuthority,
        receipt: &crate::provider::ConfigureReceipt,
    ) -> Result<()> {
        self.validate_configuration_authority(authority)?;
        let crate::provider::ConfigureReceipt::Applied(receipt) = receipt else {
            return self.validate_native_configuration_authority(authority);
        };
        receipt.validate(&crate::provider::ThreadOwner::root(&self.session.id))?;
        let before = receipt.before_history().map(|id| id.as_str());
        let after = receipt.after_history().map(|id| id.as_str());
        let captured = authority.session.provider_session_id.as_deref();
        let current = self.session.provider_session_id.as_deref();
        anyhow::ensure!(
            captured.is_none() || captured == before,
            "configuration receipt belongs to another native history"
        );
        anyhow::ensure!(
            current == captured || current == after || captured.is_none() && current == before,
            "native history changed outside the configured binding receipt"
        );
        Ok(())
    }

    /// Persist only the latest consumed identity while a configured binding's weak proof remains live.
    pub(super) fn retain_session_identity(
        &mut self,
        owner: &crate::provider::ThreadOwner,
        identity: &forge_provider_api::ProviderSessionId,
    ) -> Result<()> {
        anyhow::ensure!(
            owner == &crate::provider::ThreadOwner::root(&self.session.id),
            "session identity crosses root ownership"
        );
        if let Some(receipt) = &self.configuration_identity {
            match receipt.observed_history(owner) {
                Ok(current) if current.as_ref() != Some(identity) => return Ok(()),
                Ok(_) => {}
                Err(_) => self.configuration_identity = None,
            }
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
            anyhow::ensure!(
                self.session.provider_fork_state == crate::session::ProviderForkState::Ready,
                "fork preparation still owns the native conversation"
            );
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
        action: &Value,
    ) -> Result<PermissionConfiguration> {
        anyhow::ensure!(
            self.store
                .pending_configuration_intent(&self.session.id)?
                .is_none(),
            "session configuration requires durable recovery"
        );
        let change: crate::task::PermissionChange = serde_json::from_value(
            action
                .get("change")
                .cloned()
                .context("permission change is required")?,
        )?;
        let mut access = self.session.access.clone();
        let mut approval = self.session.approval_mode;
        if let Some(selection) = action.get("permission_selection") {
            let selection: crate::task::PermissionSelection =
                serde_json::from_value(selection.clone())?;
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
        if matches!(
            change,
            crate::task::PermissionChange::ToggleReadScope
                | crate::task::PermissionChange::ToggleWriteEnabled
                | crate::task::PermissionChange::EnableWorkspaceWrites
                | crate::task::PermissionChange::ToggleWriteScope
        ) && let Some(preference) = crate::settings::SettingsStore::read_only(&self.data_root)?
            .get(
                &self.session.workspace,
                &self.session.id,
                &self.session.provider,
            )?
            .desired
            .access
        {
            access.sandbox = preference.sandbox;
        }
        let selected_access = if matches!(change, crate::task::PermissionChange::SetApproval { .. })
        {
            None
        } else {
            let access = access.validate()?;
            if action.get("permission_selection").is_some() {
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
            operation_id: action
                .get("operation_id")
                .and_then(Value::as_str)
                .or_else(|| action.pointer("/_command/id").and_then(Value::as_str))
                .or(self.active_operation_id.as_deref())
                .map(str::to_owned),
        })
    }

    /// Capture the committed execution policy before a permission change replaces it.
    pub(crate) fn owner_policy_baseline(&self) -> PolicyBaseline {
        PolicyBaseline {
            access: self.session.access.abbreviation().to_owned(),
            approval: self.session.approval_mode,
        }
    }

    /// Resolve caller policy intent inside the owner before choosing affected execution.
    pub(crate) fn owner_permission_patch(
        &self,
        change: crate::task::PermissionChange,
    ) -> Result<crate::exchange::command::SessionConfigurationPatch> {
        let captured = self.prepare_permission_configuration(&json!({"change":change}))?;
        Ok(
            crate::exchange::command::SessionConfigurationPatch::execution_policy(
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
            anyhow::ensure!(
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
            self.save_preference(false)?;
            if self.session.approval_mode != previous.approval_mode {
                self.permission_coordinator.apply_approval_mode(
                    &crate::provider::ThreadOwner::root(&self.session.id),
                    self.session.approval_mode,
                )?;
            }
            if let Some(access) = captured.selected_access {
                let mut settings = crate::settings::SettingsStore::open(&self.data_root)?;
                let portable = crate::settings::PortableSettings {
                    access: Some(access),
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
                self.permission_coordinator
                    .apply_write_scope(&self.session.id, self.session.access.write_access);
            }
            let update = SessionUpdate::Configuration {
                snapshot: Box::new(self.snapshot()?),
                operation_id: captured.operation_id,
                catalog: Box::new(self.provider_catalog_request()?),
            };
            let delivery = self.prepare_provider_delivery(AppliedProviderEvent::Update(update))?;
            let value = serde_json::to_value(self.snapshot()?)?;
            Ok(CommittedPermission { delivery, value })
        })
    }

    /// Stage the existing paused exchange without polling provider work under the broker.
    pub(crate) fn prepare_selected_continuation(
        &mut self,
        selected: &crate::provider::ExchangeId,
        text: String,
        steering: Option<&[crate::exchange::command::InputId]>,
    ) -> Result<SelectedContinuation> {
        anyhow::ensure!(
            self.owner_resume_selected(selected)?,
            "selected exchange no longer requires resumption"
        );
        let interaction = self
            .owner_live_exchange(selected.as_str())?
            .context("no Harness interaction is available to resume")?;
        anyhow::ensure!(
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
                        if prompt.intent == crate::exchange::InputIntent::Clarification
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
        anyhow::ensure!(
            !interaction.awaiting_input(),
            "the selected Harness exchange is awaiting a user decision"
        );
        let mode = self.task_prompt_mode()?;
        let planning = match self.task_controller.current()? {
            Some(task) => self.planning_context(&task, mode)?,
            None if matches!(mode, PromptMode::Plan | PromptMode::PlanDiscussion) => {
                anyhow::bail!("planning requires an active task")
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

    /// Two interruptions carry both independent steers, not two copies per retry.
    #[tokio::test]
    async fn restart_carries_only_outstanding_user_steers_once_per_request() -> Result<()> {
        let workspace = super::super::test::repository();
        let data = tempfile::tempdir()?;
        let mut broker =
            super::super::test::planning_question_broker(workspace.path(), data.path(), false);
        let mut exchange = crate::storage::test::running_exchange("original");
        for (id, consumption) in [
            ("first", "unconfirmed"),
            ("second", "unconfirmed"),
            ("read", "consumed"),
        ] {
            exchange.node_list.push(serde_json::from_value(json!({
                "kind":"exchange_input","prompt":{"id":id,"text":"same text","created_at_ms":1,
                "intent":{"user":{"content":{"kind":"user_text","text":"same text"}}},
                "adopted_attachments":[],"consumption":consumption}
            }))?);
        }
        for _ in 0..2 {
            let input = broker.restarted_turn_input(&exchange, "Continue.".into(), None)?;
            assert_eq!(
                input.turn().restarted_steering_ids().collect::<Vec<_>>(),
                ["first", "second"]
            );
            assert_eq!(
                forge_provider_api::forge::input_block(input.turn())
                    .matches("<steering_message>")
                    .count(),
                2
            );
        }
        let selected = [
            crate::exchange::command::InputId::new("second")?,
            crate::exchange::command::InputId::new("read")?,
        ];
        let input = broker.restarted_turn_input(&exchange, "Continue.".into(), Some(&selected))?;
        assert_eq!(
            input.turn().restarted_steering_ids().collect::<Vec<_>>(),
            ["second"]
        );
        let source = workspace.path().join("steering.txt");
        std::fs::write(&source, "selected file")?;
        let selection = source.clone();
        let files = crate::attachment::resolve_selections(data.path(), vec![selection])?;
        let ExchangeNode::ExchangeInput { prompt } = &mut exchange.node_list[1] else {
            unreachable!()
        };
        prompt.submission_id = Some("accepted-second".parse()?);
        prompt.adopted_attachments = None;
        prompt.steering_attachments = files.clone();
        let base = ProviderInput::from_user_text("original").with_attachments(files.clone());
        let carried = broker.with_restart_steering(&exchange, base, Some(&selected))?;
        assert_eq!(carried.attachments().len(), 2);
        let repeated = broker.with_restart_steering(&exchange, carried, Some(&selected))?;
        assert_eq!(repeated.attachments().len(), 2);
        let consumed = broker.with_restart_steering(&exchange, repeated, Some(&[]))?;
        assert_eq!(consumed.attachments(), files.as_slice());

        let scope = crate::provider::InvocationScope::new(
            crate::provider::ThreadOwner::root(&exchange.session_id),
            exchange.id.clone(),
        );
        exchange.turn.push(crate::turn::Turn::new(
            scope.turn_id.to_string(),
            forge_provider_api::TurnAddress {
                thread_id: scope.thread_id.clone(),
                turn_id: scope.turn_id.clone(),
                scope: scope.clone(),
            },
            1,
        ));
        let typed = ProviderInput::kind(forge_provider_api::forge::TurnKind::PlanDiscussion {
            input: forge_provider_api::PromptInput::Text("Review the implementation".into()),
        })
        .with_attachments(files);
        broker.resume_exchange_runtime(&exchange)?;
        broker.exchange_runtime.as_mut().unwrap().last_turn_input = Some((scope, typed.clone()));
        let restarted =
            broker.restarted_turn_input(&exchange, "Continue.".into(), Some(&selected))?;
        let mut expected = typed;
        expected.push_notice(forge_provider_api::forge::Notice::TurnRestarted {
            reason: "Continue.".into(),
        });
        let expected = broker.with_restart_steering(&exchange, expected, Some(&selected))?;
        assert_eq!(restarted, expected);
        Ok(())
    }

    /// Apply workspace-advertised Antigravity thinking without opening a provider binding.
    #[tokio::test]
    async fn antigravity_effort_uses_workspace_catalog_before_first_prompt() -> Result<()> {
        let workspace = super::super::test::repository();
        let data = tempfile::tempdir()?;
        let mut broker =
            super::super::test::planning_question_broker(workspace.path(), data.path(), false);
        let provider = forge_provider_fixtures::catalog().select("antigravity")?;
        broker.capability = forge_provider_fixtures::catalog()
            .descriptor(&provider)?
            .capability;
        let models = [crate::provider::ProviderModel {
            id: broker.session.model.clone(),
            label: None,
            service_tiers: vec![crate::provider::ServiceTier::Standard],
            reasoning: vec!["low".into(), "high".into()],
            default_reasoning: Some("low".into()),
            selected_reasoning: None,
            context_window: Vec::new(),
            default_context_window: None,
            selected_context_window: None,
            vision: false,
            description: None,
            is_default: true,
        }];
        let preparation = broker.prepare_configuration(json!({"effort": "high"}))?;
        assert!(preparation.needs_catalog(&broker));
        let candidate = broker.build_configuration_candidate(preparation, &models)?;
        assert_eq!(candidate.configured.effort, "high");

        let preparation = broker.prepare_configuration(json!({"effort": "xhigh"}))?;
        assert!(
            broker
                .build_configuration_candidate(preparation, &models)
                .is_err()
        );

        broker.capability.effort_selection = false;
        broker.session.effort = "high".into();
        let preparation = broker.prepare_configuration(json!({"effort": "default"}))?;
        let candidate = broker.build_configuration_candidate(preparation, &models)?;
        assert_eq!(candidate.configured.effort, "default");
        Ok(())
    }

    /// Offer the session's model with two reasoning levels, so an effort change reaches the
    /// provider. Toolset toggles are Harness-owned and commit without native reconciliation.
    fn effort_catalog(broker: &HarnessBroker) -> Vec<crate::provider::ProviderModel> {
        vec![crate::provider::ProviderModel {
            id: broker.session.model.clone(),
            label: None,
            service_tiers: vec![crate::provider::ServiceTier::Standard],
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

    /// Preserve authoritative rejection without weakening the fence for uncertain writes.
    #[tokio::test]
    async fn configuration_native_rejection_preserves_binding_while_uncertainty_fences()
    -> Result<()> {
        use forge_provider_api::{
            FailureDisposition, ProviderFailure, ProviderFailureKind, ProviderOperation,
        };
        for (disposition, message) in [
            (FailureDisposition::Unchanged, None),
            (FailureDisposition::Unchanged, Some("binding is busy")),
            (FailureDisposition::Uncertain, None),
            (
                FailureDisposition::Uncertain,
                Some("binding may have changed"),
            ),
        ] {
            let workspace = super::super::test::repository();
            let data = tempfile::tempdir()?;
            let mut broker =
                super::super::test::planning_question_broker(workspace.path(), data.path(), false);
            let owner = crate::provider::ThreadOwner::root(&broker.session.id);
            let descriptor = forge_provider_fixtures::catalog()
                .descriptor(
                    &forge_provider_fixtures::catalog()
                        .nonselectable_id()
                        .unwrap(),
                )
                .unwrap();
            let native = crate::provider::test_support::EventFixtureProvider::new(
                descriptor,
                |request, _writer, start, _| async move {
                    start.observed(0).await?;
                    Ok(forge_provider_api::TurnResult::new(
                        crate::turn::TurnOutcome::Completed {
                            stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                        },
                        1,
                        None,
                        request.input_coverage(),
                        Vec::new(),
                        None,
                    )
                    .expect("fixture accepted input coverage has no conflicts"))
                },
            );
            let reject = Arc::new(std::sync::atomic::AtomicBool::new(false));
            let bindings = Arc::new(std::sync::Mutex::new(Vec::new()));
            native.with_session_configure({
                let reject = reject.clone();
                let bindings = bindings.clone();
                move |binding, _| {
                    let reject = reject.load(Ordering::Acquire);
                    bindings.lock().unwrap().push(binding);
                    async move {
                        if reject {
                            return Err(ProviderError::from_failure(
                                ProviderFailure::new(
                                    ProviderOperation::ThreadConfigure,
                                    ProviderFailureKind::ResourceConflict,
                                )
                                .at_phase(
                                    forge_provider_api::ProviderPhase::Admission,
                                    disposition,
                                ),
                                message.map(str::to_owned),
                            ));
                        }
                        Ok(())
                    }
                }
            });
            let provider = crate::provider::test_support::host_fixture_provider(
                &broker.data_root,
                broker.permission_coordinator(),
                broker.trace.clone(),
                native,
            );
            broker.set_provider_for_test(provider);
            let registry = broker.execution_registry();
            let engine = registry.owner(owner.clone()).await?;
            broker
                .provider
                .thread_open(
                    broker.provider_request(ProviderInput::from_user_text(""), PromptMode::Chat)?,
                )
                .await?;
            let original = serde_json::to_value(&broker.session)?;
            reject.store(true, Ordering::Release);
            let models = effort_catalog(&broker);
            let preparation = broker.prepare_configuration(json!({"effort":"high"}))?;
            let candidate = broker.build_configuration_candidate(preparation, &models)?;
            let error = broker
                .prepare_candidate_reconcile(&candidate)?
                .unwrap()
                .run()
                .await
                .err()
                .context("native configuration unexpectedly succeeded")?;
            let native_error = error
                .downcast_ref::<ProviderError>()
                .context("native failure identity was lost")?;
            assert_eq!(native_error.message(), message);
            assert!(
                matches!(native_error, ProviderError::Failure { failure, .. }
                if failure.kind() == ProviderFailureKind::ResourceConflict && failure.disposition() == disposition)
            );
            assert_eq!(serde_json::to_value(&broker.session)?, original);
            assert_eq!(
                broker.task_controller.configuration_is_uncertain(),
                disposition == FailureDisposition::Uncertain
            );
            if disposition == FailureDisposition::Unchanged {
                assert!(ConfigurationReconcileJob::unchanged_failure(native_error));
                registry.collect_cleanup().await?;
                assert!(engine.is_healthy().await);
                reject.store(false, Ordering::Release);
                let preparation = broker.prepare_configuration(json!({"effort":"high"}))?;
                let mut candidate = broker.build_configuration_candidate(preparation, &models)?;
                let result = broker
                    .prepare_candidate_reconcile(&candidate)?
                    .unwrap()
                    .run()
                    .await?;
                broker.certify_candidate_reconcile(&mut candidate, result)?;
                broker.commit_configuration_candidate(candidate)?;
                {
                    let bindings = bindings.lock().unwrap();
                    assert!(
                        bindings.windows(2).all(|pair| pair[0] == pair[1]),
                        "unchanged rejection replaced its binding"
                    );
                }
                let prompt = "Prompt after rejected configuration";
                broker
                    .run_interaction(
                        ProviderInput::from_user_text(prompt),
                        PromptMode::Chat,
                        Some(ExchangeAdmission::chat(prompt.into())),
                    )
                    .await?;
                let exchange = broker
                    .store
                    .latest_exchange(&broker.session.id)?
                    .context("post-rejection prompt did not retain an exchange")?;
                assert_eq!(exchange.state(), ExchangeState::Complete);
                assert_eq!(exchange.turn.len(), 1);
                engine.close().await?;
            } else {
                assert!(!ConfigurationReconcileJob::unchanged_failure(native_error));
                assert!(
                    broker
                        .prepare_configuration_reconcile(
                            broker.provider_request(
                                ProviderInput::from_user_text(""),
                                PromptMode::Chat
                            )?,
                            Default::default(),
                        )
                        .is_err(),
                    "uncertain write admitted another configuration"
                );
            }
            broker.provider.shutdown().await?;
        }
        Ok(())
    }

    /// Select whether a completed binding receipt still authorizes the pending host commit.
    #[derive(Clone, Copy)]
    enum IdentityReceiptBoundary {
        InboxPending,
    }

    /// Persist ordered identity before inbox delivery.
    #[tokio::test]
    async fn configuration_identity_receipt_preserves_ordered_history() -> Result<()> {
        assert_identity_receipt_boundary(IdentityReceiptBoundary::InboxPending).await
    }

    async fn assert_identity_receipt_boundary(boundary: IdentityReceiptBoundary) -> Result<()> {
        {
            let workspace = super::super::test::repository();
            let data = tempfile::tempdir()?;
            let mut broker =
                super::super::test::planning_question_broker(workspace.path(), data.path(), false);
            let owner = crate::provider::ThreadOwner::root(&broker.session.id);
            let descriptor = forge_provider_fixtures::catalog()
                .descriptor(
                    &forge_provider_fixtures::catalog()
                        .nonselectable_id()
                        .unwrap(),
                )
                .unwrap();
            let native = crate::provider::test_support::EventFixtureProvider::new(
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
            let fixture = crate::provider::test_support::ProviderTestSession::from_native(native)?;
            broker.set_provider_for_test(fixture.provider_handle());
            let registry = broker.execution_registry();
            let engine = registry.owner(owner.clone()).await?;
            broker
                .provider
                .thread_open(
                    broker.provider_request(ProviderInput::from_user_text(""), PromptMode::Chat)?,
                )
                .await?;
            let models = effort_catalog(&broker);
            let preparation = broker.prepare_configuration(json!({"effort":"high"}))?;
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
            match boundary {
                IdentityReceiptBoundary::InboxPending => {
                    broker.certify_candidate_reconcile(&mut candidate, result)?;
                    broker.commit_configuration_candidate(candidate)?;
                    assert_eq!(
                        broker.session.provider_session_id.as_deref(),
                        Some("configured-history-0")
                    );
                    let preparation = broker.prepare_configuration(json!({"effort":"low"}))?;
                    let mut candidate =
                        broker.build_configuration_candidate(preparation, &models)?;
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
                        |observation: &crate::provider::session_execution::OwnerObservation,
                         expected: &forge_provider_api::ProviderSessionId| {
                            if let crate::provider::session_execution::OwnerObservation::Event(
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
                            if [&first_identity, &second_identity].iter().all(|expected| {
                                retained.iter().any(|event| is_identity(event, expected))
                            }) {
                                break;
                            }
                            tokio::task::yield_now().await;
                        }
                        Ok::<_, anyhow::Error>(())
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
                        let completion = crate::provider::ProviderCompletion {
                            native: forge_provider_api::completion::ProviderCompletion {
                                provider_session_id: identity
                                    .map(|id| id.to_owned().try_into().unwrap()),
                                capability: broker.capability.clone(),
                                ..Default::default()
                            },
                            ..Default::default()
                        };
                        broker.stage_host_completion(
                            &mut exchange,
                            completion,
                            PromptMode::Chat,
                        )?;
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
                }
            }
            registry.collect_cleanup().await?;
            engine.close().await?;
            fixture.provider_handle().shutdown().await?;
        }
        Ok(())
    }

    /// A failed settings COMMIT retains the host intent and replays it exactly once.
    #[tokio::test]
    async fn configuration_commit_failure_recovers_after_host_write() -> Result<()> {
        let workspace = super::super::test::repository();
        let data = tempfile::tempdir()?;
        let mut broker =
            super::super::test::planning_question_broker(workspace.path(), data.path(), false);
        let settings = crate::settings::SettingsStore::open(data.path())?;
        settings.execute_test_sql("CREATE TABLE preferences.configuration_test_parent(id INTEGER PRIMARY KEY); CREATE TABLE preferences.configuration_test_child(id INTEGER REFERENCES configuration_test_parent(id) DEFERRABLE INITIALLY DEFERRED); CREATE TRIGGER preferences.configuration_test_fail AFTER INSERT ON setting_operation BEGIN INSERT INTO configuration_test_child VALUES(1); END;")?;
        let preparation = broker
            .prepare_configuration(json!({"approval_mode":"allow","automatic_checks":true}))?;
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
        settings.execute_test_sql("DROP TRIGGER preferences.configuration_test_fail;")?;
        assert!(broker.recover_pending_configuration()?);
        let snapshot = settings.get(
            &broker.session.workspace,
            &broker.session.id,
            &broker.session.provider,
        )?;
        assert_eq!(snapshot.desired.automatic_checks, Some(true));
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

    /// A captured permission change cannot overwrite a newer session policy.
    #[tokio::test]
    async fn permission_commit_rejects_newer_policy() -> Result<()> {
        let workspace = super::super::test::repository();
        let data = tempfile::tempdir()?;
        let mut broker =
            super::super::test::planning_question_broker(workspace.path(), data.path(), false);
        let captured = broker.prepare_permission_configuration(
            &json!({"change":{"kind":"set_approval","mode":"allow"}}),
        )?;
        let newer = if broker.session.approval_mode == crate::session::ApprovalMode::Deny {
            crate::session::ApprovalMode::Ask
        } else {
            crate::session::ApprovalMode::Deny
        };
        broker.session.approval_mode = newer;
        assert!(broker.commit_permission_configuration(captured).is_err());
        assert_eq!(broker.session.approval_mode, newer);
        Ok(())
    }
}
