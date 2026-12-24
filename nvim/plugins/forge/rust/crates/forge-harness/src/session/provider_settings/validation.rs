use std::sync::Arc;

use crate::error::{Context, Result};
use crate::session::command::{ConfigurationError, SelectionChange, SettingsFields};
use crate::session::provider::{ProviderModel, ServiceTier};
use crate::session::shell::ShellCommand;
use crate::session::{Session, SessionInfo};
use forge_provider_api::capability::{CapabilityApplication, CapabilityId};

use super::{SettingsBaseline, ProviderSettingsWrite, delegation_requires_startup};

/// Describe how resolved settings take effect on the root thread.
///
/// The provider's capability manifest declares the required timing. Running children keep
/// the settings they were spawned with.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) enum SettingsActivation {
    /// Commit Harness-owned policy without a native call or collection.
    HostOnly,
    /// Drain host tool callbacks and resume the root on its existing native binding.
    DrainWriteCallbacks,
    /// Reconcile the native binding using the provider's declared timing.
    Provider(CapabilityApplication),
}


/// The validated host configuration held across provider reconciliation.
pub(crate) struct ValidatedSettings {
    pub(super) baseline: Arc<SettingsBaseline>,
    pub(super) params: SettingsFields,
    pub(super) configured: Box<SessionInfo>,
    access: Option<crate::session::AccessPolicy>,
    pub(super) change: ConfigurationChange,
    pub(super) question_model: Option<crate::settings::AskModel>,
    pub(crate) activation: SettingsActivation,
    pub(super) update_model_preference: bool,
    pub(super) defaults: Option<crate::settings::PortableSettings>,
    resources_changed: bool,
    pub(super) provider_write: Option<ProviderSettingsWrite>,
    /// The enclosing command's deadline, until which a busy settings or history write retries.
    pub(super) commit_deadline: Option<std::time::Instant>,
}


impl ValidatedSettings {
    pub(super) fn portable_patch(&self) -> Option<crate::settings::PortableSettings> {
        use crate::settings::PortableSettings;
        if self.change == ConfigurationChange::ApplyRevision {
            return None;
        }
        let fields = &self.params;
        let mut patch = PortableSettings {
            shell: fields.shell,
            check_timing: fields.check_timing,
            automatic_checks: fields.automatic_checks,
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
            .filter(|value| *value != self.baseline.session.access.sandbox);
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

    /// Check whether the validated settings require fresh resource launch notices.
    pub(crate) fn resources_changed(&self) -> bool {
        self.resources_changed
    }

    /// Preserve recent observations while applying only configuration fields.
    pub(super) fn rebase(&mut self, current: &SessionInfo) {
        let mut rebased = current.clone();
        let selected = self.configured.as_ref();
        rebased.model = selected.model.clone();
        rebased.model_label = selected.model_label.clone();
        rebased.resolved_model = if selected.model == self.baseline.session.model {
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
        rebased.plan_executor = selected.plan_executor.clone();
        rebased.shell = selected.shell;
        rebased.approval_timeout = selected.approval_timeout;
        rebased.tool_timeout = selected.tool_timeout;
        *self.configured = rebased;
    }
}

/// Requested settings and the baseline needed to validate them.
pub(crate) struct SettingsDraft {
    change: ConfigurationChange,
    changed_resources: Vec<CapabilityId>,
    baseline: Arc<SettingsBaseline>,
    params: SettingsFields,
    defaults: Option<crate::settings::PortableSettings>,
}

impl SettingsDraft {
    pub(crate) fn needs_catalog(&self) -> bool {
        let fields = &self.params;
        fields.plan_executor_model.is_some()
            || fields.model.is_some()
            || fields.effort.is_some()
            || matches!(fields.context_window, SelectionChange::Set(_))
            || matches!(&fields.ask_model, SelectionChange::Set(selection) if selection.has_model())
            || fields.plan_executor_effort.is_some()
            || fields.plan_executor_enabled == Some(true)
            || fields
                .service_tier
                .is_some_and(|tier| tier != ServiceTier::Standard)
    }
}

/// Capture the edit target before expanding inherited values into runtime settings.
#[derive(Clone, Copy, PartialEq)]
pub(super) enum ConfigurationChange {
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
        let session = fields.sandbox_override.is_some()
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
                && fields.status_thoughts.is_none()
                && fields.show_token_usage.is_none()
                && fields.show_context_growth.is_none()
                && matches!(fields.ask_model, SelectionChange::Keep),
            "Choose session_policy or send defaults separately from session edits"
        );
        Ok(Self::Session)
    }

    pub(super) fn scope(self) -> crate::settings::SettingScope {
        use crate::settings::SettingScope;
        match self {
            Self::Session | Self::ApplyRevision => SettingScope::Session,
            Self::Defaults => SettingScope::Global,
        }
    }
}

impl Session {
    /// Capture a settings patch with resolved defaults and the current session baseline.
    pub(crate) fn draft_settings(&self, mut params: SettingsFields) -> Result<Box<SettingsDraft>> {
        crate::error::ensure!(
            self.store
                .pending_configuration_intent(&self.info.id)?
                .is_none(),
            "session configuration requires durable recovery"
        );
        let change = ConfigurationChange::resolve(&params)?;
        if let Some(access) = &params.access {
            let current = &self.info.access;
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
                &self.info.provider,
                settings,
                params.setting_fields.as_deref().unwrap_or_default(),
            )
        });
        let baseline = SettingsBaseline::capture(self, params.settings_revision)?;
        Ok(Box::new(SettingsDraft {
            change,
            changed_resources,
            baseline,
            params,
            defaults: desired,
        }))
    }

    /// Validate a draft against the current session settings and provider model catalog.
    pub(crate) fn validate_settings(
        &self,
        draft: Box<SettingsDraft>,
        models: &[ProviderModel],
    ) -> Result<Box<ValidatedSettings>> {
        draft.baseline.validate(self)?;
        let SettingsDraft {
            change,
            changed_resources,
            baseline,
            params,
            defaults,
        } = *draft;
        let mut configured = Box::new(self.info.clone());
        let resources_changed = !changed_resources.is_empty();
        let access = self.validate_host_settings(&mut configured, &params, defaults.as_ref())?;
        self.check_model_capabilities(&params)?;
        configured.plan_executor = self.resolve_executor(&params, models)?;
        let update_model_preference = self.validate_primary_model(&mut configured, &params, models)?;
        let question_model = self.resolve_question_model(&configured, &params, models)?;
        if let Some(access) = &access {
            configured.access = self.resolve_configured_access(access)?;
        }
        let activation =
            self.plan_settings_activation(&baseline.session, &configured, changed_resources)?;
        Ok(Box::new(ValidatedSettings {
            activation,
            update_model_preference,
            baseline,
            params,
            configured,
            access,
            change,
            question_model,
            defaults,
            resources_changed,
            provider_write: None,
            commit_deadline: None,
        }))
    }

    fn validate_host_settings(
        &self,
        configured: &mut SessionInfo,
        params: &SettingsFields,
        defaults: Option<&crate::settings::PortableSettings>,
    ) -> Result<Option<crate::session::AccessPolicy>> {
        configured.approval_timeout = self.observer.approvals.approval_timeout(&self.info.id)?;
        let access = params.access.clone()
            .map(crate::session::AccessPolicy::validate)
            .transpose()
            .context(ConfigurationError::AccessPolicyInvalid)?;
        if let Some(shell) = params.shell {
            shell.executable().context(ConfigurationError::ShellUnavailable)?;
            configured.shell = shell;
        }
        if let Some(mode) = params.approval_mode {
            configured.approval_mode = mode;
        }
        if let Some(settings) = defaults {
            configured.approval_timeout =
                settings.approval_timeout.unwrap_or_default().validate()?;
            configured.tool_timeout = settings.tool_timeout.unwrap_or_default().require_expiry()?;
        }
        Ok(access)
    }

    fn resolve_configured_access(
        &self,
        access: &crate::session::AccessPolicy,
    ) -> Result<crate::session::AccessPolicy> {
        // Preserve the sandbox preference for providers that cannot enforce it.
        self.capability
            .validate_access(&crate::session::AccessPolicy { sandbox: false, ..access.clone() })
            .context(ConfigurationError::AccessPolicyInvalid)?;
        Ok(self.capability.resolve_access(access.clone()))
    }

    fn plan_settings_activation(
        &self,
        previous: &SessionInfo,
        configured: &SessionInfo,
        changed_resources: Vec<CapabilityId>,
    ) -> Result<SettingsActivation> {
        let baseline;
        let manifest = match &self.latest_manifest {
            Some(manifest) => manifest,
            None => {
                baseline = forge_provider_api::CapabilityManifest::from_descriptor(
                    self.provider_runtime.provider.descriptor().clone(),
                );
                &baseline
            }
        };
        match settings_activation(previous, configured, changed_resources, manifest) {
            SettingsActivation::Provider(CapabilityApplication::Unsupported) => {
                crate::error::bail!("Provider does not support this configuration change")
            }
            SettingsActivation::Provider(CapabilityApplication::RestartHost) => {
                crate::error::bail!("This change requires restarting the host")
            }
            activation => Ok(activation),
        }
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
                crate::settings::SettingsStore::read_only(&self.observer.data_root)?
                    .through_scope(
                        &self.info.workspace,
                        crate::settings::SettingScope::Workspace,
                        &self.info.provider,
                    )?
                    .desired
                    .initial_permissions()
                    .access
                    .sandbox
            }
        };
        params
            .access
            .get_or_insert_with(|| self.info.access.clone())
            .sandbox = enabled;
        Ok(())
    }

    fn configuration_defaults(
        &self,
        params: &mut SettingsFields,
    ) -> Result<Option<crate::settings::PortableSettings>> {
        let Some(revision) = params.settings_revision else {
            return Ok(None);
        };
        let settings = crate::settings::SettingsStore::read_only(&self.observer.data_root)?.get(
            &self.info.workspace,
            &self.info.id,
            &self.info.provider,
        )?;
        crate::error::ensure!(
            revision == settings.revision,
            ConfigurationError::SettingsChanged
        );
        let mut desired = settings.desired;
        if delegation_requires_startup(&self.capability, self.latest_manifest.as_ref()) {
            desired.subagent_tools = Some(self.resource_selection.native_agents);
        }
        params.apply_defaults(&desired);
        params.access = Some(
            self.capability
                .resolve_access(desired.session_access(&self.info)),
        );
        Ok(Some(desired))
    }
}

/// Choose the strictest timing among the settings that actually changed.
fn settings_activation(
    previous: &SessionInfo,
    selected: &SessionInfo,
    mut changed: Vec<CapabilityId>,
    manifest: &forge_provider_api::CapabilityManifest,
) -> SettingsActivation {
    model_changes(previous, selected, &mut changed);
    access_changes(&previous.access, &selected.access, &mut changed);
    if !changed.is_empty() {
        return SettingsActivation::Provider(manifest.plan_configuration(&changed));
    }
    if previous.access.write_access != selected.access.write_access {
        return SettingsActivation::DrainWriteCallbacks;
    }
    SettingsActivation::HostOnly
}

fn model_changes(
    previous: &SessionInfo,
    selected: &SessionInfo,
    changed: &mut Vec<CapabilityId>,
) {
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

#[cfg(test)]
mod tests {
    use super::{CapabilityApplication, CapabilityId, Result, SettingsActivation, settings_activation};
    use super::super::ResourceSelection;

    #[tokio::test]
    async fn configuration_collects_only_for_changed_restart_settings() -> Result<()> {
        let workspace = crate::session::test::repository();
        let data = tempfile::tempdir()?;
        let live = crate::session::test::fixture_state(workspace.path(), data.path());
        let mut descriptor = live.provider_runtime.provider.descriptor().clone();
        descriptor.capability.catalog.mcp = true;
        descriptor.capability.catalog.skill = true;
        descriptor.capability.integration.applications = vec![(
            CapabilityId::McpDefinition,
            CapabilityApplication::RestartProcess,
        )];
        let manifest = forge_provider_api::CapabilityManifest::from_descriptor(descriptor);
        let defaults = crate::settings::PortableSettings::default();
        let resources = ResourceSelection::from(&defaults);
        let activation = |fields: &[String]| {
            settings_activation(
                &live.info,
                &live.info,
                resources.changes(&live.info.provider, &defaults, fields),
                &manifest,
            )
        };
        assert_eq!(activation(&[]), SettingsActivation::HostOnly);
        assert_eq!(
            activation(&["skill_definition".into()]),
            SettingsActivation::Provider(CapabilityApplication::Idle)
        );
        assert_eq!(
            activation(&["skill_definition".into(), "mcp_definition".into()]),
            SettingsActivation::Provider(CapabilityApplication::RestartProcess)
        );
        Ok(())
    }
}
