use crate::error::Result;
use crate::session::provider::{ProviderCapability, ThreadIdentity};
use crate::session::updates::{DiagnosticSeverity, DiagnosticView, SessionUpdate};
use crate::session::Session;
use crate::settings::PortableSettings;
use forge_provider_api::capability::CapabilityId;

/// Remember the portable selections sampled for the existing binding.
#[derive(PartialEq)]
pub(in crate::session) struct ResourceSelection {
    pub(super) native_agents: bool,
    skill: std::collections::BTreeMap<String, bool>,
    mcp: std::collections::BTreeMap<String, bool>,
}

impl From<&PortableSettings> for ResourceSelection {
    fn from(settings: &PortableSettings) -> Self {
        Self {
            native_agents: settings.subagent_tools.unwrap_or(true),
            skill: settings.skill.clone(),
            mcp: settings.mcp.clone(),
        }
    }
}

impl ResourceSelection {
    pub(super) fn changes(
        &self,
        provider: &str,
        desired: &PortableSettings,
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

impl Session {
    /// Record the exact command/revision before provider settings application begins.
    pub(crate) fn begin_configuration_change(
        &self,
        command: &crate::session::command::CommandId,
        revision: u64,
    ) -> Result<()> {
        crate::settings::SettingsStore::open(&self.observer.data_root)?.begin_application(
            &self.info.id,
            command.as_str(),
            revision,
        )
    }

    /// Get the retained patch or newest unapplied settings revision without starting work.
    ///
    /// An already applied revision has no patch to retry.
    pub(crate) fn retry_patch(
        &self,
        captured: &crate::session::command::SessionConfigurationPatch,
    ) -> Result<Option<Box<crate::session::command::SessionConfigurationPatch>>> {
        if captured.application_revision().is_none() {
            return Ok(Some(Box::new(captured.clone())));
        }
        let store = crate::settings::SettingsStore::read_only(&self.observer.data_root)?;
        let snapshot = store.get(
            &self.info.workspace,
            &self.info.id,
            &self.info.provider,
        )?;
        if store.application(&self.info.id)?.applied_revision == Some(snapshot.revision) {
            return Ok(None);
        }
        Ok(Some(Box::new(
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
        let settings = crate::settings::SettingsStore::open(&self.observer.data_root)?;
        let snapshot = settings.get(
            &self.info.workspace,
            &self.info.id,
            &self.info.provider,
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
            let key = |name: &str| format!("native:{}:{name}", self.info.provider);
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
        effective.access = Some(self.info.access.clone());
        effective.shell = Some(self.info.shell);
        effective.approval_timeout = Some(self.info.approval_timeout);
        effective.tool_timeout = Some(self.info.tool_timeout);
        settings.confirm_application(&self.info.id, operation, revision, effective)
    }

    /// Present a resource selection warning on the root binding.
    pub(in crate::session) fn resource_warning(&self, message: String) -> SessionUpdate {
        SessionUpdate::Diagnostic {
            diagnostic: DiagnosticView {
                kind: forge_provider_api::ProviderErrorKind::Unknown,
                message: forge_provider_api::SanitizedMessage::new(message)
                    .expect("host diagnostic is nonempty"),
                severity: DiagnosticSeverity::Warning,
                scope: crate::session::provider::EventScope::Binding {
                    thread_id: ThreadIdentity::root(&self.info.id).thread_id(),
                },
                native_scope: forge_provider_api::WarningScope::Provider,
            },
        }
    }

    /// Report new MCP resource diagnostics and retain the current notice set.
    pub(crate) fn configuration_mcp_updates(
        &mut self,
        resources: &crate::settings::SessionResources,
    ) -> Vec<SessionUpdate> {
        let mut updates = Vec::new();
        for (id, message) in &resources.launch_notice {
            if self.mcp_notice.get(id) == Some(message) {
                continue;
            }
            updates.push(self.resource_warning(message.clone()));
        }
        self.mcp_notice.clone_from(&resources.launch_notice);
        updates
    }
}

/// Check whether the binding samples delegation settings only when it opens.
pub(in crate::session) fn delegation_requires_startup(
    capability: &ProviderCapability,
    manifest: Option<&forge_provider_api::CapabilityManifest>,
) -> bool {
    let id = CapabilityId::NativeAgentSuppression;
    manifest.map_or_else(
        || capability.integration.requires_startup(id),
        |view| view.requires_startup(id),
    )
}
