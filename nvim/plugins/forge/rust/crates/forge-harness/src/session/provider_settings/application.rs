use crate::error::Result;
use crate::session::Session;
use crate::session::provider::ProviderCapability;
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
    /// Get the capabilities changed by the desired settings.
    pub(super) fn changes(&self, provider: &str, desired: &PortableSettings) -> Vec<CapabilityId> {
        let mut changed = crate::settings::mcp_changes(provider, &self.mcp, &desired.mcp);
        if self.native_agents != desired.subagent_tools.unwrap_or(true) {
            changed.push(CapabilityId::NativeAgentSuppression);
        }
        if self.skill != desired.skill {
            changed.push(CapabilityId::SkillMutation);
        }
        changed
    }
}

impl Session {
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
        let revision = crate::settings::SettingsStore::read_only(&self.view.data_root)?
            .get(&self.info.workspace, &self.info.id, &self.info.provider)?
            .revision;
        if self.applied_settings_revision == Some(revision) {
            return Ok(None);
        }
        Ok(Some(Box::new(
            crate::session::command::SessionConfigurationPatch::application(revision),
        )))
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
