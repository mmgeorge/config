//! Resolve the native skills, MCP servers and agents a session changes from provider defaults.

use super::{PortableSettings, SettingsStore, WorkspaceSettings};
use crate::error::Result;
use crate::session::provider::ResourceCatalogScope;
use forge_provider_api::ProviderDescriptor;
use forge_provider_api::capability::CapabilityId;
use forge_provider_api::session::ResourceOverrides;
use std::collections::BTreeMap;
use std::path::Path;

/// Load a session's saved overrides, or resolve `selection` instead before it is committed.
pub(crate) fn load_resource_overrides(
    root: &Path,
    scope: ResourceCatalogScope<'_>,
    descriptor: &ProviderDescriptor,
    selection: Option<&PortableSettings>,
) -> Result<ResourceOverrides> {
    let store = SettingsStore::read_only(root)?;
    let saved = store.workspace_settings(
        scope.workspace,
        descriptor.kind.as_str(),
        Some(scope.session_id),
    )?;
    Ok(saved.resource_overrides(descriptor, selection.unwrap_or(&saved.settings.desired)))
}

impl WorkspaceSettings {
    /// Combine this workspace's agent preferences with one session's skill and server choices.
    pub(crate) fn resource_overrides(
        &self,
        descriptor: &ProviderDescriptor,
        settings: &PortableSettings,
    ) -> ResourceOverrides {
        let prefix = format!("native:{}:", descriptor.kind.as_str());
        let choices = |saved: &BTreeMap<String, bool>| {
            saved
                .iter()
                .filter_map(|(key, enabled)| {
                    key.strip_prefix(&prefix)
                        .map(|name| (name.to_owned(), *enabled))
                })
                .collect()
        };
        // Tool isolation is reported independently of the delegation toggle.
        let native_agents = descriptor.capability.integration.native_delegation
            && settings.subagent_tools.unwrap_or(true);
        ResourceOverrides {
            native_agents,
            agent_overrides: if native_agents {
                self.agent_overrides.clone()
            } else {
                BTreeMap::new()
            },
            skill_overrides: choices(&settings.skill),
            mcp_overrides: choices(&settings.mcp),
            copilot_instruction_exclusions: self.copilot_instruction_exclusions.clone(),
        }
    }
}

/// Get the capabilities that changed MCP choices need.
///
/// Clearing an override also restores the provider's own setting.
pub(crate) fn mcp_changes(
    provider: &str,
    previous: &BTreeMap<String, bool>,
    desired: &BTreeMap<String, bool>,
) -> Vec<CapabilityId> {
    let prefix = format!("native:{provider}:");
    let changed = previous
        .keys()
        .chain(desired.keys())
        .filter(|key| key.starts_with(&prefix) && previous.get(*key) != desired.get(*key))
        .collect::<Vec<_>>();
    if changed.is_empty() {
        return Vec::new();
    }
    let mut capabilities = vec![CapabilityId::McpMutation];
    if changed.iter().any(|key| !desired.contains_key(*key)) {
        capabilities.push(CapabilityId::McpDefinition);
    }
    capabilities
}
