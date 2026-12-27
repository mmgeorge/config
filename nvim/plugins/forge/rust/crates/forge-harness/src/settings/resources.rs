//! Resolve the native skills, MCP servers and agents a session changes from provider defaults.

use super::{PortableSettings, SettingsStore};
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
