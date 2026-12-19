//! Private storage for credentials of explicitly supplied MCP servers.

use forge_provider_api::{ProviderError, ProviderOperation};
use forge_provider_runtime::profile::ResourceProfile;
use forge_provider_runtime::resource_cleanup::{ResourceCleanup, RetainedProfile};
use std::path::Path;
use std::sync::Arc;

/// Native servers and skills remain in their original locations.
pub(crate) fn create(
    root: &Path,
    cleanup: &ResourceCleanup,
    resources: &forge_provider_api::session::ResourceOverrides,
    operation: ProviderOperation,
) -> Result<Option<Arc<RetainedProfile>>, ProviderError> {
    if resources.mcp.is_empty() {
        return Ok(None);
    }
    let profile = ResourceProfile::create(root, "claude")
        .map_err(|error| error.into_provider_error(operation))?;
    Ok(Some(cleanup.retain_profile(profile)))
}
