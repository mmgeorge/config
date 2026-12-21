//! Bind the native adapter to its declaration.

use forge_provider_api::{
    ProviderError, ProviderLaunch,
    registration::{ProviderDefinition, ProviderInstance, ProviderResources},
};
use std::{path::PathBuf, sync::Arc};

/// Construct this adapter with the same declaration used for discovery.
pub const REGISTRATION: ProviderDefinition =
    forge_provider_antigravity_definition::definition(create);

/// Construct the owner without starting a conversation.
fn create(
    launch: ProviderLaunch,
    runtime_root: PathBuf,
    resources: ProviderResources,
) -> Result<ProviderInstance, ProviderError> {
    let mut provider =
        super::provider::AcpProvider::new(launch.kind, launch.command, runtime_root)?;
    provider.model_catalog = resources.model_catalog();
    Ok(ProviderInstance {
        test_control: None,
        adapter: Arc::new(provider),
    })
}
