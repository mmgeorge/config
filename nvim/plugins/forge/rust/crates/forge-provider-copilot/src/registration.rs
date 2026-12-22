//! Bind the native adapter to its declaration.

use forge_provider_api::{
    ProviderError, ProviderLaunch,
    registration::{ProviderDefinition, ProviderInstance, ProviderResources},
};
use std::{path::PathBuf, sync::Arc};

/// Construct this adapter with the same declaration used for discovery.
pub const REGISTRATION: ProviderDefinition = forge_provider_copilot_definition::definition(create);

/// Construct the owner without starting a conversation.
fn create(
    launch: ProviderLaunch,
    runtime_root: PathBuf,
    resources: ProviderResources,
) -> Result<ProviderInstance, ProviderError> {
    let mut provider = super::provider::CopilotProvider::new(launch.command, runtime_root)?;
    Arc::get_mut(&mut provider.runtime)
        .expect("the factory owns the new runtime")
        .supervise(&resources);
    provider.model_catalog = resources.model_catalog();
    Ok(ProviderInstance {
        test_control: None,
        adapter: Arc::new(provider),
    })
}
