//! Bind the native adapter to its declaration.

use forge_provider_api::{
    ProviderError, ProviderLaunch,
    registration::{ProviderDefinition, ProviderInstance},
};
use std::{path::PathBuf, sync::Arc};

/// Construct this adapter with the same declaration used for discovery.
pub const REGISTRATION: ProviderDefinition = forge_provider_copilot_definition::definition(create);

/// Construct the owner without starting a conversation.
fn create(
    launch: ProviderLaunch,
    runtime_root: PathBuf,
    generation_only: bool,
) -> Result<ProviderInstance, ProviderError> {
    Ok(ProviderInstance {
        test_control: None,
        adapter: Arc::new(
            super::provider::CopilotProvider::new(launch.command, runtime_root)?
                .generation_only(generation_only),
        ),
    })
}
