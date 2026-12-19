//! Bind the native adapter to its declaration.

use forge_provider_api::{
    ProviderError, ProviderLaunch,
    registration::{ProviderAllocation, ProviderDefinition, ProviderInstance},
};
use std::{path::PathBuf, sync::Arc};

/// Construct this adapter with the same declaration used for discovery.
pub const REGISTRATION: ProviderDefinition =
    forge_provider_antigravity_definition::definition(create);

/// Construct the owner without starting a conversation.
fn create(
    launch: ProviderLaunch,
    runtime_root: PathBuf,
    _allocation: ProviderAllocation,
) -> Result<ProviderInstance, ProviderError> {
    Ok(ProviderInstance {
        test_control: None,
        adapter: Arc::new(super::provider::AcpProvider::new(
            launch.kind,
            launch.command,
            runtime_root,
        )?),
    })
}
