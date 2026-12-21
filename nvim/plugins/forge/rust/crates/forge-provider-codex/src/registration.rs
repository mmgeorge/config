//! Bind the native adapter to its declaration.

use forge_provider_api::{
    ProviderError, ProviderLaunch,
    registration::{ProviderDefinition, ProviderInstance, ProviderResources},
};
use std::{path::PathBuf, sync::Arc};

/// Construct this adapter with the same declaration used for discovery.
pub const REGISTRATION: ProviderDefinition = forge_provider_codex_definition::definition(create);

/// Construct the owner without starting a conversation.
fn create(
    launch: ProviderLaunch,
    _runtime_root: PathBuf,
    resources: ProviderResources,
) -> Result<ProviderInstance, ProviderError> {
    Ok(ProviderInstance {
        test_control: None,
        adapter: Arc::new(super::provider::CodexProvider::with_model_catalog(
            launch.command,
            resources.model_catalog(),
        )?),
    })
}
