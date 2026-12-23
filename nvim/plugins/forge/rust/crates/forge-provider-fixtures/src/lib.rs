//! Test catalog for running Harness workflows without linking any native adapter.

mod events;
mod factory;
mod fixture;
pub mod step;
mod turns;

pub use events::{
    FailedRestart, activity, address, failed_restart, message, native_result, wait_gate,
};
pub use factory::{MockProvider, scripted};
pub use fixture::{EventFixtureProvider, call_tool};
pub use turns::{HeldTurn, held_provider, recording_provider};

use forge_provider_api::{registration::ProviderDefinition, registry::ProviderCatalog};
use forge_provider_mock::REGISTRATION;
use std::sync::{Arc, LazyLock};

/// Keep real provider metadata while dispatching every launch to the scripted backend.
/// The catalog integration test in forge-providers checks parity with the executable.
pub fn catalog() -> ProviderCatalog {
    static CATALOG: LazyLock<ProviderCatalog> = LazyLock::new(|| {
        const ENTRIES: &[ProviderDefinition] = &[
            forge_provider_codex_definition::definition(REGISTRATION.create),
            forge_provider_copilot_definition::definition(REGISTRATION.create),
            forge_provider_claude_definition::definition(REGISTRATION.create),
            forge_provider_antigravity_definition::definition(REGISTRATION.create),
            REGISTRATION,
        ];
        ProviderCatalog::new(ENTRIES)
            .expect("fixture definitions must have distinct names and aliases")
    });
    *CATALOG
}

/// Represent a tool invocation with no arguments.
pub fn empty_arguments() -> impl serde::Serialize {
    #[derive(serde::Serialize)]
    struct NoArguments {}
    NoArguments {}
}

/// Resolve the same mock identity as the service catalog.
pub fn descriptor() -> forge_provider_api::ProviderDescriptor {
    let catalog = catalog();
    catalog
        .descriptor(&catalog.nonselectable_id().unwrap())
        .unwrap()
}

/// Give a scripted provider the default model expected by the test client.
pub fn with_models(native: Arc<EventFixtureProvider>) -> Arc<EventFixtureProvider> {
    native.with_models(vec![model("fixture-model")])
}

/// Create a mock model with the standard reasoning levels.
pub fn model(id: &str) -> forge_provider_api::ProviderModel {
    forge_provider_api::ProviderModel {
        id: id.into(),
        reasoning: ["low", "medium", "high"].map(String::from).into(),
        context_window: Vec::new(),
        service_tiers: Vec::new(),
        vision: false,
        is_default: true,
        default_reasoning: None,
        selected_reasoning: None,
        default_context_window: None,
        selected_context_window: None,
        label: None,
        description: None,
    }
}
