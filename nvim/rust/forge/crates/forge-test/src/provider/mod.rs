//! Test catalog for running Harness workflows without linking any native adapter.

mod events;
mod factory;
mod fixture;
pub mod step;
mod turn;
mod turns;
pub use turn::ProviderTurn;

pub use events::{
    FailedRestart, activity, address, failed_restart, message, native_result, wait_gate,
};
pub use factory::{ChildPrompt, MockProvider, scripted};
pub use fixture::{EventFixtureProvider, call_tool, query_tool};
pub use turns::{HeldTurn, held_provider, recording_provider};

use forge_provider_api::{registration::ProviderDefinition, registry::ProviderCatalog};
use forge_provider_mock::REGISTRATION;
use std::sync::LazyLock;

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
