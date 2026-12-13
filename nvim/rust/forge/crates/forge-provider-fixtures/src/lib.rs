//! Test catalog for running Harness workflows without linking any native adapter.

mod events;
mod fixture;
mod registration;
mod turns;

pub use events::{
    FailedRestart, activity, address, failed_restart, message, native_result, wait_gate,
};
pub use fixture::{EventFixtureProvider, call_tool};
pub use registration::{RegistrationGuard, install, register};
pub use turns::{HeldTurn, held_provider};

use forge_provider_api::{registration::ProviderDefinition, registry::ProviderCatalog};
use forge_provider_mock::REGISTRATION;
use std::sync::LazyLock;

/// Keep real provider metadata while dispatching every launch to the scripted backend.
/// The catalog integration test in forge-providers checks parity with the executable.
pub fn catalog() -> ProviderCatalog {
    static CATALOG: LazyLock<ProviderCatalog> = LazyLock::new(|| {
        const ENTRIES: &[ProviderDefinition] = &[
            forge_provider_codex_definition::definition(registration::create),
            forge_provider_copilot_definition::definition(registration::create),
            forge_provider_claude_definition::definition(registration::create),
            forge_provider_antigravity_definition::definition(registration::create),
            ProviderDefinition {
                create: registration::create,
                ..REGISTRATION
            },
        ];
        ProviderCatalog::new(ENTRIES)
            .expect("fixture definitions must have distinct names and aliases")
    });
    *CATALOG
}
