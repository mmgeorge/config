//! Assemble the provider definitions linked into the host.
use forge_provider_api::{registration::ProviderDefinition, registry::ProviderCatalog};
use std::sync::LazyLock;

/// Get the validated, ordered catalog shared by interactive and background sessions.
pub fn catalog() -> ProviderCatalog {
    static CATALOG: LazyLock<ProviderCatalog> = LazyLock::new(|| {
        const ENTRIES: &[ProviderDefinition] = &[
            forge_provider_codex::REGISTRATION,
            forge_provider_copilot::REGISTRATION,
            forge_provider_claude::REGISTRATION,
            forge_provider_antigravity::REGISTRATION,
            forge_provider_mock::REGISTRATION,
        ];

        ProviderCatalog::new(ENTRIES)
            .expect("built-in providers must have unique names and aliases")
    });
    *CATALOG
}
