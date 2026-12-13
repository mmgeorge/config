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

#[cfg(test)]
mod tests {
    use super::*;
    use forge_provider_api::registry::CatalogError;

    /// Reject primary names and aliases that resolve to multiple adapters.
    #[test]
    fn identities_and_aliases_must_be_unique() {
        const fn alias(
            mut entry: ProviderDefinition,
            aliases: &'static [&'static str],
        ) -> ProviderDefinition {
            entry.aliases = aliases;
            entry
        }
        const SHARED: &[ProviderDefinition] = &[
            alias(forge_provider_copilot::REGISTRATION, &["shared"]),
            alias(forge_provider_mock::REGISTRATION, &["shared"]),
        ];
        const CONFLICT: &[ProviderDefinition] = &[
            alias(forge_provider_copilot::REGISTRATION, &["codex"]),
            forge_provider_codex::REGISTRATION,
        ];
        const DUPLICATE: &[ProviderDefinition] = &[
            forge_provider_codex::REGISTRATION,
            forge_provider_codex::REGISTRATION,
        ];
        assert_eq!(ProviderCatalog::new(&[]).err(), Some(CatalogError::Empty));
        for (entries, name) in [
            (SHARED, "shared"),
            (CONFLICT, "codex"),
            (DUPLICATE, "codex"),
        ] {
            assert_eq!(
                ProviderCatalog::new(entries).err(),
                Some(CatalogError::Duplicate(name))
            );
        }
    }
}
