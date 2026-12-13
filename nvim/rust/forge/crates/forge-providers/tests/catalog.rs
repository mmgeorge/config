//! Exercise catalog selection and construction without starting native CLIs.

use forge_provider_api::registration::ProviderDefinition;
use forge_provider_api::registry::{CatalogError, ProviderCatalog};
use forge_provider_api::{
    ProviderId, ProviderLaunch,
    session::{McpLaunch, McpTransport},
};
use forge_providers::catalog;

#[test]
fn catalog_defaults_and_aliases_resolve_to_selectable_adapters() {
    let declarations = catalog().descriptors();
    assert_eq!(
        declarations
            .iter()
            .map(|entry| entry.id.as_str())
            .collect::<Vec<_>>(),
        ["codex", "copilot", "claude", "antigravity", "mock"]
    );
    assert_eq!(catalog().default_id().as_str(), "codex");
    assert_eq!(
        catalog().background_default_id(),
        Some(catalog().default_id())
    );
    assert_eq!(
        catalog().select("agy").unwrap(),
        catalog().select("antigravity").unwrap()
    );
    assert_eq!(catalog().nonselectable_id().unwrap().as_str(), "mock");
    for entry in declarations {
        assert_eq!(entry.selectable, entry.id.as_str() != "mock");
    }
}

#[test]
fn only_antigravity_rejects_legacy_sse() {
    let legacy = McpLaunch {
        name: "legacy".into(),
        transport: McpTransport::Sse {
            url: "https://example.invalid".into(),
            headers: Default::default(),
        },
        timeout: None,
        working_directory: None,
        tools: None,
    };
    for entry in catalog().descriptors() {
        assert_eq!(
            catalog()
                .mcp_launch_incompatibility(entry.id.as_str(), &legacy)
                .is_some(),
            entry.id.as_str() == "antigravity"
        );
    }
}

fn launch(entry: &forge_provider_api::registration::ProviderRegistration) -> ProviderLaunch {
    ProviderLaunch {
        kind: entry.id.clone(),
        command: entry.command.iter().map(|arg| (*arg).to_owned()).collect(),
    }
}

#[test]
fn selection_and_creation_share_declared_support() {
    let root = tempfile::tempdir().unwrap();
    for entry in catalog().descriptors() {
        for construct in [
            ProviderCatalog::create,
            ProviderCatalog::create_for_generation,
        ] {
            let owner = construct(catalog(), launch(&entry), root.path().to_owned()).unwrap();
            let descriptor = owner.descriptor();
            assert_eq!(descriptor.kind, entry.id);
            assert_eq!(descriptor.label, entry.label);
            assert_eq!(descriptor.capability, entry.capability);
            assert_eq!(owner.test_control().is_some(), !entry.selectable);
        }
    }
}

#[test]
fn unknown_or_unresolved_identities_never_construct_an_adapter() {
    assert_eq!(
        catalog().select("unknown").unwrap_err().to_string(),
        "unknown provider identity: unknown"
    );
    for name in ["unknown", "agy"] {
        let id = ProviderId::new(name).unwrap();
        assert!(catalog().resolve(&id).is_err());
        for construct in [
            ProviderCatalog::create,
            ProviderCatalog::create_for_generation,
        ] {
            let launch = ProviderLaunch {
                kind: id.clone(),
                command: vec![],
            };
            assert!(construct(catalog(), launch, Default::default()).is_err());
        }
    }
}

/// Exercise the same selectable providers and launch metadata with no native processes.
#[test]
fn harness_fixtures_keep_the_host_catalog_and_use_scripted_owners() {
    let fixtures = forge_test::provider::catalog();
    assert_eq!(fixtures.descriptors(), catalog().descriptors());
    assert_eq!(fixtures.default_id(), catalog().default_id());
    assert_eq!(
        fixtures.background_default_id(),
        catalog().background_default_id()
    );
    let root = tempfile::tempdir().unwrap();
    for entry in fixtures.descriptors() {
        let owner = fixtures
            .create(launch(&entry), root.path().to_owned())
            .unwrap();
        assert_eq!(owner.descriptor().kind, entry.id);
        assert_eq!(owner.descriptor().capability, entry.capability);
        assert!(owner.test_control().is_some());
    }
}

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
