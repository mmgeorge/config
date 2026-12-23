//! Exercise catalog selection and construction without starting native CLIs.

use forge_provider_api::catalog::ResourceScope::{Global, Workspace};
use forge_provider_api::registration::ProviderDefinition;
use forge_provider_api::registry::{
    CatalogError, ProviderCatalog, ProviderInstanceRegistry, ProviderPurpose, ProviderSource,
};
use forge_provider_api::{
    ProviderId, ProviderLaunch,
    session::{McpLaunch, McpTransport},
};
use forge_providers::catalog;
use std::sync::{
    Arc, Barrier,
    atomic::{AtomicUsize, Ordering},
};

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
fn codex_context_window_sets_only_the_native_token_override() {
    use forge_provider_api::registration::LaunchSetting;

    let mut command = Vec::new();
    for provider in catalog().descriptors() {
        for feature in catalog().features(provider.id.as_str()) {
            if let LaunchSetting::ContextWindow(configure) = feature.setting {
                assert_eq!(provider.id.as_str(), "codex");
                configure(&mut command, 42000);
            }
        }
    }
    assert_eq!(command, ["-c", "model_context_window=42000"]);
}

/// Pin the native replacement boundary independently of the current delegation toggle.
#[test]
fn providers_advertise_which_settings_replace_the_native_session() {
    use forge_provider_api::capability::{CapabilityApplication::*, CapabilityId::*};
    for entry in catalog()
        .descriptors()
        .into_iter()
        .filter(|entry| entry.selectable)
    {
        let expected = match entry.id.as_str() {
            "codex" => vec![
                #[cfg(windows)]
                IsolationMode,
                NativeAgentSuppression,
                SkillMutation,
                McpMutation,
                McpDefinition,
            ],
            "copilot" => vec![McpDefinition],
            "claude" => vec![NativeAgentSuppression, SkillMutation, McpMutation],
            "antigravity" => vec![NativeAgentSuppression],
            other => panic!("missing restart contract for {other}"),
        };
        let manifest =
            forge_provider_api::CapabilityManifest::from_descriptor(entry.clone().descriptor());
        let actual = manifest
            .capability
            .iter()
            .filter(|row| {
                matches!(
                    manifest.application(row.id),
                    Some(ReopenSession | RestartProcess)
                )
            })
            .map(|row| row.id)
            .collect::<std::collections::HashSet<_>>();
        let boundary = match entry.id.as_str() {
            "codex" | "copilot" => ReopenSession,
            _ => RestartProcess,
        };
        for &id in &expected {
            assert_eq!(manifest.plan_configuration(&[id]), boundary, "{id:?}");
            assert_eq!(
                manifest.requires_startup(id),
                entry.id.as_str() == "antigravity"
            );
        }
        assert_eq!(
            actual,
            expected.into_iter().collect(),
            "{}",
            manifest.provider.as_str()
        );
    }
}

/// Reading capabilities before a session must require no handshake or fallback binding.
#[test]
fn capability_queries_are_local_and_reject_foreign_bindings() {
    use forge_provider_api::capability::{
        CapabilityId, CapabilityMethod, CapabilitySource, Support, UnavailableReason,
    };
    use std::task::{Context, Poll, Waker};

    let root = tempfile::tempdir().unwrap();
    let registry = ProviderInstanceRegistry::from(catalog());
    let foreign = forge_provider_api::BindingId::new("unopened").unwrap();
    let mut context = Context::from_waker(Waker::noop());
    for entry in catalog().descriptors() {
        let owner = registry
            .acquire(
                launch(&entry),
                root.path().to_owned(),
                root.path(),
                ProviderPurpose::Discovery,
            )
            .unwrap();
        let adapter = owner.adapter();
        let Poll::Ready(Ok(report)) = adapter.capabilities(None).as_mut().poll(&mut context) else {
            panic!("{} requires asynchronous discovery", entry.id.as_str());
        };
        assert_eq!(report.provider, entry.id);
        assert_eq!(report.source, CapabilitySource::Registration);
        if entry.selectable {
            assert!(report.supports(CapabilityId::LiveFork));
            assert_eq!(
                report.supports(CapabilityId::InstructionCatalog),
                matches!(entry.id.as_str(), "claude" | "copilot")
            );
            for id in [
                CapabilityId::ChildReplay,
                CapabilityId::ChildInterrupt,
                CapabilityId::ShellTimeout,
                CapabilityId::McpTimeout,
            ] {
                let row = report.capability.iter().find(|row| row.id == id).unwrap();
                assert_eq!(row.support, Support::Unsupported);
                assert_eq!(row.unavailable, Some(UnavailableReason::Unsupported));
            }
            assert_eq!(
                report.supports(CapabilityId::NativeFork),
                entry.id.as_str() != "antigravity"
            );
            let isolation = report
                .capability
                .iter()
                .find(|row| row.id == CapabilityId::MainToolIsolation)
                .expect("every provider reports Main tool isolation");
            assert!(entry.capability.integration.native_delegation);
            match entry.id.as_str() {
                "antigravity" => {
                    assert_eq!(isolation.support, Support::Unsupported);
                    assert_eq!(isolation.unavailable, Some(UnavailableReason::Disabled));
                }
                "copilot" => {
                    assert_eq!(isolation.method, CapabilityMethod::Forge);
                    assert!(matches!(isolation.support, Support::Limited { .. }));
                }
                "claude" | "codex" => {
                    assert_eq!(isolation.method, CapabilityMethod::Forge);
                    assert_eq!(isolation.support, Support::Supported);
                }
                _ => panic!("missing isolation contract for {}", entry.id.as_str()),
            }
            assert!(
                isolation
                    .explanation
                    .as_ref()
                    .is_some_and(|text| !text.is_empty())
            );
            // Registration has no active session toggle.
            assert!(!report.supports(CapabilityId::NativeSpawn));
            assert!(report.capability.iter().any(|row| {
                row.id == CapabilityId::NativeSpawn
                    && row.unavailable.is_some()
                    && row
                        .explanation
                        .as_ref()
                        .is_some_and(|text| !text.is_empty())
            }));
        }
        let ids = report
            .capability
            .iter()
            .map(|entry| entry.id)
            .collect::<std::collections::HashSet<_>>();
        assert_eq!(ids.len(), report.capability.len());
        assert!(report.support(CapabilityId::ChildToolExclusion).is_some());
        for id in [
            CapabilityId::ProviderMultiplexing,
            CapabilityId::LiveForkAdoption,
        ] {
            let supported = !entry.selectable
                || (id == CapabilityId::ProviderMultiplexing
                    && matches!(entry.id.as_str(), "codex" | "copilot"));
            assert_eq!(report.supports(id), supported);
            assert!(report.support(id).is_some());
        }
        assert!(matches!(
            adapter
                .capabilities(Some(&foreign))
                .as_mut()
                .poll(&mut context),
            Poll::Ready(Err(_))
        ));
    }
}

/// Compatible purposes share one construction, even when requested by concurrent callers.
#[test]
fn compatible_purposes_share_one_start_and_failed_starts_retry() {
    use forge_provider_api::{ProviderError, ProviderFailureKind, ProviderOperation};
    let starts = Arc::new(AtomicUsize::new(0));
    let registry = ProviderInstanceRegistry::new(ProviderSource::new(catalog(), {
        let starts = starts.clone();
        move |launch, root, _| {
            if starts.fetch_add(1, Ordering::Relaxed) == 0 {
                return Err(ProviderError::failure(
                    ProviderOperation::ThreadOpen,
                    ProviderFailureKind::Initialization,
                ));
            }
            let definition = &forge_provider_mock::REGISTRATION;
            (definition.create)(launch, root, Default::default())
        }
    }));
    let root = tempfile::tempdir().unwrap();
    let root = root.path();
    let launch = ProviderLaunch {
        kind: ProviderId::new("mock").unwrap(),
        command: vec![],
    };
    let acquire = |purpose| registry.acquire(launch.clone(), root.to_owned(), root, purpose);
    assert!(acquire(ProviderPurpose::Session).is_err());
    let barrier = Barrier::new(2);
    let (session, generation) = std::thread::scope(|scope| {
        let session = scope.spawn(|| {
            barrier.wait();
            acquire(ProviderPurpose::Session).unwrap()
        });
        barrier.wait();
        let generation = acquire(ProviderPurpose::Generation).unwrap();
        (session.join().unwrap(), generation)
    });
    assert!(Arc::ptr_eq(session.adapter(), generation.adapter()));
    assert_eq!(starts.load(Ordering::Relaxed), 2);
}

/// Compare launch compatibility and dedicated allocation without opening a native CLI.
#[test]
fn incompatible_launches_keep_independent_owners() {
    let registry = ProviderInstanceRegistry::from(catalog());
    let root = tempfile::tempdir().unwrap();
    let root = root.path();
    let launch = ProviderLaunch {
        kind: ProviderId::new("mock").unwrap(),
        command: vec![],
    };
    let acquire = |launch, root: &std::path::Path, workspace: &std::path::Path| {
        registry
            .acquire(launch, root.to_owned(), workspace, ProviderPurpose::Session)
            .unwrap()
    };
    let reference = acquire(launch.clone(), root, root);
    let mut different = launch.clone();
    different.command.push("orchard".into());
    for sibling in [
        acquire(different, root, root),
        acquire(launch.clone(), &root.join("data"), root),
        acquire(launch, root, &root.join("workspace")),
    ] {
        assert!(!Arc::ptr_eq(reference.adapter(), sibling.adapter()));
    }
    for name in ["codex", "copilot", "claude", "antigravity"] {
        let launch = self::launch(&catalog().resolve(&ProviderId::new(name).unwrap()).unwrap());
        let session = acquire(launch.clone(), root, root);
        let sibling = acquire(launch, root, root);
        assert_eq!(
            Arc::ptr_eq(session.adapter(), sibling.adapter()),
            matches!(name, "codex" | "copilot"),
            "{name}",
        );
    }
}

/// A linked worktree's .git file bounds discovery even when a parent also holds config.
#[test]
fn native_sources_stop_at_the_worktree_and_keep_nearest_project_settings_last() {
    let directory = tempfile::tempdir().unwrap();
    let root = directory.path().join("garden");
    let workspace = root.join("plots");
    std::fs::create_dir_all(&workspace).unwrap();
    std::fs::write(root.join(".git"), "gitdir: ../metadata").unwrap();
    for (provider, relative) in [
        ("codex", ".codex/config.toml"),
        ("claude", ".mcp.json"),
        ("copilot", ".mcp.json"),
        ("antigravity", ".agents/mcp_config.json"),
    ] {
        let sources = catalog().native_sources(provider, &workspace, None);
        let files = sources
            .mcp
            .into_iter()
            .filter_map(|(path, scope)| (scope == Workspace).then_some(path))
            .collect::<Vec<_>>();
        assert_eq!(files, [root.join(relative), workspace.join(relative)]);
    }
}

/// Copilot uses a single workspace server file per folder, even when both exist.
#[test]
fn copilot_workspace_servers_follow_native_precedence() {
    let directory = tempfile::tempdir().unwrap();
    let root = directory.path();
    std::fs::create_dir(root.join(".github")).unwrap();
    let fallback = root.join(".github/mcp.json");
    let primary = root.join(".mcp.json");
    let sources = || catalog().native_sources("copilot", root, None);
    std::fs::write(&fallback, []).unwrap();
    assert!(sources().mcp.contains(&(fallback.clone(), Workspace)));
    std::fs::write(&primary, []).unwrap();
    let configured = sources();
    assert!(configured.mcp.contains(&(primary, Workspace)));
    assert!(!configured.mcp.contains(&(fallback, Workspace)));
}

/// Discovery belongs to the registered adapter, even under a host-defined identity.
#[test]
fn renamed_fixture_discovers_only_its_own_agent_files() {
    const FIXTURE: &[ProviderDefinition] = &[ProviderDefinition {
        id: "orchard",
        ..forge_provider_mock::REGISTRATION
    }];
    let fixture = ProviderCatalog::new(FIXTURE).unwrap();
    let directory = tempfile::tempdir().unwrap();
    let config = directory.path().join("personal");
    let workspace = directory.path().join("field");
    let personal = config.join("mock/agents");
    let project = workspace.join(".mock/agents");
    std::fs::create_dir_all(&personal).unwrap();
    std::fs::create_dir_all(&project).unwrap();
    std::fs::write(personal.join("harvest.md"), []).unwrap();
    std::fs::write(project.join("prune.md"), []).unwrap();
    std::fs::write(project.join("notes.txt"), []).unwrap();
    let sources = fixture.native_sources("orchard", &workspace, Some(&config));
    assert_eq!(
        sources.agent_definition_list().unwrap(),
        [
            (personal.join("harvest.md"), Global),
            (project.join("prune.md"), Workspace)
        ]
    );
    let missing = fixture.native_sources("mock", &workspace, Some(&config));
    assert!(missing.agents.is_empty() && missing.skills.is_empty() && missing.mcp.is_empty());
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
    let registry = ProviderInstanceRegistry::from(catalog());
    for entry in catalog().descriptors() {
        for purpose in [
            ProviderPurpose::Session,
            ProviderPurpose::Generation,
            ProviderPurpose::Discovery,
        ] {
            let lease = registry
                .acquire(launch(&entry), root.path().to_owned(), root.path(), purpose)
                .unwrap();
            let owner = lease.registered();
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
        let registry = ProviderInstanceRegistry::from(catalog());
        for purpose in [
            ProviderPurpose::Session,
            ProviderPurpose::Generation,
            ProviderPurpose::Discovery,
        ] {
            let launch = ProviderLaunch {
                kind: id.clone(),
                command: vec![],
            };
            assert!(
                registry
                    .acquire(
                        launch,
                        Default::default(),
                        std::path::Path::new(""),
                        purpose
                    )
                    .is_err()
            );
        }
    }
}

/// Exercise the same selectable providers and launch metadata with no native processes.
#[test]
fn harness_fixtures_keep_the_host_catalog_and_use_scripted_owners() {
    let fixtures = forge_provider_fixtures::catalog();
    assert_eq!(fixtures.descriptors(), catalog().descriptors());
    assert_eq!(fixtures.default_id(), catalog().default_id());
    assert_eq!(
        fixtures.background_default_id(),
        catalog().background_default_id()
    );
    let root = tempfile::tempdir().unwrap();
    let registry = ProviderInstanceRegistry::from(fixtures);
    for entry in fixtures.descriptors() {
        let owner = registry
            .acquire(
                launch(&entry),
                root.path().to_owned(),
                root.path(),
                ProviderPurpose::Session,
            )
            .unwrap();
        let owner = owner.registered();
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
