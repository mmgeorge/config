use forge_provider_api::capability::*;
use forge_provider_api::{ProviderCapability, ProviderIntegration};
use forge_provider_api::{ProviderDescriptor, ProviderId};

fn manifest(capability: ProviderCapability) -> CapabilityManifest {
    CapabilityManifest::from_descriptor(ProviderDescriptor {
        kind: ProviderId::new("test").expect("valid id"),
        label: "Test".into(),
        capability,
    })
}

fn selectable() -> ProviderCapability {
    ProviderCapability {
        model_selection: true,
        effort_selection: true,
        fast_mode: true,
        ultrafast_mode: true,
        catalog: forge_provider_api::catalog::CatalogCapability {
            skill: true,
            mcp: true,
        },
        ..Default::default()
    }
}

/// A delayed report must reflect a later consumed revocation and retain discovery limits.
#[test]
fn consumed_revocation_supersedes_report_without_losing_discovery_limits() {
    let binding = forge_provider_api::BindingId::new("plot").unwrap();
    let catalog = Capability::limited(
        CapabilityId::AgentCatalog,
        CapabilityMethod::FileScan,
        CapabilityRestriction::CustomRoleFiles,
        "Only local files are visible.",
    );
    let mut report = manifest(selectable()).report(Some(&binding), "fixture", [catalog]);
    let mut provider_manifest = manifest(selectable());
    provider_manifest.effective_revision = 2;
    provider_manifest.set_support(CapabilityId::EffortSelection, Support::Unsupported);
    report.apply_binding_capabilities(&provider_manifest).unwrap();
    assert!(!report.supports(CapabilityId::EffortSelection));
    assert!(report.supports(CapabilityId::AgentCatalog));
    assert!(report.apply_binding_capabilities(&manifest(selectable())).is_err());
    assert_eq!(report.effective_revision, 2);
    assert!(!report.supports(CapabilityId::EffortSelection));
}

#[test]
fn baseline_selection_and_resource_changes_settle() {
    let manifest = manifest(selectable());
    for id in [
        CapabilityId::ModelSelection,
        CapabilityId::EffortSelection,
        CapabilityId::FastMode,
        CapabilityId::UltrafastMode,
        CapabilityId::SkillMutation,
        CapabilityId::McpMutation,
        CapabilityId::FilesystemAccess,
    ] {
        assert_eq!(
            manifest.application(id),
            Some(CapabilityApplication::Idle),
            "{id:?}"
        );
    }
}

/// Keep unrelated capabilities settled when an adapter changes or disables skill mutation.
#[test]
fn application_respects_support_and_adapter_overrides() {
    for (support, expected) in [
        (Support::Supported, Some(CapabilityApplication::ReopenSession)),
        (Support::Unsupported, None),
    ] {
        let mut capability = selectable();
        capability.integration = ProviderIntegration {
            limitations: vec![FeatureLimitation {
                id: CapabilityId::SkillMutation,
                support,
            }],
            applications: vec![(CapabilityId::SkillMutation, CapabilityApplication::ReopenSession)],
            ..Default::default()
        };
        let manifest = manifest(capability);
        assert_eq!(manifest.application(CapabilityId::SkillMutation), expected);
        assert_eq!(
            manifest.application(CapabilityId::McpMutation),
            Some(CapabilityApplication::Idle)
        );
        assert_eq!(manifest.application(CapabilityId::NativeFork), None);
        assert_eq!(
            manifest.plan_configuration(&[CapabilityId::SkillMutation, CapabilityId::ModelSelection]),
            expected.unwrap_or(CapabilityApplication::Unsupported)
        );
    }
}
