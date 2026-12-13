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
            Some(CapabilityApplication::Settled),
            "{id:?}"
        );
    }
}

/// Keep unrelated capabilities settled when an adapter changes or disables skill mutation.
#[test]
fn application_respects_support_and_adapter_overrides() {
    for (support, expected) in [
        (Support::Supported, Some(CapabilityApplication::Restart)),
        (Support::Unsupported, None),
    ] {
        let mut capability = selectable();
        capability.integration = ProviderIntegration {
            limitations: vec![FeatureLimitation {
                id: CapabilityId::SkillMutation,
                support,
                application: Some(CapabilityApplication::Restart),
            }],
            ..Default::default()
        };
        let manifest = manifest(capability);
        assert_eq!(manifest.application(CapabilityId::SkillMutation), expected);
        assert_eq!(
            manifest.application(CapabilityId::McpMutation),
            Some(CapabilityApplication::Settled)
        );
        assert_eq!(manifest.application(CapabilityId::NativeFork), None);
    }
}
