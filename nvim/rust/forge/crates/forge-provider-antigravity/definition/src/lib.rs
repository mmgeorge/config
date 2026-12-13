//! Antigravity identity, capabilities and launch constraints.

mod features;

use forge_provider_api::{
    ProviderCapability, ProviderIntegration,
    approval::ApprovalMode,
    capability::{CapabilityId, CapabilityRestriction, FeatureLimitation, Support},
    catalog::CatalogCapability,
    registration::{ProviderDefinition, ProviderFactory},
    session::{McpLaunch, McpTransport},
};

/// Bind this adapter's declaration to the factory supplied by the caller.
pub const fn definition(create: ProviderFactory) -> ProviderDefinition {
    ProviderDefinition {
        id: "antigravity",
        features: features::FEATURES,
        label: "Antigravity",
        detail: "Bundled Antigravity CLI ACP server",
        selectable: true,
        aliases: &["agy"],
        command: &["agy", "acp", "--process-per-session"],
        background_generation: None,
        capability,
        create,
        mcp_launch_incompatibility,
    }
}

/// Declare support before any runtime restrictions apply.
fn capability() -> ProviderCapability {
    let approvals = vec![ApprovalMode::Ask, ApprovalMode::Deny, ApprovalMode::Allow];
    let catalog = CatalogCapability {
        skill: true,
        mcp: true,
    };
    ProviderCapability {
        integration: ProviderIntegration {
            host_tool_endpoint: true,
            compact_tool_definitions: true,
            isolated_generation: true,
            tracked_submission: true,
            resource_target: Some("antigravity-cli".into()),
            limitations: vec![
                FeatureLimitation {
                    id: CapabilityId::FileDiff,
                    support: Support::Limited {
                        restrictions: vec![CapabilityRestriction::UnstructuredDiffs],
                    },
                    application: None,
                },
                FeatureLimitation {
                    id: CapabilityId::PermissionCallbacks,
                    support: Support::Limited {
                        restrictions: vec![CapabilityRestriction::EnterpriseTerminalPolicy],
                    },
                    application: None,
                },
                FeatureLimitation {
                    id: CapabilityId::SkillCatalog,
                    support: Support::Limited {
                        restrictions: vec![CapabilityRestriction::InheritedSkills],
                    },
                    application: None,
                },
                FeatureLimitation {
                    id: CapabilityId::SkillMutation,
                    support: Support::Unsupported,
                    application: None,
                },
                FeatureLimitation {
                    id: CapabilityId::McpMutation,
                    support: Support::Unsupported,
                    application: None,
                },
            ],
            ..Default::default()
        },
        native_steer: true,
        model_selection: true,
        effort_selection: true,
        permission_control: true,
        catalog,
        approval_mode_list: approvals,
        ..Default::default()
    }
}

/// Describe the first launch option an Antigravity session cannot honor.
pub fn mcp_launch_incompatibility(launch: &McpLaunch) -> Option<&'static str> {
    if matches!(launch.transport, McpTransport::Sse { .. }) {
        Some(
            "Antigravity requires stdio or Streamable HTTP. Replace legacy SSE in the MCP definition",
        )
    } else if launch.timeout.is_some() {
        Some(
            "Antigravity does not support a per-server timeout. Remove the timeout from the MCP definition",
        )
    } else if launch.working_directory.is_some() {
        Some(
            "Antigravity uses the workspace for stdio servers. Remove the working directory from the MCP definition",
        )
    } else if matches!(
        launch.tools,
        Some(forge_provider_api::session::McpToolSelection::Only(_))
    ) {
        Some("Antigravity cannot restrict a server to selected tools")
    } else {
        None
    }
}
