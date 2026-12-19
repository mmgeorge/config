//! Antigravity identity, capabilities and launch constraints.

mod features;

use forge_provider_api::catalog::ResourceScope::{Global, Workspace};
use forge_provider_api::discovery::{AgentFormat, NativeSources};
use std::path::Path;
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
        native_sources,
        create,
        mcp_launch_incompatibility,
    }
}

/// Locate native definitions without constructing the provider.
pub fn native_sources(workspace: &Path, _config: Option<&Path>) -> NativeSources {
    let mut sources = NativeSources {
        agent_format: Some(AgentFormat::Markdown),
        workspace_mcp_read_only: true,
        ..NativeSources::default()
    };
    let home = std::env::home_dir();
    if let Some(directory) = &home {
        sources.skills.push((directory.join(".agents/skills"), Global));
    }
    let configured = NativeSources::configured_directory("ANTIGRAVITY_GEMINI_DIR")
        .unwrap_or_else(|| ".gemini".into());
    let personal = if configured.is_absolute() {
        Some(configured)
    } else {
        home.map(|root| root.join(configured))
    };
    if let Some(directory) = personal {
        sources.include(&directory.join("config"), Global, "mcp_config.json");
        sources.skills.push((directory.join("skills"), Global));
        sources.skills.push((directory.join("antigravity-cli/skills"), Global));
    }
    for directory in NativeSources::workspace_layers(workspace) {
        sources.include(&directory.join(".agents"), Workspace, "mcp_config.json");
    }
    sources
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
            native_resources: true,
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
