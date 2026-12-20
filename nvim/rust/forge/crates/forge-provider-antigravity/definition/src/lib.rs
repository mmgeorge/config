//! Antigravity identity, capabilities and launch constraints.

mod features;

use forge_provider_api::catalog::ResourceScope::{Global, Workspace};
use forge_provider_api::discovery::NativeSources;
use forge_provider_api::{
    ProviderCapability, ProviderIntegration,
    approval::ApprovalMode,
    capability::{CapabilityId, CapabilityRestriction, FeatureLimitation, Support},
    catalog::CatalogCapability,
    registration::{ProviderDefinition, ProviderFactory},
    session::{McpLaunch, McpTransport},
};
use std::path::Path;

/// Describe this transport's observable limits without starting a provider.
pub fn capability_report(
    manifest: forge_provider_api::CapabilityManifest,
    binding: Option<&forge_provider_api::BindingId>,
    native_agents: bool,
    reports_children: bool,
) -> forge_provider_api::CapabilityManifest {
    use forge_provider_api::capability::{
        Capability, CapabilityId as Id, CapabilityMethod as Method,
        CapabilityRestriction as Restriction, UnavailableReason as Reason,
    };
    let mut spawn = if native_agents {
        Capability::limited(
            Id::NativeSpawn,
            Method::Native,
            Restriction::SettledOnly,
            "The interactive profile permits delegation, but the selected model may omit the tools. Shared MCP calls use session authority, so children may call tools reserved for Main.",
        )
    } else {
        Capability::unavailable(
            Id::NativeSpawn,
            Reason::Disabled,
            "Enable agents in a durable interactive session to include delegation tools in the next ACP profile.",
        )
    };
    spawn.application = forge_provider_api::capability::CapabilityApplication::Restart;
    manifest.report(
        binding,
        "ACP",
        [
            Capability::unavailable(Id::ProviderMultiplexing, Reason::Unverified, "Forge uses a dedicated ACP client until concurrent sessions and independent cleanup are verified."),
            Capability::unavailable(Id::IndependentTermination, Reason::Unverified, "The adapter has no verified way to force collection of one ACP session on a shared client."),
            Capability::unavailable(Id::LiveForkAdoption, Reason::Unsupported, "The ACP adapter does not transfer an open fork target."),
            Capability::unavailable(
                Id::MainToolIsolation,
                Reason::Disabled,
                "The shared MCP endpoint cannot distinguish Main from a child. Children can invoke Main-only tools with the session's authority.",
            ),
            spawn,
            Capability::unavailable(
                Id::AgentCatalog,
                Reason::Unsupported,
                "Antigravity manages its own roles. Forge does not discover or edit their definitions.",
            ),
            Capability::unavailable(
                Id::ChildCallerIdentity,
                Reason::Unverified,
                "A request on the shared MCP endpoint does not establish which agent called the tool.",
            ),
            Capability::unavailable(
                Id::ChildApproval,
                Reason::Unverified,
                "Forge handles forwarded permission requests for the session. ACP may omit the requesting agent.",
            ),
            Capability::unavailable(
                Id::ChildToolInheritance,
                Reason::Unverified,
                "Native roles control MCP inheritance. Forge cannot verify the tools available to each child.",
            ),
            if native_agents && reports_children {
                Capability::limited(
                    Id::ChildActivity,
                    Method::Native,
                    Restriction::AttributedCallsOnly,
                    "Forge records messages and tools for sessions announced by the parent. ACP may omit the announcement or final state, leaving only partial activity.",
                )
            } else {
                Capability::unavailable(
                    Id::ChildActivity,
                    if native_agents { Reason::Unverified } else { Reason::Disabled },
                    "Child activity requires enabled delegation and negotiated ACP subagent notifications.",
                )
            },
            Capability::unavailable(
                Id::ChildReplay,
                Reason::Unverified,
                "Forge can recover a missing final reply from a fresh log linked by ACP. It cannot reopen an arbitrary child or reconstruct unreported tools from a descriptor.",
            ),
            Capability::unavailable(
                Id::McpTimeout,
                Reason::Unverified,
                "The native timeout also affects connection and discovery. Forge leaves it unchanged.",
            ),
        ],
    )
}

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
        allocation: forge_provider_api::registration::ProviderAllocation::Dedicated,
        create,
        mcp_launch_incompatibility,
    }
}

/// Locate native definitions without constructing the provider.
pub fn native_sources(workspace: &Path, _config: Option<&Path>) -> NativeSources {
    let mut sources = NativeSources {
        workspace_mcp_read_only: true,
        ..NativeSources::default()
    };
    let home = std::env::home_dir();
    if let Some(directory) = &home {
        sources
            .skills
            .push((directory.join(".agents/skills"), Global));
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
        sources
            .skills
            .push((directory.join("antigravity-cli/skills"), Global));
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
        skill: false,
        mcp: true,
    };
    ProviderCapability {
        integration: ProviderIntegration {
            native_delegation: true,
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
                    id: CapabilityId::McpMutation,
                    support: Support::Unsupported,
                    application: None,
                },
            ],
            ..Default::default()
        },
        live_fork: true,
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
