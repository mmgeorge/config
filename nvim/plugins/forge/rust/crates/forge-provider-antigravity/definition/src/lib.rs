//! Antigravity identity, capabilities and launch constraints.

mod features;

use forge_provider_api::catalog::ResourceScope::{Global, Workspace};
use forge_provider_api::discovery::NativeSources;
use forge_provider_api::{
    ProviderCapability, ProviderIntegration,
    approval::ApprovalMode,
    capability::{
        CapabilityApplication::RestartProcess, CapabilityId, CapabilityRestriction,
        FeatureLimitation, Support,
    },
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
            "Delegation is available in interactive sessions when the selected model exposes it.",
        )
    } else {
        Capability::unavailable(
            Id::NativeSpawn,
            Reason::Disabled,
            "Enable agents and restart the interactive session.",
        )
    };
    spawn.application = RestartProcess;
    let mut replay = Capability::unavailable(
        Id::ChildReplay,
        Reason::Unsupported,
        "Forge cannot reopen a child's timeline from ACP history.",
    );
    if native_agents && reports_children {
        replay = replay.with_workaround(
            "During live observation, Forge can recover a final reply from a fresh log linked to the child.",
        );
    }
    manifest.report(
        binding,
        "ACP",
        [
            Capability::unavailable(
                Id::ProviderMultiplexing,
                Reason::Unsupported,
                "Each conversation runs with its own ACP client and profile.",
            ),
            Capability::unavailable(
                Id::IndependentTermination,
                Reason::Unsupported,
                "ACP has no force-stop request for one session on a shared client.",
            )
            .with_workaround("If cancellation fails, Forge can stop the conversation's dedicated ACP process."),
            Capability::unavailable(
                Id::LiveForkAdoption,
                Reason::Unsupported,
                "Forge closes the ACP fork before using it.",
            )
            .with_workaround("Forge resumes the copy in a separate session when ACP supports forking."),
            Capability::unavailable(
                Id::MainToolIsolation,
                Reason::Disabled,
                "Forge cannot distinguish Main from a child on the shared MCP connection.",
            ),
            spawn,
            Capability::unavailable(
                Id::AgentCatalog,
                Reason::Unsupported,
                "Antigravity manages its roles outside Forge.",
            ),
            Capability::unavailable(
                Id::ChildCallerIdentity,
                Reason::Unsupported,
                "Shared MCP requests identify the session only.",
            ),
            Capability::unavailable(
                Id::ChildApproval,
                Reason::Unsupported,
                "Forge handles permissions for Main. Child sessions have no separate approval route.",
            ),
            Capability::unavailable(
                Id::ChildToolInheritance,
                Reason::Unsupported,
                "ACP gives Forge no way to pass its tool list to a child.",
            ),
            if native_agents && reports_children {
                Capability::limited(
                    Id::ChildActivity,
                    Method::Native,
                    Restriction::AttributedCallsOnly,
                    "Forge shows messages and tools for children announced by ACP.",
                )
            } else {
                Capability::unavailable(
                    Id::ChildActivity,
                    if native_agents { Reason::Unsupported } else { Reason::Disabled },
                    if native_agents {
                        "ACP must advertise child session events."
                    } else {
                        "Enable agents to collect child activity."
                    },
                )
            },
            replay,
            Capability::unavailable(
                Id::McpTimeout,
                Reason::Unsupported,
                "The native timeout also governs MCP connection and discovery.",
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
            native_agent_suppression: true,
            // The ACP agent definition fixes delegation tools when the session opens.
            applications: vec![(CapabilityId::NativeAgentSuppression, RestartProcess)],
            host_tool_endpoint: true,
            compact_tool_definitions: true,
            isolated_generation: true,
            tracked_submission: true,
            native_resources: true,
            limitations: vec![
                FeatureLimitation {
                    id: CapabilityId::NativeAgentSuppression,
                    support: Support::Limited {
                        restrictions: vec![CapabilityRestriction::StartupOnly],
                    },
                },
                FeatureLimitation {
                    id: CapabilityId::FileDiff,
                    support: Support::Limited {
                        restrictions: vec![CapabilityRestriction::UnstructuredDiffs],
                    },
                },
                FeatureLimitation {
                    id: CapabilityId::PermissionCallbacks,
                    support: Support::Limited {
                        restrictions: vec![CapabilityRestriction::EnterpriseTerminalPolicy],
                    },
                },
                FeatureLimitation {
                    id: CapabilityId::McpMutation,
                    support: Support::Unsupported,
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
