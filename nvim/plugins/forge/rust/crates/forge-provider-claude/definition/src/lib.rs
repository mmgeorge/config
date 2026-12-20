//! Claude identity, capabilities and launch constraints.

mod features;

use forge_provider_api::catalog::ResourceScope::{Global, Workspace};
use forge_provider_api::discovery::{AgentFormat, NativeSources};
use forge_provider_api::{
    ProviderCapability, ProviderIntegration,
    approval::ApprovalMode,
    capability::{CapabilityApplication, CapabilityId, FeatureLimitation, Support},
    catalog::CatalogCapability,
    compaction::CompactionCapability,
    registration::{BackgroundGenerationDefaults, ProviderDefinition, ProviderFactory},
};
use std::path::Path;

/// Describe this transport's observable limits without starting a provider.
pub fn capability_report(
    manifest: forge_provider_api::CapabilityManifest,
    binding: Option<&forge_provider_api::BindingId>,
    native_agents: bool,
) -> forge_provider_api::CapabilityManifest {
    use forge_provider_api::capability::{
        Capability, CapabilityId as Id, CapabilityMethod as Method,
        CapabilityRestriction as Restriction, UnavailableReason as Reason,
    };
    manifest.report(
        binding,
        "Stream JSON",
        [
            Capability::unavailable(Id::ProviderMultiplexing, Reason::Unsupported, "Stream JSON uses a dedicated CLI process per conversation."),
            Capability::unavailable(Id::IndependentTermination, Reason::Unsupported, "Force collection ends this conversation's dedicated CLI process."),
            Capability::unavailable(Id::LiveForkAdoption, Reason::Unsupported, "Stream JSON does not transfer an open target through a provider fork."),
            Capability::forge(
                Id::MainToolIsolation,
                "Forge checks the linked Agent tool use and rejects Main-only tools during discovery or dispatch.",
            ),
            if native_agents {
                Capability::limited(
                    Id::NativeSpawn,
                    Method::Native,
                    Restriction::RoleMetadata,
                    "Foreground Agent calls only. Main can run checks while children work. Role restrictions still apply.",
                )
            } else {
                Capability::unavailable(
                    Id::NativeSpawn,
                    Reason::Disabled,
                    "Enable agents in an interactive session to allow foreground Agent calls.",
                )
            },
            Capability::limited(
                Id::AgentCatalog,
                Method::Native,
                Restriction::RoleMetadata,
                "Claude reports role metadata during initialization. A listed role may still be denied.",
            ),
            Capability::limited(
                Id::AgentEnablement,
                Method::Forge,
                Restriction::RoleMetadata,
                "Forge denies disabled names in Claude's Agent hook. Enabling a name removes that restriction without overriding Claude's own denials.",
            ),
            Capability::limited(
                Id::AgentModel,
                Method::Forge,
                Restriction::RoleMetadata,
                "Forge sets the model family on a named foreground Agent call. Claude loads the original role, permissions and hooks. Forks inherit the parent model.",
            ),
            Capability::limited(
                Id::AgentEffort,
                Method::Forge,
                Restriction::RoleMetadata,
                "Forge supplies the default effort on foreground Agent calls. An explicit effort on the invocation takes precedence. Forks inherit the parent's effort.",
            ),
            Capability::limited(
                Id::ChildToolInheritance,
                Method::Native,
                Restriction::RoleMetadata,
                "Interactive foreground agents inherit SDK tools subject to each native role's permissions.",
            ),
            Capability::limited(
                Id::ChildCallerIdentity,
                Method::EventCorrelation,
                Restriction::PermissionCallbacksOnly,
                "Forge rejects calls without a matching live tool-use ID and verified agent link.",
            ),
            Capability::limited(
                Id::ChildApproval,
                Method::EventCorrelation,
                Restriction::PermissionCallbacksOnly,
                "Only forwarded requests reach Forge. Claude may apply its own role restrictions locally.",
            ),
            Capability::limited(
                Id::ChildActivity,
                Method::EventCorrelation,
                Restriction::RoleMetadata,
                "Forge links forwarded assistant blocks and tool results to foreground agents.",
            ),
            Capability::unavailable(
                Id::ChildReplay,
                Reason::Unverified,
                "Forge can fill a missing reply from a completed Agent result linked to one foreground child. Claude does not supply a verified transcript link for reopening the child later.",
            ),
        ],
    )
}

/// Bind this adapter's declaration to the factory supplied by the caller.
pub const fn definition(create: ProviderFactory) -> ProviderDefinition {
    ProviderDefinition {
        id: "claude",
        features: features::FEATURES,
        label: "Claude Code",
        detail: "Claude Code stream-json CLI",
        selectable: true,
        aliases: &[],
        command: &["claude"],
        background_generation: Some(BackgroundGenerationDefaults {
            model: "haiku",
            reasoning_effort: "low",
        }),
        capability,
        native_sources,
        allocation: forge_provider_api::registration::ProviderAllocation::Dedicated,
        create,
        mcp_launch_incompatibility: |_| None,
    }
}

/// Locate native definitions without constructing the provider.
fn native_sources(workspace: &Path, _config: Option<&Path>) -> NativeSources {
    let mut sources = NativeSources {
        agent_format: Some(AgentFormat::Markdown),
        ..NativeSources::default()
    };
    if let Some(directory) = NativeSources::configured_directory("CLAUDE_CONFIG_DIR") {
        sources.include(&directory, Global, ".claude.json");
    } else if let Some(home) = std::env::home_dir() {
        sources.skills.push((home.join(".claude/skills"), Global));
        sources.agents.push((home.join(".claude/agents"), Global));
        sources.mcp.push((home.join(".claude.json"), Global));
    }
    for directory in NativeSources::workspace_layers(workspace) {
        sources
            .skills
            .push((directory.join(".claude/skills"), Workspace));
        sources
            .agents
            .push((directory.join(".claude/agents"), Workspace));
        sources.mcp.push((directory.join(".mcp.json"), Workspace));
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
            background_generation: true,
            isolated_generation: true,
            tracked_submission: true,
            native_agent_suppression: true,
            native_delegation: true,
            mcp_runtime_status: true,
            mcp_tool_catalog: true,
            native_resources: true,
            // Claude replaces its CLI process, resuming the same session, when skills or MCP
            // servers change.
            limitations: vec![
                FeatureLimitation {
                    id: CapabilityId::SkillMutation,
                    support: Support::Supported,
                    application: Some(CapabilityApplication::Restart),
                },
                FeatureLimitation {
                    id: CapabilityId::McpMutation,
                    support: Support::Supported,
                    application: Some(CapabilityApplication::Restart),
                },
            ],
            ..Default::default()
        },
        native_fork: true,
        live_fork: true,
        native_compact: true,
        compaction: CompactionCapability {
            lifecycle: true,
            background: false,
            summary: true,
            metrics: true,
        },
        native_steer: true,
        native_conversation_rewind: true,
        // The CLI resumes only at a transcript entry, so it cannot rewind past every turn.
        conversation_rewind_requires_checkpoint: true,
        // A compaction boundary starts a new transcript chain, and the CLI resumes only at an
        // entry of the chain it loads, so no entry before the boundary can be resumed.
        conversation_rewind_stops_at_compaction: true,
        model_selection: true,
        effort_selection: true,
        permission_control: true,
        approval_mode_list: approvals,
        catalog,
        ..Default::default()
    }
}
