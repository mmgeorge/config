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
        Capability, CapabilityApplication as Application, CapabilityId as Id, CapabilityMethod as Method,
        CapabilityRestriction as Restriction, UnavailableReason as Reason,
    };
    manifest.report(
        binding,
        "Stream JSON",
        [
            Capability::unavailable(
                Id::ProviderMultiplexing,
                Reason::Unsupported,
                "Each conversation runs in its own Claude CLI process.",
            ),
            Capability::unavailable(
                Id::IndependentTermination,
                Reason::Unsupported,
                "Forced cleanup ends the Claude CLI process for the conversation.",
            ),
            Capability::unavailable(
                Id::LiveForkAdoption,
                Reason::Unsupported,
                "The fork leaves the new session closed after copying its history.",
            )
            .with_workaround("Forge starts a new process with the copied history."),
            Capability::native(Id::InstructionCatalog, Application::Immediate),
            Capability::forge(
                Id::MainToolIsolation,
                "Only Main can run these tools.",
            )
            .with_workaround("Forge checks the originating Agent call during tool discovery and dispatch."),
            if native_agents {
                Capability::limited(
                    Id::NativeSpawn,
                    Method::Native,
                    Restriction::RoleMetadata,
                    "Supports foreground agents within their role permissions.",
                )
            } else {
                Capability::unavailable(
                    Id::NativeSpawn,
                    Reason::Disabled,
                "Enable agents in an interactive session to launch foreground agents.",
                )
            },
            Capability::limited(
                Id::AgentCatalog,
                Method::Native,
                Restriction::RoleMetadata,
                "Claude lists role metadata at startup. Its permissions still govern which roles can run.",
            ),
            Capability::limited(
                Id::AgentEnablement,
                Method::Forge,
                Restriction::RoleMetadata,
                "Enabled roles still need permission from Claude.",
            )
            .with_workaround("Forge blocks disabled roles in Claude's Agent hook."),
            Capability::limited(
                Id::AgentModel,
                Method::Forge,
                Restriction::RoleMetadata,
                "Applies to named foreground agents. Forked agents inherit the parent's model.",
            )
            .with_workaround("Forge supplies the model family on the Agent call. Claude still applies the role's permissions and hooks."),
            Capability::limited(
                Id::AgentEffort,
                Method::Forge,
                Restriction::RoleMetadata,
                "An explicit effort takes precedence. Forked agents inherit the parent's effort.",
            )
            .with_workaround("Forge supplies the default effort on foreground Agent calls."),
            Capability::limited(
                Id::ChildToolInheritance,
                Method::Native,
                Restriction::RoleMetadata,
                "Foreground agents inherit Forge tools within their role permissions.",
            ),
            Capability::limited(
                Id::ChildCallerIdentity,
                Method::EventCorrelation,
                Restriction::PermissionCallbacksOnly,
                "Forge rejects requests it cannot link to a child during permission checks.",
            )
            .with_workaround("Forge matches the live tool request to its originating Agent call."),
            Capability::limited(
                Id::ChildApproval,
                Method::EventCorrelation,
                Restriction::PermissionCallbacksOnly,
                "Forge can ask about requests Claude forwards. Claude also applies role permissions locally.",
            )
            .with_workaround("Forge links forwarded requests to the originating Agent call."),
            Capability::limited(
                Id::ChildActivity,
                Method::EventCorrelation,
                Restriction::RoleMetadata,
                "Forge shows the messages and tool results Claude forwards for foreground agents.",
            )
            .with_workaround("Forge matches forwarded events to the originating Agent call."),
            if native_agents {
                Capability::limited(
                    Id::ChildEditAttribution,
                    Method::EventCorrelation,
                    Restriction::UnstructuredDiffs,
                    "Shows edits when Claude includes structured changes in a child's tool result.",
                )
                .with_workaround("Forge matches the edit result to the originating Agent call.")
            } else {
                Capability::unavailable(
                    Id::ChildEditAttribution,
                    Reason::Disabled,
                    "Enable agents to attribute edits to them.",
                )
            },
            Capability::unavailable(
                Id::ChildReplay,
                Reason::Unsupported,
                "Forge cannot reopen a child's transcript.",
            )
            .with_workaround("During live observation, Forge can recover a missing reply from a completed Agent result linked to one foreground child."),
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
