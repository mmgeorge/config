//! Copilot identity, capabilities and launch constraints.

mod features;

use forge_provider_api::catalog::ResourceScope::{Global, Workspace};
use forge_provider_api::discovery::{AgentFormat, NativeSources};
use forge_provider_api::{
    ProviderCapability, ProviderIntegration,
    approval::ApprovalMode,
    capability::{CapabilityApplication::ReopenSession, CapabilityId},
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
        Capability, CapabilityApplication as Application, CapabilityId as Id,
        CapabilityMethod as Method, CapabilityRestriction as Restriction,
        UnavailableReason as Reason,
    };
    manifest.report(
        binding,
        "Copilot SDK",
        [
            Capability::unavailable(
                Id::ProviderMultiplexing,
                Reason::Unsupported,
                "Each conversation runs with its own SDK runtime.",
            ),
            Capability::unavailable(
                Id::IndependentTermination,
                Reason::Unsupported,
                "Forced cleanup ends the SDK runtime.",
            )
            .with_workaround("Each conversation has a dedicated runtime, so cleanup leaves other conversations running."),
            Capability::unavailable(
                Id::LiveForkAdoption,
                Reason::Unsupported,
                "The SDK fork returns a history ID without an open session.",
            )
            .with_workaround("Forge resumes the copy with the new conversation's settings."),
            Capability::limited(
                Id::MainToolIsolation,
                Method::Forge,
                Restriction::AttributedCallsOnly,
                "Calls without a child identity can still reach Main-only tools.",
            )
            .with_workaround("Forge blocks Main-only tools on calls it can link to a child."),
            Capability::native(Id::InstructionCatalog, Application::Immediate),
            Capability::native(Id::InstructionSelection, ReopenSession),
            Capability::native(Id::AgentEnablement, Application::NextTurn),
            Capability::native(Id::AgentModel, Application::NextTurn),
            Capability::native(Id::AgentEffort, Application::NextTurn),
            Capability::limited(
                Id::AgentCatalog,
                Method::Native,
                Restriction::RoleMetadata,
                "Copilot lists workspace agents. Built-ins appear when the SDK supports listing them.",
            ),
            if native_agents {
                Capability::native(Id::NativeSpawn, Application::Idle)
            } else {
                Capability::unavailable(
                    Id::NativeSpawn,
                    Reason::Disabled,
                    "Enable agents in this interactive session.",
                )
            },
            Capability::limited(
                Id::ChildApproval,
                Method::Native,
                Restriction::PermissionCallbacksOnly,
                "Forge shows requests Copilot forwards. A request may omit the child who made it.",
            ),
            Capability::limited(
                Id::ChildToolInheritance,
                Method::Native,
                Restriction::RoleMetadata,
                "Copilot roles choose which registered tools they inherit.",
            ),
            Capability::limited(
                Id::ChildCallerIdentity,
                Method::EventCorrelation,
                Restriction::AttributedCallsOnly,
                "Some tool calls arrive without a child identity.",
            )
            .with_workaround("Forge can match a call to a child by its SDK agent ID or a related tool event."),
            Capability::limited(
                Id::ChildActivity,
                Method::EventCorrelation,
                Restriction::AttributedCallsOnly,
                "Detached or unlabeled child activity can be missing.",
            )
            .with_workaround("Forge links events to the child's original launch."),
            Capability::unavailable(
                Id::ChildReplay,
                Reason::Unsupported,
                "Forge cannot reopen a child's timeline from SDK history.",
            )
            .with_workaround("While the session is open, Forge can fill in a partial reply from matching history."),
        ],
    )
}

/// Bind this adapter's declaration to the factory supplied by the caller.
pub const fn definition(create: ProviderFactory) -> ProviderDefinition {
    ProviderDefinition {
        id: "copilot",
        features: features::FEATURES,
        label: "Copilot CLI",
        detail: "GitHub Copilot SDK",
        selectable: true,
        aliases: &[],
        command: &[],
        background_generation: Some(BackgroundGenerationDefaults {
            model: "gpt-6-luna",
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
    let home = std::env::home_dir();
    let personal = home.as_ref().map(|root| root.join(".copilot"));
    let configured = NativeSources::configured_directory("COPILOT_HOME");
    if (configured.is_none() || configured == personal)
        && let Some(home) = home
    {
        sources.skills.push((home.join(".agents/skills"), Global));
    }
    if let Some(directory) = configured.or(personal) {
        sources.include(&directory, Global, "mcp-config.json");
    }

    // Copilot searches each directory kind across the whole repository before the next.
    let layers = NativeSources::workspace_layers(workspace);
    for directory in [".claude/skills", ".agents/skills", ".github/skills"] {
        for layer in &layers {
            sources.skills.push((layer.join(directory), Workspace));
        }
    }
    for directory in [".claude/agents", ".github/agents"] {
        for layer in &layers {
            sources.agents.push((layer.join(directory), Workspace));
        }
    }
    for layer in layers {
        let primary = layer.join(".mcp.json");
        let fallback = layer.join(".github/mcp.json");
        let source = if !primary.is_file() && fallback.is_file() {
            fallback
        } else {
            primary
        };
        sources.mcp.push((source, Workspace));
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
            terminal_termination: true,
            native_agent_suppression: true,
            native_delegation: true,
            mcp_runtime_status: true,
            mcp_tool_catalog: true,
            tracked_submission: true,
            native_resources: true,
            // The SDK refreshes the session for access and resource changes.
            applications: vec![
                (CapabilityId::FilesystemAccess, ReopenSession),
                (CapabilityId::NativeAgentSuppression, ReopenSession),
                (CapabilityId::SkillMutation, ReopenSession),
                (CapabilityId::McpMutation, ReopenSession),
            ],
            ..Default::default()
        },
        native_fork: true,
        live_fork: true,
        native_compact: true,
        compaction: CompactionCapability {
            lifecycle: true,
            background: true,
            summary: true,
            metrics: true,
        },
        native_steer: true,
        native_turn_rollback: true,
        native_conversation_rewind: true,
        model_selection: true,
        effort_selection: true,
        permission_control: true,
        background_terminals: true,
        approval_mode_list: approvals,
        agent: Default::default(),
        catalog,
        ..Default::default()
    }
}
