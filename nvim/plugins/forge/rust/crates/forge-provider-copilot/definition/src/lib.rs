//! Copilot identity, capabilities and launch constraints.

mod features;

use forge_provider_api::catalog::ResourceScope::{Global, Workspace};
use forge_provider_api::discovery::{AgentFormat, NativeSources};
use forge_provider_api::{
    ProviderCapability, ProviderIntegration,
    approval::ApprovalMode,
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
            Capability::unavailable(Id::ProviderMultiplexing, Reason::Unverified, "Forge uses a dedicated SDK runtime because failed binding cleanup can invalidate its generation."),
            Capability::unavailable(Id::IndependentTermination, Reason::Unverified, "The adapter can retire the native generation during failed binding cleanup."),
            Capability::unavailable(Id::LiveForkAdoption, Reason::Unverified, "Forge resumes the copied history with the target's policy after collecting its temporary writer."),
            Capability::limited(
                Id::MainToolIsolation,
                Method::Forge,
                Restriction::AttributedCallsOnly,
                "Forge rejects Main-only tools for calls linked to a child. Unattributed calls may use Main's tools.",
            ),
            Capability::native(Id::InstructionCatalog, Application::Immediate),
            Capability::native(Id::InstructionSelection, Application::Settled),
            Capability::native(Id::AgentEnablement, Application::Settled),
            Capability::native(Id::AgentModel, Application::Settled),
            Capability::native(Id::AgentEffort, Application::Settled),
            Capability::limited(
                Id::AgentCatalog,
                Method::Native,
                Restriction::RoleMetadata,
                "The SDK discovers workspace agents. A live session can also list built-ins when its server supports that operation.",
            ),
            if native_agents {
                Capability::native(Id::NativeSpawn, Application::Settled)
            } else {
                Capability::unavailable(
                    Id::NativeSpawn,
                    Reason::Disabled,
                    "Enable agents in an interactive Copilot session.",
                )
            },
            Capability::limited(
                Id::ChildApproval,
                Method::Native,
                Restriction::PermissionCallbacksOnly,
                "Copilot forwards permission requests through the session. The SDK may omit the requesting agent.",
            ),
            Capability::limited(
                Id::ChildToolInheritance,
                Method::Native,
                Restriction::RoleMetadata,
                "Copilot roles can inherit registered tools subject to their native restrictions.",
            ),
            Capability::limited(
                Id::ChildCallerIdentity,
                Method::EventCorrelation,
                Restriction::AttributedCallsOnly,
                "Forge uses the SDK agent ID or a matching child tool event. Some calls have neither.",
            ),
            Capability::limited(
                Id::ChildActivity,
                Method::EventCorrelation,
                Restriction::AttributedCallsOnly,
                "Forge displays activity linked to a native launch. Detached or unattributed events may be missing.",
            ),
            Capability::unavailable(
                Id::ChildReplay,
                Reason::Unverified,
                "While the SDK session is active, Forge can complete a partial child reply from matching history. A wholly missing message or a closed session cannot be recovered this way.",
            ),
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
