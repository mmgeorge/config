//! Codex identity, capabilities and launch constraints.

mod features;

use forge_provider_api::catalog::ResourceScope::{Global, Workspace};
use forge_provider_api::discovery::{AgentFormat, NativeSources};
use forge_provider_api::{
    ProviderCapability, ProviderIntegration,
    approval::ApprovalMode,
    capability::{
        CapabilityApplication::ReopenSession, CapabilityId, CapabilityRestriction,
        FeatureLimitation, Support,
    },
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
    let role_preference = |id| {
        let mut preference = Capability::limited(
            id,
            Method::TemporaryConfiguration,
            Restriction::CustomRoleFiles,
            "Applies to custom roles with a unique name and a matching role file.",
        )
        .with_workaround("Forge writes the preference to a private copy of the role configuration when opening or resuming with agents enabled.");
        preference.application = ReopenSession;
        preference
    };
    let mut report = manifest.report(
        binding,
        "App Server V2",
        [
            Capability::unavailable(
                Id::ProviderMultiplexing,
                Reason::Unsupported,
                "Forge opens a separate app-server process for each conversation.",
            ),
            Capability::unavailable(
                Id::IndependentTermination,
                Reason::Unsupported,
                "Forced cleanup ends the app-server process and all the work it owns.",
            ),
            Capability::unavailable(
                Id::LiveForkAdoption,
                Reason::Unsupported,
                "A native fork restores the source tool list and cannot replace it with the target's.",
            )
            .with_workaround("Forge releases the fork's writer and resumes the copied history with the target's tools."),
            role_preference(Id::AgentModel),
            role_preference(Id::AgentEffort),
            Capability::forge(
                Id::MainToolIsolation,
                "Children can see the full tool list.",
            )
            .with_workaround("Forge checks the calling thread and turn before running Main-only tools."),
            Capability::unavailable(
                Id::NativeSpawn,
                Reason::Disabled,
                "Enable agents in an interactive session with a V2-capable model.",
            ),
            Capability::limited(
                Id::AgentCatalog,
                Method::FileScan,
                Restriction::CustomRoleFiles,
                "Built-in and config-only roles may be missing. Presence does not indicate enablement.",
            )
            .with_workaround("Forge scans custom TOML role files to build the list."),
            Capability::unavailable(
                Id::AgentEnablement,
                Reason::Unsupported,
                "Codex can disable delegation as a whole. It has no per-role switch.",
            ),
            Capability::unavailable(
                Id::ChildToolInheritance,
                Reason::Disabled,
                "Enable agents with a V2-capable model to share Forge tools with children.",
            ),
            Capability::unavailable(
                Id::ChildToolExclusion,
                Reason::Unsupported,
                "Codex gives children the full registered tool list.",
            ),
            Capability::unavailable(
                Id::ChildCallerIdentity,
                Reason::Disabled,
                "Enable agents to identify child tool callers.",
            ),
            Capability::unavailable(
                Id::ChildApproval,
                Reason::Disabled,
                "Enable agents to receive their approval requests.",
            ),
            Capability::unavailable(
                Id::ChildActivity,
                Reason::Disabled,
                "Enable agents to see their activity.",
            ),
            Capability::unavailable(
                Id::ChildEditAttribution,
                Reason::Disabled,
                "Enable agents to attribute edits to them.",
            ),
            Capability::unavailable(
                Id::ChildReplay,
                Reason::Unsupported,
                "Forge cannot reload a child's complete activity from history.",
            )
            .with_workaround("During the parent turn, Forge can recover a missing final reply from a linked, saved child turn."),
            Capability::unavailable(
                Id::ChildInterrupt,
                Reason::Unsupported,
                "Forge stops the parent and its active children together.",
            ),
        ],
    );
    if native_agents {
        for (id, explanation, workaround) in [
            (
                Id::NativeSpawn,
                "Codex can launch children while Main continues working.",
                None,
            ),
            (
                Id::ChildToolInheritance,
                "Children inherit the entire list of registered Forge tools.",
                None,
            ),
            (
                Id::ChildCallerIdentity,
                "Requests without a known child identity are rejected.",
                Some("Forge checks the thread and turn on each tool request."),
            ),
            (
                Id::ChildActivity,
                "Forge shows live child messages and tool activity.",
                Some("Forge matches live events to the child thread and turn."),
            ),
            (
                Id::ChildApproval,
                "Forge handles the approval requests Codex forwards.",
                None,
            ),
            (
                Id::ChildEditAttribution,
                "Shell changes may have no author.",
                Some("Forge matches file-change events to the child thread and turn."),
            ),
        ] {
            if let Some(entry) = report.capability.iter_mut().find(|entry| entry.id == id) {
                entry.support = Support::Supported;
                entry.unavailable = None;
                entry.explanation = Some(explanation.to_owned());
                if let Some(workaround) = workaround {
                    entry.method = Method::EventCorrelation;
                    entry.workaround = Some(workaround.to_owned());
                }
            }
        }
    }
    report
}

/// Bind this adapter's declaration to the factory supplied by the caller.
pub const fn definition(create: ProviderFactory) -> ProviderDefinition {
    ProviderDefinition {
        id: "codex",
        features: features::FEATURES,
        label: "Codex CLI",
        detail: "OpenAI Codex app-server",
        selectable: true,
        aliases: &[],
        command: &["codex", "app-server"],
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
        agent_format: Some(AgentFormat::Toml),
        runtime_mcp_read_only: true,
        ..NativeSources::default()
    };
    let home = std::env::home_dir();
    if let Some(directory) = &home {
        sources
            .skills
            .push((directory.join(".agents/skills"), Global));
    }
    if let Some(directory) = NativeSources::configured_directory("CODEX_HOME")
        .or_else(|| home.map(|root| root.join(".codex")))
    {
        sources.include(&directory, Global, "config.toml");
    }
    for directory in NativeSources::workspace_layers(workspace) {
        sources
            .skills
            .push((directory.join(".agents/skills"), Workspace));
        sources
            .agents
            .push((directory.join(".codex/agents"), Workspace));
        sources
            .mcp
            .push((directory.join(".codex/config.toml"), Workspace));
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
            context_channel: forge_provider_api::forge::ContextChannel::DeveloperMessage,
            isolation_modes: if cfg!(windows) {
                vec![
                    forge_provider_api::model::IsolationMode { id: "elevated".into(), label: "Elevated".into(), description: "Dedicated low-privilege users and filesystem ACLs. Setup needs admin approval; sandboxed commands do not run as administrator.".into() },
                    forge_provider_api::model::IsolationMode { id: "unelevated".into(), label: "Unelevated".into(), description: "Restricted token for the current user without admin setup. Weaker network isolation; denied-read paths are unsupported.".into() },
                    forge_provider_api::model::IsolationMode { id: "mxc".into(), label: "MXC".into(), description: "Prefer Microsoft Execution Containers where supported; falls back to Elevated. Child processes stop when the command exits.".into() },
                ]
            } else {
                Vec::new()
            },
            // Configure releases the native writer and starts or resumes a thread on the same server.
            applications: vec![
                (CapabilityId::ModelSelection, ReopenSession),
                (CapabilityId::EffortSelection, ReopenSession),
                (CapabilityId::FastMode, ReopenSession),
                (CapabilityId::UltrafastMode, ReopenSession),
                (CapabilityId::FilesystemAccess, ReopenSession),
                (CapabilityId::OsSandbox, ReopenSession),
                (CapabilityId::NativeAgentSuppression, ReopenSession),
                (CapabilityId::SkillMutation, ReopenSession),
                (CapabilityId::McpMutation, ReopenSession),
            ],
            limitations: vec![FeatureLimitation {
                id: CapabilityId::FilesystemAccess,
                support: Support::Limited {
                    restrictions: vec![
                        CapabilityRestriction::PermissionCallbacksOnly,
                        CapabilityRestriction::UnconfinedReads,
                    ],
                },
            }],
            ..Default::default()
        },
        os_sandbox: true,
        native_fork: true,
        live_fork: true,
        native_compact: true,
        compaction: CompactionCapability {
            lifecycle: true,
            background: false,
            summary: false,
            metrics: false,
        },
        native_steer: true,
        native_turn_rollback: true,
        native_conversation_rewind: true,
        conversation_rewind_requires_checkpoint: false,
        conversation_rewind_stops_at_compaction: false,
        model_selection: true,
        effort_selection: true,
        fast_mode: true,
        ultrafast_mode: true,
        permission_control: true,
        background_terminals: true,
        approval_mode_list: approvals,
        agent: Default::default(),
        catalog,
    }
}
