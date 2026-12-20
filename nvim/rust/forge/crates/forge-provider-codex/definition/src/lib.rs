//! Codex identity, capabilities and launch constraints.

mod features;

use forge_provider_api::catalog::ResourceScope::{Global, Workspace};
use forge_provider_api::discovery::{AgentFormat, NativeSources};
use forge_provider_api::{
    ProviderCapability, ProviderIntegration,
    approval::ApprovalMode,
    capability::{CapabilityId, CapabilityRestriction, FeatureLimitation, Support},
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
            "Save a preference for a unique user role before enabling delegation. Workspace roles require a matching Codex source path. Forge applies the private copy on open or resume with agents enabled and waits for a named child to confirm the setting.",
        );
        preference.application = forge_provider_api::capability::CapabilityApplication::Restart;
        preference
    };
    let mut report = manifest.report(
        binding,
        "App Server V2",
        [
            Capability::unavailable(Id::ProviderMultiplexing, Reason::Unverified, "Forge uses a dedicated app-server until failed cancellation is isolated across bindings."),
            Capability::unavailable(Id::IndependentTermination, Reason::Unverified, "App-server process collection can terminate work on another loaded conversation."),
            Capability::unavailable(Id::LiveForkAdoption, Reason::Unverified, "V2 fork restores the source's historical dynamic tools. The fork request cannot set the target's dynamic tool list."),
            role_preference(Id::AgentModel),
            role_preference(Id::AgentEffort),
            Capability::forge(
                Id::MainToolIsolation,
                "Codex children inherit the tool catalog. Forge uses the calling thread and turn to reject Main-only tools at dispatch.",
            ),
            Capability::unavailable(
                Id::NativeSpawn,
                Reason::Disabled,
                "Enable agents in an interactive session with a V2-capable model.",
            ),
            Capability::limited(
                Id::AgentCatalog,
                Method::FileScan,
                Restriction::CustomRoleFiles,
                "Forge scans custom TOML files because Codex exposes no resolved role list. Built-ins and configuration-only roles may be missing. File presence cannot confirm enablement.",
            ),
            Capability::unavailable(
                Id::AgentEnablement,
                Reason::Unsupported,
                "Codex rejects the per-role enabled field. Disabling all delegation is separate.",
            ),
            Capability::unavailable(
                Id::ChildToolInheritance,
                Reason::Disabled,
                "Codex V2 dynamic tool inheritance requires an opt-in switch and copies the entire tool set.",
            ),
            Capability::unavailable(
                Id::ChildToolExclusion,
                Reason::Unsupported,
                "Codex copies registered dynamic tools as a group. Individual tools cannot be hidden at registration.",
            ),
            Capability::unavailable(
                Id::ChildCallerIdentity,
                Reason::Unverified,
                "Native thread and turn IDs identify the caller in probes. Forge must validate them before accepting privileged calls.",
            ),
            Capability::unavailable(
                Id::ChildReplay,
                Reason::Unverified,
                "While Main is active, Forge can fill a missing final answer from a linked persistent child turn. Live traffic takes priority. Ephemeral threads rely on live events. Full transcript replay is unavailable.",
            ),
            Capability::unavailable(
                Id::ChildInterrupt,
                Reason::Unverified,
                "A targeted interrupt was acknowledged, but the parent remained waiting.",
            ),
        ],
    );
    if native_agents {
        for (id, explanation) in [
            (
                Id::NativeSpawn,
                "Codex owns V2 delegation. Main can run checks while children work.",
            ),
            (
                Id::ChildToolInheritance,
                "Codex inherits the entire dynamic tool catalog. Forge rejects root-only calls at dispatch.",
            ),
            (
                Id::ChildCallerIdentity,
                "Each callback must match an admitted child thread and turn.",
            ),
            (
                Id::ChildActivity,
                "Forge associates child events using native delegation, thread and turn identifiers.",
            ),
            (
                Id::ChildApproval,
                "Only native requests routed to Forge require a host decision.",
            ),
            (
                Id::ChildEditAttribution,
                "Only structured child file events identify an author. Shell changes may remain unattributed.",
            ),
        ] {
            if let Some(entry) = report.capability.iter_mut().find(|entry| entry.id == id) {
                entry.support = Support::Supported;
                entry.unavailable = None;
                entry.explanation = Some(explanation.to_owned());
                if matches!(
                    id,
                    Id::ChildActivity | Id::ChildCallerIdentity | Id::ChildEditAttribution
                ) {
                    entry.method = Method::EventCorrelation;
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
            limitations: vec![FeatureLimitation {
                id: CapabilityId::FilesystemAccess,
                support: Support::Limited {
                    restrictions: vec![
                        CapabilityRestriction::PermissionCallbacksOnly,
                        CapabilityRestriction::UnconfinedReads,
                    ],
                },
                application: None,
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
