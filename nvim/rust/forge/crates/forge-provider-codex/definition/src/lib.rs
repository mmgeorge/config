//! Codex identity, capabilities and launch constraints.

mod features;

use forge_provider_api::{
    ProviderCapability, ProviderIntegration,
    approval::ApprovalMode,
    capability::{CapabilityId, CapabilityRestriction, FeatureLimitation, Support},
    catalog::CatalogCapability,
    compaction::CompactionCapability,
    registration::{BackgroundGenerationDefaults, ProviderDefinition, ProviderFactory},
};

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
        create,
        mcp_launch_incompatibility: |_| None,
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
            background_generation: true,
            isolated_generation: true,
            terminal_termination: true,
            native_agent_suppression: true,
            mcp_runtime_status: true,
            mcp_tool_catalog: true,
            tracked_submission: true,
            resource_target: Some("codexcli".into()),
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
