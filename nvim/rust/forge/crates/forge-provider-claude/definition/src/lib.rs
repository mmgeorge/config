//! Claude identity, capabilities and launch constraints.

mod features;

use forge_provider_api::catalog::ResourceScope::{Global, Workspace};
use forge_provider_api::discovery::{AgentFormat, NativeSources};
use std::path::Path;
use forge_provider_api::{
    ProviderCapability, ProviderIntegration,
    approval::ApprovalMode,
    capability::{CapabilityApplication, CapabilityId, FeatureLimitation, Support},
    catalog::CatalogCapability,
    compaction::CompactionCapability,
    registration::{BackgroundGenerationDefaults, ProviderDefinition, ProviderFactory},
};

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
        sources.skills.push((directory.join(".claude/skills"), Workspace));
        sources.agents.push((directory.join(".claude/agents"), Workspace));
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
