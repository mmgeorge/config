//! Native identity, declared support and construction.

use forge_provider_api::catalog::ResourceScope::{Global, Workspace};
use forge_provider_api::discovery::{AgentFormat, NativeSources};
use forge_provider_api::{
    ProviderCapability, ProviderError, ProviderIntegration, ProviderLaunch,
    approval::ApprovalMode,
    compaction::CompactionCapability,
    registration::{ProviderAllocation, ProviderDefinition, ProviderInstance},
};
use std::path::Path;
use std::{path::PathBuf, sync::Arc};

/// Metadata and constructor for mock.
pub const REGISTRATION: ProviderDefinition = ProviderDefinition {
    id: "mock",
    features: &[],
    label: "Mock",
    detail: "Harness test provider",
    selectable: false,
    aliases: &[],
    command: &["mock"],
    background_generation: None,
    capability,
    native_sources,
    allocation: ProviderAllocation::Shared,
    create,
    mcp_launch_incompatibility: |_| None,
};

/// Construct the owner without starting a conversation.
fn create(
    _launch: ProviderLaunch,
    runtime_root: PathBuf,
    _resources: forge_provider_api::registration::ProviderResources,
) -> Result<ProviderInstance, ProviderError> {
    let provider = crate::provider::MockProvider::new(runtime_root)?;
    Ok(ProviderInstance {
        test_control: Some(provider.fixture_control()),
        adapter: Arc::new(provider),
    })
}

/// Locate fixture definitions without constructing the provider.
fn native_sources(workspace: &Path, config: Option<&Path>) -> NativeSources {
    let mut sources = NativeSources {
        agent_format: Some(AgentFormat::Markdown),
        ..NativeSources::default()
    };
    if let Some(directory) = config {
        sources.include(&directory.join("mock"), Global, "mcp.json");
    }
    sources.include(&workspace.join(".mock"), Workspace, "mcp.json");
    sources
}

/// Declare support before any runtime restrictions apply.
fn capability() -> ProviderCapability {
    let approvals = vec![ApprovalMode::Ask, ApprovalMode::Deny, ApprovalMode::Allow];
    ProviderCapability {
        integration: ProviderIntegration {
            background_generation: true,
            isolated_generation: true,
            terminal_termination: false,
            native_agent_suppression: true,
            mcp_runtime_status: true,
            mcp_tool_catalog: true,
            local_acceptance: true,
            native_resources: true,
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
        native_turn_rollback: true,
        native_conversation_rewind: true,
        model_selection: true,
        effort_selection: true,
        fast_mode: true,
        ultrafast_mode: true,
        permission_control: true,
        background_terminals: false,
        approval_mode_list: approvals,
        agent: forge_provider_api::agent::AgentCapability { observe: true },
        catalog: Default::default(),
        ..Default::default()
    }
}
