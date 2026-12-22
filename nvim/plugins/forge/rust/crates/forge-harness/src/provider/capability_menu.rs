//! Compose the read-only Capabilities tab from the adapter report and effective host settings.

use forge_provider_api::capability::{
    Capability, CapabilityApplication, CapabilityId, CapabilityManifest, CapabilityMethod,
    CapabilitySource, Support, UnavailableReason,
};
use serde::Serialize;

/// Identify the component that implements one menu row.
#[derive(Clone, Copy, Debug, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum CapabilityImplementation {
    /// Harness implements the behavior, independently of or on top of provider facts.
    Forge,
    /// The provider implements the behavior and Harness forwards or observes it.
    Provider,
}

/// Identify a workflow that Harness implements without provider capability negotiation.
#[derive(Clone, Copy, Debug, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum HostCapabilityId {
    Goals,
    Queue,
    Undo,
    Plans,
    Questions,
    SessionDelete,
    Checks,
    CheckTimeout,
    LspTools,
    SessionTools,
}

/// Identify one menu row by its provider or host capability; both serialize as one flat string.
#[derive(Clone, Copy, Debug, Eq, PartialEq, Serialize)]
#[serde(untagged)]
pub enum CapabilityRowId {
    Provider(CapabilityId),
    Host(HostCapabilityId),
}

/// Present one capability with its grouping, ownership, support, and explanation.
#[derive(Clone, Debug, Serialize)]
pub struct CapabilityRow {
    pub id: CapabilityRowId,
    pub group: &'static str,
    pub label: &'static str,
    pub required: bool,
    pub implementation: CapabilityImplementation,
    pub support: Support,
    pub application: CapabilityApplication,
    pub method: Option<CapabilityMethod>,
    pub unavailable: Option<UnavailableReason>,
    pub reason: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub workaround: Option<String>,
}

/// Present the provider manifest and Harness workflows as one inspect-only response.
#[derive(Clone, Debug, Serialize)]
pub struct CapabilityMenu {
    pub provider: forge_provider_api::ProviderId,
    pub label: String,
    pub revision: u64,
    pub effective_revision: u64,
    pub provider_version: Option<String>,
    pub source: CapabilitySource,
    pub transport: Option<String>,
    pub notice: Vec<String>,
    pub capability: Vec<CapabilityRow>,
}

/// Describe the operation independently of provider support.
struct ProviderRowText {
    group: &'static str,
    label: &'static str,
    required: bool,
    implementation: CapabilityImplementation,
    reason: &'static str,
}

const fn provider_row(
    group: &'static str,
    label: &'static str,
    implementation: CapabilityImplementation,
    reason: &'static str,
) -> ProviderRowText {
    ProviderRowText {
        group,
        label,
        required: false,
        implementation,
        reason,
    }
}

fn provider_row_text(id: CapabilityId) -> ProviderRowText {
    use CapabilityImplementation::{Forge, Provider};
    let required = |label, reason| ProviderRowText {
        required: true,
        ..provider_row("Conversation", label, Provider, reason)
    };
    match id {
        CapabilityId::Prompt => required(
            "Streaming",
            "Read the reply and follow tool calls as they happen.",
        ),
        CapabilityId::Cancel => required(
            "Stop",
            "Cancel the current turn. Completed edits stay on disk.",
        ),
        CapabilityId::Resume => required(
            "Resume",
            "Continue a saved conversation with its earlier context.",
        ),
        CapabilityId::Cleanup => required(
            "Cleanup",
            "Wait for pending work to finish and release session resources.",
        ),
        CapabilityId::Tools => required(
            "Forge tools",
            "Let the model call the tools enabled for this session.",
        ),
        CapabilityId::NativeFork => provider_row(
            "History",
            "Checkpoint fork",
            Provider,
            "Start a new conversation at a saved checkpoint.",
        ),
        CapabilityId::LiveFork => provider_row(
            "History",
            "Live fork",
            Provider,
            "Copy the latest conversation while the original keeps running.",
        ),
        CapabilityId::ProviderMultiplexing => provider_row(
            "Conversation",
            "Shared process",
            Provider,
            "Run independent sessions in one provider process.",
        ),
        CapabilityId::LiveForkAdoption => provider_row(
            "History",
            "Direct fork",
            Provider,
            "Use the new conversation immediately, without reopening it.",
        ),
        CapabilityId::NativeCompact => provider_row(
            "History",
            "Compact now",
            Provider,
            "Summarize earlier messages to free up context.",
        ),
        CapabilityId::NativeSteer => provider_row(
            "Steering",
            "Steering",
            Provider,
            "Send new instructions during the current turn.",
        ),
        CapabilityId::NativeTurnRollback => provider_row(
            "History",
            "Retract prompt",
            Provider,
            "Remove a cancelled prompt from history if it produced no output.",
        ),
        CapabilityId::NativeConversationRewind => provider_row(
            "History",
            "Rewind",
            Provider,
            "Discard later messages without changing files.",
        ),
        CapabilityId::CompactionLifecycle => provider_row(
            "History",
            "Compaction events",
            Provider,
            "See when the provider starts and finishes summarizing context.",
        ),
        CapabilityId::BackgroundCompaction => provider_row(
            "History",
            "Auto-compaction",
            Provider,
            "Track context summaries the provider creates between turns.",
        ),
        CapabilityId::CompactionSummary => provider_row(
            "History",
            "Summary text",
            Provider,
            "Read the summary that replaces earlier messages.",
        ),
        CapabilityId::CompactionMetrics => provider_row(
            "History",
            "Token counts",
            Provider,
            "Compare context usage before and after compaction.",
        ),
        CapabilityId::ModelSelection => provider_row(
            "Models",
            "Model",
            Provider,
            "Choose the model for future prompts to this provider.",
        ),
        CapabilityId::EffortSelection => provider_row(
            "Models",
            "Reasoning effort",
            Provider,
            "Choose how much effort the model spends reasoning.",
        ),
        CapabilityId::FastMode => provider_row(
            "Models",
            "Fast mode",
            Provider,
            "Request faster processing on eligible models and accounts.",
        ),
        CapabilityId::UltrafastMode => provider_row(
            "Models",
            "Ultrafast mode",
            Provider,
            "Request ultrafast processing on eligible models and accounts.",
        ),
        CapabilityId::SkillCatalog => provider_row(
            "Skills",
            "Skill list",
            Provider,
            "Browse the skills the provider can find.",
        ),
        CapabilityId::McpCatalog => provider_row(
            "MCP",
            "Server list",
            Provider,
            "See which MCP servers the provider has configured.",
        ),
        CapabilityId::PermissionCallbacks => ProviderRowText {
            required: true,
            ..provider_row(
                "Security",
                "Approvals",
                Provider,
                "Let Forge answer permission requests the provider forwards.",
            )
        },
        CapabilityId::OsSandbox => provider_row(
            "Security",
            "OS sandbox",
            Provider,
            "Use the operating system to restrict provider processes.",
        ),
        CapabilityId::IsolationMode => provider_row(
            "Security",
            "Isolation mode",
            Provider,
            "Choose how the operating system enforces the sandbox.",
        ),
        CapabilityId::BackgroundTerminals => provider_row(
            "Execution",
            "Background jobs",
            Provider,
            "See which commands are still running in the background.",
        ),
        CapabilityId::FileDiff => provider_row(
            "Observability",
            "File diffs",
            Provider,
            "Review changes the provider reports for individual edits.",
        ),
        CapabilityId::BackgroundTermination => provider_row(
            "Execution",
            "Stop a job",
            Provider,
            "End one background command and leave the others running.",
        ),
        CapabilityId::IsolatedGeneration => provider_row(
            "Harness",
            "Text generation",
            Provider,
            "Generate recaps, session names and commit messages outside the conversation.",
        ),
        CapabilityId::NativeAgentSuppression => provider_row(
            "Subagents",
            "Disable agents",
            Provider,
            "Block new subagents while keeping existing transcripts.",
        ),
        CapabilityId::SkillMutation => provider_row(
            "Skills",
            "Skill selection",
            Provider,
            "Choose which skills the provider loads.",
        ),
        CapabilityId::McpMutation => provider_row(
            "MCP",
            "Server selection",
            Provider,
            "Choose which MCP servers the session uses.",
        ),
        CapabilityId::McpDefinition => provider_row(
            "MCP",
            "Server definitions",
            Provider,
            "Change server launches managed by Forge.",
        ),
        CapabilityId::McpRuntimeStatus => provider_row(
            "MCP",
            "Connections",
            Provider,
            "See which servers are ready to handle requests.",
        ),
        CapabilityId::McpToolCatalog => provider_row(
            "MCP",
            "Tool list",
            Provider,
            "Browse the tools each connected server offers.",
        ),
        CapabilityId::InstructionCatalog => provider_row(
            "Instructions",
            "Sources",
            Provider,
            "See which instruction files the provider found.",
        ),
        CapabilityId::InstructionSelection => provider_row(
            "Instructions",
            "Exclusions",
            Provider,
            "Skip selected instruction files in this workspace.",
        ),
        CapabilityId::AgentCatalog => provider_row(
            "Subagents",
            "Agent list",
            Provider,
            "Browse the roles available to the provider.",
        ),
        CapabilityId::NativeSpawn => provider_row(
            "Subagents",
            "Delegation",
            Provider,
            "Let the model assign work to a subagent.",
        ),
        CapabilityId::AgentEnablement => provider_row(
            "Subagents",
            "Role selection",
            Provider,
            "Choose which roles the model can use automatically or by name.",
        ),
        CapabilityId::AgentModel => provider_row(
            "Subagents",
            "Agent model",
            Provider,
            "Set the default model for a role.",
        ),
        CapabilityId::AgentEffort => provider_row(
            "Subagents",
            "Agent effort",
            Provider,
            "Set the default reasoning effort for a role.",
        ),
        CapabilityId::AgentServiceTier => provider_row(
            "Subagents",
            "Service tier",
            Provider,
            "Choose a different processing tier for subagents.",
        ),
        CapabilityId::ChildToolInheritance => provider_row(
            "Tool access",
            "Shared tools",
            Provider,
            "Give subagents access to tools registered by Forge.",
        ),
        CapabilityId::ChildToolExclusion => provider_row(
            "Tool access",
            "Hidden tools",
            Provider,
            "Hide specific tools from all subagents.",
        ),
        CapabilityId::MainToolIsolation => provider_row(
            "Tool access",
            "Main-only tools",
            Provider,
            "Prevent children from using tools reserved for Main, such as check_run.",
        ),
        CapabilityId::ChildCallerIdentity => provider_row(
            "Tool access",
            "Caller identity",
            Provider,
            "Identify which subagent requested a tool before running it.",
        ),
        CapabilityId::ChildApproval => provider_row(
            "Tool access",
            "Child approvals",
            Provider,
            "Review permission requests from subagents.",
        ),
        CapabilityId::ChildInterrupt => provider_row(
            "Subagents",
            "Stop one agent",
            Provider,
            "Cancel one subagent while the others and Main keep working.",
        ),
        CapabilityId::ChildActivity => provider_row(
            "Observability",
            "Child activity",
            Provider,
            "Follow a subagent’s progress as it works.",
        ),
        CapabilityId::ChildReplay => provider_row(
            "Observability",
            "Child history",
            Provider,
            "Recover a subagent’s timeline from saved messages.",
        ),
        CapabilityId::ChildEditAttribution => provider_row(
            "Observability",
            "Child edits",
            Provider,
            "See which subagent made each file change.",
        ),
        CapabilityId::ShellTimeout => provider_row(
            "Timeouts",
            "Shell commands",
            Provider,
            "Apply the configured timeout to commands the model runs.",
        ),
        CapabilityId::McpTimeout => provider_row(
            "Timeouts",
            "MCP calls",
            Provider,
            "Apply the configured timeout to calls to inherited MCP servers.",
        ),
        CapabilityId::FilesystemAccess => provider_row(
            "Security",
            "File access",
            Forge,
            "Enforce read and write permissions on file operations the provider sends to Forge.",
        ),
    }
}

/// Describe host workflows separately from the session settings that enable them.
const HOST_WORKFLOW: &[(HostCapabilityId, &str, &str, CapabilityApplication, &str)] = &[
    (
        HostCapabilityId::Goals,
        "Harness",
        "Goals",
        CapabilityApplication::Immediate,
        "Keep an objective active across turns. Pause, resume or clear it at any time.",
    ),
    (
        HostCapabilityId::Queue,
        "Harness",
        "Prompt queue",
        CapabilityApplication::Immediate,
        "Save a follow-up for the next turn.",
    ),
    (
        HostCapabilityId::Undo,
        "Harness",
        "Restore files",
        CapabilityApplication::Immediate,
        "Restore a workspace checkpoint without changing the conversation.",
    ),
    (
        HostCapabilityId::Plans,
        "Harness",
        "Plans",
        CapabilityApplication::Immediate,
        "Review proposed changes and compare the result with the accepted plan.",
    ),
    (
        HostCapabilityId::Questions,
        "Harness",
        "Questions",
        CapabilityApplication::Immediate,
        "Answer the model’s questions with a choice or a written reply.",
    ),
    (
        HostCapabilityId::SessionDelete,
        "Harness",
        "Delete session",
        CapabilityApplication::Immediate,
        "Remove a session from Forge history. Files and provider history may remain.",
    ),
    (
        HostCapabilityId::Checks,
        "Tool access",
        "Saved checks",
        CapabilityApplication::Immediate,
        "Let Main run project checks while subagents work.",
    ),
    (
        HostCapabilityId::CheckTimeout,
        "Timeouts",
        "Checks",
        CapabilityApplication::Immediate,
        "Set a time limit for new checks. Running checks keep their original limit.",
    ),
    (
        HostCapabilityId::LspTools,
        "Tool access",
        "Language servers",
        CapabilityApplication::Immediate,
        "Let the model query editor language servers within its access permissions.",
    ),
    (
        HostCapabilityId::SessionTools,
        "Tool access",
        "Session history",
        CapabilityApplication::Immediate,
        "Let the model search and inspect sessions. It can always inspect configuration.",
    ),
];

fn provider_capability_row(capability: &Capability) -> CapabilityRow {
    let text = provider_row_text(capability.id);
    let mut reason = text.reason.to_owned();
    if let Some(detail) = &capability.explanation {
        reason.push(' ');
        reason.push_str(detail);
    }
    CapabilityRow {
        id: CapabilityRowId::Provider(capability.id),
        group: text.group,
        label: text.label,
        required: text.required,
        implementation: if capability.method == CapabilityMethod::Forge {
            CapabilityImplementation::Forge
        } else {
            text.implementation
        },
        support: capability.support.clone(),
        application: capability.application,
        method: (!matches!(capability.support, Support::Unsupported)).then_some(capability.method),
        unavailable: matches!(capability.support, Support::Unsupported).then_some(
            capability
                .unavailable
                .unwrap_or(UnavailableReason::Unsupported),
        ),
        reason,
        workaround: capability.workaround.clone().or_else(|| {
            (capability.id == CapabilityId::NativeSteer && capability.support == Support::Unsupported)
                .then(|| "Queue a follow-up for the next turn.".to_owned())
        }),
    }
}

impl CapabilityMenu {
    /// Compose the menu for `provider_label` from the provider's effective manifest.
    ///
    /// Provider rows keep the manifest order; Harness workflow rows follow the required
    /// conversation contract so the menu lists Forge-owned behavior before optional provider
    /// features.
    pub fn compose(
        provider_label: String,
        manifest: CapabilityManifest,
        settings: &crate::broker::BrokerSnapshot,
    ) -> Self {
        let (required, optional): (Vec<_>, Vec<_>) = manifest
            .capability
            .iter()
            .map(provider_capability_row)
            .partition(|row| row.group == "Conversation");
        let host = HOST_WORKFLOW
            .iter()
            .map(|&(id, group, label, application, reason)| {
                let enabled = match id {
                    HostCapabilityId::LspTools => settings.permission_state.lsp_tools.running,
                    HostCapabilityId::SessionTools => {
                        settings.permission_state.session_tools.running
                    }
                    HostCapabilityId::Goals
                    | HostCapabilityId::Queue
                    | HostCapabilityId::Undo
                    | HostCapabilityId::Plans
                    | HostCapabilityId::Questions
                    | HostCapabilityId::SessionDelete
                    | HostCapabilityId::Checks
                    | HostCapabilityId::CheckTimeout => true,
                };
                CapabilityRow {
                    id: CapabilityRowId::Host(id),
                    group,
                    label,
                    required: false,
                    implementation: CapabilityImplementation::Forge,
                    support: if enabled {
                        Support::Supported
                    } else {
                        Support::Unsupported
                    },
                    application,
                    method: enabled.then_some(CapabilityMethod::Forge),
                    unavailable: (!enabled).then_some(UnavailableReason::Disabled),
                    reason: reason.to_owned(),
                    workaround: None,
                }
            });
        Self {
            provider: manifest.provider,
            label: provider_label,
            revision: manifest.revision,
            effective_revision: manifest.effective_revision,
            provider_version: manifest.provider_version,
            source: manifest.source,
            transport: manifest.transport,
            notice: manifest.notice,
            capability: required.into_iter().chain(host).chain(optional).collect(),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn capability_menu_keeps_operation_and_provider_explanation() {
        let capability = Capability::forge(
            CapabilityId::MainToolIsolation,
            "The orchard adapter checks the caller before opening the gate.",
        )
        .with_workaround("Use the side gate.");
        let row = provider_capability_row(&capability);
        assert_eq!(row.workaround.as_deref(), Some("Use the side gate."));
        assert!(!row.reason.contains("side gate"));
        assert!(row.reason.contains("Prevent children"));
        assert!(row.reason.contains("checks the caller"));
    }
}
