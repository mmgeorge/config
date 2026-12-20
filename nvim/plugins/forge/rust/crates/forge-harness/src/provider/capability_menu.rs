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

/// Describe a provider capability row; `unsupported_reason` replaces `reason` when the
/// provider reports the capability as unsupported.
struct ProviderRowText {
    group: &'static str,
    label: &'static str,
    required: bool,
    implementation: CapabilityImplementation,
    reason: &'static str,
    unsupported_reason: Option<&'static str>,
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
        unsupported_reason: None,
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
            "Streaming prompts",
            "Send a message and display the provider's response as it arrives, including progress and tool activity.",
        ),
        CapabilityId::Cancel => required(
            "Cancel active work",
            "Ask the provider to stop the current turn. Stopping work leaves completed edits on disk.",
        ),
        CapabilityId::Resume => required(
            "Resume conversation",
            "Reconnect to the provider's saved conversation so the next prompt continues with its earlier context.",
        ),
        CapabilityId::Cleanup => required(
            "Collect provider execution",
            "Wait for outstanding provider work to finish and release its resources before closing the session.",
        ),
        CapabilityId::Tools => required(
            "Harness control tools",
            "Let the provider call tools registered by Forge. Session settings determine which tools are available.",
        ),
        CapabilityId::NativeFork => provider_row(
            "History",
            "Fork at a checkpoint",
            Provider,
            "Start a separate conversation from a selected checkpoint in provider history.",
        ),
        CapabilityId::LiveFork => provider_row(
            "History",
            "Fork latest provider history",
            Provider,
            "Start a separate conversation from the provider's latest available context while the source can keep working.",
        ),
        CapabilityId::ProviderMultiplexing => provider_row(
            "Conversation",
            "Provider multiplexing",
            Provider,
            "Share a compatible native instance across interactive sessions, Background and utility work. Each conversation retains its own binding.",
        ),
        CapabilityId::IndependentTermination => provider_row(
            "Conversation",
            "Independent termination",
            Provider,
            "Collect one binding after failed cancellation while preserving sibling conversations on the provider instance.",
        ),
        CapabilityId::LiveForkAdoption => provider_row(
            "History",
            "Live fork adoption",
            Provider,
            "Keep the copied history's configured native binding and event reader. Begin using the new conversation without a separate resume.",
        ),
        CapabilityId::NativeCompact => provider_row(
            "History",
            "Compact context manually",
            Provider,
            "Ask the provider to summarize earlier messages to free context space before the next prompt.",
        ),
        CapabilityId::NativeSteer => provider_row(
            "Steering",
            "Steer active work",
            Provider,
            "Deliver new instructions to a running turn. If the provider cannot accept them, you can still queue a follow-up.",
        ),
        CapabilityId::NativeTurnRollback => provider_row(
            "History",
            "Retract output-free cancelled prompt",
            Provider,
            "Remove a cancelled prompt from provider history when it produced no output. Cancellation can still stop work if the prompt stays in history.",
        ),
        CapabilityId::NativeConversationRewind => provider_row(
            "History",
            "Roll back conversation",
            Provider,
            "Discard later native history. Workspace checkpoint restoration is separate.",
        ),
        CapabilityId::CompactionLifecycle => provider_row(
            "History",
            "Compaction timeline events",
            Provider,
            "Show when the provider starts and finishes shortening context. Forge relies on provider events to mark these boundaries.",
        ),
        CapabilityId::BackgroundCompaction => provider_row(
            "History",
            "Observe background compaction",
            Provider,
            "Track automatic context reduction between turns, even when no prompt is running.",
        ),
        CapabilityId::CompactionSummary => provider_row(
            "History",
            "Compaction summary",
            Provider,
            "Show the condensed text the provider kept in place of earlier messages, when it shares that text.",
        ),
        CapabilityId::CompactionMetrics => provider_row(
            "History",
            "Compaction metrics",
            Provider,
            "Show how context usage changes during compaction using token counts reported by the provider.",
        ),
        CapabilityId::ModelSelection => provider_row(
            "Models",
            "Select model",
            Provider,
            "Choose which model answers subsequent prompts. Forge remembers the choice separately for each provider.",
        ),
        CapabilityId::EffortSelection => provider_row(
            "Models",
            "Select reasoning effort",
            Provider,
            "Adjust how much reasoning the model uses before answering. The available levels depend on the selected model.",
        ),
        CapabilityId::FastMode => provider_row(
            "Models",
            "Fast service tier",
            Provider,
            "Request the provider's fast processing tier for eligible models. Pricing and availability depend on the account.",
        ),
        CapabilityId::UltrafastMode => provider_row(
            "Models",
            "Ultrafast service tier",
            Provider,
            "Request the provider's ultrafast processing tier. The provider determines which models and accounts can use it.",
        ),
        CapabilityId::SkillCatalog => provider_row(
            "Skills",
            "Discover skills",
            Provider,
            "List skill definitions separately from changing their enablement.",
        ),
        CapabilityId::McpCatalog => provider_row(
            "MCP",
            "Discover MCP servers",
            Provider,
            "List configured servers separately from connection status or selection.",
        ),
        CapabilityId::PermissionCallbacks => ProviderRowText {
            required: true,
            ..provider_row(
                "Security",
                "Provider approval requests",
                Provider,
                "Forge can answer requests the provider forwards. Native decisions can bypass callbacks.",
            )
        },
        CapabilityId::OsSandbox => provider_row(
            "Security",
            "Enforce OS sandbox",
            Provider,
            "Restrict provider processes through the operating system. Forge approval prompts alone cannot confine a process.",
        ),
        CapabilityId::BackgroundTerminals => provider_row(
            "Execution",
            "Inspect background terminals",
            Provider,
            "List background commands that the provider still tracks so you can inspect work continuing after a turn.",
        ),
        CapabilityId::FileDiff => provider_row(
            "Observability",
            "Provider file diffs",
            Provider,
            "Show changes reported by native editing tools in tool history and the timeline. Shell writes may lack a structured diff.",
        ),
        CapabilityId::BackgroundTermination => provider_row(
            "Execution",
            "Terminate one background terminal",
            Provider,
            "Stop one background command while leaving the rest of the session running. Without individual controls you can still cancel the active turn.",
        ),
        CapabilityId::IsolatedGeneration => ProviderRowText {
            unsupported_reason: Some(
                "Requires a provider runtime that generates text outside the main conversation",
            ),
            ..provider_row(
                "Harness",
                "Generate recap, session name, and commit text",
                Provider,
                "Use a separate prompt for short text such as a recap or commit message. Its output stays out of the main conversation.",
            )
        },
        CapabilityId::NativeAgentSuppression => provider_row(
            "Subagents",
            "Disable provider-native agent tools",
            Provider,
            "Prevent the provider from starting new children when you turn agents off. Existing child transcripts remain available.",
        ),
        CapabilityId::SkillMutation => ProviderRowText {
            unsupported_reason: Some(
                "This integration cannot replace skill selections on an existing binding",
            ),
            ..provider_row(
                "Skills",
                "Apply skill selection",
                Provider,
                "Choose which skills the provider should load. Forge saves the selection and checks whether the provider applied it.",
            )
        },
        CapabilityId::McpMutation => ProviderRowText {
            unsupported_reason: Some(
                "This integration cannot replace MCP selections on an existing binding",
            ),
            ..provider_row(
                "MCP",
                "Apply MCP selection",
                Provider,
                "Choose which MCP servers the session should use. Forge stores this preference separately from the provider's own configuration.",
            )
        },
        CapabilityId::McpRuntimeStatus => provider_row(
            "MCP",
            "Inspect MCP connection status",
            Provider,
            "Check which configured MCP servers are connected and ready to serve requests.",
        ),
        CapabilityId::McpToolCatalog => provider_row(
            "MCP",
            "Browse MCP tool definitions",
            Provider,
            "Inspect the tools each MCP server advertises. A configured server may not yet have reported its tools.",
        ),
        CapabilityId::InstructionCatalog => provider_row(
            "Instructions",
            "List instruction sources",
            Provider,
            "List instructions resolved by this provider.",
        ),
        CapabilityId::InstructionSelection => provider_row(
            "Instructions",
            "Select instruction sources",
            Provider,
            "Apply workspace exclusions to native instruction files.",
        ),
        CapabilityId::AgentCatalog => provider_row(
            "Subagents",
            "Agent discovery",
            Provider,
            "List native agent definitions.",
        ),
        CapabilityId::NativeSpawn => provider_row(
            "Subagents",
            "Native spawning",
            Provider,
            "Let the provider delegate work to a child using its own agent tools. The selected model must expose those tools.",
        ),
        CapabilityId::AgentEnablement => provider_row(
            "Subagents",
            "Enable individual agents",
            Provider,
            "Control automatic selection and explicit requests by name.",
        ),
        CapabilityId::AgentModel => provider_row(
            "Subagents",
            "Child model override",
            Provider,
            "Choose a role's default model.",
        ),
        CapabilityId::AgentEffort => provider_row(
            "Subagents",
            "Child reasoning override",
            Provider,
            "Choose a role's default reasoning effort.",
        ),
        CapabilityId::AgentServiceTier => provider_row(
            "Subagents",
            "Child service tier",
            Provider,
            "Select a child service tier independently of the parent.",
        ),
        CapabilityId::ChildToolInheritance => provider_row(
            "Tool access",
            "Child tool inheritance",
            Provider,
            "Expose registered tools to a native child.",
        ),
        CapabilityId::ChildToolExclusion => provider_row(
            "Tool access",
            "Individual tool exclusion",
            Provider,
            "Hide a registered tool from every child.",
        ),
        CapabilityId::MainToolIsolation => provider_row(
            "Tool access",
            "Main tool isolation",
            Provider,
            "Prevent children from running tools reserved for Main, including check_run and goal_complete.",
        ),
        CapabilityId::ChildCallerIdentity => provider_row(
            "Tool access",
            "Child caller identification",
            Provider,
            "Match a tool request to the child that issued it before Forge runs the tool. This lets Forge enforce Main-only restrictions on identified calls.",
        ),
        CapabilityId::ChildApproval => provider_row(
            "Tool access",
            "Child approval requests",
            Provider,
            "Show approval requests that the provider forwards during child work. A request can use the session's approval rules without naming a child.",
        ),
        CapabilityId::ChildInterrupt => provider_row(
            "Subagents",
            "Individual cancellation",
            Provider,
            "Stop one child without affecting its parent or siblings.",
        ),
        CapabilityId::ChildActivity => provider_row(
            "Observability",
            "Live child activity",
            Provider,
            "Observe child events while the child runs.",
        ),
        CapabilityId::ChildReplay => provider_row(
            "Observability",
            "Child timeline recovery",
            Provider,
            "Read retained child history after execution.",
        ),
        CapabilityId::ChildEditAttribution => provider_row(
            "Observability",
            "Changed files by child",
            Provider,
            "Show which child changed a file when a reported edit identifies its author. A workspace diff alone cannot establish who made the change.",
        ),
        CapabilityId::ShellTimeout => provider_row(
            "Timeouts",
            "Native shell deadline",
            Provider,
            "Apply the configured timeout to model-initiated shell commands.",
        ),
        CapabilityId::McpTimeout => provider_row(
            "Timeouts",
            "MCP tool deadline",
            Provider,
            "Apply the configured timeout to inherited MCP tool calls.",
        ),
        CapabilityId::FilesystemAccess => provider_row(
            "Security",
            "Filesystem access scopes",
            Forge,
            "Scopes and write-off apply to reported file operations. Shell commands, MCP internals, and operations without permission callbacks retain provider-native restrictions",
        ),
    }
}

/// Describe host workflows separately from the session settings that enable them.
const HOST_WORKFLOW: &[(HostCapabilityId, &str, &str, CapabilityApplication, &str)] = &[
    (
        HostCapabilityId::Goals,
        "Harness",
        "Set, pause, resume, and clear goals",
        CapabilityApplication::Immediate,
        "Keep an objective active across turns. Pause it to work on something else, resume it later or clear it to end the workflow.",
    ),
    (
        HostCapabilityId::Queue,
        "Harness",
        "Queue prompts",
        CapabilityApplication::Immediate,
        "Save a follow-up while the current turn runs. Forge delivers it when the session is ready, even if the provider cannot steer active work.",
    ),
    (
        HostCapabilityId::Undo,
        "Harness",
        "Restore workspace checkpoint",
        CapabilityApplication::Immediate,
        "Restore files captured by a workspace checkpoint. Rewinding the provider's conversation is a separate operation.",
    ),
    (
        HostCapabilityId::Plans,
        "Harness",
        "Plan review and execution",
        CapabilityApplication::Immediate,
        "Review proposed changes before implementation. Forge keeps the accepted revision so it can compare the finished work with the plan.",
    ),
    (
        HostCapabilityId::Questions,
        "Harness",
        "Harness question forms",
        CapabilityApplication::Immediate,
        "Answer structured questions in the editor. Forge sends the selected choices or written answers back to the waiting interaction.",
    ),
    (
        HostCapabilityId::SessionDelete,
        "Harness",
        "Delete Forge history",
        CapabilityApplication::Immediate,
        "Remove the saved session from Forge history. This does not undo workspace edits or guarantee deletion of the provider's own history.",
    ),
    (
        HostCapabilityId::Checks,
        "Tool access",
        "Main-only checks",
        CapabilityApplication::Immediate,
        "Run saved checks from Main while children work. Main tool isolation determines whether Forge can reject child calls to check_run.",
    ),
    (
        HostCapabilityId::CheckTimeout,
        "Timeouts",
        "Check execution timeout",
        CapabilityApplication::Immediate,
        "The check supervisor keeps the deadline assigned when each check starts.",
    ),
    (
        HostCapabilityId::LspTools,
        "Tool access",
        "Language server tools",
        CapabilityApplication::Settled,
        "Use running editor language servers within the caller's access scope.",
    ),
    (
        HostCapabilityId::SessionTools,
        "Tool access",
        "Inspect and search Harness sessions",
        CapabilityApplication::Settled,
        "Disabling history tools leaves configuration inspection available.",
    ),
];

fn provider_capability_row(capability: &Capability) -> CapabilityRow {
    let text = provider_row_text(capability.id);
    let mut reason = text.reason.to_owned();
    let detail = capability.explanation.as_deref().or_else(|| {
        matches!(capability.support, Support::Unsupported)
            .then_some(text.unsupported_reason)
            .flatten()
    });
    if let Some(detail) = detail.filter(|detail| !detail.is_empty() && *detail != text.reason) {
        reason.push('\n');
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
                    HostCapabilityId::LspTools => settings.lsp_tools,
                    HostCapabilityId::SessionTools => settings.session_tools,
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
                    reason: if enabled {
                        reason.to_owned()
                    } else {
                        format!("Disabled in the current session. {reason}")
                    },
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
        );
        let row = provider_capability_row(&capability);
        assert!(row.reason.contains("Prevent children"));
        assert!(row.reason.contains("checks the caller"));
    }
}
