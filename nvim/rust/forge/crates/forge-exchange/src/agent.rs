//! Recorded child assignments, messages and parent delivery facts.

use serde::{Deserialize, Serialize};
use std::sync::Arc;

/// Persisted display totals for the latest finished child exchange of each agent.
#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
pub struct AgentTotals {
    /// Number of child exchanges completed successfully.
    pub agent_completed_count: Option<u64>,
    /// Number of child exchanges that failed.
    pub agent_failed_count: Option<u64>,
    /// Number of child exchanges cancelled by a user or parent.
    pub agent_cancelled_count: Option<u64>,
    /// Number of child exchanges interrupted.
    pub agent_interrupted_count: Option<u64>,
    /// Wall-clock span from the earliest start to the latest finish.
    pub agent_elapsed_ms: Option<u64>,
    /// Total tool calls across the child exchanges.
    pub agent_tool_count: Option<u64>,
    /// Successful tool calls across the child exchanges.
    pub agent_tool_success_count: Option<u64>,
    /// Denied tool calls across the child exchanges.
    pub agent_tool_denial_count: Option<u64>,
    /// Combined occupied time of child tools.
    pub agent_tool_duration_ms: Option<u64>,
    /// Input tokens across the child exchanges.
    pub agent_token_input_count: Option<u64>,
    /// Cached input tokens across the child exchanges.
    pub agent_token_cached_input_count: Option<u64>,
    /// Output tokens across the child exchanges.
    pub agent_token_output_count: Option<u64>,
    /// Distinct workspace paths changed across the child exchanges.
    pub agent_file_changed_count: Option<u64>,
}

impl AgentTotals {
    /// Calculate display totals from the latest finished child exchanges selected by the caller.
    ///
    /// Empty input leaves all fields absent. A field remains absent when any selected exchange
    /// lacks that measurement or when summing it overflows.
    pub fn from_exchanges<'a>(exchanges: impl IntoIterator<Item = &'a crate::Exchange>) -> Self {
        Self::measure_exchanges(exchanges).0
    }

    /// Measure exchanges and retain their distinct reported paths for incremental attribution.
    pub fn measure_exchanges<'a>(
        exchanges: impl IntoIterator<Item = &'a crate::Exchange>,
    ) -> (Self, crate::change::ProviderChangeIndex) {
        Self::measure(exchanges, true)
    }

    /// Measure exchange lifecycle and usage without revisiting their reported file operations.
    pub fn measure_without_paths<'a>(
        exchanges: impl IntoIterator<Item = &'a crate::Exchange>,
    ) -> Self {
        Self::measure(exchanges, false).0
    }

    fn measure<'a>(
        exchanges: impl IntoIterator<Item = &'a crate::Exchange>,
        include_paths: bool,
    ) -> (Self, crate::change::ProviderChangeIndex) {
        let mut totals = Self::default();
        let mut any_exchange = false;
        let mut completed_count = 0_u64;
        let mut failed_count = 0_u64;
        let mut cancelled_count = 0_u64;
        let mut interrupted_count = 0_u64;
        let mut earliest_start = None::<i64>;
        let mut latest_finish = None::<i64>;
        let mut elapsed_complete = true;
        let mut tool_count = OptionSum::default();
        let mut tool_success_count = OptionSum::default();
        let mut tool_denial_count = OptionSum::default();
        let mut tool_duration_ms = OptionSum::default();
        let mut token_input_count = OptionSum::default();
        let mut token_cached_input_count = OptionSum::default();
        let mut token_output_count = OptionSum::default();
        let mut changes = crate::change::ProviderChangeIndex::default();

        for exchange in exchanges {
            any_exchange = true;
            match exchange.state() {
                crate::ExchangeState::Complete => completed_count += 1,
                crate::ExchangeState::Failed => failed_count += 1,
                crate::ExchangeState::Cancelled => cancelled_count += 1,
                crate::ExchangeState::Interrupted => interrupted_count += 1,
                crate::ExchangeState::Queued
                | crate::ExchangeState::Running
                | crate::ExchangeState::Finalizing => {}
            }

            // Finishing pauses the clock, so use the first turn's durable start.
            if let Some(started_at_ms) = exchange
                .turn
                .first()
                .map(|turn| turn.started_at_ms())
                .or_else(|| exchange.execution_started_at_ms())
            {
                earliest_start = Some(
                    earliest_start.map_or(started_at_ms, |earliest| earliest.min(started_at_ms)),
                );
            } else {
                elapsed_complete = false;
            }
            if let Some(completed_at_ms) = exchange.completed_at_ms() {
                latest_finish = Some(
                    latest_finish.map_or(completed_at_ms, |latest| latest.max(completed_at_ms)),
                );
            } else {
                elapsed_complete = false;
            }

            tool_count.add(u64::try_from(exchange.tool_counter.total).ok());
            tool_success_count.add(u64::try_from(exchange.tool_counter.completed).ok());
            tool_denial_count.add(u64::try_from(exchange.tool_counter.denied).ok());
            let display_at_ms = exchange.completed_at_ms().unwrap_or(exchange.created_at_ms);
            let tool_duration = if exchange.tool_counter.total == 0 {
                Some(0)
            } else {
                exchange.tool_duration(display_at_ms)
            };
            tool_duration_ms.add(tool_duration);
            let usage = exchange.usage();
            token_input_count.add(usage.input);
            token_cached_input_count.add(usage.cached_input);
            token_output_count.add(usage.output);

            if include_paths {
                changes.record(exchange);
            }
        }

        if !any_exchange {
            return (totals, changes);
        }

        totals.agent_completed_count = Some(completed_count);
        totals.agent_failed_count = Some(failed_count);
        totals.agent_cancelled_count = Some(cancelled_count);
        totals.agent_interrupted_count = Some(interrupted_count);
        totals.agent_elapsed_ms = match (elapsed_complete, earliest_start, latest_finish) {
            (true, Some(start), Some(finish)) => {
                u64::try_from(finish.saturating_sub(start).max(0)).ok()
            }
            _ => None,
        };
        totals.agent_tool_count = tool_count.finish();
        totals.agent_tool_success_count = tool_success_count.finish();
        totals.agent_tool_denial_count = tool_denial_count.finish();
        totals.agent_tool_duration_ms = tool_duration_ms.finish();
        totals.agent_token_input_count = token_input_count.finish();
        totals.agent_token_cached_input_count = token_cached_input_count.finish();
        totals.agent_token_output_count = token_output_count.finish();
        if include_paths {
            totals.agent_file_changed_count = u64::try_from(
                crate::change::workspace_paths(changes.paths().iter().cloned()).count(),
            )
            .ok();
        }
        (totals, changes)
    }
}

struct OptionSum(Option<u64>);

impl Default for OptionSum {
    fn default() -> Self {
        Self(Some(0))
    }
}

impl OptionSum {
    fn add(&mut self, value: Option<u64>) {
        self.0 = self
            .0
            .zip(value)
            .and_then(|(total, value)| total.checked_add(value));
    }

    fn finish(self) -> Option<u64> {
        self.0
    }
}

/// Identify the built-in prompt to prepare for each assignment of a saved child.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "kebab-case")]
pub enum BuiltinAgentId {
    PlanImplementor,
}

#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
/// Persists a child's resolved provider selection and inherited execution authority.
pub struct AgentSelection {
    /// Captures the selected profile so later edits cannot change this child.
    pub profile: String,
    pub instructions: String,
    /// Retain the built-in identity for future assignments.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub builtin: Option<BuiltinAgentId>,
    /// Chooses the adapter independently of the root provider.
    pub provider: forge_provider_api::ProviderId,
    /// Keep the child's inherited-history instructions across follow-ups and reopen.
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub forked: bool,
    /// Retains the advertised model selected before task admission.
    pub model: String,
    /// Retains reasoning validated against that model's supported choices.
    pub reasoning_effort: String,
    /// Retains the selected provider context tier.
    pub context_window: Option<String>,
    /// Retains a compatible provider service tier.
    pub service_tier: forge_provider_api::ServiceTier,
    /// The root's access policy at spawn, with the child's resolved write scope.
    ///
    /// Every dispatch of this child uses this snapshot. Later changes to the root's access never
    /// reach an existing child.
    pub access: forge_provider_api::access::AccessPolicy,
    /// The root's approval mode at spawn, applied to every dispatch of this child.
    pub approval_mode: forge_provider_api::approval::ApprovalMode,
}

#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
/// Distinguishes root identity, model delegation, and explicit user admission.
pub enum AgentSource {
    /// Owns the visible session and its workflow controls.
    Root,
    /// Requires automatic delivery to the unfinished parent exchange.
    Model,
    /// Publishes results without independently scheduling the root.
    User,
}

impl AgentSource {
    /// Describe a child cancel this source requested, as the parent's report of the child states it.
    pub fn cancellation_reason(self) -> &'static str {
        match self {
            Self::Model => "Interrupted by its parent agent before it finished.",
            Self::User | Self::Root => "Cancelled by the user before it finished.",
        }
    }
}

#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
/// Records whether an informational message still needs a provider input boundary.
pub enum MessageDelivery {
    /// Retains information for the next explicit task.
    Queued,
    /// Confirms native steering accepted the information.
    Steered,
    /// Includes the information in an admitted task's provider input.
    Attached,
}

/// Report the live attempt independently of the immutable queue admission.
#[derive(Clone, Copy, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum MessageOutcome {
    /// No live attempt occurred or the provider declined it.
    Pending,
    /// The active provider acknowledged this message.
    Steered,
    /// No definitive acknowledgement survived dispatch or recovery.
    #[default]
    Unconfirmed,
}

/// Preserve one ordered informational message independently of child assignment cancellation.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct AgentMessage {
    /// Identifies the message independently of its text.
    pub id: String,
    /// Preserves arrival order within one reusable agent inbox.
    pub ordinal: u64,
    /// Retains the caller's supplied information.
    pub message: Arc<String>,
    /// Reports the confirmed delivery boundary.
    pub delivery: MessageDelivery,
    /// Identify the latest unfinished assignment when the sender addressed the child.
    pub task_id: Option<String>,
    /// Keep live acknowledgement separate from the admission receipt on replay.
    #[serde(default)]
    pub outcome: MessageOutcome,
    /// Identify the resident assignment offering this queued message to its provider.
    #[serde(skip)]
    pub attached_task_id: Option<String>,
    /// Records durable admission time.
    pub created_at_ms: i64,
}

impl PartialEq for AgentMessage {
    /// Compare published fields independently of resident state.
    fn eq(&self, other: &Self) -> bool {
        let Self {
            id,
            ordinal,
            message,
            delivery,
            task_id,
            outcome,
            attached_task_id: _,
            created_at_ms,
        } = self;
        *id == other.id
            && *ordinal == other.ordinal
            && *message == other.message
            && *delivery == other.delivery
            && *task_id == other.task_id
            && *outcome == other.outcome
            && *created_at_ms == other.created_at_ms
    }
}

impl AgentMessage {
    /// Preserve the original metadata on a live or queued send.
    pub fn provider_message(&self) -> forge_provider_api::forge::AgentMessage {
        forge_provider_api::forge::AgentMessage {
            from: forge_provider_api::forge::ROOT_AGENT_PATH.into(),
            text: Arc::clone(&self.message),
            task_id: self.task_id.clone(),
            sent_at_ms: Some(self.created_at_ms),
        }
    }

    /// Address a managed send across all recipient inboxes.
    pub fn pending_id(recipient: &str, operation_id: &str) -> String {
        format!(
            "managed-message:{}:{recipient}:{operation_id}",
            recipient.chars().count()
        )
    }
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
/// Separates one child task's execution and parent delivery from the reusable identity.
pub struct AgentTask {
    /// Identifies the child exchange that owns this task's complete timeline.
    pub id: String,
    /// Restricts the task to one visible root session.
    pub session_id: String,
    /// Identifies the reusable child conversation.
    pub agent_id: String,
    /// Retains the authenticated admission identity for duplicate delivery recovery.
    pub operation_id: String,
    /// Preserves task ordering within one child.
    pub ordinal: u64,
    /// Distinguishes automatic parent delivery from user-only execution.
    pub source: AgentSource,
    /// Identifies the causal primary exchange, including manual admission history.
    pub parent_exchange_id: String,
    /// Retains the explicit task without copying parent conversation history.
    pub message: String,
    /// Uses the same durable lifecycle as the owning exchange.
    pub state: crate::ExchangeState,
    /// Retains the provider's final response separately from its complete transcript.
    pub final_response: Option<String>,
    /// Reports launch, provider, or cleanup failure without silently retrying work.
    pub error: Option<String>,
    /// Prevents replayed completion from scheduling duplicate parent synthesis.
    pub parent_reported: bool,
    /// Names who interrupted a task that Harness cancelled, or `None` when nobody did.
    #[serde(default)]
    pub cancelled_by: Option<AgentSource>,
    /// Records admission before provider dispatch.
    pub created_at_ms: i64,
    #[serde(default)]
    /// Last accepted provider activity for this run, unchanged by inspection.
    pub last_activity_at_ms: Option<i64>,
    /// Records confirmed completion after required cleanup settles.
    pub completed_at_ms: Option<i64>,
}

impl AgentTask {
    /// Address the pending report for the child exchange that produced it.
    pub fn report_id(exchange_id: &str) -> String {
        format!("child-report:{exchange_id}")
    }

    /// Report whether this settled task's result wakes its waiting parent for a continuation.
    ///
    /// A child the parent's own model interrupted does not, because the model decided that
    /// during its turn and its report travels with the next input. A child the user cancelled
    /// does, so the model can report or respawn: a parent whose every child the user cancelled
    /// once settled on its last words, often a promise to report later, with nothing to wake it.
    pub fn starts_parent_continuation(&self) -> bool {
        self.state != crate::ExchangeState::Cancelled
            || self.cancelled_by != Some(AgentSource::Model)
    }

    /// Tell the model, with the next prompt after a request the user stopped, that this child
    /// was cancelled with that request, so it neither waits for the child nor reports it.
    pub const STOPPED_REQUEST_CANCELLATION: &str = "Cancelled when the user stopped the request \
        that started it. This agent will not report on that task.";
}
