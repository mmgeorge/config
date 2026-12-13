//! Recorded child assignments, messages and parent delivery facts.

use serde::{Deserialize, Serialize};
use std::sync::Arc;

/// Identify the built-in prompt to prepare for each assignment of a saved child.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "kebab-case")]
pub enum BuiltinAgentId {
    PlanImplementor,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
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

#[derive(Clone, Debug, Deserialize, Serialize)]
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

#[cfg(test)]
mod tests {
    use super::{AgentSource, AgentTask};
    use crate::ExchangeState;

    fn settled_task(state: ExchangeState, cancelled_by: Option<AgentSource>) -> AgentTask {
        AgentTask {
            id: "task".into(),
            session_id: "session".into(),
            agent_id: "agent".into(),
            operation_id: "operation".into(),
            ordinal: 1,
            source: AgentSource::Model,
            parent_exchange_id: "parent".into(),
            message: "inspect".into(),
            state,
            final_response: None,
            error: None,
            parent_reported: false,
            cancelled_by,
            created_at_ms: 1,
            last_activity_at_ms: None,
            completed_at_ms: Some(2),
        }
    }

    /// Only a cancel the parent's own model requested leaves its waiting parent asleep.
    #[test]
    fn only_a_model_interrupt_withholds_the_parent_continuation() {
        assert!(settled_task(ExchangeState::Complete, None).starts_parent_continuation());
        assert!(settled_task(ExchangeState::Failed, None).starts_parent_continuation());
        assert!(
            settled_task(ExchangeState::Cancelled, Some(AgentSource::User))
                .starts_parent_continuation()
        );
        assert!(
            !settled_task(ExchangeState::Cancelled, Some(AgentSource::Model))
                .starts_parent_continuation()
        );
    }
}
