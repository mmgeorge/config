//! Editor operations for the active session's input queue.
pub use crate::session::input::{InputAction, InputOperation, InputSnapshot, InputUpdate};
pub use forge_exchange::input::{AttachmentSelection, InputChoice, InputConfig};
pub use forge_exchange::input::{
    InputDelivery, InputDraft, InputIntent, InputMessage, InputPurpose, InputSubmissionTarget,
};
use forge_protocol::RpcRequest;
use serde::{Deserialize, Serialize};

#[derive(Serialize, Deserialize)]
pub struct GetInput {}

impl RpcRequest for GetInput {
    const METHOD: &'static str = "session.active.input.get";
    type Response = InputSnapshot;
}

#[derive(Clone, Serialize, Deserialize)]
pub struct ApplyInput {
    #[serde(flatten)]
    pub operation: InputOperation,
    #[serde(
        default,
        skip_serializing_if = "Option::is_none",
        deserialize_with = "decode_target"
    )]
    pub target: Option<InputSubmissionTarget>,
}

// An omitted target selects ordinary input. An explicit null is an invalid target.
fn decode_target<'de, D: serde::Deserializer<'de>>(
    input: D,
) -> Result<Option<InputSubmissionTarget>, D::Error> {
    InputSubmissionTarget::deserialize(input).map(Some)
}

impl RpcRequest for ApplyInput {
    const METHOD: &'static str = "session.active.input.apply";
    type Response = InputUpdate;
}

impl ApplyInput {
    pub fn new(id: impl Into<String>, action: InputAction) -> Self {
        Self {
            operation: InputOperation {
                id: id.into(),
                control_revision: 0,
                after_control: None,
                action,
            },
            target: None,
        }
    }

    pub fn submit(id: &str, text: &str, intent: InputIntent) -> Self {
        let message = InputMessage::queued(InputDraft {
            id: id.into(),
            text: text.into(),
            purpose: InputPurpose::User,
            attachments: Vec::new(),
            config: None,
            intent,
        });
        Self::new(
            id,
            InputAction::Submit {
                message: Box::new(message),
            },
        )
    }

    /// Submit the expanded draft while retaining the original composer input for recall.
    pub fn submit_draft(
        operation_id: &str,
        id: &str,
        intent: InputIntent,
        draft: crate::attachment::PromptDraft,
        authored: Option<crate::attachment::PromptDraft>,
    ) -> Self {
        let message = InputMessage::queued(InputDraft {
            id: id.into(),
            text: draft.text,
            purpose: InputPurpose::User,
            attachments: draft.attachments,
            config: None,
            intent,
        })
        .with_authored_draft(authored);
        Self::new(
            operation_id,
            InputAction::Submit {
                message: Box::new(message),
            },
        )
    }
}

#[derive(Default, Serialize, Deserialize)]
pub struct CancelTurn {
    #[serde(skip_serializing_if = "Option::is_none")]
    pub operation_id: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub restore_prompt_if_no_output: Option<bool>,
}

impl RpcRequest for CancelTurn {
    const METHOD: &'static str = "session.active.turn.cancel";
    type Response = CancelReceipt;
}

#[derive(Debug, Serialize, Deserialize)]
pub struct CancelReceipt {
    pub cancel_requested: bool,
    pub command_id: String,
    pub sequence: u64,
    pub revision: u64,
    pub(crate) outcome: crate::session::command::CommandOutcome,
    pub input_control_revision: u64,
    pub input_control_operation_id: Option<String>,
    pub input_suspended: bool,
    pub input: InputSnapshot,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub restored_drafts: Vec<RestoredDraft>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub restored_draft_ids: Vec<RestoredDraftId>,
}

#[derive(Debug, Serialize, Deserialize)]
pub struct RestoredDraft {
    pub text: String,
    pub attachments: Vec<AttachmentSelection>,
}

#[derive(Debug, Serialize, Deserialize)]
pub struct RestoredDraftId {
    pub id: String,
    pub revision: u64,
}

#[derive(Serialize, Deserialize)]
pub struct GetState {}

#[derive(Serialize, Deserialize)]
pub struct AgentHistory {}

impl RpcRequest for AgentHistory {
    const METHOD: &'static str = "session.active.agent.history.list";
    type Response = serde_json::Value;
}

impl RpcRequest for GetState {
    const METHOD: &'static str = "session.active.state.get";
    type Response = ActiveState;
}

/// The session and its input queue observed at one live publication boundary.
#[derive(Debug, Deserialize)]
pub struct ActiveState {
    pub session: crate::session::HarnessSession,
    pub status: SessionStatus,
    pub input: InputSnapshot,
    pub live_publication: PublicationBoundary,
    pub questions: forge_exchange::question::QuestionSnapshot,
    pub artifact: Vec<crate::session::planning::ArtifactSummary>,
    pub agent: AgentState,
    pub observed_agents: Vec<crate::session::agents::ObservedAgent>,
    #[serde(default)]
    pub prompt_recall: bool,
    pub prompt_history: Option<Vec<crate::attachment::PromptDraft>>,
}

impl ActiveState {
    /// A paused task can coexist with an unrelated working chat turn.
    pub fn task_status(&self) -> Option<crate::session::tasks::TaskStatus> {
        self.session
            .active_task
            .as_ref()
            .map(crate::session::tasks::Task::status)
    }
}

/// Full snapshots and incremental updates carry the same workflow phase.
pub use crate::session::state_machine::{SessionPhase as SessionStatus, WorkflowActivity};

#[derive(Debug, Deserialize)]
pub struct PublicationBoundary {
    pub epoch: String,
    pub sequence: u64,
}

#[derive(Debug, Deserialize)]
pub struct AgentState {
    pub summary: std::collections::HashMap<String, crate::protocol::input::AgentSummary>,
}

/// Submit a prompt from the composer, optionally retaining its document lifetime.
#[derive(Default, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct SubmitPrompt {
    pub text: String,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub attachments: Vec<AttachmentSelection>,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub queued: bool,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub intent: Option<InputIntent>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub input_id: Option<forge_exchange::input::InputId>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub operation_id: Option<forge_exchange::input::CommandId>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub config: Option<InputConfig>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub model: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub effort: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub service_tier: Option<crate::session::provider::ServiceTier>,
    #[serde(default, skip_serializing_if = "InputChoice::is_omitted")]
    pub context_window: InputChoice<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub submission: Option<ComposerSubmission>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub target: Option<super::RootTarget>,
    #[serde(rename = "_command", skip_serializing_if = "Option::is_none")]
    pub command: Option<crate::session::receipts::CommandIdentity>,
}

impl SubmitPrompt {
    /// Submit an editor-authored message without overriding model defaults.
    pub fn new(text: impl Into<String>) -> Self {
        Self {
            text: text.into(),
            ..Self::default()
        }
    }

    /// Retain a caller-supplied idempotency key across retries.
    pub fn identified(id: &str, text: impl Into<String>) -> crate::error::Result<Self> {
        Ok(Self {
            operation_id: Some(forge_exchange::input::CommandId::new(id.to_owned())?),
            ..Self::new(text)
        })
    }
}

impl RpcRequest for SubmitPrompt {
    const METHOD: &'static str = "session.active.prompt.submit";
    type Response = PromptReceipt;
}

/// Bind an admission event to the document whose draft it acknowledges.
#[derive(Deserialize, Serialize)]
pub struct ComposerSubmission {
    pub document: Option<forge_buffer::identity::DocumentId>,
    pub token: u64,
}

/// Identify the queue input admitted by a direct prompt submission.
#[derive(Deserialize)]
pub struct PromptReceipt {
    pub input_id: String,
    pub accepted: bool,
}

#[derive(Serialize)]
#[serde(tag = "action", rename_all = "snake_case")]
pub enum ContextCommand {
    Compact { operation_id: String },
}

#[derive(Debug, Deserialize)]
#[serde(tag = "state", rename_all = "snake_case")]
pub enum CompactionReceipt {
    Completed,
    Failed { error: String },
    OutcomeUnknown { error: String },
}

impl RpcRequest for ContextCommand {
    const METHOD: &'static str = "session.active.command.apply";
    type Response = CompactionReceipt;
}

/// Interrupt the active turn to collect pending steering input.
#[derive(Serialize)]
pub struct InterruptTurn {}

impl RpcRequest for InterruptTurn {
    const METHOD: &'static str = "session.active.turn.interrupt";
    type Response = InterruptReceipt;
}

#[derive(Serialize, Deserialize)]
pub struct InterruptReceipt {
    pub(crate) outcome: crate::session::command::CommandOutcome,
}

impl InterruptReceipt {
    /// Identify an interrupt that had no eligible turn.
    pub fn no_work(&self) -> bool {
        use crate::session::command::{CancellationOutcome, CommandOutcome};
        matches!(
            self.outcome,
            CommandOutcome::Cancelled(CancellationOutcome::NoWork)
        )
    }
}

/// Project the latest exchange state when one exists, otherwise the agent's own lifecycle.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(untagged)]
pub enum AgentSummaryState {
    /// Preserve the identity's opening or closing state before its first assignment.
    Agent(crate::session::agents::AgentState),
    /// Show the most recent assignment's lifecycle.
    Exchange(crate::session::ExchangeState),
}

/// Publish the latest assignment and cumulative tool usage for a managed child.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct AgentSummary {
    pub state: AgentSummaryState,
    pub elapsed_ms: u64,
    pub running_since_ms: Option<i64>,
    pub tool_label: Option<String>,
    pub run_tool_label: Option<String>,
    pub target: Option<forge_provider_api::TurnAddress>,
    pub exchange_count: usize,
    pub latest_exchange_id: Option<String>,
}
