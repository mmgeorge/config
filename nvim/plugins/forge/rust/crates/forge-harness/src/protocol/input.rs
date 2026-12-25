//! Editor operations for the active session's input queue.
pub use crate::session::input::{InputAction, InputOperation, InputSnapshot, InputUpdate};
pub use forge_exchange::input::{
    AttachmentSelection, InputChoice, InputConfig, InputEditId, InputId, InputRevision, PromptDraft,
};
pub use forge_exchange::input::{
    InputStatus, InputDraft, InputIntent, InputMessage, InputKind, InputSubmissionTarget,
};
use forge_exchange::input::EmptyIdentityError;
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
                pause_revision: 0,
                after_pause: None,
                action,
            },
            target: None,
        }
    }

    /// Submit a text prompt using its input ID as the operation ID.
    pub fn submit(id: &str, text: &str, intent: InputIntent) -> Result<Self, EmptyIdentityError> {
        Self::submit_draft(
            id,
            id,
            intent,
            crate::attachment::PromptDraft { text: text.into(), attachments: Vec::new() },
            None,
        )
    }

    /// Submit the expanded draft while retaining the original composer input for recall.
    pub fn submit_draft(
        operation_id: &str,
        id: &str,
        intent: InputIntent,
        draft: crate::attachment::PromptDraft,
        authored: Option<crate::attachment::PromptDraft>,
    ) -> Result<Self, EmptyIdentityError> {
        let message = InputMessage::queued(InputDraft {
            id: InputId::new(id)?,
            text: draft.text,
            kind: InputKind::User,
            attachments: draft.attachments,
            config: None,
            intent,
        })
        .with_authored_draft(authored);
        Ok(Self::new(
            operation_id,
            InputAction::Submit {
                message: Box::new(message),
            },
        ))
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
    pub restored_drafts: Vec<PromptDraft>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub restored_draft_ids: Vec<InputRevision>,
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

/// The session and its input queue at one editor event cursor.
#[derive(Debug, Deserialize)]
pub struct ActiveState {
    pub session: crate::session_info::SessionInfo,
    pub status: SessionStatus,
    pub input: InputSnapshot,
    #[serde(rename = "live_publication")]
    pub event_cursor: EventCursor,
    pub questions: forge_exchange::question::QuestionSnapshot,
    pub artifact: Vec<crate::plan::ArtifactSummary>,
    pub agent: AgentState,
    #[serde(rename = "observed_agents")]
    pub children: Vec<crate::session::agents::Agent>,
    #[serde(default)]
    pub prompt_recall: bool,
    pub prompt_history: Option<Vec<crate::attachment::PromptDraft>>,
}

impl ActiveState {
    /// A paused task can coexist with an unrelated working chat turn.
    pub fn task_status(&self) -> Option<crate::task::TaskStatus> {
        self.session
            .active_task
            .as_ref()
            .map(crate::task::Task::status)
    }
}

/// Full snapshots and incremental updates carry the same workflow phase.
pub use crate::session::phase::{SessionPhase as SessionStatus, WorkflowActivity};

/// Identify a position in a session's live editor event stream.
#[derive(Debug, Deserialize, Serialize)]
pub struct EventCursor<Epoch = String> {
    pub epoch: Epoch,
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
    pub service_tier: Option<forge_provider_api::ServiceTier>,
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

/// Lifecycle recorded with a saved agent identity.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum AgentLifecycle {
    Starting,
    Ready,
    Closing,
    Closed,
}

/// Decode the last assignment or the saved agent lifecycle before its first assignment.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(untagged)]
pub enum AgentSummaryState {
    /// Preserve the identity's opening or closing state before its first assignment.
    Agent(AgentLifecycle),
    /// Show the most recent assignment's lifecycle.
    Exchange(forge_exchange::ExchangeState),
}

/// Read a saved managed-agent summary from an older host.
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
