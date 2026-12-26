//! Editor operations for the active session's input queue.
pub use crate::session::input::InputAction;
pub(crate) use crate::session::input::InputOperation;
pub use crate::session::input::InputSnapshot;
pub use crate::session::input::InputUpdate;
pub use forge_exchange::input::AttachmentSelection;
use forge_exchange::input::EmptyIdentityError;
pub use forge_exchange::input::InputChoice;
pub use forge_exchange::input::InputConfig;
pub(crate) use forge_exchange::input::InputDraft;
pub use forge_exchange::input::InputEditId;
pub use forge_exchange::input::InputId;
pub use forge_exchange::input::InputKind;
pub use forge_exchange::input::InputMessage;
pub(crate) use forge_exchange::input::InputRevision;
pub use forge_exchange::input::InputStatus;
pub use forge_exchange::input::InputSubmissionTarget;
pub use forge_exchange::input::PromptDraft;
use forge_protocol::RpcRequest;
use serde::{Deserialize, Serialize};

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

    /// Submit a text prompt that can steer the running turn, using its input ID as the operation ID.
    pub fn submit(id: &str, text: &str) -> Result<Self, EmptyIdentityError> {
        Self::prompt(id, text, true)
    }

    /// Submit a text prompt that waits for its own exchange.
    pub fn queue(id: &str, text: &str) -> Result<Self, EmptyIdentityError> {
        Self::prompt(id, text, false)
    }

    fn prompt(id: &str, text: &str, can_steer: bool) -> Result<Self, EmptyIdentityError> {
        let draft = crate::attachment::PromptDraft {
            text: text.into(),
            attachments: Vec::new(),
        };
        Self::submit_draft(id, id, can_steer, draft, None)
    }

    /// Submit the expanded draft while retaining the original composer input for recall.
    pub fn submit_draft(
        operation_id: &str,
        id: &str,
        can_steer: bool,
        draft: crate::attachment::PromptDraft,
        authored: Option<crate::attachment::PromptDraft>,
    ) -> Result<Self, EmptyIdentityError> {
        let message = InputMessage::queued(InputDraft {
            id: InputId::new(id)?,
            text: draft.text,
            kind: InputKind::User,
            attachments: draft.attachments,
            config: None,
            can_steer,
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
    pub(crate) command_id: String,
    pub sequence: u64,
    pub(crate) revision: u64,
    pub(crate) outcome: crate::session::command::CommandOutcome,
    pub(crate) input_control_revision: u64,
    pub(crate) input_control_operation_id: Option<String>,
    pub input_suspended: bool,
    pub input: InputSnapshot,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub restored_drafts: Vec<PromptDraft>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub(crate) restored_draft_ids: Vec<InputRevision>,
}

/// Full snapshots and incremental updates carry the same workflow phase.
pub use crate::session::phase::SessionPhase as SessionStatus;

/// Identify a position in a session's live editor event stream.
#[derive(Debug, Deserialize, Serialize)]
pub struct EventCursor<Epoch = String> {
    pub epoch: Epoch,
    pub sequence: u64,
}

/// Outcome of an interrupt request.
#[derive(Serialize)]
pub struct InterruptReceipt {
    pub(crate) outcome: crate::session::command::CommandOutcome,
}
