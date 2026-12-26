//! Serialized inputs, authored prompts and send status shared by live queues and history.
use serde::{Deserialize, Serialize};

mod attachment;
mod config;
mod content;
mod message;
mod prompt;
mod provider;
mod question;
mod selection;
mod target;

pub use attachment::AttachmentSelection;
pub use attachment::InputAttachment;
pub use attachment::PromptDraft;
pub use config::InputChoice;
pub use config::InputConfig;
pub use content::QuestionReplyContent;
pub use content::UserInputContent;
pub use message::ContentUndo;
pub use message::InputDraft;
pub use message::InputMessage;
pub use message::InputMessageError;
pub use message::InputRevision;
pub use message::InputStatusUndo;
pub use message::SteeringPriority;
pub use prompt::PromptId;
pub use provider::ProviderInput;
pub use provider::parse_user_input;
pub use question::QuestionId;
pub use question::QuestionMessageKind;
pub use selection::TaskSelection;
pub use target::ApprovalQuestionSetId;
pub use target::CommandId;
pub use target::ContextCompactionId;
pub use target::EmptyIdentityError;
pub use target::InputEditId;
pub use target::InputId;
pub use target::InputSubmissionTarget;
pub use target::PlanId;

/// A refused steer may be retried as a new turn. Each attempt records its own route.
#[derive(Clone, Copy, Debug, Deserialize, Serialize, PartialEq, Eq)]
#[serde(rename_all = "snake_case")]
pub enum InputRoute {
    Turn,
    Steering,
}

#[derive(Clone, Copy, Debug, Default, Deserialize, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum InputStatus {
    #[default]
    Queued,
    #[serde(rename = "delivering")]
    Sending,
    Accepted,
    Failed,
}

/// Keeps user input independent of task selection and fences generated task input by revision.
#[derive(Clone, Debug, Default, Deserialize, PartialEq, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum InputKind {
    #[default]
    User,
    /// Run compaction at this entry's position in the live input queue.
    Compact,
    /// Send a collected result only to the exchange that requested its run.
    CheckResult { exchange_id: String, run_id: String },
    /// Answer the plan review question selected by the caller.
    Clarification { target: InputSubmissionTarget },
    Question {
        #[serde(default, skip_serializing_if = "Option::is_none")]
        content_revision: Option<u64>,
        question_id: QuestionId,
        task_id: Option<String>,
        message_kind: QuestionMessageKind,
        reply: forge_provider_api::QuestionReply,
        #[serde(default, skip_serializing_if = "Vec::is_empty")]
        additional_replies: Vec<forge_provider_api::QuestionReply>,
    },
    /// Ask the current provider to wrap up. The new goal still starts on the next turn.
    #[serde(skip)]
    GoalChanged { revision: crate::task::TaskRevision },
    TaskEntry {
        revision: crate::task::TaskRevision,
        id: crate::task::TaskInputId,
        /// Announce the task only on its first entry; a resumed entry continues the same task.
        #[serde(default, skip_serializing_if = "Option::is_none")]
        start: Option<crate::task::TaskStart>,
    },
    #[serde(rename = "task_continuation")]
    TaskFollowUp {
        revision: crate::task::TaskRevision,
        id: crate::task::TaskInputId,
        completed_turn_id: crate::task::TaskTurnId,
        reason: String,
    },
}

impl InputKind {
    /// Identify composer input subject to user queue ordering and Stop.
    pub fn is_composer_input(&self) -> bool {
        matches!(self, Self::User | Self::Compact)
    }

    /// Get the exchange that requested a child or check result.
    pub fn result_exchange_id(&self) -> Option<&str> {
        match self {
            Self::CheckResult { exchange_id, .. } => Some(exchange_id),
            _ => None,
        }
    }
}

pub const STOP_DRAFT_RESTORED: &str = "Returned by Stop. Retry or edit this draft.";
pub const STOP_DRAFT_PREFIX: &str = "stop-draft:";
