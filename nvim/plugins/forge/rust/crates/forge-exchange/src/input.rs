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

pub use attachment::{AttachmentSelection, InputAttachment, PromptDraft};
pub use config::{InputChoice, InputConfig};
pub use content::{QuestionReplyContent, UserInputContent};
pub use message::{
    ContentUndo, InputDraft, InputMessage, InputMessageError, InputRevision, InputStatusUndo,
    SteeringPriority,
};
pub use prompt::PromptId;
pub use provider::{ProviderInput, parse_user_input};
pub use question::{QuestionId, QuestionMessageKind};
pub use selection::{ExchangeSelection, TaskSelection};
pub use target::{
    ApprovalQuestionSetId, CommandId, ContextCompactionId, EmptyIdentityError, InputEditId, InputId,
    InputSubmissionTarget, PlanId,
};

#[derive(Clone, Debug, Default, Deserialize, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum InputIntent {
    #[default]
    Auto,
    Queue,
}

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
    CheckResult {
        exchange_id: String,
        run_id: String,
    },
    /// Resume the assigning exchange with child reports already in its recipient inbox.
    ChildResults {
        exchange_id: String,
    },
    /// Preserve the exact legacy planning/exchange question selected by the caller.
    Clarification {
        target: InputSubmissionTarget,
    },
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
    /// Resume the exact exchange the user selected in the question view.
    #[serde(
        rename = "workflow_continuation",
        alias = "explicit_question_continuation"
    )]
    ResumeQuestions {
        exchange: ExchangeSelection,
    },
    /// Send the answers automatically once the last required question is resolved.
    #[serde(rename = "question_continuation")]
    QuestionFollowUp {
        exchange_id: String,
    },
    /// Ask the current provider to wrap up. The new goal still starts on the next turn.
    #[serde(skip)]
    GoalChanged {
        revision: crate::task::TaskRevision,
    },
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
            Self::ChildResults { exchange_id } | Self::CheckResult { exchange_id, .. } => {
                Some(exchange_id)
            }
            _ => None,
        }
    }
}

pub const STOP_DRAFT_RESTORED: &str = "Returned by Stop. Retry or edit this draft.";
pub const STOP_DRAFT_PREFIX: &str = "stop-draft:";
