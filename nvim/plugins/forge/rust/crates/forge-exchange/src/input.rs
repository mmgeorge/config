//! Serialized inputs, authored prompts and delivery state shared by live queues and history.
use serde::{Deserialize, Serialize};

mod attachment;
mod config;
mod content;
mod continuation;
mod message;
mod prompt;
mod provider;
mod question;
mod target;

pub use attachment::{AttachmentSelection, InputAttachment, PromptDraft};
pub use config::{InputChoice, InputConfig};
pub use content::{QuestionReplyContent, UserInputContent};
pub use continuation::{ExchangeContinuationSelection, SelectedTask};
pub use message::{ContentUndo, DeliveryUndo, InputDraft, InputMessage, InputMessageError};
pub use prompt::PromptId;
pub use provider::{ProviderInput, parse_user_input};
pub use question::{QuestionId, QuestionMessageKind};
pub use target::{
    ApprovalQuestionSetId, CommandId, ContextCompactionId, EmptyIdentity, InputEditId, InputId,
    InputSubmissionTarget, PlanId,
};

#[derive(Clone, Debug, Default, Deserialize, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum InputIntent {
    #[default]
    Auto,
    Queue,
}

/// Selects whether admission starts a queued turn or adds input to the active turn.
#[derive(Clone, Copy, Debug, Deserialize, Serialize, PartialEq, Eq)]
#[serde(rename_all = "snake_case")]
pub enum InputRoute {
    Turn,
    Steering,
}

/// How accepted typed input reached its provider, which decides what proves it was read.
#[derive(Clone, Copy, Debug, Eq, PartialEq, serde::Deserialize, serde::Serialize)]
#[serde(rename_all = "snake_case")]
pub enum AcceptedInputDelivery {
    /// The input joined a running native turn, which reports when the model reads it.
    Steering,
    /// The input is the prompt of the invocation that carried it, as when a steer the provider
    /// refused before dispatch is resent as the next turn's prompt. The model reads a turn's
    /// prompt when that turn starts, and no provider echoes it, so acceptance is the evidence.
    TurnPrompt,
}

#[derive(Clone, Copy, Debug, Default, Deserialize, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum InputDelivery {
    #[default]
    Queued,
    Delivering,
    Accepted,
    Failed,
}

/// Keeps user input independent of task selection and fences generated task input by revision.
#[derive(Clone, Debug, Default, Deserialize, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum InputPurpose {
    #[default]
    User,
    /// Run compaction at this entry's position in the live input queue.
    Compact,
    /// Deliver a collected result only to the exchange that requested its run.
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
    /// Keep taskless continuation tied to the immutable exchange selected before admission.
    #[serde(
        rename = "workflow_continuation",
        alias = "explicit_question_continuation"
    )]
    ExplicitQuestionContinuation {
        exchange: ExchangeContinuationSelection,
    },
    QuestionContinuation {
        exchange_id: String,
    },
    /// Notify only the captured invocation. The actual entry stays on the task.
    #[serde(skip)]
    TaskNotice {
        revision: crate::task::TaskRevision,
    },
    TaskEntry {
        revision: crate::task::TaskRevision,
        id: crate::task::TaskInputId,
        /// Announce the task only on its first entry; a resumed entry continues the same task.
        #[serde(default, skip_serializing_if = "Option::is_none")]
        start: Option<crate::task::TaskStart>,
    },
    TaskContinuation {
        revision: crate::task::TaskRevision,
        id: crate::task::TaskInputId,
        completed_turn_id: crate::task::TaskTurnId,
        reason: String,
    },
}

impl InputPurpose {
    /// Identify composer input subject to user queue ordering and Stop.
    pub fn is_composer_input(&self) -> bool {
        matches!(self, Self::User | Self::Compact)
    }

    pub fn deliverable_exchange(&self) -> Option<&str> {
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
