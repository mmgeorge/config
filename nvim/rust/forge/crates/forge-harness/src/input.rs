use serde::{Deserialize, Serialize};
use serde_json::Value;

mod content;
pub use content::{QuestionReplyContent, UserInputContent};

mod authority;
mod journal;
mod message;
mod mutation;
pub(crate) use authority::{InputAuthorityError, input_purpose_is_current};
pub(crate) use message::InputDraft;
pub use message::InputMessage;
mod queue;
mod readiness;
pub(crate) use queue::{SessionInputQueue, SteeringTransfer};
#[cfg(test)]
pub(crate) use queue::has_admitted_input;
pub(crate) use readiness::{
    InputOfferError,
    InputQueuePolicy, InputReadiness, PendingInput, TaskSuccessor, TurnOfferGates,
    questions_block_task_work, select_pending_input, successor_turn_pending,
    task_successor_pending,
};
mod rejection;
mod steering;
pub(crate) use steering::{interrupt_available, interrupt_candidates, pending_for_restart};
pub(crate) use rejection::InputRejection;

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

/// Delivery order within an active invocation. Check results have a separate inbox.
#[derive(Clone, Copy, Eq, Ord, PartialEq, PartialOrd)]
pub(crate) enum SteeringInputKind {
    User,
    Question,
    Deliverable,
}

/// Result of selecting from the inputs addressed to an active invocation.
pub(crate) enum SteeringSelection {
    Ready(usize),
    Empty,
}

/// Require the claimed revision or its bound receipt before updating delivery.
pub(crate) enum InputDeliveryGuard<'a> {
    /// Bind a receipt only to the exact input revision claimed before preparation.
    Claimed(u64),
    /// Apply later evidence only to the input still bound to this receipt.
    Receipt(&'a forge_provider_api::SubmissionId),
}

impl InputDeliveryGuard<'_> {
    /// Get whether the message still holds the authority this guard observed.
    fn admits(&self, message: &InputMessage) -> bool {
        match self {
            Self::Claimed(revision) => {
                message.revision == *revision && message.delivery() == InputDelivery::Delivering
            }
            Self::Receipt(receipt) => message.submission_id() == Some(receipt.as_str()),
        }
    }
}

/// Where a Stop leaves one message of the user queue.
///
/// [`SessionInputQueue::suspend_for_stop`] applies this to every user message in the commit that
/// pauses the queue, so each message has exactly one place after the Stop. A prompt the Stop
/// returns to the composer is retracted before that commit by [`SessionInputQueue::retract`],
/// which leaves an unsent copy that this function then reads as [`Self::AwaitsRetry`].
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum StopDisposition {
    /// No owner claimed the message. It stays queued and unsent.
    Held,
    /// An owner claimed the message and the provider never received it. It returns to the queue
    /// unsent, as a follow-up.
    QueuedUnsent,
    /// The stopped exchange keeps the input after handoff.
    KeptInExchange,
    /// The message failed before the Stop and waits for the user's retry, edit, or removal.
    AwaitsRetry,
}

impl StopDisposition {
    /// Choose the disposition from the message's delivery and its receipt.
    ///
    /// `receipt` is the record [`crate::provider::submission::Submission::retire_for_stop`]
    /// returned for the message's submission, or `None` for a message that has none.
    pub(crate) fn of(
        delivery: InputDelivery,
        receipt: Option<&crate::provider::submission::SubmissionRecord>,
    ) -> Self {
        match delivery {
            InputDelivery::Queued => Self::Held,
            InputDelivery::Failed => Self::AwaitsRetry,
            InputDelivery::Accepted => Self::KeptInExchange,
            // Only a send stopped before handoff can return an unsent draft.
            InputDelivery::Delivering => match receipt {
                None => Self::KeptInExchange,
                Some(record) => {
                    use crate::provider::submission::SendAttemptState;
                    match record.delivery {
                        SendAttemptState::Accepted { .. } => Self::KeptInExchange,
                        SendAttemptState::Sending { .. } | SendAttemptState::Discarded => {
                            Self::KeptInExchange
                        }
                        SendAttemptState::Prepared | SendAttemptState::Cancelled => {
                            Self::QueuedUnsent
                        }
                    }
                }
            },
        }
    }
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
        target: crate::exchange::command::InputSubmissionTarget,
    },
    Question {
        #[serde(default, skip_serializing_if = "Option::is_none")]
        content_revision: Option<u64>,
        question_id: crate::question::QuestionId,
        task_id: Option<String>,
        message_kind: crate::question::QuestionMessageKind,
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
        exchange: crate::exchange::command::ExchangeContinuationSelection,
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
        start: Option<crate::exchange::TaskStart>,
    },
    TaskContinuation {
        revision: crate::task::TaskRevision,
        id: crate::task::TaskInputId,
        completed_turn_id: crate::task::TaskTurnId,
        reason: String,
    },
}

impl InputPurpose {
    /// Bind a native send to its owner before any attempt can cross the provider boundary.
    pub(crate) fn submission_policy(
        &self,
        id: crate::exchange::command::InputId,
    ) -> crate::provider::submission::SubmissionPolicy {
        use crate::provider::submission::SubmissionPolicy;
        match self {
            Self::User => SubmissionPolicy::Editable(id),
            Self::TaskNotice { .. } => SubmissionPolicy::Notice(id),
            Self::TaskEntry { .. }
            | Self::TaskContinuation { .. }
            | Self::CheckResult { .. }
            | Self::ChildResults { .. }
            | Self::Question { .. }
            | Self::Clarification { .. }
            | Self::QuestionContinuation { .. }
            | Self::ExplicitQuestionContinuation { .. } => SubmissionPolicy::Immutable(id),
            Self::Compact => unreachable!("compaction has no provider input"),
        }
    }

    /// Get the workflow input acknowledged by delivery, independently of its route.
    pub(crate) fn task_receipt(
        &self,
    ) -> Option<(
        crate::task::TaskReceiptInput,
        &crate::task::TaskRevision,
        &crate::task::TaskInputId,
    )> {
        use crate::task::TaskReceiptInput;
        match self {
            Self::TaskEntry { revision, id, .. } => Some((TaskReceiptInput::Entry, revision, id)),
            Self::TaskContinuation { revision, id, .. } => {
                Some((TaskReceiptInput::Continuation, revision, id))
            }
            Self::TaskNotice { .. }
            | Self::User
            | Self::Compact
            | Self::CheckResult { .. }
            | Self::ChildResults { .. }
            | Self::Question { .. }
            | Self::Clarification { .. }
            | Self::QuestionContinuation { .. }
            | Self::ExplicitQuestionContinuation { .. } => None,
        }
    }

    /// Identify composer input subject to user queue ordering and Stop.
    pub(crate) fn is_composer_input(&self) -> bool {
        matches!(self, Self::User | Self::Compact)
    }

    pub(crate) fn deliverable_exchange(&self) -> Option<&str> {
        match self {
            Self::ChildResults { exchange_id } | Self::CheckResult { exchange_id, .. } => {
                Some(exchange_id)
            }
            _ => None,
        }
    }
}

impl InputPurpose {
    /// An independently authorized task input or reply can pass parked composer drafts.
    ///
    /// A task entry exists only while its task runs, and a Stop pauses the task itself, so the
    /// pause of the composer queue never has to hold one.
    pub(crate) fn runs_while_queue_paused(&self) -> bool {
        matches!(
            self,
            Self::Question { .. }
                | Self::Clarification { .. }
                | Self::TaskEntry { .. }
                | Self::TaskContinuation { .. }
        )
    }
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct InputEdit {
    pub id: String,
    pub revision: u64,
    pub text: String,
    #[serde(default)]
    pub attachments: Vec<Value>,
    pub config: Option<Value>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum InputAction {
    Retry {
        id: String,
        revision: u64,
    },
    Resume,
    Submit {
        message: Box<InputMessage>,
    },
    /// Append a compact operation with the given queue entry identity.
    Compact {
        id: String,
    },
    Reserve {
        id: String,
        revision: u64,
        reservation: String,
    },
    Commit {
        reservation: String,
        edits: Vec<InputEdit>,
    },
    /// Release the edit identity from every message it holds, or only from `id`.
    ///
    /// Queue navigation reserves each message it visits. A message the editor leaves
    /// unchanged is released alone, so it can be delivered while the edit continues.
    Release {
        reservation: String,
        #[serde(default, skip_serializing_if = "Option::is_none")]
        id: Option<String>,
    },
    Remove {
        id: String,
        revision: u64,
    },
}

impl InputAction {
    /// Get the identity of a newly submitted queue entry.
    fn submitted_id(&self) -> Option<&str> {
        match self {
            Self::Submit { message } => Some(&message.id),
            Self::Compact { id } => Some(id),
            Self::Retry { .. }
            | Self::Resume
            | Self::Reserve { .. }
            | Self::Commit { .. }
            | Self::Release { .. }
            | Self::Remove { .. } => None,
        }
    }
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct InputOperation {
    pub id: String,
    #[serde(default)]
    pub control_revision: u64,
    pub after_control: Option<String>,
    pub action: InputAction,
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct InputUpdate {
    pub snapshot: Option<InputSnapshot>,
    pub operation_id: Option<String>,
    pub revision: u64,
    pub upsert: Vec<InputMessage>,
    pub removed: Vec<String>,
    pub suspended: bool,
    pub control_revision: u64,
    pub error: Option<String>,
    /// Normalized rejection when the owner can classify the failure.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(crate) error_code: Option<InputRejection>,
    pub prepend: bool,
    /// Identity of the input this update retracted. A retracted user prompt's unsent copy is the
    /// update's only upsert, and it stays in the queue for the user to retry, edit, or remove.
    pub retracted: Option<String>,
}

impl InputUpdate {
    /// Acknowledge a targeted clarification committed outside the user input queue.
    pub(crate) fn question_committed(operation_id: String, snapshot: InputSnapshot) -> Self {
        Self {
            operation_id: Some(operation_id),
            revision: snapshot.revision,
            suspended: snapshot.suspended,
            control_revision: snapshot.control_revision,
            snapshot: Some(snapshot),
            ..Self::default()
        }
    }

    fn replay(&self, snapshot: &InputSnapshot) -> Self {
        let mut update = self.clone();
        update.revision = snapshot.revision;
        update.suspended = snapshot.suspended;
        update.control_revision = snapshot.control_revision;
        update.snapshot = Some(snapshot.clone());
        update
    }
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct InputSnapshot {
    pub revision: u64,
    pub messages: Vec<InputMessage>,
    pub suspended: bool,
    pub control_revision: u64,
    pub control_operation_id: Option<String>,
}

impl InputSnapshot {
    /// Find the return receipt that still needs an editor to take ownership of its drafts.
    pub(crate) fn restored_stop_drafts(
        &self,
        operation_id: &str,
    ) -> impl Iterator<Item = &InputMessage> {
        let prefix = stop_draft_prefix(operation_id);
        self.messages
            .iter()
            .filter(move |message| message.is_stop_return() && message.id.starts_with(&prefix))
    }

    /// Pick the first eligible input in each class and preserve unresolved send evidence.
    pub(crate) fn select_steering(&self) -> SteeringSelection {
        let candidate = self
            .messages
            .iter()
            .enumerate()
            .filter_map(|(index, message)| {
                let kind = message.steering_kind()?;
                if self.suspended && !message.purpose.runs_while_queue_paused() {
                    return None;
                }
                match message.delivery() {
                    InputDelivery::Queued if message.reservation().is_none() => Some((kind, index)),
                    _ => None,
                }
            })
            .min();
        match candidate {
            Some((_, index)) => SteeringSelection::Ready(index),
            None => SteeringSelection::Empty,
        }
    }
}

const STOP_DRAFT_RESTORED: &str = "Returned by Stop. Retry or edit this draft.";
const STOP_DRAFT_PREFIX: &str = "stop-draft:";

fn stop_draft_prefix(operation_id: &str) -> String {
    format!("{STOP_DRAFT_PREFIX}{}:{operation_id}:", operation_id.len())
}

#[cfg(test)]
mod durability_test;

/// Report whether task input sits outside native delivery, so retiring its task authority can
/// remove it. Queued input never reached the provider, and failed input ended without acceptance;
/// a failed task input whose revision is retired can never be retried under its own authority.
/// Delivering, unknown, and accepted input stay owned by their delivery receipts.
pub(crate) fn task_input_retirable(message: &InputMessage) -> bool {
    matches!(
        message.delivery(),
        InputDelivery::Queued | InputDelivery::Failed
    )
}
