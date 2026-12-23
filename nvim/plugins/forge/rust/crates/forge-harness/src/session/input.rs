use forge_exchange::input::{AttachmentSelection, InputConfig};
use serde::{Deserialize, Serialize};

pub(crate) use forge_exchange::input::InputDraft;
pub use forge_exchange::input::{
    InputDelivery, InputIntent, InputMessage, InputPurpose, InputRoute, QuestionReplyContent,
    UserInputContent,
};
use forge_exchange::input::{STOP_DRAFT_PREFIX, STOP_DRAFT_RESTORED};

mod authority;
mod journal;
mod mutation;
pub(crate) use authority::{InputAuthorityError, input_purpose_is_current};
mod queue;
mod readiness;
#[cfg(test)]
pub(crate) use queue::has_admitted_input;
pub(crate) use queue::{SessionInputQueue, SteeringTransfer};
pub(crate) use readiness::{
    InputOfferError, InputQueuePolicy, InputReadiness, PendingInput, TaskSuccessor, TurnOfferGates,
    questions_block_task_work, select_pending_input, successor_turn_pending,
    task_successor_pending,
};
mod rejection;
mod steering;
pub(crate) use rejection::InputRejection;
pub(crate) use steering::{interrupt_available, interrupt_candidates, pending_for_restart};

/// Delivery order within an active invocation. Check results have a separate inbox.
#[derive(Clone, Copy, Eq, Ord, PartialEq, PartialOrd)]
pub(crate) enum SteeringInputKind {
    User,
    Question,
    Deliverable,
}

/// Decide how a recorded input participates in the live queue.
pub(crate) trait InputDeliveryPolicy {
    fn steering_kind(&self) -> Option<SteeringInputKind>;
    fn keeps_queue_place(&self) -> bool;
    fn retracted_copy(&self, id: String) -> Self;
}

impl InputDeliveryPolicy for InputMessage {
    /// Classify input that can target an invocation independently of queued follow-ups.
    fn steering_kind(&self) -> Option<SteeringInputKind> {
        if self.intent != InputIntent::Auto || self.config.is_some() || self.text.trim().is_empty()
        {
            return None;
        }
        match &self.purpose {
            InputPurpose::User => Some(SteeringInputKind::User),
            InputPurpose::Question { .. } => Some(SteeringInputKind::Question),
            InputPurpose::CheckResult { .. } | InputPurpose::ChildResults { .. } => {
                Some(SteeringInputKind::Deliverable)
            }
            _ => None,
        }
    }

    /// Report whether a Stop that retracts this message leaves its unsent copy at its position.
    ///
    /// A follow-up, or the resend copy of a stopped prompt, runs in queue order, so the entries
    /// behind it were submitted after it and its copy stays ahead of them. Like any failed
    /// entry at the head, the copy holds them until the user retries, edits, or removes it. An
    /// automatic prompt ran ahead of the queue instead, and holds no place among its entries.
    fn keeps_queue_place(&self) -> bool {
        self.intent == InputIntent::Queue
    }

    /// Create the unsent entry that keeps a retracted prompt's content under a new identity.
    ///
    /// The provider journal answers a later preparation of an identity it has seen with that
    /// identity's record, and a retracted prompt's record can be `Accepted`, so a retry under the
    /// old identity would never be sent. The entry stays failed, which no owner delivers, until
    /// the user retries, edits, or removes it. It becomes a follow-up whatever the prompt's
    /// intent was, because the user stopped the prompt: a retry must wait its turn in the queue
    /// instead of steering active work, and a newer prompt must not wait behind it.
    fn retracted_copy(&self, id: String) -> Self {
        let reason = if matches!(self.purpose, InputPurpose::Compact) {
            "Compaction was interrupted. Retry to compact again."
        } else {
            "Interrupted before the model replied. Retry to send it again."
        };
        self.recoverable_copy(id, reason)
    }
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
    /// `receipt` is the record [`crate::session::provider::submission::Submission::retire_for_stop`]
    /// returned for the message's submission, or `None` for a message that has none.
    pub(crate) fn of(
        delivery: InputDelivery,
        receipt: Option<&crate::session::provider::submission::SubmissionRecord>,
    ) -> Self {
        match delivery {
            InputDelivery::Queued => Self::Held,
            InputDelivery::Failed => Self::AwaitsRetry,
            InputDelivery::Accepted => Self::KeptInExchange,
            // Only a send stopped before handoff can return an unsent draft.
            InputDelivery::Delivering => match receipt {
                None => Self::KeptInExchange,
                Some(record) => {
                    use crate::session::provider::submission::SendAttemptState;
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

/// Apply live admission and task receipt policies to a recorded input.
pub(crate) trait InputPurposeExt {
    fn runs_while_queue_paused(&self) -> bool;

    fn submission_policy(
        &self,
        id: crate::session::command::InputId,
    ) -> crate::session::provider::submission::SubmissionPolicy;

    fn task_receipt(
        &self,
    ) -> Option<(
        crate::session::tasks::TaskReceiptInput,
        &crate::session::tasks::TaskRevision,
        &crate::session::tasks::TaskInputId,
    )>;
}

impl InputPurposeExt for InputPurpose {
    /// An independently authorized task input or reply can pass parked composer drafts.
    ///
    /// A task entry exists only while its task runs, and a Stop pauses the task itself, so the
    /// pause of the composer queue never has to hold one.
    fn runs_while_queue_paused(&self) -> bool {
        matches!(
            self,
            Self::Question { .. }
                | Self::Clarification { .. }
                | Self::TaskEntry { .. }
                | Self::TaskContinuation { .. }
        )
    }

    /// Bind a native send to its owner before any attempt can cross the provider boundary.
    fn submission_policy(
        &self,
        id: crate::session::command::InputId,
    ) -> crate::session::provider::submission::SubmissionPolicy {
        use crate::session::provider::submission::SubmissionPolicy;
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
    fn task_receipt(
        &self,
    ) -> Option<(
        crate::session::tasks::TaskReceiptInput,
        &crate::session::tasks::TaskRevision,
        &crate::session::tasks::TaskInputId,
    )> {
        use crate::session::tasks::TaskReceiptInput;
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
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct InputEdit {
    pub id: String,
    pub revision: u64,
    pub text: String,
    #[serde(default)]
    pub attachments: Vec<AttachmentSelection>,
    pub config: Option<InputConfig>,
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
