use forge_exchange::input::{AttachmentSelection, InputConfig, InputEditId, InputId};
use serde::{Deserialize, Serialize};

pub(crate) use forge_exchange::input::InputDraft;
pub use forge_exchange::input::{
    InputStatus, InputIntent, InputMessage, InputKind, InputRoute, QuestionReplyContent,
    UserInputContent,
};
use forge_exchange::input::{STOP_DRAFT_PREFIX, STOP_DRAFT_RESTORED};

pub(super) mod send;
mod mutation;
mod queue;
mod readiness;
#[cfg(test)]
pub(crate) use queue::has_admitted_input;
pub(crate) use queue::{ProvisionalInput, ProvisionalInputUpdate, SessionInputQueue};
pub(crate) use readiness::{
    InputQueuePolicy, InputReadiness, PendingInput, ScheduleError, ScheduleResult,
    questions_block_task_work, select_pending_input, successor_turn_pending,
    task_successor_pending,
};
pub(super) mod submissions;
mod steering;
pub(crate) use crate::error::InputRejectedError;
pub(crate) use steering::{interrupt_available, interrupt_candidates, pending_for_restart};

/// Match the claimed revision or bound receipt before updating an input.
pub(crate) enum InputMatch<'a> {
    /// Bind a receipt only to the exact input revision claimed before preparation.
    Claimed(u64),
    /// Apply later evidence only to the input still bound to this receipt.
    Receipt(&'a forge_provider_api::SubmissionId),
}

impl InputMatch<'_> {
    /// Check the exact claim or receipt before changing the message.
    fn admits(&self, message: &InputMessage) -> bool {
        match self {
            Self::Claimed(revision) => {
                message.revision == *revision && message.status() == InputStatus::Sending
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
    /// Determine where Stop leaves the message from its status and receipt.
    ///
    /// `receipt` is the record [`crate::session::provider::submission::Submission::retire_for_stop`]
    /// returned for the message's submission, or `None` for a message that has none.
    pub(crate) fn of(
        status: InputStatus,
        receipt: Option<&crate::session::provider::submission::SubmissionRecord>,
    ) -> Self {
        match status {
            InputStatus::Queued => Self::Held,
            InputStatus::Failed => Self::AwaitsRetry,
            InputStatus::Accepted => Self::KeptInExchange,
            // Only a send stopped before handoff can return an unsent draft.
            InputStatus::Sending => match receipt {
                None => Self::KeptInExchange,
                Some(record) => {
                    use crate::session::provider::submission::SubmissionStatus;
                    match record.send_state {
                        SubmissionStatus::Accepted { .. } => Self::KeptInExchange,
                        SubmissionStatus::Sending { .. } | SubmissionStatus::Discarded => {
                            Self::KeptInExchange
                        }
                        SubmissionStatus::Prepared | SubmissionStatus::Cancelled => {
                            Self::QueuedUnsent
                        }
                    }
                }
            },
        }
    }
}

/// Decide when a queued input can run and which task it belongs to.
pub(crate) trait InputKindExt {
    fn runs_while_queue_paused(&self) -> bool;

    fn submission_policy(
        &self,
        id: InputId,
    ) -> crate::session::provider::submission::SubmissionPolicy;

    fn task_input(
        &self,
    ) -> Option<(
        crate::task::TaskInputKind,
        &crate::task::TaskRevision,
        &crate::task::TaskInputId,
    )>;
}

impl InputKindExt for InputKind {
    /// A task input or reply can pass paused composer drafts.
    ///
    /// A task entry exists only while its task runs, and a Stop pauses the task itself, so the
    /// pause of the composer queue never has to hold one.
    fn runs_while_queue_paused(&self) -> bool {
        matches!(
            self,
            Self::Question { .. }
                | Self::Clarification { .. }
                | Self::TaskEntry { .. }
                | Self::TaskFollowUp { .. }
        )
    }

    /// Choose how the queue tracks an input sent to the provider.
    fn submission_policy(
        &self,
        id: InputId,
    ) -> crate::session::provider::submission::SubmissionPolicy {
        use crate::session::provider::submission::SubmissionPolicy;
        match self {
            Self::User => SubmissionPolicy::Editable(id),
            Self::GoalChanged { .. } => SubmissionPolicy::Transient(id),
            Self::TaskEntry { .. }
            | Self::TaskFollowUp { .. }
            | Self::CheckResult { .. }
            | Self::ChildResults { .. }
            | Self::Question { .. }
            | Self::Clarification { .. }
            | Self::QuestionFollowUp { .. }
            | Self::ResumeQuestions { .. } => SubmissionPolicy::Immutable(id),
            Self::Compact => unreachable!("compaction has no provider input"),
        }
    }

    /// Get the task input that provider acceptance acknowledges, independently of its route.
    fn task_input(
        &self,
    ) -> Option<(
        crate::task::TaskInputKind,
        &crate::task::TaskRevision,
        &crate::task::TaskInputId,
    )> {
        use crate::task::TaskInputKind;
        match self {
            Self::TaskEntry { revision, id, .. } => Some((TaskInputKind::Entry, revision, id)),
            Self::TaskFollowUp { revision, id, .. } => {
                Some((TaskInputKind::FollowUp, revision, id))
            }
            Self::GoalChanged { .. }
            | Self::User
            | Self::Compact
            | Self::CheckResult { .. }
            | Self::ChildResults { .. }
            | Self::Question { .. }
            | Self::Clarification { .. }
            | Self::QuestionFollowUp { .. }
            | Self::ResumeQuestions { .. } => None,
        }
    }
}

#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub struct InputEdit {
    pub id: InputId,
    pub revision: u64,
    pub text: String,
    #[serde(default)]
    pub attachments: Vec<AttachmentSelection>,
    pub config: Option<InputConfig>,
}

#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum InputAction {
    Retry {
        id: InputId,
        revision: u64,
    },
    Resume,
    Submit {
        message: Box<InputMessage>,
    },
    /// Append a compact operation with the given queue entry identity.
    Compact {
        id: InputId,
    },
    Reserve {
        id: InputId,
        revision: u64,
        reservation: InputEditId,
    },
    Commit {
        reservation: InputEditId,
        edits: Vec<InputEdit>,
    },
    /// Release the edit identity from every message it holds, or only from `id`.
    ///
    /// Queue navigation reserves each message it visits. A message the editor leaves
    /// unchanged is released alone, so it can be sent while the edit continues.
    Release {
        reservation: InputEditId,
        #[serde(default, skip_serializing_if = "Option::is_none")]
        id: Option<InputId>,
    },
    Remove {
        id: InputId,
        revision: u64,
    },
}

impl InputAction {
    /// Get the identity of a newly submitted queue entry.
    fn submitted_id(&self) -> Option<&InputId> {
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

#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub struct InputOperation {
    pub id: String,
    #[serde(default, rename = "control_revision")]
    pub pause_revision: u64,
    #[serde(rename = "after_control")]
    pub after_pause: Option<String>,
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
    #[serde(rename = "control_revision")]
    pub pause_revision: u64,
    pub error: Option<String>,
    /// Normalized rejection when the owner can classify the failure.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(crate) error_code: Option<InputRejectedError>,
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
            pause_revision: snapshot.pause_revision,
            snapshot: Some(snapshot),
            ..Self::default()
        }
    }

    fn replay(&self, snapshot: &InputSnapshot) -> Self {
        let mut update = self.clone();
        update.revision = snapshot.revision;
        update.suspended = snapshot.suspended;
        update.pause_revision = snapshot.pause_revision;
        update.snapshot = Some(snapshot.clone());
        update
    }
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct InputSnapshot {
    pub revision: u64,
    pub messages: Vec<InputMessage>,
    pub suspended: bool,
    #[serde(rename = "control_revision")]
    pub pause_revision: u64,
    #[serde(rename = "control_operation_id")]
    pub pause_operation_id: Option<String>,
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
            .filter(move |message| message.is_stop_return() && message.id.as_str().starts_with(&prefix))
    }

    /// Pick the first eligible input in each class and preserve unresolved send evidence.
    pub(crate) fn select_steering(&self) -> Option<usize> {
        self.messages
            .iter()
            .enumerate()
            .filter_map(|(index, message)| {
                let priority = message.steering_priority()?;
                if self.suspended && !message.kind.runs_while_queue_paused() {
                    return None;
                }
                match message.status() {
                    InputStatus::Queued if message.reservation().is_none() => Some((priority, index)),
                    _ => None,
                }
            })
            .min()
            .map(|(_, index)| index)
    }
}

fn stop_draft_prefix(operation_id: &str) -> String {
    format!("{STOP_DRAFT_PREFIX}{}:{operation_id}:", operation_id.len())
}

/// Check whether ending a task can remove its queued or failed input. Queued input never reached the provider, and failed input ended without acceptance;
/// a failed task input whose revision is retired can never be retried under its own authority.
/// An active or accepted send retains its receipt.
pub(crate) fn task_input_retirable(message: &InputMessage) -> bool {
    matches!(
        message.status(),
        InputStatus::Queued | InputStatus::Failed
    )
}
