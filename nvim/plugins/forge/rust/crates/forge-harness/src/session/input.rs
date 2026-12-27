use forge_exchange::input::{AttachmentSelection, InputConfig, InputEditId, InputId};
use serde::{Deserialize, Serialize};

pub(crate) use forge_exchange::input::InputDraft;
pub use forge_exchange::input::InputKind;
pub use forge_exchange::input::InputMessage;
pub(crate) use forge_exchange::input::InputRoute;
pub use forge_exchange::input::InputStatus;
pub use forge_exchange::input::QuestionReplyContent;
pub use forge_exchange::input::UserInputContent;
use forge_exchange::input::{STOP_DRAFT_PREFIX, STOP_DRAFT_RESTORED};

mod mutation;
mod queue;
mod readiness;
pub(super) mod send;
pub(crate) use queue::ProvisionalInput;
pub(crate) use queue::ProvisionalInputUpdate;
pub(crate) use queue::SessionInputQueue;
#[cfg(test)]
pub(crate) use queue::has_admitted_input;
pub(crate) use readiness::InputQueuePolicy;
pub(crate) use readiness::InputReadiness;
pub use readiness::PendingInput;
pub(crate) use readiness::ScheduleError;
pub(super) use readiness::can_send;
pub(crate) use readiness::questions_block_task_work;
pub(crate) use readiness::select_pending_input;
pub(crate) use readiness::successor_turn_pending;
pub(crate) use readiness::task_successor_pending;
mod steering;
pub(super) mod submissions;
pub(crate) use submissions::InputSubmissionError;
pub(crate) use crate::error::InputRejectedError;
pub(crate) use steering::interrupt_available;
pub(crate) use steering::interrupt_candidates;
pub(crate) use steering::pending_for_restart;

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
            | Self::Question { .. }
            | Self::Clarification { .. } => SubmissionPolicy::Immutable(id),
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
            | Self::Question { .. }
            | Self::Clarification { .. } => None,
        }
    }
}

#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub struct InputEdit {
    pub(crate) id: InputId,
    pub(crate) revision: u64,
    pub(crate) text: String,
    #[serde(default)]
    pub(crate) attachments: Vec<AttachmentSelection>,
    pub(crate) config: Option<InputConfig>,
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
    pub(crate) revision: u64,
    pub upsert: Vec<InputMessage>,
    pub removed: Vec<String>,
    pub(crate) suspended: bool,
    #[serde(rename = "control_revision")]
    pub(crate) pause_revision: u64,
    pub error: Option<String>,
    /// Normalized rejection when the owner can classify the failure.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(crate) error_code: Option<InputRejectedError>,
    pub(crate) prepend: bool,
    /// Identity of the input this update retracted. A retracted user prompt's unsent copy is the
    /// update's only upsert, and it stays in the queue for the user to retry, edit, or remove.
    pub(crate) retracted: Option<String>,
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
        self.messages.iter().filter(move |message| {
            message.is_stop_return() && message.id.as_str().starts_with(&prefix)
        })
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
                    InputStatus::Queued if message.reservation().is_none() => {
                        Some((priority, index))
                    }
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
