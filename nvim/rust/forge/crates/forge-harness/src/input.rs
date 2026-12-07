use std::{
    collections::HashMap,
    sync::{Arc, Mutex},
};

use anyhow::{Context, Result, ensure};
use serde::{Deserialize, Serialize};
use serde_json::Value;

mod content;
pub use content::{QuestionReplyContent, UserInputContent};

mod authority;
mod journal;
mod message;
pub(crate) use message::is_user_steering_text;
mod mutation;
pub(crate) use authority::{InputAuthorityError, input_purpose_is_current};
pub(crate) use message::InputDraft;
pub use message::InputMessage;
use mutation::QueueMutation;
mod rejection;
pub(crate) use rejection::InputRejection;

/// Separate caller-controlled input from host-owned diagnostic delivery.
#[derive(Clone, Copy, Default, PartialEq, Eq)]
pub(crate) enum InputChannel {
    /// Accept editable user input and respect explicit queue controls.
    #[default]
    User,
    /// Retain immutable check evidence independently of user queue controls.
    CheckResults,
}

/// Distinguish an unavailable retained journal from a missing operation receipt.
#[derive(Debug, thiserror::Error)]
#[error("input operation journal is unavailable")]
pub(crate) struct InputJournalUnavailable;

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
    CheckResult,
}

/// Result of selecting from the inputs addressed to an active invocation.
pub(crate) enum SteeringSelection {
    Ready(usize),
    Uncertain,
    Empty,
}

/// Require observed queued/claimed content or its bound receipt before updating delivery.
pub(crate) enum InputDeliveryGuard<'a> {
    /// Settle local work only while the original unsent revision is still unreserved.
    Queued(u64),
    /// Bind a receipt only to the exact input revision claimed before preparation.
    Claimed(u64),
    /// Apply later evidence only to the input still bound to this receipt.
    Receipt(&'a forge_provider_api::SubmissionId),
}

impl InputDeliveryGuard<'_> {
    /// Get whether the message still holds the authority this guard observed.
    fn admits(&self, message: &InputMessage) -> bool {
        match self {
            Self::Queued(revision) => {
                message.revision == *revision
                    && message.delivery() == InputDelivery::Queued
                    && message.reservation().is_none()
                    && message.submission_id().is_none()
            }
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
    /// The Stop cannot prove that the send never reached the provider. The message is queued
    /// again as a resend copy.
    QueuedForResend,
    /// The provider accepted the message, or the message has no receipt and its owner still
    /// settles it. The stopped exchange keeps it, and its receipt settles the queue entry.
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
            // Only an accepted receipt proves the provider holds the message. Every other
            // receipt state sends the message again, whatever intent an earlier retirement
            // recorded, because a prompt sent twice costs less than a prompt that never ran.
            InputDelivery::Delivering | InputDelivery::Unknown => match receipt {
                None => Self::KeptInExchange,
                Some(record) => {
                    use crate::provider::submission::SubmissionState;
                    match record.delivery {
                        SubmissionState::Accepted { .. } => Self::KeptInExchange,
                        SubmissionState::Sending { .. } | SubmissionState::Discarded => {
                            Self::QueuedForResend
                        }
                        SubmissionState::Prepared | SubmissionState::Cancelled => {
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
    Unknown,
    Failed,
}

/// Keeps user input independent of task selection and fences generated task input by revision.
#[derive(Clone, Debug, Default, Deserialize, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum InputPurpose {
    #[default]
    User,
    /// Deliver a collected result only to the exchange that requested its run.
    CheckResult {
        exchange_id: String,
        run_id: String,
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

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct InputOperation {
    pub id: String,
    #[serde(default)]
    pub control_revision: u64,
    pub after_control: Option<String>,
    pub action: InputAction,
}

/// Match the admitted check evidence across owner-local queue revisions.
fn check_admission_matches(original: &str, retry: &InputOperation) -> Result<bool> {
    let admitted: InputOperation = serde_json::from_str(original)?;
    let (InputAction::Submit { mut message }, InputAction::Submit { message: retry }) =
        (admitted.action, &retry.action)
    else {
        return Ok(false);
    };
    message.revision = retry.revision;
    Ok(serde_json::to_value(message)? == serde_json::to_value(retry)?)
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
    /// Normalized rejection, absent on success and on receipts from older runtimes.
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

/// Carry the claimed message and the editor delta committed at the same revision.
pub(crate) struct InputClaim {
    pub(crate) message: InputMessage,
    pub(crate) update: Option<InputUpdate>,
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
                // Unknown delivery must be resolved before offering another input of this class.
                match message.delivery() {
                    InputDelivery::Unknown => Some((kind, false, index)),
                    InputDelivery::Queued if message.reservation().is_none() => {
                        Some((kind, true, index))
                    }
                    _ => None,
                }
            })
            .min();
        match candidate {
            Some((_, true, index)) => SteeringSelection::Ready(index),
            Some((_, false, _)) => SteeringSelection::Uncertain,
            None => SteeringSelection::Empty,
        }
    }
}

const STOP_DRAFT_RESTORED: &str = "Returned by Stop. Retry or edit this draft.";
const STOP_OPENING_UNKNOWN: &str = "Delivery unknown. Retry may send this prompt again.";
const STOP_DRAFT_PREFIX: &str = "stop-draft:";

fn stop_draft_prefix(operation_id: &str) -> String {
    format!("{STOP_DRAFT_PREFIX}{}:{operation_id}:", operation_id.len())
}

#[derive(Default)]
struct InputState {
    snapshot: InputSnapshot,
    submitted: std::collections::HashSet<String>,
    operation: HashMap<String, (String, InputUpdate)>,
}

/// The durable queue predecessor and selected rows for an ownership transfer.
pub(crate) struct SteeringTransfer<'queue> {
    pub(crate) revision: u64,
    pub(crate) control_revision: u64,
    pub(crate) previous_control: Option<&'queue str>,
    pub(crate) message_count: usize,
    pub(crate) operation_id: &'queue str,
    pub(crate) removed: &'queue [(usize, InputMessage)],
    pub(crate) source_start: usize,
}

/// Own one session's accepted input and commit mutations before publishing them.
#[derive(Default)]
pub(crate) struct SessionInputQueue {
    channel: InputChannel,
    state: Mutex<InputState>,
    journal: Option<Mutex<journal::InputJournal>>,
    /// Provider journal whose records an explicit discard of uncertain input retires.
    submissions: Option<Arc<crate::provider::submission::SubmissionStore>>,
    stop_collection: Arc<tokio::sync::watch::Sender<Option<String>>>,
    pub changed: Arc<tokio::sync::Notify>,
}

/// Keep a Stop result pending while its retired work can still change the returned drafts.
pub(crate) struct StopDraftCollection {
    operation: String,
    steers: Vec<InputMessage>,
    pending: Arc<tokio::sync::watch::Sender<Option<String>>>,
}

struct StopDraftOrder<'stop> {
    opening: Option<&'stop str>,
    claimed: &'stop [InputMessage],
}

impl StopDraftCollection {
    pub(crate) fn operation(&self) -> &str {
        &self.operation
    }

    pub(crate) fn steers(&self) -> &[InputMessage] {
        &self.steers
    }
}

impl Drop for StopDraftCollection {
    fn drop(&mut self) {
        self.pending.send_if_modified(|operation| {
            if operation.as_deref() == Some(self.operation.as_str()) {
                *operation = None;
                return true;
            }
            false
        });
    }
}

impl SessionInputQueue {
    /// Restore accepted input suspended, retaining delivery evidence without replaying it.
    ///
    /// `exchanged_inputs` names the inputs that already own an exchange in the transcript. A
    /// prompt interrupted before dispatch is shown once: as that interrupted exchange when one
    /// exists, otherwise as a failed queue entry the user retries explicitly.
    pub(crate) fn open(
        root: &std::path::Path,
        session_id: &str,
        submissions: &Arc<crate::provider::submission::SubmissionStore>,
        exchanged_inputs: &std::collections::HashSet<String>,
    ) -> Result<Self> {
        Self::restore(
            root,
            session_id,
            submissions,
            InputChannel::User,
            exchanged_inputs,
        )
    }

    /// Restore one delivery channel without sharing its control or idempotency state.
    pub(crate) fn open_channel(
        root: &std::path::Path,
        session_id: &str,
        submissions: &Arc<crate::provider::submission::SubmissionStore>,
        channel: InputChannel,
    ) -> Result<Self> {
        Self::restore(root, session_id, submissions, channel, &Default::default())
    }

    fn restore(
        root: &std::path::Path,
        session_id: &str,
        submissions: &Arc<crate::provider::submission::SubmissionStore>,
        channel: InputChannel,
        exchanged_inputs: &std::collections::HashSet<String>,
    ) -> Result<Self> {
        // Load active input independently of completed interaction history.
        let mut journal = journal::InputJournal::open_channel(root, session_id, channel)?;
        let (mut state, restored) = journal.load()?;
        if restored {
            let mut submitted = Vec::new();
            state.snapshot.control_revision = state
                .snapshot
                .control_revision
                .checked_add(1)
                .context("input control revision exhausted")?;
            state.snapshot.revision = state
                .snapshot
                .revision
                .checked_add(1)
                .context("input revision exhausted")?;
            // Retain receipt evidence and complete the queue side of any committed Stop retirement.
            let mut cancelled = std::collections::HashSet::new();
            let mut restored_drafts = Vec::new();
            let automatic = Self::automatic_prompts(&state.snapshot.messages);
            for message in &mut state.snapshot.messages {
                if message.reservation().is_some() {
                    message.reserve(None)?;
                    message.revision = message
                        .revision
                        .checked_add(1)
                        .context("input message revision exhausted")?;
                }
                if let Some(id) = message.submission_id() {
                    let submission = submissions.submission(id)?;
                    let record = submission.record()?;
                    ensure!(
                        record.request.harness_session_id == session_id,
                        "input submission belongs to another session"
                    );
                    match record.delivery {
                        crate::provider::submission::SubmissionState::Accepted { .. } => {
                            if message.route() == Some(InputRoute::Steering)
                                && matches!(message.purpose, InputPurpose::User)
                                && let Some((scope, delivery)) = record.steering_target()
                            {
                                ensure!(
                                    record.input_message_id.as_deref() == Some(message.id.as_str()),
                                    "steering receipt belongs to another input"
                                );
                                journal.restore_accepted_steering(
                                    message,
                                    &submission,
                                    scope,
                                    delivery,
                                )?;
                            }
                            message.set_delivery(InputDelivery::Accepted, None, None)?;
                        }
                        crate::provider::submission::SubmissionState::Sending { .. } => {
                            let reason = if matches!(message.purpose, InputPurpose::User) {
                                "Delivery unconfirmed. Retry may send this prompt again."
                            } else {
                                "Delivery requires reconciliation before retry"
                            };
                            message.set_delivery(
                                InputDelivery::Unknown,
                                None,
                                Some(reason.into()),
                            )?;
                        }
                        crate::provider::submission::SubmissionState::Prepared => {
                            if channel == InputChannel::CheckResults {
                                submission.retire_prepared()?;
                                message.queue();
                            } else if exchanged_inputs.contains(&message.id) {
                                // The transcript already shows this prompt as an interrupted
                                // exchange, so it settles there and never runs again.
                                submission.retire_prepared()?;
                                cancelled.insert(message.id.clone());
                            } else {
                                message.set_delivery(
                                    InputDelivery::Failed,
                                    None,
                                    Some(
                                        "Interrupted before provider dispatch; retry explicitly"
                                            .into(),
                                    ),
                                )?;
                            }
                        }
                        // Retirement can commit before the queue sees it. Preserve explicit
                        // return intent without treating ordinary cancellation as queued work.
                        crate::provider::submission::SubmissionState::Cancelled
                            if channel == InputChannel::User
                                && record.restores_draft_after_stop() =>
                        {
                            let draft = message
                                .retracted_copy(format!("retracted:{}", uuid::Uuid::new_v4()));
                            if state.submitted.insert(draft.id.clone()) {
                                submitted.push(draft.id.clone());
                            }
                            // The copy takes the place `retract_at` would have given it.
                            if message.keeps_queue_place() {
                                *message = draft;
                                continue;
                            }
                            cancelled.insert(message.id.clone());
                            restored_drafts.push(draft);
                        }
                        crate::provider::submission::SubmissionState::Cancelled
                            if (channel == InputChannel::CheckResults
                                || record.returns_to_queue())
                                && message.delivery() != InputDelivery::Failed =>
                        {
                            if record.retired_for_stop() {
                                message.intent = InputIntent::Queue;
                            }
                            message.queue();
                        }
                        crate::provider::submission::SubmissionState::Cancelled
                            if message.delivery() == InputDelivery::Failed => {}
                        crate::provider::submission::SubmissionState::Discarded
                            if channel == InputChannel::User && record.resends_after_stop() =>
                        {
                            message.queue_resend(submission.receipt_id().clone(), false);
                            if state.submitted.insert(message.id.clone()) {
                                submitted.push(message.id.clone());
                            }
                        }
                        crate::provider::submission::SubmissionState::Cancelled
                        | crate::provider::submission::SubmissionState::Discarded => {
                            cancelled.insert(message.id.clone());
                        }
                    }
                    message.revision = message
                        .revision
                        .checked_add(1)
                        .context("input message revision exhausted")?;
                } else if message.resend_unsettled() {
                    // The Stop that queued this copy never settled its interrupt, and the
                    // provider it waited on is gone. The copy stays, as after an interrupt that
                    // brought no acknowledgment.
                    message.settle_resend();
                    message.revision = message
                        .revision
                        .checked_add(1)
                        .context("input message revision exhausted")?;
                } else if message.delivery() == InputDelivery::Delivering {
                    message.queue();
                    message.revision = message
                        .revision
                        .checked_add(1)
                        .context("input message revision exhausted")?;
                }
            }
            // Recovery holds every restored prompt as a Stop does, and the loop above completes a
            // Stop whose receipt retirement committed before its queue update, so the automatic
            // prompts take the place a Stop gives them.
            if channel == InputChannel::User {
                Self::restore_stop_order(&mut state.snapshot, &automatic);
            }
            state.snapshot.messages.retain(|message| {
                message.delivery() != InputDelivery::Accepted && !cancelled.contains(&message.id)
            });
            state.snapshot.messages.extend(restored_drafts);
            if channel == InputChannel::User && !state.snapshot.messages.is_empty() {
                state.snapshot.suspended = true;
            }
            // Publish recovered revisions only after the suspended state is durable.
            journal.save(
                &state.snapshot,
                None,
                submitted.iter().map(String::as_str),
                &Default::default(),
            )?;
        }
        Ok(Self {
            channel,
            state: Mutex::new(state),
            journal: Some(Mutex::new(journal)),
            submissions: Some(submissions.clone()),
            stop_collection: Arc::default(),
            changed: Arc::default(),
        })
    }

    /// Remove queue state and duplicate receipts only when the session is explicitly deleted.
    pub(crate) fn delete_persisted(root: &std::path::Path, session_id: &str) -> Result<()> {
        journal::InputJournal::open(root, session_id)?.delete()
    }

    /// Commit the ordered state and its new admission evidence before releasing the queue lock.
    fn commit<'input>(
        &self,
        mutation: QueueMutation<'_>,
        receipt: Option<(&str, &str, &InputUpdate)>,
        submitted: impl IntoIterator<Item = &'input str>,
    ) -> Result<()> {
        if let Some(journal) = &self.journal {
            journal
                .lock()
                .map_err(|_| anyhow::anyhow!("input journal lock poisoned"))?
                .save(
                    mutation.snapshot(),
                    receipt,
                    submitted,
                    &mutation.removed_ids(),
                )?;
        }
        mutation.commit();
        Ok(())
    }

    pub(crate) fn has_pending(&self) -> Result<(u64, bool)> {
        let state = self
            .state
            .lock()
            .map_err(|_| anyhow::anyhow!("input queue lock poisoned"))?;
        Ok((
            state.snapshot.revision,
            state.snapshot.messages.iter().any(|message| {
                !message.requires_explicit_stop_recovery()
                    && !matches!(
                        message.delivery(),
                        InputDelivery::Delivering | InputDelivery::Accepted
                    )
            }),
        ))
    }

    pub fn snapshot(&self) -> Result<InputSnapshot> {
        let state = self
            .state
            .lock()
            .map_err(|_| anyhow::anyhow!("input queue lock poisoned"))?;
        Ok(state.snapshot.clone())
    }

    pub(crate) fn collect_stop_drafts(
        &self,
        operation: &str,
        steers: Vec<InputMessage>,
    ) -> StopDraftCollection {
        let operation = operation.to_owned();
        self.stop_collection.send_replace(Some(operation.clone()));
        StopDraftCollection {
            operation,
            steers,
            pending: self.stop_collection.clone(),
        }
    }

    pub(crate) async fn wait_for_stop_drafts(&self, operation: &str) {
        let mut pending = self.stop_collection.subscribe();
        let _ = pending
            .wait_for(|current| current.as_deref() != Some(operation))
            .await;
    }

    /// Recognize an admitted identity after its active delivery has been removed.
    pub(crate) fn owns(&self, id: &str) -> Result<bool> {
        Ok(self
            .state
            .lock()
            .map_err(|_| anyhow::anyhow!("input queue lock poisoned"))?
            .submitted
            .contains(id))
    }

    pub fn operation(&self, id: &str) -> Result<Option<InputUpdate>> {
        let state = self
            .state
            .lock()
            .map_err(|_| anyhow::anyhow!("input queue lock poisoned"))?;
        Ok(state
            .operation
            .get(id)
            .map(|(_, receipt)| receipt.replay(&state.snapshot)))
    }

    /// Check whether the current delivery control resumed the specified recovery hold.
    pub(crate) fn resumed_recovery_hold(&self, hold: &str) -> Result<bool> {
        let state = self
            .state
            .lock()
            .map_err(|_| anyhow::anyhow!("input queue lock poisoned"))?;
        let snapshot = &state.snapshot;
        if snapshot.suspended || snapshot.control_operation_id.as_deref() != Some(hold) {
            return Ok(false);
        }
        // Resume advances the revision while preserving the Stop identity used by delayed Send.
        for (request, receipt) in state.operation.values() {
            if receipt.control_revision == snapshot.control_revision
                && receipt.error.is_none()
                && receipt.error_code.is_none()
            {
                let request: InputOperation = serde_json::from_str(request)?;
                if matches!(request.action, InputAction::Resume)
                    && request.control_revision.checked_add(1) == Some(snapshot.control_revision)
                {
                    return Ok(true);
                }
            }
        }
        Ok(false)
    }

    /// Get the immutable admission receipt without pairing an old delta with the current queue revision.
    pub(crate) fn admission_receipt(
        &self,
        id: &str,
    ) -> std::result::Result<Option<InputUpdate>, InputJournalUnavailable> {
        let state = self.state.lock().map_err(|_| InputJournalUnavailable)?;
        Ok(state.operation.get(id).map(|(_, receipt)| receipt.clone()))
    }

    /// Get immutable successful check admissions, including removed and delivered messages.
    pub(crate) fn check_result_receipts(&self) -> Result<Vec<InputUpdate>> {
        let state = self
            .state
            .lock()
            .map_err(|_| anyhow::anyhow!("input queue lock poisoned"))?;
        state
            .operation
            .values()
            .filter(|(_, receipt)| receipt.error.is_none())
            .filter_map(|(request, receipt)| {
                match serde_json::from_str::<InputOperation>(request) {
                    Ok(InputOperation {
                        action: InputAction::Submit { message },
                        ..
                    }) if matches!(message.purpose, InputPurpose::CheckResult { .. }) => {
                        Some(Ok(receipt.clone()))
                    }
                    Ok(_) => None,
                    Err(error) => Some(Err(error.into())),
                }
            })
            .collect()
    }

    /// Remove internal task or check inputs whose originating authority is no longer current.
    /// Only unreserved revisions outside delivery are removed; see [`task_input_retirable`].
    pub(crate) fn retire_internal_input(
        &self,
        retired: &[(String, u64)],
    ) -> Result<Option<InputUpdate>> {
        let mut retained = self
            .state
            .lock()
            .map_err(|_| anyhow::anyhow!("input queue lock poisoned"))?;
        let mut mutation = QueueMutation::new(&mut retained.snapshot);
        let mut update = InputUpdate::default();
        for index in (0..mutation.messages().len()).rev() {
            let message = &mutation.messages()[index];
            let remove = matches!(
                message.purpose,
                InputPurpose::TaskEntry { .. }
                    | InputPurpose::TaskContinuation { .. }
                    | InputPurpose::CheckResult { .. }
            ) && task_input_retirable(message)
                && message.reservation().is_none()
                && retired
                    .iter()
                    .any(|(id, revision)| *id == message.id && *revision == message.revision);
            if remove {
                update.removed.push(mutation.remove(index).id.clone());
            }
        }
        if update.removed.is_empty() {
            return Ok(None);
        }
        update.removed.reverse();
        mutation.advance(&mut update);
        self.commit(mutation, None, None)?;
        drop(retained);
        self.changed.notify_one();
        Ok(Some(update))
    }

    /// Clear pending and in-flight results for the stopped conversation.
    pub(crate) fn retire_stopped_check_inputs(
        &self,
        retired_runs: Option<&std::collections::HashSet<String>>,
    ) -> Result<()> {
        ensure!(
            self.channel == InputChannel::CheckResults,
            "expected the check result queue"
        );
        let mut retained = self
            .state
            .lock()
            .map_err(|_| anyhow::anyhow!("input queue lock poisoned"))?;
        let should_retire = |message: &InputMessage| {
            retired_runs.is_none_or(|runs| {
            matches!(&message.purpose, InputPurpose::CheckResult { run_id, .. } if runs.contains(run_id))
                || message.turn().is_some_and(|turn| turn.check_results().any(|result| runs.contains(&result.run_id)))
        })
        };
        if let Some(submissions) = &self.submissions {
            for id in retained
                .snapshot
                .messages
                .iter()
                .filter(|message| should_retire(message))
                .filter_map(InputMessage::submission_id)
            {
                submissions.submission(id)?.discard()?;
            }
        }
        let mut mutation = QueueMutation::new(&mut retained.snapshot);
        let mut removed = false;
        for index in (0..mutation.messages().len()).rev() {
            if should_retire(&mutation.messages()[index]) {
                mutation.remove(index);
                removed = true;
            }
        }
        if !removed {
            return Ok(());
        }
        mutation.advance(&mut InputUpdate::default());
        self.commit(mutation, None, None)?;
        drop(retained);
        self.changed.notify_one();
        Ok(())
    }

    pub fn apply(&self, operation: InputOperation) -> Result<InputUpdate> {
        self.apply_with_retry_evidence(operation, None)
    }

    /// Re-enable uncertain input after retained non-acceptance or explicit prompt retry authorization.
    /// Validate revision and receipt identity again under the input commit lock.
    pub(crate) fn retry_reconciled(
        &self,
        operation: InputOperation,
        evidence: &crate::provider::submission::SubmissionRecord,
    ) -> Result<InputUpdate> {
        self.apply_with_retry_evidence(operation, Some(evidence))
    }

    /// Validate a complete candidate before atomically publishing input and command receipts.
    fn apply_with_retry_evidence(
        &self,
        operation: InputOperation,
        evidence: Option<&crate::provider::submission::SubmissionRecord>,
    ) -> Result<InputUpdate> {
        ensure!(
            !operation.id.is_empty(),
            "input operation identity is required"
        );
        let request = serde_json::to_string(&operation)?;
        let mut retained = self
            .state
            .lock()
            .map_err(|_| anyhow::anyhow!("input queue lock poisoned"))?;
        if let Some((original, receipt)) = retained.operation.get(&operation.id) {
            let replay = original == &request
                || crate::storage::database::EVENT_HISTORY_ACTIVE
                    && self.channel == InputChannel::CheckResults
                    && check_admission_matches(original, &operation)?;
            ensure!(replay, "input operation identity was reused");
            return Ok(receipt.replay(&retained.snapshot));
        }
        if matches!(
            &operation.action,
            InputAction::Submit { .. } | InputAction::Remove { .. }
        ) && let Some(journal) = &self.journal
            && let Some(mut receipt) = journal
                .lock()
                .map_err(|_| anyhow::anyhow!("input journal lock poisoned"))?
                .replay_prompt_action(&operation.id, &operation.action, &retained.snapshot)?
        {
            let snapshot = receipt.snapshot.take();
            retained
                .operation
                .insert(operation.id, (request, receipt.clone()));
            receipt.snapshot = snapshot;
            return Ok(receipt);
        }
        let mut update = InputUpdate {
            operation_id: Some(operation.id.clone()),
            ..Default::default()
        };
        // Validate the complete edit before changing any message in the queue.
        let channel_valid = match (&self.channel, &operation.action) {
            (InputChannel::User, InputAction::Submit { message }) => {
                !matches!(message.purpose, InputPurpose::CheckResult { .. })
            }
            (InputChannel::CheckResults, InputAction::Submit { message }) => {
                matches!(message.purpose, InputPurpose::CheckResult { .. })
                    && message.turn().is_some()
                    && message.config.is_none()
                    && message.attachments.is_empty()
            }
            (InputChannel::CheckResults, _) => false,
            (InputChannel::User, _) => true,
        };
        let validation = if !channel_valid {
            Err(InputRejection::WrongChannel)
        } else if let InputAction::Submit { message } = &operation.action
            && retained.submitted.contains(&message.id)
        {
            Err(InputRejection::AlreadySubmitted)
        } else {
            Self::validate_retry_evidence(&retained.snapshot, &operation, evidence)
                .and_then(|reconciled| Self::validate(&retained.snapshot, &operation, reconciled))
        };
        // Retire the uncertain provider record before the queue forgets it. A failed queue
        // commit then leaves a discarded record behind an entry the next removal still finds.
        let validation = match (&validation, &operation.action) {
            (Ok(()), InputAction::Remove { id, revision }) => {
                match Self::uncertain(&retained.snapshot, id, *revision) {
                    Some(submission) => match &self.submissions {
                        Some(submissions) => {
                            submissions.submission(submission)?.discard()?;
                            validation
                        }
                        None => Err(InputRejection::DeliveryStarted),
                    },
                    None => validation,
                }
            }
            _ => validation,
        };
        let submitted = match (&validation, &operation.action) {
            (Ok(()), InputAction::Submit { message }) => Some(message.id.clone()),
            _ => None,
        };
        let mut mutation = QueueMutation::new(&mut retained.snapshot);
        let needs_snapshot = match validation {
            Err(error) => {
                update.error = Some(error.to_string());
                update.error_code = Some(error);
                false
            }
            Ok(()) => Self::apply_action(
                &mut mutation,
                operation.action,
                operation.control_revision,
                operation.after_control.as_deref(),
                &mut update,
            ),
        };
        mutation.advance(&mut update);
        self.commit(
            mutation,
            Some((&operation.id, &request, &update)),
            submitted.as_deref(),
        )?;
        retained
            .operation
            .insert(operation.id, (request, update.clone()));
        if let Some(id) = submitted {
            retained.submitted.insert(id);
        }
        if needs_snapshot {
            update.snapshot = Some(retained.snapshot.clone());
        }
        drop(retained);
        self.changed.notify_one();
        Ok(update)
    }

    /// Validate retained authority for retrying the exact queued delivery.
    fn validate_retry_evidence(
        snapshot: &InputSnapshot,
        operation: &InputOperation,
        evidence: Option<&crate::provider::submission::SubmissionRecord>,
    ) -> Result<bool, InputRejection> {
        let Some(evidence) = evidence else {
            return Ok(false);
        };
        let InputAction::Retry { id, revision } = &operation.action else {
            return Err(InputRejection::DeliveryUnconfirmed);
        };
        let message = snapshot
            .messages
            .iter()
            .find(|message| message.id == *id)
            .ok_or(InputRejection::InputMissing)?;
        if message.revision != *revision || message.submission_id() != Some(evidence.id.as_str()) {
            return Err(InputRejection::RevisionChanged);
        }
        if evidence.allows_explicit_retry() {
            if !matches!(message.purpose, InputPurpose::User)
                || message.reservation().is_some()
                || evidence.input_message_id.as_deref() != Some(id.as_str())
            {
                return Err(InputRejection::DeliveryUnconfirmed);
            }
        } else if !matches!(
            evidence.delivery,
            crate::provider::submission::SubmissionState::Prepared
                | crate::provider::submission::SubmissionState::Cancelled
        ) {
            return Err(InputRejection::DeliveryUnconfirmed);
        }
        Ok(message.delivery() == InputDelivery::Unknown)
    }

    fn validate(
        snapshot: &InputSnapshot,
        operation: &InputOperation,
        reconciled: bool,
    ) -> Result<(), InputRejection> {
        match &operation.action {
            InputAction::Retry { id, revision } => {
                if reconciled {
                    return Ok(());
                }
                let message = Self::editable(snapshot, id, *revision)?;
                if message.delivery() != InputDelivery::Failed {
                    return Err(InputRejection::DeliveryUnconfirmed);
                }
                if message.reservation().is_some() {
                    return Err(InputRejection::EditInProgress);
                }
            }
            InputAction::Resume => {
                if snapshot.control_revision != operation.control_revision {
                    return Err(InputRejection::ControlChanged);
                }
            }
            InputAction::Submit { message } => {
                if message.id.is_empty()
                    || message.text.trim().is_empty() && message.config.is_none()
                {
                    return Err(InputRejection::MissingContent);
                }
                if snapshot.messages.iter().any(|entry| entry.id == message.id) {
                    return Err(InputRejection::AlreadyQueued);
                }
            }
            InputAction::Reserve {
                id,
                revision,
                reservation,
            } => {
                if reservation.is_empty() {
                    return Err(InputRejection::MissingEditIdentity);
                }
                let message = Self::editable(snapshot, id, *revision)?;
                if message
                    .reservation()
                    .is_some_and(|owner| owner != reservation)
                {
                    return Err(InputRejection::EditOwned);
                }
            }
            InputAction::Commit { reservation, edits } => {
                let mut seen = std::collections::HashSet::new();
                for edit in edits {
                    if !seen.insert(&edit.id) {
                        return Err(InputRejection::DuplicateEdit);
                    }
                    let message = Self::editable(snapshot, &edit.id, edit.revision)?;
                    if message.reservation() != Some(reservation.as_str()) {
                        return Err(InputRejection::EditExpired);
                    }
                }
            }
            InputAction::Release { .. } => {}
            InputAction::Remove { id, revision } => {
                if Self::uncertain(snapshot, id, *revision).is_none() {
                    Self::editable(snapshot, id, *revision)?;
                }
            }
        }
        Ok(())
    }

    /// Select the receipt of uncertain input that an explicit removal discards.
    ///
    /// Uncertain input otherwise has no exit: it blocks every later claim, no provider supplies
    /// evidence that would let it be retried, and it survives restarts. Removing it retires its
    /// provider record to the terminal `Discarded` state, which never replays it.
    fn uncertain<'state>(
        snapshot: &'state InputSnapshot,
        id: &str,
        revision: u64,
    ) -> Option<&'state str> {
        snapshot
            .messages
            .iter()
            .find(|message| {
                message.id == id
                    && message.revision == revision
                    && message.delivery() == InputDelivery::Unknown
            })
            .and_then(InputMessage::submission_id)
    }

    /// Resume a paused queue, keeping each prompt it held as its own turn.
    ///
    /// The held prompts were submitted one by one while nothing ran, so each is a separate
    /// request. Left steerable, every prompt behind the first resumed one would join that turn
    /// as steering, out of submission order.
    fn resume_held(mutation: &mut QueueMutation<'_>, update: &mut InputUpdate) {
        mutation.set_suspended(false);
        mutation.advance_control();
        for index in 0..mutation.messages().len() {
            let message = &mutation.messages()[index];
            if !(message.intent == InputIntent::Auto
                && matches!(message.purpose, InputPurpose::User)
                && message.delivery() == InputDelivery::Queued)
            {
                continue;
            }
            let message = mutation.delivery_mut(index);
            message.intent = InputIntent::Queue;
            message.revision += 1;
            update.upsert.push(message.clone());
        }
    }

    fn apply_action(
        mutation: &mut QueueMutation<'_>,
        action: InputAction,
        control_revision: u64,
        after_control: Option<&str>,
        update: &mut InputUpdate,
    ) -> bool {
        match action {
            InputAction::Retry { id, .. } => {
                let index = mutation
                    .messages()
                    .iter()
                    .position(|message| message.id == id)
                    .expect("validated message");
                let message = mutation.delivery_mut(index);
                message.queue();
                message.revision += 1;
                update.upsert.push(message.clone());
                // A retry asks to send this message now. A paused queue would hold it with
                // nothing left to resume delivery, so the retry resumes the queue as well.
                if mutation.snapshot().suspended {
                    Self::resume_held(mutation, update);
                }
            }
            InputAction::Resume => Self::resume_held(mutation, update),
            InputAction::Submit { message } => {
                let mut message = *message;
                // The serialized operation carries the source draft into the admission transaction.
                drop(message.take_authored_draft());
                message.revision = 1;
                message.queue();
                let resume = message.intent == InputIntent::Auto
                    && !matches!(message.purpose, InputPurpose::CheckResult { .. })
                    && (control_revision == mutation.snapshot().control_revision
                        || after_control.is_some()
                            && after_control
                                == mutation.snapshot().control_operation_id.as_deref());
                update.prepend = mutation.snapshot().suspended && resume;
                // A prompt that resumes a paused queue runs first. Every prompt the queue held,
                // including a steer a stop returned with its automatic intent, becomes an
                // ordinary follow-up first, so the new prompt is placed ahead of all of them and
                // none joins its turn as steering.
                if update.prepend {
                    Self::resume_held(mutation, update);
                }
                update.upsert.push(message.clone());
                // An automatic prompt also enters ahead of a failed one. The failed prompt waits
                // for its explicit retry and blocks the follow-ups behind it, and a prompt the
                // user sends after the failure would otherwise wait there with nothing running.
                let index = if message.intent == InputIntent::Auto {
                    mutation
                        .messages()
                        .iter()
                        .position(|entry| {
                            entry.intent == InputIntent::Queue
                                || entry.delivery() == InputDelivery::Failed
                        })
                        .unwrap_or(mutation.messages().len())
                } else {
                    mutation.messages().len()
                };
                let previous_count = mutation.messages().len();
                mutation.insert(index, message);
                update.prepend |= index == 0 && previous_count != 0;
                if resume {
                    mutation.set_suspended(false);
                }
                return index != if update.prepend { 0 } else { previous_count };
            }
            InputAction::Reserve {
                id, reservation, ..
            } => {
                let index = mutation
                    .messages()
                    .iter()
                    .position(|message| message.id == id)
                    .expect("validated message");
                let message = mutation.delivery_mut(index);
                message
                    .reserve(Some(reservation))
                    .expect("validated edit reservation");
                message.revision += 1;
                update.upsert.push(message.clone());
            }
            InputAction::Commit { reservation, edits } => {
                for edit in edits {
                    let index = mutation
                        .messages()
                        .iter()
                        .position(|entry| entry.id == edit.id)
                        .expect("validated message");
                    if edit.text.trim().is_empty() && edit.config.is_none() {
                        mutation.remove(index);
                        update.removed.push(edit.id);
                    } else {
                        mutation.replace_content(index, edit.text, edit.attachments, edit.config);
                        let message = mutation.delivery_mut(index);
                        message.queue();
                        message.revision += 1;
                        update.upsert.push(message.clone());
                    }
                }
                Self::release(mutation, &reservation, None, update);
            }
            InputAction::Release { reservation, id } => {
                Self::release(mutation, &reservation, id.as_deref(), update)
            }
            InputAction::Remove { id, .. } => {
                let index = mutation
                    .messages()
                    .iter()
                    .position(|message| message.id == id)
                    .expect("validated message");
                mutation.remove(index);
                update.removed.push(id);
            }
        }
        false
    }

    /// Clear `reservation` from every message it holds, or only from the message `id`.
    fn release(
        mutation: &mut QueueMutation<'_>,
        reservation: &str,
        id: Option<&str>,
        update: &mut InputUpdate,
    ) {
        for index in 0..mutation.messages().len() {
            let message = &mutation.messages()[index];
            if message.reservation() == Some(reservation) && id.is_none_or(|id| message.id == id) {
                let message = mutation.delivery_mut(index);
                message.reserve(None).expect("reserved input is editable");
                message.revision += 1;
                update.upsert.push(message.clone());
            }
        }
    }

    pub fn suspend(&self, suspended: bool, operation_id: Option<&str>) -> Result<InputUpdate> {
        ensure!(
            self.channel == InputChannel::User,
            "internal results have no user pause control"
        );
        let mut retained = self
            .state
            .lock()
            .map_err(|_| anyhow::anyhow!("input queue lock poisoned"))?;
        let mut mutation = QueueMutation::new(&mut retained.snapshot);
        mutation.set_suspended(suspended);
        mutation.set_control(operation_id.map(str::to_owned));
        let mut update = InputUpdate::default();
        mutation.advance(&mut update);
        self.commit(mutation, None, None)?;
        drop(retained);
        self.changed.notify_one();
        Ok(update)
    }

    /// Pause automatic delivery and preserve any user input whose receipt could not settle.
    ///
    /// `unproven` names the input whose accepted receipt proves nothing, because the Stop ends
    /// the provider process before the provider showed that it took the input. That input is
    /// queued for resend like a send of unknown delivery.
    ///
    /// `interrupted` names the send that the Stop's interrupt settles: the stopped turn's own
    /// send, when the Stop keeps the provider. The provider can still acknowledge it, so a
    /// copy queued for it is marked unsettled until [`Self::settle_stop_resend`] decides it.
    pub(crate) fn suspend_for_stop(
        &self,
        operation_id: &str,
        unproven: Option<&str>,
        interrupted: Option<&forge_provider_api::SubmissionId>,
    ) -> Result<InputUpdate> {
        self.commit_stop(operation_id, unproven, interrupted, false)
            .map(|(update, _)| update)
    }

    /// Save the queued drafts as Stop recovery copies while retiring active send receipts.
    pub(crate) fn suspend_and_return_stop_drafts(
        &self,
        operation_id: &str,
        unproven: Option<&str>,
        interrupted: Option<&forge_provider_api::SubmissionId>,
    ) -> Result<(InputUpdate, Vec<InputMessage>)> {
        self.commit_stop(operation_id, unproven, interrupted, true)
    }

    /// Retire idle user entries and keep recovery copies in the same queue transaction.
    pub(crate) fn drain_idle_stop_drafts(&self, operation_id: &str) -> Result<Option<InputUpdate>> {
        let mut state = self
            .state
            .lock()
            .map_err(|_| anyhow::anyhow!("input queue lock poisoned"))?;
        if state
            .snapshot
            .restored_stop_drafts(operation_id)
            .next()
            .is_some()
        {
            return Ok(None);
        }
        let mut update = InputUpdate {
            operation_id: Some(operation_id.to_owned()),
            ..Default::default()
        };
        let mut mutation = QueueMutation::new(&mut state.snapshot);
        Self::stage_queued_stop_drafts(&mut mutation, operation_id, &mut update);
        if update.upsert.is_empty() {
            return Ok(None);
        }
        mutation.set_control(Some(operation_id.to_owned()));
        mutation.advance(&mut update);
        self.commit(
            mutation,
            None,
            update.upsert.iter().map(|draft| draft.id.as_str()),
        )?;
        state
            .submitted
            .extend(update.upsert.iter().map(|draft| draft.id.clone()));
        drop(state);
        self.changed.notify_one();
        Ok(Some(update))
    }

    fn stage_queued_stop_drafts(
        mutation: &mut QueueMutation<'_>,
        operation_id: &str,
        update: &mut InputUpdate,
    ) {
        let mut selected = mutation
            .messages()
            .iter()
            .enumerate()
            .filter(|(_, message)| {
                matches!(message.purpose, InputPurpose::User)
                    && message.delivery() == InputDelivery::Queued
                    && !message.awaits_resend()
            })
            .collect::<Vec<_>>();
        if selected.is_empty() {
            return;
        }
        selected.sort_by_key(|(_, message)| !message.is_direct_prompt());
        let prefix = stop_draft_prefix(operation_id);
        let mut positions = Vec::with_capacity(selected.len());
        for (position, message) in selected {
            positions.push(position);
            update.removed.push(message.id.clone());
            update.upsert.push(
                message.recoverable_copy(format!("{prefix}{}", message.id), STOP_DRAFT_RESTORED),
            );
        }
        positions.sort_unstable();
        for position in positions.into_iter().rev() {
            mutation.remove(position);
        }
        for draft in &update.upsert {
            mutation.insert(mutation.messages().len(), draft.clone());
        }
    }

    /// Move definitely unsent steering into its parked exchange in one history commit.
    pub(crate) fn transfer_restart_steering(
        &self,
        operation_id: &str,
        exchange: &mut crate::exchange::Exchange,
        input_ids: &[crate::exchange::command::InputId],
    ) -> Result<InputUpdate> {
        let mut retained = self
            .state
            .lock()
            .map_err(|_| anyhow::anyhow!("input queue lock poisoned"))?;
        ensure!(
            self.channel == InputChannel::User
                && !retained.snapshot.suspended
                && exchange.is_parked(),
            "steering transfer no longer eligible"
        );
        let mut journal = self
            .journal
            .as_ref()
            .map(|journal| {
                journal
                    .lock()
                    .map_err(|_| anyhow::anyhow!("input journal lock poisoned"))
            })
            .transpose()?;
        let mut update = InputUpdate::default();
        let mut selected = std::collections::BTreeSet::new();
        let mut retire_attempts = Vec::new();
        let mut rows = Vec::new();
        for id in input_ids {
            let Some(index) = retained
                .snapshot
                .messages
                .iter()
                .position(|message| message.id == id.as_str())
            else {
                continue;
            };
            if selected.contains(&index) {
                continue;
            }
            let message = &retained.snapshot.messages[index];
            ensure!(
                !matches!(message.delivery(), InputDelivery::Unknown) && !message.awaits_resend(),
                "cannot restart with an unresolved steering delivery"
            );
            if message.reservation().is_some() || !matches!(message.purpose, InputPurpose::User) {
                continue;
            }
            if let Some(row) = exchange.input_node(&message.id) {
                ensure!(
                    row.text == message.text,
                    "selected steering changed content"
                );
            } else {
                if !message.is_pending_steering() {
                    ensure!(
                        message.delivery() != InputDelivery::Accepted,
                        "accepted steer has no exchange row"
                    );
                    continue;
                }
                if let Some(submission) = message.submission_id() {
                    retire_attempts.push(submission);
                }
                let attachments = if message.attachments.is_empty() {
                    Vec::new()
                } else {
                    journal
                        .as_ref()
                        .context("missing attachment store")?
                        .resolve_attachments(
                            message
                                .attachments
                                .iter()
                                .cloned()
                                .map(serde_json::from_value)
                                .collect::<std::result::Result<_, _>>()?,
                        )?
                };
                rows.push(exchange.prepare_unsent_steer(
                    message,
                    attachments,
                    crate::broker::Clock::now_ms(&crate::broker::SystemClock),
                )?);
            }
            selected.insert(index);
            update.removed.push(message.id.clone());
        }
        let source_start = exchange.source_node_count();
        let revision = retained.snapshot.revision;
        let control_revision = retained.snapshot.control_revision;
        let next_revision = revision
            .checked_add(1)
            .context("input revision exhausted")?;
        let next_control_revision = control_revision
            .checked_add(1)
            .context("input control revision exhausted")?;
        let message_count = retained.snapshot.messages.len();
        for submission in retire_attempts {
            let store = self
                .submissions
                .as_ref()
                .context("missing steering journal")?;
            // Fence late workers before removing the queue revisions they could dispatch.
            store
                .submission(submission)?
                .retire_for_steering_transfer()?;
        }
        let snapshot = &mut retained.snapshot;
        let previous_control = snapshot
            .control_operation_id
            .replace(operation_id.to_owned());
        snapshot.control_revision = next_control_revision;
        snapshot.revision = next_revision;
        let removed = selected
            .into_iter()
            .rev()
            .map(|index| (index, snapshot.messages.remove(index)))
            .collect::<Vec<_>>();
        let result = exchange.commit_unsent_steering(rows, |staged| {
            if let Some(journal) = journal.as_mut() {
                journal.save_steering_transfer(
                    staged,
                    SteeringTransfer {
                        revision,
                        control_revision,
                        previous_control: previous_control.as_deref(),
                        message_count,
                        operation_id,
                        removed: &removed,
                        source_start,
                    },
                )?;
            }
            Ok(())
        });
        if let Err(error) = result {
            for (index, message) in removed.into_iter().rev() {
                snapshot.messages.insert(index, message);
            }
            snapshot.revision = revision;
            snapshot.control_revision = control_revision;
            snapshot.control_operation_id = previous_control;
            return Err(error);
        }
        update.revision = snapshot.revision;
        update.suspended = snapshot.suspended;
        update.control_revision = snapshot.control_revision;
        self.changed.notify_one();
        Ok(update)
    }

    /// Retain failed replacement drafts together, behind the follow-ups already waiting.
    pub(crate) fn recover_restart_steering(
        &self,
        receipt: &forge_provider_api::SubmissionId,
        ids: &[&str],
        reason: &str,
    ) -> Result<Option<InputUpdate>> {
        let prefix = format!("steer-recovery:{}:", receipt.as_str());
        self.recover_transferred_steers(&prefix, ids, reason, None)
    }

    /// Put unread steers before the follow-ups already saved for this Stop.
    pub(crate) fn return_stopped_steers(
        &self,
        operation: &str,
        ids: &[&str],
        stopped: &[InputMessage],
    ) -> Result<Option<InputUpdate>> {
        let prefix = stop_draft_prefix(operation);
        self.recover_transferred_steers(
            &prefix,
            ids,
            STOP_DRAFT_RESTORED,
            Some(StopDraftOrder {
                opening: None,
                claimed: stopped,
            }),
        )
    }

    pub(crate) fn return_rewound_opening(
        &self,
        operation: &str,
        opening: &str,
        ids: &[&str],
    ) -> Result<Option<InputUpdate>> {
        let prefix = stop_draft_prefix(operation);
        self.recover_transferred_steers(
            &prefix,
            ids,
            STOP_DRAFT_RESTORED,
            Some(StopDraftOrder {
                opening: Some(opening),
                claimed: &[],
            }),
        )
    }

    fn recover_transferred_steers(
        &self,
        prefix: &str,
        ids: &[&str],
        reason: &str,
        stop: Option<StopDraftOrder<'_>>,
    ) -> Result<Option<InputUpdate>> {
        let stopped = stop.as_ref().map_or(&[] as &[_], |order| order.claimed);
        if ids.is_empty() && stopped.is_empty() {
            return Ok(None);
        }
        let mut state = self
            .state
            .lock()
            .map_err(|_| anyhow::anyhow!("input queue lock poisoned"))?;
        let mut update = InputUpdate::default();
        let order = {
            let journal = self
                .journal
                .as_ref()
                .context("missing steering journal")?
                .lock()
                .map_err(|_| anyhow::anyhow!("input journal lock poisoned"))?;
            for id in ids {
                let copy = format!("{prefix}{id}");
                if !state.submitted.contains(&copy) {
                    let draft = match stopped.iter().find(|message| message.id == *id) {
                        Some(message) => message.clone(),
                        None => journal.load_transferred_steer(id)?,
                    };
                    update.upsert.push(draft.recoverable_copy(copy, reason));
                }
            }
            stop.as_ref()
                .map(|_| journal.submission_order(ids))
                .transpose()?
        };
        let mut mutation = QueueMutation::new(&mut state.snapshot);
        for index in (0..mutation.messages().len()).rev() {
            let message = &mutation.messages()[index];
            let replaces_resend = stop.is_some()
                && message.awaits_resend()
                && message
                    .source_prompt()
                    .is_some_and(|source| ids.contains(&source));
            if replaces_resend
                || stopped.iter().any(|steer| {
                    message.id == steer.id
                        || message
                            .resend_receipt()
                            .is_some_and(|receipt| steer.submission_id() == Some(receipt.as_str()))
                })
            {
                update.removed.push(mutation.remove(index).id.clone());
            }
        }
        if update.upsert.is_empty() && update.removed.is_empty() {
            return Ok(None);
        }
        let position = stop
            .is_some()
            .then(|| {
                mutation
                    .messages()
                    .iter()
                    .position(|draft| draft.is_stop_return() && draft.id.starts_with(prefix))
            })
            .flatten();
        let start = position.unwrap_or(mutation.messages().len());
        for (offset, draft) in update.upsert.iter().enumerate() {
            mutation.insert(start + offset, draft.clone());
        }
        let reordered = if let (Some(stop), Some(order)) = (stop, order) {
            let rank = ids
                .iter()
                .copied()
                .zip(order)
                .collect::<std::collections::HashMap<_, _>>();
            let mut group = mutation
                .messages()
                .iter()
                .enumerate()
                .filter_map(|(position, draft)| {
                    let id = draft
                        .id
                        .strip_prefix(prefix)
                        .filter(|_| draft.is_stop_return())?;
                    let key = if stop.opening == Some(id) {
                        (0, 0)
                    } else if let Some(order) = rank.get(id) {
                        (1, *order)
                    } else {
                        (2, 0)
                    };
                    Some((position, key))
                })
                .collect::<Vec<_>>();
            let positions = group
                .iter()
                .map(|(position, _)| *position)
                .collect::<Vec<_>>();
            group.sort_by_key(|(_, key)| *key);
            if positions
                .iter()
                .zip(&group)
                .any(|(target, (source, _))| target != source)
            {
                let mut permutation = (0..mutation.messages().len()).collect::<Vec<_>>();
                for (target, (source, _)) in positions.into_iter().zip(group) {
                    permutation[target] = source;
                }
                mutation.reorder(permutation);
                true
            } else {
                false
            }
        } else {
            false
        };
        mutation.advance(&mut update);
        self.commit(
            mutation,
            None,
            update.upsert.iter().map(|draft| draft.id.as_str()),
        )?;
        state
            .submitted
            .extend(update.upsert.iter().map(|draft| draft.id.clone()));
        if position.is_some() || reordered {
            update.snapshot = Some(state.snapshot.clone());
        }
        drop(state);
        self.changed.notify_one();
        Ok(Some(update))
    }

    /// Retire prior sends and pause the queue in one commit.
    fn commit_stop(
        &self,
        operation_id: &str,
        unproven: Option<&str>,
        interrupted: Option<&forge_provider_api::SubmissionId>,
        return_queued: bool,
    ) -> Result<(InputUpdate, Vec<InputMessage>)> {
        ensure!(
            self.channel == InputChannel::User,
            "expected the user input queue"
        );
        let mut retained = self
            .state
            .lock()
            .map_err(|_| anyhow::anyhow!("input queue lock poisoned"))?;
        let InputState {
            snapshot,
            submitted,
            ..
        } = &mut *retained;
        let mut mutation = QueueMutation::new(snapshot);
        let mut admitted = Vec::new();
        let mut update = InputUpdate::default();
        let stopped_steers = if return_queued {
            mutation
                .messages()
                .iter()
                .filter(|message| {
                    matches!(message.purpose, InputPurpose::User)
                        && (message.route() == Some(InputRoute::Steering)
                            && matches!(
                                message.delivery(),
                                InputDelivery::Delivering
                                    | InputDelivery::Unknown
                                    | InputDelivery::Accepted
                            )
                            || message.is_direct_prompt()
                                && message.delivery() == InputDelivery::Queued
                                && !message.awaits_resend())
                })
                .cloned()
                .collect()
        } else {
            Vec::new()
        };
        if let Some(submissions) = &self.submissions {
            // The Stop pauses the task, and resuming it schedules a new input. A task input
            // whose send the provider never accepted would otherwise settle as delivery
            // unknown, which no user action on a task input resolves and which blocks the
            // resume's own input.
            let mut stopped = Vec::new();
            for (index, message) in mutation.messages().iter().enumerate() {
                if !matches!(
                    message.purpose,
                    InputPurpose::TaskEntry { .. } | InputPurpose::TaskContinuation { .. }
                ) || !matches!(
                    message.delivery(),
                    InputDelivery::Delivering | InputDelivery::Unknown
                ) {
                    continue;
                }
                let Some(id) = message.submission_id() else {
                    continue;
                };
                let record = submissions.submission(id)?.retire_for_stop()?;
                if !matches!(
                    record.delivery,
                    crate::provider::submission::SubmissionState::Accepted { .. }
                ) {
                    stopped.push(index);
                }
            }
            for index in stopped.into_iter().rev() {
                update.removed.push(mutation.remove(index).id.clone());
            }
            update.removed.reverse();
        }
        if return_queued {
            Self::stage_queued_stop_drafts(&mut mutation, operation_id, &mut update);
            admitted.extend(update.upsert.iter().map(|draft| draft.id.clone()));
        }
        let automatic = Self::automatic_prompts(mutation.messages());
        if let Some(submissions) = &self.submissions {
            for index in 0..mutation.messages().len() {
                let message = &mutation.messages()[index];
                if !matches!(message.purpose, InputPurpose::User) {
                    continue;
                }
                let unproven = unproven == Some(message.id.as_str());
                // Only a send in flight has a receipt for the Stop to retire.
                let submission = match message.delivery() {
                    InputDelivery::Delivering | InputDelivery::Unknown => message
                        .submission_id()
                        .map(|id| submissions.submission(id))
                        .transpose()?,
                    InputDelivery::Accepted if unproven => message
                        .submission_id()
                        .map(|id| submissions.submission(id))
                        .transpose()?,
                    InputDelivery::Queued | InputDelivery::Accepted | InputDelivery::Failed => None,
                };
                let record = submission
                    .as_ref()
                    .map(|submission| {
                        if unproven {
                            submission.retire_unproven_for_stop()
                        } else {
                            submission.retire_for_stop()
                        }
                    })
                    .transpose()?;
                let disposition = match (message.delivery(), record.as_ref()) {
                    // The queue entry already reads accepted, so its receipt decides.
                    (InputDelivery::Accepted, Some(record)) if record.resends_after_stop() => {
                        StopDisposition::QueuedForResend
                    }
                    (delivery, record) => StopDisposition::of(delivery, record),
                };
                let message = match disposition {
                    StopDisposition::QueuedForResend => {
                        let submission = submission.context("a resend has a receipt")?;
                        let previous = submission.receipt_id().clone();
                        let unsettled = interrupted == Some(&previous);
                        let mut copy = message.clone();
                        copy.queue_resend(previous, unsettled);
                        if !submitted.contains(&copy.id) {
                            admitted.push(copy.id.clone());
                        }
                        mutation.replace(index, copy)
                    }
                    StopDisposition::QueuedUnsent => {
                        let message = mutation.delivery_mut(index);
                        message.intent = InputIntent::Queue;
                        message.queue();
                        message
                    }
                    StopDisposition::Held
                    | StopDisposition::KeptInExchange
                    | StopDisposition::AwaitsRetry => continue,
                };
                message.revision = message
                    .revision
                    .checked_add(1)
                    .context("input message revision exhausted")?;
            }
        }
        if let Some(order) = Self::order_behind_resends(mutation.messages(), &automatic) {
            mutation.reorder(order);
        }
        mutation.set_suspended(true);
        mutation.set_control(Some(operation_id.to_owned()));
        mutation.advance(&mut update);
        self.commit(mutation, None, admitted.iter().map(String::as_str))?;
        submitted.extend(admitted);
        update.snapshot = Some(retained.snapshot.clone());
        drop(retained);
        self.changed.notify_one();
        Ok((update, stopped_steers))
    }

    /// Mark, by position, the user prompts that entered `messages` as automatic submissions.
    ///
    /// Call before a Stop or recovery converts entries, because both turn a returned prompt into
    /// a follow-up, and pass the result to [`Self::order_behind_resends`] afterwards.
    fn automatic_prompts(messages: &[InputMessage]) -> Vec<bool> {
        messages
            .iter()
            .map(InputMessage::is_direct_prompt)
            .collect()
    }

    /// Apply live Stop ordering to a restored queue using each prompt's prior delivery intent.
    pub(crate) fn restore_stop_order(snapshot: &mut InputSnapshot, automatic: &[bool]) -> bool {
        let Some(order) = Self::order_behind_resends(&snapshot.messages, automatic) else {
            return false;
        };
        let mut mutation = QueueMutation::new(snapshot);
        mutation.reorder(order);
        mutation.commit();
        true
    }

    /// Place the automatic prompts a Stop holds behind the resend copies of earlier Stops.
    ///
    /// A new automatic prompt enters ahead of every queued entry so that it runs first, which
    /// puts it ahead of the copies earlier Stops queued for resend. A Stop that returns it, or
    /// that finds it still unclaimed, leaves it at that position, so several stopped prompts
    /// would wait newest first and a resume would run them in reverse. Those copies are older
    /// than every such prompt, so each prompt marked in `automatic` that now waits unsent moves
    /// directly behind the last of them, keeping the prompts' own order. An entry that was not an
    /// automatic prompt, such as a resend copy or a follow-up stopped while it ran in queue
    /// order, already sits where it was submitted and stays. Explicitly queued follow-ups
    /// therefore remain behind everything a Stop returned.
    fn order_behind_resends(messages: &[InputMessage], automatic: &[bool]) -> Option<Vec<usize>> {
        debug_assert_eq!(messages.len(), automatic.len());
        let held = |index: usize, message: &InputMessage| {
            automatic[index] && message.delivery() == InputDelivery::Queued
        };
        let last_resend = messages
            .iter()
            .enumerate()
            .rposition(|(index, message)| message.awaits_resend() && !held(index, message))?;
        let (mut ahead, mut returned) = (Vec::new(), Vec::new());
        for (index, message) in messages[..=last_resend].iter().enumerate() {
            if held(index, message) {
                returned.push(index);
            } else {
                ahead.push(index);
            }
        }
        if returned.is_empty() {
            return None;
        }
        ahead.extend(returned);
        ahead.extend(last_resend + 1..messages.len());
        Some(ahead)
    }

    /// Decide the resend copy of a stopped send once the Stop's interrupt has settled.
    ///
    /// A Stop that lands while a send is in flight cannot know whether the provider took the
    /// prompt, so it queues a copy for resend and marks it unsettled. The Stop keeps the
    /// provider, which can still acknowledge the send before the Stop's interrupt settles.
    /// `acknowledged` names a send the provider acknowledged by then. That prompt is in the
    /// provider's conversation as the stopped exchange, and sending the copy would deliver it
    /// twice, so its copy leaves the queue. A copy that already left the queue is not touched.
    /// Every other unsettled copy stays and loses its mark, because nothing can acknowledge
    /// its send any more: it reads as a prompt of unknown delivery from here on.
    ///
    /// Call this for every collected Stop, whatever its interrupt answered, so that no copy
    /// stays unsettled. Returns `None` when the queue holds nothing to decide.
    pub(crate) fn settle_stop_resend(
        &self,
        acknowledged: Option<&forge_provider_api::SubmissionId>,
    ) -> Result<Option<InputUpdate>> {
        let mut retained = self
            .state
            .lock()
            .map_err(|_| anyhow::anyhow!("input queue lock poisoned"))?;
        let mut mutation = QueueMutation::new(&mut retained.snapshot);
        let mut update = InputUpdate::default();
        if let Some(previous) = acknowledged
            && let Some(index) = mutation
                .messages()
                .iter()
                .position(|message| message.awaits_resend_of(previous))
        {
            update.removed.push(mutation.remove(index).id.clone());
        }
        for index in 0..mutation.messages().len() {
            if !mutation.messages()[index].resend_unsettled() {
                continue;
            }
            let message = mutation.delivery_mut(index);
            message.settle_resend();
            message.revision = message
                .revision
                .checked_add(1)
                .context("input message revision exhausted")?;
            update.upsert.push(message.clone());
        }
        if update.removed.is_empty() && update.upsert.is_empty() {
            return Ok(None);
        }
        mutation.advance(&mut update);
        self.commit(mutation, None, None)?;
        drop(retained);
        self.changed.notify_one();
        Ok(Some(update))
    }

    /// Keep the exact receipt of an uncertain opening and require explicit retry.
    pub(crate) fn hold_stopped_opening(
        &self,
        receipt: &forge_provider_api::SubmissionId,
    ) -> Result<Option<InputUpdate>> {
        let mut retained = self
            .state
            .lock()
            .map_err(|_| anyhow::anyhow!("input queue lock poisoned"))?;
        let Some(index) = retained
            .snapshot
            .messages
            .iter()
            .position(|message| message.awaits_resend_of(receipt))
        else {
            return Ok(None);
        };
        let mut mutation = QueueMutation::new(&mut retained.snapshot);
        let message = mutation.delivery_mut(index);
        message.settle_resend();
        message.set_delivery(
            InputDelivery::Failed,
            None,
            Some(STOP_OPENING_UNKNOWN.into()),
        )?;
        message.revision = message
            .revision
            .checked_add(1)
            .context("input message revision exhausted")?;
        let mut update = InputUpdate {
            upsert: vec![message.clone()],
            ..Default::default()
        };
        mutation.advance(&mut update);
        self.commit(mutation, None, None)?;
        drop(retained);
        self.changed.notify_one();
        Ok(Some(update))
    }

    /// Retract the newest user prompt that no owner has claimed yet.
    ///
    /// A cancel can run before the owner claims a just-submitted prompt. That cancel
    /// finds no foreground work to stop, so without retraction the prompt would start
    /// right after the user interrupted it. Retracting it returns the draft to the composer
    /// as a cancel of started work does, through the unsent copy [`Self::retract`] describes.
    /// Deliberately queued follow-ups stay queued.
    ///
    /// A paused queue starts nothing, so it has no such prompt. An automatic prompt waiting
    /// there is one an earlier Stop held, such as a steer that Stop found unclaimed, and it
    /// already shows as a queue entry. A cancel with nothing running leaves it in place.
    pub(crate) fn retract_unclaimed_submission(
        &self,
        operation_id: &str,
    ) -> Result<Option<InputUpdate>> {
        let mut retained = self
            .state
            .lock()
            .map_err(|_| anyhow::anyhow!("input queue lock poisoned"))?;
        if retained.snapshot.suspended {
            return Ok(None);
        }
        let Some(index) = retained.snapshot.messages.iter().rposition(|message| {
            matches!(message.purpose, InputPurpose::User)
                && message.intent == InputIntent::Auto
                && message.delivery() == InputDelivery::Queued
                && message.reservation().is_none()
                && message.submission_id().is_none()
        }) else {
            return Ok(None);
        };
        let update = self.retract_at(&mut retained, index, Some(operation_id), false)?;
        drop(retained);
        self.changed.notify_one();
        Ok(Some(update))
    }

    /// Retire a retracted input while its original authority still matches.
    ///
    /// Restoring a retracted prompt is the editor's work, and the editor can exit before it
    /// hears of the retraction. The same commit that retires the input therefore keeps a user
    /// prompt as an unsent entry, which an editor removes once its composer holds the text and
    /// which a restart otherwise restores.
    pub(crate) fn retract(
        &self,
        id: &str,
        guard: InputDeliveryGuard<'_>,
    ) -> Result<Option<InputUpdate>> {
        self.retract_guarded(id, guard, None)
    }

    /// Return a provably unsent opening through this Stop's durable composer reply.
    pub(crate) fn retract_for_stop(
        &self,
        id: &str,
        guard: InputDeliveryGuard<'_>,
        operation: &str,
    ) -> Result<Option<InputUpdate>> {
        self.retract_guarded(id, guard, Some(operation))
    }

    fn retract_guarded(
        &self,
        id: &str,
        guard: InputDeliveryGuard<'_>,
        stop: Option<&str>,
    ) -> Result<Option<InputUpdate>> {
        let mut retained = self
            .state
            .lock()
            .map_err(|_| anyhow::anyhow!("input queue lock poisoned"))?;
        let Some(index) = retained
            .snapshot
            .messages
            .iter()
            .position(|message| message.id == id)
        else {
            return Ok(None);
        };
        if !guard.admits(&retained.snapshot.messages[index]) {
            return Ok(None);
        }
        let update = self.retract_at(&mut retained, index, stop, stop.is_some())?;
        drop(retained);
        self.changed.notify_one();
        Ok(Some(update))
    }

    /// Remove the retracted message at `index`, queue its unsent copy, and describe the change.
    ///
    /// Harness-produced input carries no user text, and its task or question keeps the authority
    /// to produce it again, so only a user prompt leaves a copy behind.
    ///
    /// The copy of a message that [`InputMessage::keeps_queue_place`] replaces it at `index`.
    /// The copy of an automatic prompt goes to the back of the queue.
    fn retract_at(
        &self,
        state: &mut InputState,
        index: usize,
        operation_id: Option<&str>,
        restore_to_composer: bool,
    ) -> Result<InputUpdate> {
        let mut mutation = QueueMutation::new(&mut state.snapshot);
        let retracted = mutation.remove(index);
        let mut update = InputUpdate {
            operation_id: operation_id.map(str::to_owned),
            removed: vec![retracted.id.clone()],
            retracted: Some(retracted.id.clone()),
            ..InputUpdate::default()
        };
        let mut admitted = None;
        let needs_snapshot = match &retracted.purpose {
            InputPurpose::User if restore_to_composer => {
                let prefix =
                    stop_draft_prefix(operation_id.context("missing opening Stop operation")?);
                let draft = retracted
                    .recoverable_copy(format!("{prefix}{}", retracted.id), STOP_DRAFT_RESTORED);
                admitted = Some(draft.id.clone());
                update.upsert.push(draft.clone());
                mutation.insert(0, draft);
                true
            }
            InputPurpose::User => {
                let unsent =
                    retracted.retracted_copy(format!("retracted:{}", uuid::Uuid::new_v4()));
                let keeps_place = retracted.keeps_queue_place();
                admitted = Some(unsent.id.clone());
                let previous_count = mutation.messages().len();
                update.upsert.push(unsent.clone());
                if keeps_place {
                    mutation.insert(index, unsent);
                    update.prepend = index == 0 && previous_count != 0;
                    index != 0 && index != previous_count
                } else {
                    // A failed entry blocks every claim behind it. At the back of the queue the
                    // copy blocks neither the follow-ups already queued nor a newer prompt, which
                    // enters ahead of follow-ups.
                    mutation.insert(previous_count, unsent);
                    false
                }
            }
            InputPurpose::CheckResult { .. }
            | InputPurpose::Clarification { .. }
            | InputPurpose::Question { .. }
            | InputPurpose::ExplicitQuestionContinuation { .. }
            | InputPurpose::QuestionContinuation { .. }
            | InputPurpose::TaskEntry { .. }
            | InputPurpose::TaskContinuation { .. } => false,
        };
        mutation.advance(&mut update);
        self.commit(mutation, None, admitted.as_deref())?;
        if let Some(id) = admitted {
            state.submitted.insert(id);
        }
        if needs_snapshot {
            update.snapshot = Some(state.snapshot.clone());
        }
        Ok(update)
    }

    pub fn claim(&self, id: &str, revision: u64, route: InputRoute) -> Result<Option<InputClaim>> {
        self.claim_with_order(id, revision, route, route == InputRoute::Steering)
    }

    /// Claim the next user steer for a native turn in its parked check exchange.
    pub(crate) fn claim_steering_turn(
        &self,
        id: &str,
        revision: u64,
    ) -> Result<Option<InputClaim>> {
        self.claim_with_order(id, revision, InputRoute::Turn, true)
    }

    fn claim_with_order(
        &self,
        id: &str,
        revision: u64,
        route: InputRoute,
        steering_order: bool,
    ) -> Result<Option<InputClaim>> {
        let mut retained = self
            .state
            .lock()
            .map_err(|_| anyhow::anyhow!("input queue lock poisoned"))?;
        let snapshot = &retained.snapshot;
        let Some(index) = snapshot
            .messages
            .iter()
            .position(|message| message.id == id)
        else {
            return Ok(None);
        };
        let message = &snapshot.messages[index];
        if (snapshot.suspended && !message.purpose.runs_while_queue_paused())
            || message.revision != revision
            || message.reservation().is_some()
            || message.delivery() != InputDelivery::Queued
        {
            return Ok(None);
        }
        let blocked = if steering_order {
            !matches!(snapshot.select_steering(), SteeringSelection::Ready(selected) if selected == index)
        } else {
            snapshot
                .messages
                .iter()
                .any(|previous| previous.delivery() == InputDelivery::Unknown)
                || snapshot.messages[..index].iter().any(|previous| {
                    let input_precedes_task = matches!(
                        previous.purpose,
                        InputPurpose::TaskEntry { .. } | InputPurpose::TaskContinuation { .. }
                    ) && (message.is_direct_prompt()
                        || previous.error().is_some()
                            && matches!(message.purpose, InputPurpose::User)
                        || matches!(
                            message.purpose,
                            InputPurpose::Question { .. }
                                | InputPurpose::Clarification { .. }
                                | InputPurpose::QuestionContinuation { .. }
                                | InputPurpose::ExplicitQuestionContinuation { .. }
                        ));
                    let user_precedes_result =
                        matches!(previous.purpose, InputPurpose::CheckResult { .. })
                            && matches!(
                                message.purpose,
                                InputPurpose::User
                                    | InputPurpose::Question { .. }
                                    | InputPurpose::Clarification { .. }
                            );
                    let previous_is_paused =
                        snapshot.suspended && !previous.purpose.runs_while_queue_paused();
                    let task_precedes_follow_up =
                        matches!(
                            message.purpose,
                            InputPurpose::TaskEntry { .. } | InputPurpose::TaskContinuation { .. }
                        ) && matches!(previous.purpose, InputPurpose::User)
                            && (previous.intent == InputIntent::Queue
                                || previous.error().is_some()
                                || previous.reservation().is_some());
                    !(input_precedes_task
                        || user_precedes_result
                        || previous_is_paused
                        || task_precedes_follow_up
                        || previous.requires_explicit_stop_recovery()
                        || matches!(
                            previous.delivery(),
                            InputDelivery::Delivering | InputDelivery::Accepted
                        ))
                })
        };
        if blocked {
            return Ok(None);
        }
        let mut mutation = QueueMutation::new(&mut retained.snapshot);
        let message = mutation.delivery_mut(index);
        message.claim(route);
        message.revision += 1;
        let claimed = message.clone();
        let mut update = InputUpdate::default();
        mutation.advance(&mut update);
        self.commit(mutation, None, None)?;
        drop(retained);
        self.changed.notify_one();
        Ok(Some(InputClaim {
            update: (self.channel == InputChannel::User).then(|| {
                update.upsert.push(claimed.clone());
                update
            }),
            message: claimed,
        }))
    }

    #[cfg(test)]
    pub fn delivery(
        &self,
        id: &str,
        delivery: Option<InputDelivery>,
        submission_id: Option<String>,
        error: Option<String>,
    ) -> Result<InputUpdate> {
        self.delivery_matching(id, None, delivery, submission_id, error)?
            .context("unconditional input delivery must produce an update")
    }

    /// Commit a delivery fact only while its original input/receipt authority still matches.
    pub(crate) fn delivery_if_current(
        &self,
        id: &str,
        guard: InputDeliveryGuard<'_>,
        delivery: Option<InputDelivery>,
        submission_id: Option<String>,
        error: Option<String>,
    ) -> Result<Option<InputUpdate>> {
        self.delivery_matching(id, Some(guard), delivery, submission_id, error)
    }

    /// Check authority and commit the queue mutation within the same journal lock.
    fn delivery_matching(
        &self,
        id: &str,
        guard: Option<InputDeliveryGuard<'_>>,
        delivery: Option<InputDelivery>,
        submission_id: Option<String>,
        error: Option<String>,
    ) -> Result<Option<InputUpdate>> {
        let mut retained = self
            .state
            .lock()
            .map_err(|_| anyhow::anyhow!("input queue lock poisoned"))?;
        let Some(index) = retained
            .snapshot
            .messages
            .iter()
            .position(|message| message.id == id)
        else {
            if guard.is_some() {
                return Ok(None);
            }
            return Ok(Some(InputUpdate {
                revision: retained.snapshot.revision,
                snapshot: Some(retained.snapshot.clone()),
                ..Default::default()
            }));
        };
        if guard.is_some_and(|guard| !guard.admits(&retained.snapshot.messages[index])) {
            return Ok(None);
        }
        let mut update = InputUpdate::default();
        if retained.snapshot.messages[index].delivery() == InputDelivery::Accepted
            && delivery.is_some()
        {
            return Ok(Some(InputUpdate {
                revision: retained.snapshot.revision,
                snapshot: Some(retained.snapshot.clone()),
                ..Default::default()
            }));
        }
        let mut mutation = QueueMutation::new(&mut retained.snapshot);
        if let Some(delivery) = delivery {
            let message = mutation.delivery_mut(index);
            message.set_delivery(delivery, submission_id, error)?;
            message.revision += 1;
            update.upsert.push(message.clone());
            // A failed user prompt stays first and blocks every later follow-up until it is
            // retried, so the queue is paused and says so, as restart recovery leaves it. A newer
            // automatic prompt enters ahead of it and resumes the queue, as after an interrupt.
            if self.channel == InputChannel::User
                && delivery == InputDelivery::Failed
                && matches!(message.purpose, InputPurpose::User)
            {
                mutation.set_suspended(true);
            }
        } else {
            mutation.remove(index);
            update.removed.push(id.into());
        }
        mutation.advance(&mut update);
        self.commit(mutation, None, None)?;
        drop(retained);
        self.changed.notify_one();
        Ok(Some(update))
    }

    /// Acknowledge an already accepted provider retry and its removal in one transaction.
    pub(crate) fn acknowledge_retry(&self, operation: InputOperation) -> Result<InputUpdate> {
        ensure!(
            !operation.id.is_empty(),
            "input operation identity is required"
        );
        let InputAction::Retry { id, revision } = &operation.action else {
            anyhow::bail!("accepted delivery requires a retry operation");
        };
        let request = serde_json::to_string(&operation)?;
        let mut retained = self
            .state
            .lock()
            .map_err(|_| anyhow::anyhow!("input queue lock poisoned"))?;
        if let Some((original, receipt)) = retained.operation.get(&operation.id) {
            ensure!(original == &request, "input operation identity was reused");
            return Ok(receipt.replay(&retained.snapshot));
        }
        let mut mutation = QueueMutation::new(&mut retained.snapshot);
        if let Some(index) = mutation
            .messages()
            .iter()
            .position(|message| &message.id == id)
        {
            ensure!(
                mutation.messages()[index].revision == *revision,
                "message changed before retry acknowledgment"
            );
            mutation.remove(index);
        }
        let mut update = InputUpdate {
            operation_id: Some(operation.id.clone()),
            removed: vec![id.clone()],
            ..Default::default()
        };
        mutation.advance(&mut update);
        self.commit(mutation, Some((&operation.id, &request, &update)), None)?;
        retained
            .operation
            .insert(operation.id, (request, update.clone()));
        drop(retained);
        self.changed.notify_one();
        Ok(update)
    }

    /// Validate the selected input and revision before permitting content mutation.
    fn editable<'state>(
        snapshot: &'state InputSnapshot,
        id: &str,
        revision: u64,
    ) -> Result<&'state InputMessage, InputRejection> {
        let message = snapshot
            .messages
            .iter()
            .find(|entry| entry.id == id)
            .ok_or(InputRejection::InputMissing)?;
        if message.revision != revision {
            return Err(InputRejection::RevisionChanged);
        }
        if !matches!(
            message.delivery(),
            InputDelivery::Queued | InputDelivery::Failed
        ) {
            return Err(InputRejection::DeliveryStarted);
        }
        Ok(message)
    }
}

#[cfg(test)]
mod tests;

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
