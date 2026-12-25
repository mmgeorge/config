//! Own committed input revisions, claims and transfers for one session.

mod history;
mod stop;

use std::{
    collections::HashMap,
    sync::{
        Arc, Mutex,
        atomic::{AtomicBool, Ordering},
    },
};

use crate::error::{Context, Result, ensure};
use crate::session::command::{
    Command, CommandId, CommandRequest, ExecuteCommandError, ExpectedPauseRevision,
};
use crate::session::command_records::{CommandRecordError, CommandRecords};

use super::{
    InputAction, InputDraft, InputId, InputIntent, InputMatch, InputStatus,
    InputMessage, InputOperation, InputKind, InputKindExt, InputRejectedError, InputRoute,
    InputSnapshot, InputUpdate, STOP_DRAFT_RESTORED,
    mutation::QueueMutation, stop_draft_prefix, task_input_retirable,
};

/// Choose whether an editor input can apply before promotion.
pub(crate) enum ProvisionalInput {
    Draft(InputOperation),
    Replay(InputUpdate),
    Live,
}

/// Identify whether an input update mutated the provisional queue or replayed an earlier result.
pub(crate) enum ProvisionalInputUpdate {
    Applied(InputUpdate),
    Replay(InputUpdate),
}

/// Carry the claimed message and the editor delta committed at the same revision.
pub(crate) struct InputClaim {
    pub(crate) message: InputMessage,
    pub(crate) update: Option<InputUpdate>,
}

/// Keep editable drafts and pending provider inputs for a single session.
pub(crate) struct SessionInputQueue {
    workspace: std::path::PathBuf,
    state: Mutex<InputState>,
    writer: crate::history::writer::HistoryWriter,
    commands: CommandRecords,
    session_id: String,
    inline_discussion: bool,
    pub(crate) pending: Arc<crate::history::pending_messages::PendingInputs>,
    provisional: AtomicBool,
    /// Provider attempts that an explicit discard of uncertain input retires.
    submissions: Arc<crate::session::provider::submission::SubmissionStore>,
    pub(crate) schedule: tokio::sync::watch::Sender<crate::session::InputSchedule>,
    pub changed: Arc<tokio::sync::Notify>,
}

impl SessionInputQueue {
    /// Open an empty queue with a fresh revision for this session.
    pub(crate) fn open(
        writer: crate::history::writer::HistoryWriter,
        session_id: &str,
        inline_discussion: bool,
        submissions: &Arc<crate::session::provider::submission::SubmissionStore>,
        workspace: &std::path::Path,
        commands: CommandRecords,
    ) -> Result<Self> {
        let changed = Arc::default();
        let bytes = uuid::Uuid::new_v4();
        let revision = (u64::from_le_bytes(bytes.as_bytes()[..8].try_into()?) >> 16) + 1;
        let snapshot = InputSnapshot {
            revision,
            ..Default::default()
        };
        let state = InputState {
            submitted: Default::default(),
            snapshot,
            operation: HashMap::new(),
            provisional_stops: HashMap::new(),
            retired: false,
        };
        Ok(Self {
            workspace: workspace.to_owned(),
            state: Mutex::new(state),
            writer,
            commands,
            session_id: session_id.to_owned(),
            inline_discussion,
            pending: Arc::new(crate::history::pending_messages::PendingInputs::new(Arc::clone(&changed))),
            provisional: AtomicBool::new(false),
            submissions: Arc::clone(submissions),
            schedule: tokio::sync::watch::Sender::new(Default::default()),
            changed,
        })
    }

    /// Get the cached workspace used to resolve composer attachments.
    pub(crate) fn workspace(&self) -> &std::path::Path {
        &self.workspace
    }

    /// Reserve an in-memory admission path before the session row exists.
    pub(crate) fn begin_provisional(&self) {
        self.provisional.store(true, Ordering::Release);
    }

    pub(crate) fn is_provisional(&self) -> bool {
        self.provisional.load(Ordering::Acquire)
    }

    /// Materialize the retained authored inputs after the session itself commits.
    pub(crate) fn commit_provisional(&self, validate: impl FnOnce() -> Result<()>) -> Result<()> {
        let mut state = self.lock()?;
        if !self.is_provisional() {
            return Ok(());
        }
        ensure!(!state.retired, "input recipient is offline");
        let mut snapshot = state.snapshot.clone();
        // Recover the original composer draft from the live operation, even if the
        // user edited the queued copy while the provider opened.
        for record in state.operation.values() {
            if record.update.error.is_some() {
                continue;
            }
            if let InputAction::Submit { message } = &record.operation.action
                && let Some(retained) = snapshot
                    .messages
                    .iter_mut()
                    .find(|item| item.id == message.id)
            {
                *retained = retained.clone().with_authored_draft(Some(
                    message.authored_draft().cloned().unwrap_or_else(|| {
                        crate::attachment::PromptDraft {
                            text: message.text.clone(),
                            attachments: message.attachments.clone(),
                        }
                    }),
                ));
            }
        }
        let prompts = self.save(
            &snapshot,
            None,
            snapshot.messages.iter().map(|message| &message.id),
            std::iter::empty(),
        )?;
        let mut mutation = QueueMutation::new(&mut state.snapshot);
        mutation.bind_prompts(prompts);
        mutation.keep_changes();
        validate()?;
        self.provisional.store(false, Ordering::Release);
        self.changed.notify_one();
        Ok(())
    }

    /// Stop queued work while the recipient has never admitted a native turn.
    /// Keep the receipt in this owner so an uncertain reply cannot stop a successor.
    pub(crate) fn stop_provisional(
        &self,
        operation_id: &str,
        request: &crate::session::command::CancelExchangeRequest,
        admits: impl FnOnce() -> bool,
    ) -> Result<Option<(bool, InputSnapshot)>> {
        use crate::session::command::CancelledInputPolicy;
        let mut state = self.lock()?;
        if let Some((original, stopped)) = state.provisional_stops.get(operation_id) {
            ensure!(original == request, "Stop operation identity was reused");
            return Ok(Some((*stopped, state.snapshot.clone())));
        }
        if !self.is_provisional() {
            return Ok(None);
        }
        ensure!(!state.retired, "input recipient is offline");
        let admits = admits();
        let restore = request.input == CancelledInputPolicy::RestoreIfUnconsumed;
        let active = admits && !state.snapshot.suspended && !state.snapshot.messages.is_empty();
        let mut stopped = false;
        if admits {
            let retracted = restore
                && if let Some(index) = Self::unclaimed_submission(&state.snapshot) {
                    self.restore_unsent_at(&mut state, index, Some(operation_id))?;
                    true
                } else {
                    false
                };
            let mut mutation = QueueMutation::new(&mut state.snapshot);
            let mut update = InputUpdate::default();
            if restore {
                stop::discard_queued(&mut mutation, &mut update, retracted);
            }
            stopped = retracted || !update.removed.is_empty() || (!restore && active);
            if stopped {
                if retracted || !restore {
                    mutation.set_suspended(true);
                }
                mutation.record_pause_request(Some(operation_id.to_owned()));
                mutation.advance(&mut update);
                self.save_changes(mutation, None, None)?;
            }
        }
        state
            .provisional_stops
            .insert(operation_id.to_owned(), (request.clone(), stopped));
        let snapshot = state.snapshot.clone();
        drop(state);
        self.changed.notify_one();
        Ok(Some((stopped, snapshot)))
    }

    /// Prevent new admission while the owner collects work it already admitted.
    pub(crate) fn close_admission(&self) {
        self.state
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .retired = true;
        self.changed.notify_one();
    }

    /// Discard unsent drafts after collecting the provider work this owner admitted.
    pub(crate) fn retire(&self) {
        let mut state = self
            .state
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        state.retired = true;
        state.snapshot.messages.clear();
        state.submitted.clear();
        state.operation.clear();
        state.provisional_stops.clear();
        self.changed.notify_one();
    }

    /// Commit the ordered state and its new admission evidence before releasing the queue lock.
    fn save_changes(
        &self,
        mut mutation: QueueMutation<'_>,
        receipt: Option<(&InputOperation, &InputUpdate)>,
        submitted: Option<&InputId>,
    ) -> Result<()> {
        if !self.is_provisional() {
            let prompts = self.save(
                mutation.snapshot(),
                receipt,
                submitted,
                mutation.removed_ids(),
            )?;
            mutation.bind_prompts(prompts);
        }
        mutation.keep_changes();
        Ok(())
    }

    pub(crate) fn has_pending(&self) -> Result<(u64, bool)> {
        let state = self.lock()?;
        Ok((
            state.snapshot.revision,
            state.snapshot.messages.iter().any(|message| {
                !message.is_stop_return()
                    && !matches!(
                        message.status(),
                        InputStatus::Sending | InputStatus::Accepted
                    )
            }),
        ))
    }

    /// Read the current resume revision without copying pending messages.
    pub(crate) fn pause_revision(&self) -> Result<u64> {
        Ok(self.lock()?.snapshot.pause_revision)
    }

    /// Copy the admitted action once and resolve the expected pause revision.
    pub(crate) fn command_input(&self, request: &CommandRequest) -> Result<InputOperation> {
        Ok(self.lock()?.command_input(request))
    }

    fn lock(&self) -> Result<std::sync::MutexGuard<'_, InputState>> {
        self.state.lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("input queue lock poisoned"))
    }

    pub fn snapshot(&self) -> Result<InputSnapshot> {
        let state = self.lock()?;
        Ok(state.snapshot.clone())
    }

    /// Copy the selected sending input while its claim or receipt still matches.
    pub(super) fn sending_message(
        &self,
        id: &str,
        claim: InputMatch<'_>,
    ) -> Result<Option<InputMessage>> {
        let state = self.lock()?;
        Ok(state
            .snapshot
            .messages
            .iter()
            .find(|message| {
                message.id.as_str() == id
                    && message.status() == InputStatus::Sending
                    && claim.admits(message)
            })
            .cloned())
    }

    /// Read the selected input's status and whether the queue is suspended.
    pub(super) fn status(&self, id: &str) -> Result<(Option<InputStatus>, bool)> {
        let state = self.lock()?;
        let status = state
            .snapshot
            .messages
            .iter()
            .find(|message| message.id.as_str() == id)
            .map(InputMessage::status);
        Ok((status, state.snapshot.suspended))
    }

    /// Check whether a Stop still holds ordinary queued input.
    pub(super) fn is_suspended(&self) -> Result<bool> {
        let state = self.lock()?;
        Ok(state.snapshot.suspended)
    }

    pub fn operation(&self, id: &str) -> Result<Option<InputUpdate>> {
        let state = self.lock()?;
        Ok(state
            .operation
            .get(id)
            .map(|record| record.update.replay(&state.snapshot)))
    }

    /// Check whether the queue resumed from the specified Stop.
    pub(crate) fn resumed_recovery_hold(&self, hold: &str) -> Result<bool> {
        let state = self.lock()?;
        let snapshot = &state.snapshot;
        if snapshot.suspended || snapshot.pause_operation_id.as_deref() != Some(hold) {
            return Ok(false);
        }
        // Resume advances the revision while preserving the Stop identity used by delayed Send.
        for record in state.operation.values() {
            let InputRecord { operation, update, .. } = record;
            if update.pause_revision == snapshot.pause_revision
                && update.error.is_none()
                && update.error_code.is_none()
                && matches!(operation.action, InputAction::Resume)
                && operation.pause_revision.checked_add(1) == Some(snapshot.pause_revision)
            {
                return Ok(true);
            }
        }
        Ok(false)
    }

    /// Remove internal task or check inputs whose originating authority is no longer current.
    /// Only unreserved revisions outside status are removed; see [`task_input_retirable`].
    pub(crate) fn retire_internal_input(
        &self,
        retired: &[(InputId, u64)],
    ) -> Result<Option<InputUpdate>> {
        let mut retained = self.lock()?;
        let mut mutation = QueueMutation::new(&mut retained.snapshot);
        let mut update = InputUpdate::default();
        for index in (0..mutation.messages().len()).rev() {
            let message = &mutation.messages()[index];
            let remove = matches!(
                message.kind,
                InputKind::TaskEntry { .. }
                    | InputKind::TaskFollowUp { .. }
                    | InputKind::CheckResult { .. }
            ) && task_input_retirable(message)
                && message.reservation().is_none()
                && retired
                    .iter()
                    .any(|(id, revision)| id == &message.id && *revision == message.revision);
            if remove {
                update.removed.push(mutation.remove(index).id.as_str().to_owned());
            }
        }
        if update.removed.is_empty() {
            return Ok(None);
        }
        update.removed.reverse();
        mutation.advance(&mut update);
        self.save_changes(mutation, None, None)?;
        drop(retained);
        self.changed.notify_one();
        Ok(Some(update))
    }

    /// A restoring Stop passed this submit before it could mutate the queue. Retain the
    /// same live receipt as a removal, without inserting the message or resuming status.
    pub(crate) fn discard_before_apply(
        &self,
        request: &crate::session::command::CommandRequest,
        input: &InputId,
    ) -> Result<u64> {
        let mut state = self.lock()?;
        ensure!(!state.retired, "input recipient is offline");
        let operation = state.command_input(request);
        let revision = state.snapshot.revision;
        let receipt = InputUpdate {
            operation_id: Some(operation.id.clone()),
            revision,
            suspended: state.snapshot.suspended,
            pause_revision: state.snapshot.pause_revision,
            removed: vec![input.as_str().to_owned()],
            ..Default::default()
        };
        state.submitted.insert(input.clone());
        state
            .operation
            .insert(operation.id.clone(), InputRecord {
                operation,
                update: receipt,
                identity: InputIdentity::Live,
            });
        Ok(revision)
    }

    /// Apply one editing or retry operation against the current live queue.
    pub fn apply(&self, operation: InputOperation) -> Result<InputUpdate> {
        let retained = self.lock()?;
        self.apply_locked(operation, InputIdentity::Live, retained)
    }

    /// Get the previous result or choose the path for a new input under the promotion lock.
    pub(crate) fn provisional_input(&self, request: &CommandRequest) -> Result<ProvisionalInput> {
        let state = self.lock()?;
        if let Some(update) = state.replay_provisional(request)? {
            return Ok(ProvisionalInput::Replay(update));
        }
        if !self.is_provisional() {
            return Ok(ProvisionalInput::Live);
        }
        Ok(ProvisionalInput::Draft(state.command_input(request)))
    }

    /// Reject a legacy input command whose ID belongs to a provisional editor request.
    pub(crate) fn check_provisional_id(
        &self,
        id: &CommandId,
    ) -> std::result::Result<(), ExecuteCommandError> {
        let state = self.lock().map_err(|_| ExecuteCommandError::SessionClosed)?;
        if state.operation.get(id.as_str()).is_some_and(|record| {
            !matches!(record.identity, InputIdentity::Live)
        }) {
            return Err(ExecuteCommandError::IdentityConflict);
        }
        Ok(())
    }

    /// Apply a scanned draft before promotion. Recheck identity after the scan so a
    /// concurrent retry can observe either the first result or the live queue.
    pub(crate) fn apply_provisional(
        &self,
        request: &CommandRequest,
        operation: InputOperation,
    ) -> Result<Option<ProvisionalInputUpdate>> {
        let retained = self.lock()?;
        if let Some(update) = retained.replay_provisional(request)? {
            return Ok(Some(ProvisionalInputUpdate::Replay(update)));
        }
        if !self.is_provisional() {
            return Ok(None);
        }
        let Command::Input { action, .. } = &request.command else {
            unreachable!("only input commands mutate the input queue")
        };
        let identity = if action == &operation.action {
            InputIdentity::Provisional
        } else {
            InputIdentity::FilteredProvisional(Box::new(action.clone()))
        };
        self.apply_locked(operation, identity, retained)
            .map(|update| Some(ProvisionalInputUpdate::Applied(update)))
    }

    fn apply_locked(
        &self,
        operation: InputOperation,
        identity: InputIdentity,
        mut retained: std::sync::MutexGuard<'_, InputState>,
    ) -> Result<InputUpdate> {
        ensure!(
            !operation.id.is_empty(),
            "input operation identity is required"
        );
        ensure!(!retained.retired, "input recipient is offline");
        if let Some(record) = retained.operation.get(&operation.id) {
            if !record.matches(
                &operation.action,
                operation.pause_revision,
                operation.after_pause.as_deref(),
            ) {
                return Err(CommandRecordError::IdentityConflict.into());
            }
            return Ok(record.update.replay(&retained.snapshot));
        }
        let mut update = InputUpdate {
            operation_id: Some(operation.id.clone()),
            ..Default::default()
        };
        // Validate the complete edit before changing any message in the queue.
        let channel_valid = !matches!(
            &operation.action,
            InputAction::Submit { message } if matches!(message.kind, InputKind::CheckResult { .. })
        );
        let submitted = operation.action.submitted_id();
        let validation = if !channel_valid {
            Err(InputRejectedError::WrongChannel)
        } else if submitted.is_some_and(|id| retained.submitted.contains(id)) {
            Err(InputRejectedError::AlreadySubmitted)
        } else {
            Self::validate(&retained.snapshot, &operation)
        };
        let submitted = submitted.filter(|_| validation.is_ok()).cloned();
        let mut mutation = QueueMutation::new(&mut retained.snapshot);
        let needs_snapshot = match validation {
            Err(error) => {
                update.error = Some(error.to_string());
                update.error_code = Some(error);
                false
            }
            Ok(()) => Self::apply_action(
                &mut mutation,
                &operation.action,
                operation.pause_revision,
                operation.after_pause.as_deref(),
                &mut update,
            ),
        };
        mutation.advance(&mut update);
        self.save_changes(mutation, Some((&operation, &update)), submitted.as_ref())?;
        retained
            .operation
            .insert(operation.id.clone(), InputRecord {
                operation,
                update: update.clone(),
                identity,
            });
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

    fn validate(
        snapshot: &InputSnapshot,
        operation: &InputOperation,
    ) -> Result<(), InputRejectedError> {
        match &operation.action {
            InputAction::Retry { id, revision } => {
                let message = Self::editable(snapshot, id, *revision)?;
                if message.status() != InputStatus::Failed {
                    return Err(InputRejectedError::SendUnconfirmed);
                }
                if message.reservation().is_some() {
                    return Err(InputRejectedError::EditInProgress);
                }
            }
            InputAction::Resume => {
                if snapshot.pause_revision != operation.pause_revision {
                    return Err(InputRejectedError::PauseStateChanged);
                }
            }
            InputAction::Submit { message } => {
                if message.text.trim().is_empty()
                    && message.attachments.is_empty()
                    && message.config.is_none()
                {
                    return Err(InputRejectedError::MissingContent);
                }
            }
            InputAction::Compact { .. } => {}
            InputAction::Reserve {
                id,
                revision,
                reservation,
            } => {
                let message = Self::editable(snapshot, id, *revision)?;
                if matches!(message.kind, InputKind::Compact) {
                    return Err(InputRejectedError::WrongChannel);
                }
                if message
                    .reservation()
                    .is_some_and(|held| held != reservation.as_str())
                {
                    return Err(InputRejectedError::EditOwned);
                }
            }
            InputAction::Commit { reservation, edits } => {
                let mut seen = std::collections::HashSet::new();
                for edit in edits {
                    if !seen.insert(&edit.id) {
                        return Err(InputRejectedError::DuplicateEdit);
                    }
                    let message = Self::editable(snapshot, &edit.id, edit.revision)?;
                    if message.reservation() != Some(reservation.as_str()) {
                        return Err(InputRejectedError::EditExpired);
                    }
                }
            }
            InputAction::Release { .. } => {}
            InputAction::Remove { id, revision } => {
                Self::editable(snapshot, id, *revision)?;
            }
        }
        if let Some(id) = operation.action.submitted_id()
            && snapshot.messages.iter().any(|entry| &entry.id == id)
        {
            return Err(InputRejectedError::AlreadyQueued);
        }
        Ok(())
    }

    /// Resume a paused queue, keeping each prompt it held as its own turn.
    ///
    /// The held prompts were submitted one by one while nothing ran, so each is a separate
    /// request. Left steerable, every prompt behind the first resumed one would join that turn
    /// as steering, out of submission order.
    fn resume_held(mutation: &mut QueueMutation<'_>, update: &mut InputUpdate) {
        mutation.set_suspended(false);
        mutation.advance_pause_revision();
        for index in 0..mutation.messages().len() {
            let message = &mutation.messages()[index];
            if !(message.intent == InputIntent::Auto
                && matches!(message.kind, InputKind::User)
                && message.status() == InputStatus::Queued)
            {
                continue;
            }
            let message = mutation.status_mut(index);
            message.intent = InputIntent::Queue;
            message.revision += 1;
            update.upsert.push(message.clone());
        }
    }

    fn apply_action(
        mutation: &mut QueueMutation<'_>,
        action: &InputAction,
        pause_revision: u64,
        after_pause: Option<&str>,
        update: &mut InputUpdate,
    ) -> bool {
        match action {
            InputAction::Retry { id, .. } => {
                let index = mutation
                    .messages()
                    .iter()
                    .position(|message| &message.id == id)
                    .expect("validated message");
                let message = mutation.status_mut(index);
                message.queue();
                message.revision += 1;
                update.upsert.push(message.clone());
                // A retry asks to send this message now. A paused queue would hold it with
                // nothing left to resume status, so the retry resumes the queue as well.
                if mutation.snapshot().suspended {
                    Self::resume_held(mutation, update);
                }
            }
            InputAction::Resume => Self::resume_held(mutation, update),
            InputAction::Submit { message } => {
                let mut message = (**message).clone();
                // The operation retains the authored draft for the history.
                drop(message.take_authored_draft());
                message.revision = 1;
                message.queue();
                let resume = message.intent == InputIntent::Auto
                    && !matches!(message.kind, InputKind::CheckResult { .. })
                    && (pause_revision == mutation.snapshot().pause_revision
                        || after_pause.is_some()
                            && after_pause
                                == mutation.snapshot().pause_operation_id.as_deref());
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
                                || entry.status() == InputStatus::Failed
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
            InputAction::Compact { id } => {
                let mut message = InputMessage::queued(InputDraft {
                    id: id.clone(),
                    text: "/compact".into(),
                    kind: InputKind::Compact,
                    attachments: Vec::new(),
                    config: None,
                    intent: InputIntent::Queue,
                });
                message.revision = 1;
                update.upsert.push(message.clone());
                mutation.insert(mutation.messages().len(), message);
            }
            InputAction::Reserve {
                id, reservation, ..
            } => {
                let index = mutation
                    .messages()
                    .iter()
                    .position(|message| &message.id == id)
                    .expect("validated message");
                let message = mutation.status_mut(index);
                message
                    .reserve(Some(reservation.as_str().to_owned()))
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
                    if edit.text.trim().is_empty()
                        && edit.attachments.is_empty()
                        && edit.config.is_none()
                    {
                        mutation.remove(index);
                        update.removed.push(edit.id.as_str().to_owned());
                    } else {
                        mutation.replace_content(
                            index,
                            edit.text.clone(),
                            edit.attachments.clone(),
                            edit.config.clone(),
                        );
                        let message = mutation.status_mut(index);
                        message.queue();
                        message.revision += 1;
                        update.upsert.push(message.clone());
                    }
                }
                Self::release(mutation, reservation.as_str(), None, update);
            }
            InputAction::Release { reservation, id } => {
                Self::release(mutation, reservation.as_str(), id.as_ref(), update)
            }
            InputAction::Remove { id, .. } => {
                let index = mutation
                    .messages()
                    .iter()
                    .position(|message| &message.id == id)
                    .expect("validated message");
                mutation.remove(index);
                update.removed.push(id.as_str().to_owned());
            }
        }
        false
    }

    /// Clear `reservation` from every message it holds, or only from the message `id`.
    fn release(
        mutation: &mut QueueMutation<'_>,
        reservation: &str,
        id: Option<&InputId>,
        update: &mut InputUpdate,
    ) {
        for index in 0..mutation.messages().len() {
            let message = &mutation.messages()[index];
            if message.reservation() == Some(reservation) && id.is_none_or(|id| &message.id == id) {
                let message = mutation.status_mut(index);
                message.reserve(None).expect("reserved input is editable");
                message.revision += 1;
                update.upsert.push(message.clone());
            }
        }
    }

    pub fn suspend(&self, suspended: bool, operation_id: Option<&str>) -> Result<InputUpdate> {
        let mut retained = self.lock()?;
        let mut mutation = QueueMutation::new(&mut retained.snapshot);
        mutation.set_suspended(suspended);
        mutation.record_pause_request(operation_id.map(str::to_owned));
        let mut update = InputUpdate::default();
        mutation.advance(&mut update);
        self.save_changes(mutation, None, None)?;
        drop(retained);
        self.changed.notify_one();
        Ok(update)
    }

    /// Pause automatic input and retire the sends that Stop interrupted.
    pub(crate) fn suspend_for_stop(&self, operation_id: &str) -> Result<InputUpdate> {
        self.stop_sends(operation_id, false)
    }

    /// Pause automatic input and discard queued user drafts while retiring interrupted sends.
    pub(crate) fn suspend_and_discard_stop_inputs(
        &self,
        operation_id: &str,
    ) -> Result<InputUpdate> {
        self.stop_sends(operation_id, true)
    }

    /// Discard queued follow-ups and steers without interrupting a provider.
    pub(crate) fn discard_idle_stop_inputs(
        &self,
        operation_id: &str,
    ) -> Result<Option<InputUpdate>> {
        let mut state = self.lock()?;
        let mut update = InputUpdate {
            operation_id: Some(operation_id.to_owned()),
            ..Default::default()
        };
        let mut mutation = QueueMutation::new(&mut state.snapshot);
        stop::discard_queued(&mut mutation, &mut update, false);
        if update.removed.is_empty() {
            return Ok(None);
        }
        mutation.record_pause_request(Some(operation_id.to_owned()));
        mutation.advance(&mut update);
        self.save_changes(mutation, None, None)?;
        drop(state);
        self.changed.notify_one();
        Ok(Some(update))
    }

    /// Move unsent steers into the exchange, or discard them and report a failed transfer.
    pub(crate) fn transfer_restart_steering(
        &self,
        operation_id: &str,
        exchange: &mut crate::session::Exchange,
        input_ids: &[InputId],
    ) -> Result<InputUpdate> {
        let mut retained = self.lock()?;
        ensure!(
            !retained.snapshot.suspended && exchange.is_waiting(),
            "steering transfer no longer eligible"
        );
        let mut update = InputUpdate::default();
        let mut selected = std::collections::BTreeSet::new();
        let mut retire_attempts = Vec::new();
        let mut rows = Vec::new();
        for id in input_ids {
            let Some(index) = retained
                .snapshot
                .messages
                .iter()
                .position(|message| &message.id == id)
            else {
                continue;
            };
            if selected.contains(&index) {
                continue;
            }
            let message = &retained.snapshot.messages[index];
            if message.reservation().is_some() || !matches!(message.kind, InputKind::User) {
                continue;
            }
            if let Some(row) = exchange.input_node(message.id.as_str()) {
                ensure!(
                    row.text == message.text,
                    "selected steering changed content"
                );
            } else {
                if !message.is_pending_steering() {
                    ensure!(
                        message.status() != InputStatus::Accepted,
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
                    crate::attachment::resolve_selections(
                        &self.workspace,
                        message.attachments.clone(),
                    )?
                };
                rows.push(exchange.prepare_unsent_steer(
                    message,
                    attachments,
                    crate::clock::Clock::now_ms(&crate::clock::SystemClock),
                )?);
            }
            selected.insert(index);
            update.removed.push(message.id.as_str().to_owned());
        }
        let source_start = exchange.source_node_count();
        let revision = retained.snapshot.revision;
        let pause_revision = retained.snapshot.pause_revision;
        let next_revision = revision
            .checked_add(1)
            .context("input revision exhausted")?;
        let next_pause_revision = pause_revision
            .checked_add(1)
            .context("input pause revision exhausted")?;
        for submission in retire_attempts {
            // Fence late sends before removing their queued revisions.
            self.submissions
                .submission(submission)?
                .retire_for_steering_transfer()?;
        }
        let snapshot = &mut retained.snapshot;
        snapshot.pause_operation_id = Some(operation_id.to_owned());
        snapshot.pause_revision = next_pause_revision;
        snapshot.revision = next_revision;
        let removed = selected
            .into_iter()
            .rev()
            .map(|index| snapshot.messages.remove(index))
            .collect::<Vec<_>>();
        let result: Result<()> = exchange.commit_unsent_steering(rows, |staged| {
            self.transfer_steering(staged, &removed, source_start)
        });
        if let Err(error) = result {
            update.error = Some(format!("Could not save steering transfer: {error:#}"));
        }
        update.revision = snapshot.revision;
        update.suspended = snapshot.suspended;
        update.pause_revision = snapshot.pause_revision;
        self.changed.notify_one();
        Ok(update)
    }

    /// Restore proven unsent replacement drafts without leaving their adopted copies eligible.
    pub(crate) fn restore_unsent_steering(
        &self,
        unsent: &[InputMessage],
        cause: &str,
    ) -> Result<()> {
        if unsent.is_empty() {
            return Ok(());
        }
        let mut state = self.lock()?;
        let mut mutation = QueueMutation::new(&mut state.snapshot);
        let mut update = InputUpdate::default();
        let mut restored = Vec::new();
        let reason = format!("The steer was not sent: {cause}");
        for message in unsent {
            if let Some(submission) = message.submission_id() {
                if self.submissions.submission(submission)?.retire_prepared_for_queue()?
                    != crate::session::provider::submission::SubmissionRetirement::Cancelled
                {
                    continue;
                }
            }
            if let Some(index) = mutation
                .messages()
                .iter()
                .position(|entry| entry.id == message.id)
            {
                if !mutation.messages()[index].is_pending_steering()
                    || mutation.messages()[index].submission_id() != message.submission_id()
                {
                    continue;
                }
                mutation.remove(index);
            }
            let id = InputId::new(format!("steering-retry:{}", uuid::Uuid::new_v4()))?;
            let draft = message.retry_copy(id, &reason);
            restored.push((&message.id, draft.id.clone()));
            mutation.insert(mutation.messages().len(), draft);
        }
        if restored.is_empty() {
            return Ok(());
        }
        mutation.advance(&mut update);
        self.retire_unsent_steering(restored.iter().map(|(id, _)| *id))?;
        mutation.keep_changes();
        state
            .submitted
            .extend(restored.into_iter().map(|(_, id)| id));
        drop(state);
        self.changed.notify_one();
        Ok(())
    }

    /// Retire interrupted sends and save the suspended queue together.
    fn stop_sends(
        &self,
        operation_id: &str,
        discard_queued: bool,
    ) -> Result<InputUpdate> {
        let mut retained = self.lock()?;
        let mut mutation = QueueMutation::new(&mut retained.snapshot);
        let mut update = InputUpdate::default();
        stop::retire_task_inputs(&mut mutation, &mut update, &self.submissions)?;
        if discard_queued {
            stop::discard_queued(&mut mutation, &mut update, true);
        }
        stop::retire_composer_inputs(&mut mutation, &mut update, &self.submissions, discard_queued)?;
        mutation.set_suspended(true);
        mutation.record_pause_request(Some(operation_id.to_owned()));
        mutation.advance(&mut update);
        self.save_changes(mutation, None, None)?;
        update.snapshot = Some(retained.snapshot.clone());
        drop(retained);
        self.changed.notify_one();
        Ok(update)
    }

    /// Restore the newest prompt if Stop arrived before the session could claim it.
    /// A suspended queue already shows its held drafts and leaves them in place.
    pub(crate) fn restore_unclaimed_prompt(
        &self,
        operation_id: &str,
    ) -> Result<Option<InputUpdate>> {
        let mut retained = self.lock()?;
        let Some(index) = Self::unclaimed_submission(&retained.snapshot) else {
            return Ok(None);
        };
        let update = self.restore_unsent_at(&mut retained, index, Some(operation_id))?;
        drop(retained);
        self.changed.notify_one();
        Ok(Some(update))
    }

    fn unclaimed_submission(snapshot: &InputSnapshot) -> Option<usize> {
        if snapshot.suspended {
            return None;
        }
        snapshot.messages.iter().rposition(|message| {
            matches!(message.kind, InputKind::User)
                && message.intent == InputIntent::Auto
                && message.status() == InputStatus::Queued
                && message.reservation().is_none()
                && message.submission_id().is_none()
        })
    }

    /// Restore an unsent input only if its revision or send attempt still matches.
    /// Stop puts a user prompt back in the composer. Other retries stay in the queue.
    pub(crate) fn restore_unsent(
        &self,
        id: &str,
        guard: InputMatch<'_>,
        stop: Option<&str>,
    ) -> Result<Option<InputUpdate>> {
        let mut retained = self.lock()?;
        let Some(index) = retained
            .snapshot
            .messages
            .iter()
            .position(|message| message.id.as_str() == id)
        else {
            return Ok(None);
        };
        if !guard.admits(&retained.snapshot.messages[index]) {
            return Ok(None);
        }
        let update = self.restore_unsent_at(&mut retained, index, stop)?;
        drop(retained);
        self.changed.notify_one();
        Ok(Some(update))
    }

    /// Keep a queued prompt at its original position and put an automatic retry last.
    /// The task or question can regenerate its own input, so it needs no copy.
    fn restore_unsent_at(
        &self,
        state: &mut InputState,
        index: usize,
        operation_id: Option<&str>,
    ) -> Result<InputUpdate> {
        let mut mutation = QueueMutation::new(&mut state.snapshot);
        let retracted = mutation.remove(index);
        let mut update = InputUpdate {
            operation_id: operation_id.map(str::to_owned),
            removed: vec![retracted.id.as_str().to_owned()],
            retracted: Some(retracted.id.as_str().to_owned()),
            ..InputUpdate::default()
        };
        let mut admitted = None;
        let needs_snapshot = match (&retracted.kind, operation_id) {
            (InputKind::User, Some(operation)) => {
                let prefix = stop_draft_prefix(operation);
                let id = InputId::new(format!("{prefix}{}", retracted.id.as_str()))?;
                let draft = retracted.retry_copy(id, STOP_DRAFT_RESTORED);
                admitted = Some(draft.id.clone());
                update.upsert.push(draft.clone());
                mutation.insert(0, draft);
                true
            }
            (InputKind::User | InputKind::Compact, _) => {
                let id = InputId::new(format!("retracted:{}", uuid::Uuid::new_v4()))?;
                let reason = if matches!(retracted.kind, InputKind::Compact) {
                    "Compaction was interrupted. Retry to compact again."
                } else {
                    "Interrupted before the model replied. Retry to send it again."
                };
                let unsent = retracted.retry_copy(id, reason);
                let keeps_place = retracted.intent == InputIntent::Queue;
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
            _ => false,
        };
        mutation.advance(&mut update);
        self.save_changes(mutation, None, admitted.as_ref())?;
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

    /// Claim the next steer for a native turn while its exchange waits for checks.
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
        let mut retained = self.lock()?;
        let snapshot = &retained.snapshot;
        if retained.retired || self.is_provisional() {
            return Ok(None);
        }
        let Some(index) = snapshot
            .messages
            .iter()
            .position(|message| message.id.as_str() == id)
        else {
            return Ok(None);
        };
        let message = &snapshot.messages[index];
        if (snapshot.suspended && !message.kind.runs_while_queue_paused())
            || message.revision != revision
            || message.reservation().is_some()
            || message.status() != InputStatus::Queued
        {
            return Ok(None);
        }
        let blocked = if steering_order {
            snapshot.select_steering() != Some(index)
        } else {
            snapshot.messages[..index].iter().any(|previous| {
                let input_precedes_task = matches!(
                    previous.kind,
                    InputKind::TaskEntry { .. } | InputKind::TaskFollowUp { .. }
                ) && (message.is_direct_prompt()
                    || previous.error().is_some() && message.kind.is_composer_input()
                    || matches!(
                        message.kind,
                        InputKind::Question { .. }
                            | InputKind::Clarification { .. }
                            | InputKind::QuestionFollowUp { .. }
                            | InputKind::ResumeQuestions { .. }
                    ));
                let user_precedes_result =
                    matches!(previous.kind, InputKind::CheckResult { .. })
                        && (message.kind.is_composer_input()
                            || matches!(
                                message.kind,
                                InputKind::Question { .. } | InputKind::Clarification { .. }
                            ));
                let previous_is_paused =
                    snapshot.suspended && !previous.kind.runs_while_queue_paused();
                let task_precedes_follow_up = matches!(
                    message.kind,
                    InputKind::TaskEntry { .. } | InputKind::TaskFollowUp { .. }
                ) && previous.kind.is_composer_input()
                    && (previous.intent == InputIntent::Queue
                        || previous.error().is_some()
                        || previous.reservation().is_some());
                !(input_precedes_task
                    || user_precedes_result
                    || previous_is_paused
                    || task_precedes_follow_up
                    || previous.is_stop_return()
                    || matches!(
                        previous.status(),
                        InputStatus::Sending | InputStatus::Accepted
                    ))
            })
        };
        if blocked {
            return Ok(None);
        }
        let mut mutation = QueueMutation::new(&mut retained.snapshot);
        let message = mutation.status_mut(index);
        message.claim(route);
        message.revision += 1;
        let claimed = message.clone();
        let mut update = InputUpdate::default();
        mutation.advance(&mut update);
        self.save_changes(mutation, None, None)?;
        drop(retained);
        self.changed.notify_one();
        update.upsert.push(claimed.clone());
        Ok(Some(InputClaim {
            update: Some(update),
            message: claimed,
        }))
    }

    #[cfg(test)]
    pub fn set_status(
        &self,
        id: &str,
        status: Option<InputStatus>,
        submission_id: Option<String>,
        error: Option<String>,
    ) -> Result<InputUpdate> {
        self.update_matching_status(id, None, status, submission_id, error, None)?
            .context("unconditional input change must produce an update")
    }

    /// Set the status or remove the input while the original claim or receipt still matches.
    pub(crate) fn set_status_if_current(
        &self,
        id: &str,
        guard: InputMatch<'_>,
        status: Option<InputStatus>,
        submission_id: Option<String>,
        error: Option<String>,
    ) -> Result<Option<InputUpdate>> {
        self.update_matching_status(id, Some(guard), status, submission_id, error, None)
    }

    /// Restore an unsent steer as an independent follow-up under its existing input identity.
    pub(crate) fn follow_up_if_current(
        &self,
        id: &str,
        guard: InputMatch<'_>,
    ) -> Result<Option<InputUpdate>> {
        self.update_matching_status(
            id,
            Some(guard),
            Some(InputStatus::Queued),
            None,
            None,
            Some(InputIntent::Queue),
        )
    }

    /// Check the input match and commit the change under one queue lock.
    fn update_matching_status(
        &self,
        id: &str,
        guard: Option<InputMatch<'_>>,
        status: Option<InputStatus>,
        submission_id: Option<String>,
        error: Option<String>,
        intent: Option<InputIntent>,
    ) -> Result<Option<InputUpdate>> {
        let mut retained = self.lock()?;
        let Some(index) = retained
            .snapshot
            .messages
            .iter()
            .position(|message| message.id.as_str() == id)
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
        if retained.snapshot.messages[index].status() == InputStatus::Accepted
            && status.is_some()
        {
            return Ok(Some(InputUpdate {
                revision: retained.snapshot.revision,
                snapshot: Some(retained.snapshot.clone()),
                ..Default::default()
            }));
        }
        let mut mutation = QueueMutation::new(&mut retained.snapshot);
        if let Some(status) = status {
            let message = mutation.status_mut(index);
            if let Some(intent) = intent {
                message.intent = intent;
            }
            message.set_status(status, submission_id, error)?;
            message.revision += 1;
            update.upsert.push(message.clone());
            // A failed user prompt stays first and blocks every later follow-up until it is
            // retried, so the queue is paused and says so, as restart recovery leaves it. A newer
            // automatic prompt enters ahead of it and resumes the queue, as after an interrupt.
            if status == InputStatus::Failed && message.kind.is_composer_input() {
                mutation.set_suspended(true);
            }
        } else {
            mutation.remove(index);
            update.removed.push(id.into());
        }
        mutation.advance(&mut update);
        self.save_changes(mutation, None, None)?;
        drop(retained);
        self.changed.notify_one();
        Ok(Some(update))
    }

    /// Validate the selected input and revision before permitting content mutation.
    fn editable<'state>(
        snapshot: &'state InputSnapshot,
        id: &InputId,
        revision: u64,
    ) -> Result<&'state InputMessage, InputRejectedError> {
        let message = snapshot
            .messages
            .iter()
            .find(|entry| &entry.id == id)
            .ok_or(InputRejectedError::InputMissing)?;
        if message.revision != revision {
            return Err(InputRejectedError::RevisionChanged);
        }
        if !matches!(
            message.status(),
            InputStatus::Queued | InputStatus::Failed
        ) {
            return Err(InputRejectedError::SendStarted);
        }
        Ok(message)
    }
}

#[derive(Default)]
struct InputState {
    snapshot: InputSnapshot,
    submitted: std::collections::HashSet<InputId>,
    operation: HashMap<String, InputRecord>,
    provisional_stops: HashMap<String, (crate::session::command::CancelExchangeRequest, bool)>,
    retired: bool,
}

impl InputState {
    fn replay_provisional(&self, request: &CommandRequest) -> Result<Option<InputUpdate>> {
        let Some(record) = self.operation.get(request.id.as_str()) else {
            return Ok(None);
        };
        if matches!(record.identity, InputIdentity::Live) {
            return Ok(None);
        }
        let Command::Input {
            action,
            expected_revision: ExpectedPauseRevision::Exact { revision, after },
        } = &request.command else {
            return Err(CommandRecordError::IdentityConflict.into());
        };
        if !record.matches(action, *revision, after.as_ref().map(|id| id.as_str())) {
            return Err(CommandRecordError::IdentityConflict.into());
        }
        Ok(Some(record.update.replay(&self.snapshot)))
    }

    fn command_input(&self, request: &CommandRequest) -> InputOperation {
        let Command::Input { action, expected_revision } = &request.command else {
            unreachable!("only input commands mutate the input queue")
        };
        let (pause_revision, after_pause) = match expected_revision {
            ExpectedPauseRevision::Exact { revision, after } => {
                (*revision, after.as_ref().map(|id| id.as_str().to_owned()))
            }
            ExpectedPauseRevision::Latest => (
                self.snapshot.pause_revision,
                self.snapshot.pause_operation_id.clone(),
            ),
        };
        InputOperation {
            id: request.id.as_str().to_owned(),
            action: action.clone(),
            pause_revision,
            after_pause,
        }
    }
}

struct InputRecord {
    operation: InputOperation,
    update: InputUpdate,
    identity: InputIdentity,
}

enum InputIdentity {
    Live,
    Provisional,
    FilteredProvisional(Box<InputAction>),
}

impl InputRecord {
    fn matches(&self, action: &InputAction, revision: u64, after: Option<&str>) -> bool {
        let original = match &self.identity {
            InputIdentity::FilteredProvisional(original) => original.as_ref(),
            InputIdentity::Live | InputIdentity::Provisional => &self.operation.action,
        };
        original == action
            && self.operation.pause_revision == revision
            && self.operation.after_pause.as_deref() == after
    }
}

#[cfg(test)]
mod tests;

#[cfg(test)]
pub(crate) use tests::has_admitted_input;
