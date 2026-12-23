//! Own committed input revisions, claims and transfers for one session.

use std::{
    collections::HashMap,
    sync::{
        Arc, Mutex,
        atomic::{AtomicBool, Ordering},
    },
};

use crate::error::{Context, Result, ensure};

use super::{
    InputAction, InputDelivery, InputDeliveryGuard, InputDeliveryPolicy, InputDraft, InputIntent,
    InputMessage, InputOperation, InputPurpose, InputPurposeExt, InputRejection, InputRoute,
    InputSnapshot, InputUpdate, STOP_DRAFT_RESTORED, SteeringSelection, StopDisposition, journal,
    mutation::QueueMutation, stop_draft_prefix, task_input_retirable,
};

/// Carry the claimed message and the editor delta committed at the same revision.
pub(crate) struct InputClaim {
    pub(crate) message: InputMessage,
    pub(crate) update: Option<InputUpdate>,
}

/// The live queue predecessor and selected rows for an ownership transfer.
pub(crate) struct SteeringTransfer<'queue> {
    pub(crate) removed: &'queue [(usize, InputMessage)],
    pub(crate) source_start: usize,
}

/// Own one session's accepted input and commit mutations before publishing them.
#[derive(Default)]
pub(crate) struct SessionInputQueue {
    workspace: std::path::PathBuf,
    state: Mutex<InputState>,
    journal: Option<Mutex<journal::InputJournal>>,
    provisional: AtomicBool,
    /// Provider journal whose records an explicit discard of uncertain input retires.
    submissions: Option<Arc<crate::session::provider::submission::SubmissionStore>>,
    pub changed: Arc<tokio::sync::Notify>,
}

impl SessionInputQueue {
    /// Open an empty editor queue under the new session owner.
    pub(crate) fn open(
        root: &std::path::Path,
        session_id: &str,
        inline_discussion: bool,
        submissions: &Arc<crate::session::provider::submission::SubmissionStore>,
        workspace: &std::path::Path,
    ) -> Result<Self> {
        let journal = journal::InputJournal::open(root, session_id, inline_discussion)?;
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
            journal: Some(Mutex::new(journal)),
            provisional: AtomicBool::new(false),
            submissions: Some(submissions.clone()),
            changed: Arc::default(),
        })
    }

    /// Get the resident workspace used to resolve composer attachments.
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
        let mut state = self
            .state
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("input queue lock poisoned"))?;
        if !self.is_provisional() {
            return Ok(());
        }
        ensure!(!state.retired, "input recipient is offline");
        let mut snapshot = state.snapshot.clone();
        // Recover the original composer draft from the live operation, even if the
        // user edited the queued copy while the provider opened.
        for (request, outcome) in state.operation.values() {
            if outcome.error.is_some() {
                continue;
            }
            let operation: InputOperation = serde_json::from_str(request)?;
            if let InputAction::Submit { message } = operation.action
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
        if let Some(journal) = &self.journal {
            let prompts = journal
                .lock()
                .map_err(|_| crate::error::HarnessError::Poisoned("input journal lock poisoned"))?
                .save(
                    &self.workspace,
                    &snapshot,
                    None,
                    snapshot.messages.iter().map(|message| message.id.as_str()),
                    &HashMap::new(),
                )?;
            let mut mutation = QueueMutation::new(&mut state.snapshot);
            mutation.bind_authored(prompts);
            mutation.commit();
        }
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
        let mut state = self
            .state
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("input queue lock poisoned"))?;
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
                    self.retract_at(&mut state, index, Some(operation_id), true)?;
                    true
                } else {
                    false
                };
            let mut mutation = QueueMutation::new(&mut state.snapshot);
            let mut update = InputUpdate::default();
            if restore {
                Self::discard_queued_stop_inputs(&mut mutation, &mut update, retracted);
            }
            stopped = retracted || !update.removed.is_empty() || (!restore && active);
            if stopped {
                if retracted || !restore {
                    mutation.set_suspended(true);
                }
                mutation.set_control(Some(operation_id.to_owned()));
                mutation.advance(&mut update);
                self.commit(mutation, None, None)?;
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
    fn commit<'input>(
        &self,
        mut mutation: QueueMutation<'_>,
        receipt: Option<(&str, &str, &InputUpdate)>,
        submitted: impl IntoIterator<Item = &'input str>,
    ) -> Result<()> {
        if !self.is_provisional()
            && let Some(journal) = &self.journal
        {
            let prompts = journal
                .lock()
                .map_err(|_| crate::error::HarnessError::Poisoned("input journal lock poisoned"))?
                .save(
                    &self.workspace,
                    mutation.snapshot(),
                    receipt,
                    submitted,
                    &mutation.removed_submissions(),
                )?;
            mutation.bind_authored(prompts);
        }
        mutation.commit();
        Ok(())
    }

    pub(crate) fn has_pending(&self) -> Result<(u64, bool)> {
        let state = self
            .state
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("input queue lock poisoned"))?;
        Ok((
            state.snapshot.revision,
            state.snapshot.messages.iter().any(|message| {
                !message.is_stop_return()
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
            .map_err(|_| crate::error::HarnessError::Poisoned("input queue lock poisoned"))?;
        Ok(state.snapshot.clone())
    }

    pub fn operation(&self, id: &str) -> Result<Option<InputUpdate>> {
        let state = self
            .state
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("input queue lock poisoned"))?;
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
            .map_err(|_| crate::error::HarnessError::Poisoned("input queue lock poisoned"))?;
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

    /// Remove internal task or check inputs whose originating authority is no longer current.
    /// Only unreserved revisions outside delivery are removed; see [`task_input_retirable`].
    pub(crate) fn retire_internal_input(
        &self,
        retired: &[(String, u64)],
    ) -> Result<Option<InputUpdate>> {
        let mut retained = self
            .state
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("input queue lock poisoned"))?;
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

    /// A restoring Stop passed this submit before it could mutate the queue. Retain the
    /// same live receipt as a removal, without inserting the message or resuming delivery.
    pub(crate) fn discard_before_apply(
        &self,
        request: &crate::session::command::CommandRequest,
        input: &str,
    ) -> Result<u64> {
        let mut state = self
            .state
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("input queue lock poisoned"))?;
        ensure!(!state.retired, "input recipient is offline");
        let operation = request.input_operation(&state.snapshot);
        let serialized = serde_json::to_string(&operation)?;
        let revision = state.snapshot.revision;
        let receipt = InputUpdate {
            operation_id: Some(operation.id.clone()),
            revision,
            suspended: state.snapshot.suspended,
            control_revision: state.snapshot.control_revision,
            removed: vec![input.to_owned()],
            ..Default::default()
        };
        state.submitted.insert(input.to_owned());
        state.operation.insert(operation.id, (serialized, receipt));
        Ok(revision)
    }

    /// Apply one editing or retry operation against the current live queue.
    pub fn apply(&self, operation: InputOperation) -> Result<InputUpdate> {
        let retained = self.state.lock().map_err(|_| {
            crate::error::HarnessError::Rejected("input queue lock poisoned".to_owned())
        })?;
        self.apply_locked(operation, retained)
    }

    /// Admit before the session row commits. The queue lock also serializes this
    /// with promotion, so a racing command can use the normal owner path instead.
    pub(crate) fn apply_provisional(
        &self,
        operation: InputOperation,
    ) -> Result<Option<InputUpdate>> {
        let retained = self.state.lock().map_err(|_| {
            crate::error::HarnessError::Rejected("input queue lock poisoned".to_owned())
        })?;
        if !self.is_provisional() {
            return Ok(None);
        }
        self.apply_locked(operation, retained).map(Some)
    }

    fn apply_locked(
        &self,
        operation: InputOperation,
        mut retained: std::sync::MutexGuard<'_, InputState>,
    ) -> Result<InputUpdate> {
        ensure!(
            !operation.id.is_empty(),
            "input operation identity is required"
        );
        let request = serde_json::to_string(&operation)?;
        ensure!(!retained.retired, "input recipient is offline");
        if let Some((original, receipt)) = retained.operation.get(&operation.id) {
            ensure!(original == &request, "input operation identity was reused");
            return Ok(receipt.replay(&retained.snapshot));
        }
        let mut update = InputUpdate {
            operation_id: Some(operation.id.clone()),
            ..Default::default()
        };
        // Validate the complete edit before changing any message in the queue.
        let channel_valid = !matches!(
            &operation.action,
            InputAction::Submit { message } if matches!(message.purpose, InputPurpose::CheckResult { .. })
        );
        let submitted = operation.action.submitted_id();
        let validation = if !channel_valid {
            Err(InputRejection::WrongChannel)
        } else if submitted.is_some_and(|id| retained.submitted.contains(id)) {
            Err(InputRejection::AlreadySubmitted)
        } else {
            Self::validate(&retained.snapshot, &operation)
        };
        let submitted = submitted.filter(|_| validation.is_ok()).map(str::to_owned);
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

    fn validate(
        snapshot: &InputSnapshot,
        operation: &InputOperation,
    ) -> Result<(), InputRejection> {
        match &operation.action {
            InputAction::Retry { id, revision } => {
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
                if message.text.trim().is_empty()
                    && message.attachments.is_empty()
                    && message.config.is_none()
                {
                    return Err(InputRejection::MissingContent);
                }
            }
            InputAction::Compact { .. } => {}
            InputAction::Reserve {
                id,
                revision,
                reservation,
            } => {
                if reservation.is_empty() {
                    return Err(InputRejection::MissingEditIdentity);
                }
                let message = Self::editable(snapshot, id, *revision)?;
                if matches!(message.purpose, InputPurpose::Compact) {
                    return Err(InputRejection::WrongChannel);
                }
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
                Self::editable(snapshot, id, *revision)?;
            }
        }
        if let Some(id) = operation.action.submitted_id() {
            if id.is_empty() {
                return Err(InputRejection::MissingContent);
            }
            if snapshot.messages.iter().any(|entry| entry.id == id) {
                return Err(InputRejection::AlreadyQueued);
            }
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
            InputAction::Compact { id } => {
                let mut message = InputMessage::queued(InputDraft {
                    id,
                    text: "/compact".into(),
                    purpose: InputPurpose::Compact,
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
                    if edit.text.trim().is_empty()
                        && edit.attachments.is_empty()
                        && edit.config.is_none()
                    {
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
        let mut retained = self.state.lock().map_err(|_| {
            crate::error::HarnessError::Rejected("input queue lock poisoned".to_owned())
        })?;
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
    }

    /// Discard queued user input while retiring active send receipts for Stop.
    pub(crate) fn suspend_and_discard_stop_inputs(
        &self,
        operation_id: &str,
        unproven: Option<&str>,
        interrupted: Option<&forge_provider_api::SubmissionId>,
    ) -> Result<InputUpdate> {
        self.commit_stop(operation_id, unproven, interrupted, true)
    }

    /// Discard queued follow-ups and steers without interrupting a provider.
    pub(crate) fn discard_idle_stop_inputs(
        &self,
        operation_id: &str,
    ) -> Result<Option<InputUpdate>> {
        let mut state = self.state.lock().map_err(|_| {
            crate::error::HarnessError::Rejected("input queue lock poisoned".to_owned())
        })?;
        let mut update = InputUpdate {
            operation_id: Some(operation_id.to_owned()),
            ..Default::default()
        };
        let mut mutation = QueueMutation::new(&mut state.snapshot);
        Self::discard_queued_stop_inputs(&mut mutation, &mut update, false);
        if update.removed.is_empty() {
            return Ok(None);
        }
        mutation.set_control(Some(operation_id.to_owned()));
        mutation.advance(&mut update);
        self.commit(mutation, None, std::iter::empty())?;
        drop(state);
        self.changed.notify_one();
        Ok(Some(update))
    }

    fn discard_queued_stop_inputs(
        mutation: &mut QueueMutation<'_>,
        update: &mut InputUpdate,
        had_active_work: bool,
    ) {
        for index in (0..mutation.messages().len()).rev() {
            let message = &mutation.messages()[index];
            if message.purpose.is_composer_input()
                && message.delivery() == InputDelivery::Queued
                && (had_active_work || !message.is_direct_prompt())
            {
                update.removed.push(mutation.remove(index).id.clone());
            }
        }
    }

    /// Move unsent steers into the exchange, or discard them and report a failed transfer.
    pub(crate) fn transfer_restart_steering(
        &self,
        operation_id: &str,
        exchange: &mut crate::session::Exchange,
        input_ids: &[crate::session::command::InputId],
    ) -> Result<InputUpdate> {
        let mut retained = self.state.lock().map_err(|_| {
            crate::error::HarnessError::Rejected("input queue lock poisoned".to_owned())
        })?;
        ensure!(
            !retained.snapshot.suspended && exchange.is_waiting(),
            "steering transfer no longer eligible"
        );
        let mut journal = self
            .journal
            .as_ref()
            .map(|journal| {
                journal.lock().map_err(|_| {
                    crate::error::HarnessError::Rejected("input journal lock poisoned".to_owned())
                })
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
        snapshot.control_operation_id = Some(operation_id.to_owned());
        snapshot.control_revision = next_control_revision;
        snapshot.revision = next_revision;
        let removed = selected
            .into_iter()
            .rev()
            .map(|index| (index, snapshot.messages.remove(index)))
            .collect::<Vec<_>>();
        let result: Result<()> = exchange.commit_unsent_steering(rows, |staged| {
            if let Some(journal) = journal.as_mut() {
                journal.save_steering_transfer(
                    staged,
                    SteeringTransfer {
                        removed: &removed,
                        source_start,
                    },
                )?;
            }
            Ok(())
        });
        if let Err(error) = result {
            update.error = Some(format!("Could not save steering transfer: {error:#}"));
        }
        update.revision = snapshot.revision;
        update.suspended = snapshot.suspended;
        update.control_revision = snapshot.control_revision;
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
        let mut state = self.state.lock().map_err(|_| {
            crate::error::HarnessError::Rejected("input queue lock poisoned".to_owned())
        })?;
        let mut mutation = QueueMutation::new(&mut state.snapshot);
        let mut update = InputUpdate::default();
        let mut restored = Vec::new();
        let reason = format!("The steer was not sent: {cause}");
        for message in unsent {
            if let Some(submission) = message.submission_id() {
                let store = self
                    .submissions
                    .as_ref()
                    .context("missing steering journal")?;
                if store.submission(submission)?.retire_prepared_for_queue()?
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
            let draft = message
                .recoverable_copy(format!("steering-retry:{}", uuid::Uuid::new_v4()), &reason);
            restored.push((message.id.as_str(), draft.id.clone()));
            mutation.insert(mutation.messages().len(), draft);
        }
        if restored.is_empty() {
            return Ok(());
        }
        mutation.advance(&mut update);
        if let Some(journal) = &self.journal {
            journal
                .lock()
                .map_err(|_| {
                    crate::error::HarnessError::Rejected("input journal lock poisoned".to_owned())
                })?
                .retire_unsent_steering(restored.iter().map(|(id, _)| *id))?;
        }
        mutation.commit();
        state
            .submitted
            .extend(restored.into_iter().map(|(_, id)| id));
        drop(state);
        self.changed.notify_one();
        Ok(())
    }

    /// Retire prior sends and pause the queue in one commit.
    fn commit_stop(
        &self,
        operation_id: &str,
        unproven: Option<&str>,
        _interrupted: Option<&forge_provider_api::SubmissionId>,
        discard_queued: bool,
    ) -> Result<InputUpdate> {
        let mut retained = self.state.lock().map_err(|_| {
            crate::error::HarnessError::Rejected("input queue lock poisoned".to_owned())
        })?;
        let mut mutation = QueueMutation::new(&mut retained.snapshot);
        let mut update = InputUpdate::default();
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
                ) || !matches!(message.delivery(), InputDelivery::Delivering)
                {
                    continue;
                }
                let Some(id) = message.submission_id() else {
                    continue;
                };
                let record = submissions.submission(id)?.retire_for_stop()?;
                if !matches!(
                    record.delivery,
                    crate::session::provider::submission::SendAttemptState::Accepted { .. }
                ) {
                    stopped.push(index);
                }
            }
            for index in stopped.into_iter().rev() {
                update.removed.push(mutation.remove(index).id.clone());
            }
            update.removed.reverse();
        }
        if discard_queued {
            Self::discard_queued_stop_inputs(&mut mutation, &mut update, true);
        }
        if let Some(submissions) = &self.submissions {
            let mut delivered = Vec::new();
            for index in 0..mutation.messages().len() {
                let message = &mutation.messages()[index];
                if !message.purpose.is_composer_input() {
                    continue;
                }
                let unproven = unproven == Some(message.id.as_str());
                // Only a send in flight has a receipt for the Stop to retire.
                let submission = match message.delivery() {
                    InputDelivery::Delivering => message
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
                let disposition = StopDisposition::of(message.delivery(), record.as_ref());
                let message = match disposition {
                    StopDisposition::QueuedUnsent if discard_queued => {
                        delivered.push(index);
                        continue;
                    }
                    StopDisposition::QueuedUnsent => {
                        let message = mutation.delivery_mut(index);
                        message.intent = InputIntent::Queue;
                        message.queue();
                        message
                    }
                    StopDisposition::KeptInExchange => {
                        delivered.push(index);
                        continue;
                    }
                    StopDisposition::Held
                        if discard_queued && message.route() == Some(InputRoute::Steering) =>
                    {
                        delivered.push(index);
                        continue;
                    }
                    StopDisposition::Held | StopDisposition::AwaitsRetry => continue,
                };
                message.revision = message
                    .revision
                    .checked_add(1)
                    .context("input message revision exhausted")?;
            }
            for index in delivered.into_iter().rev() {
                update.removed.push(mutation.remove(index).id.clone());
            }
        }
        mutation.set_suspended(true);
        mutation.set_control(Some(operation_id.to_owned()));
        mutation.advance(&mut update);
        self.commit(mutation, None, std::iter::empty())?;
        update.snapshot = Some(retained.snapshot.clone());
        drop(retained);
        self.changed.notify_one();
        Ok(update)
    }

    /// Retract the newest user prompt that no owner has claimed yet.
    ///
    /// A cancel can run before the owner claims a just-submitted prompt. That cancel
    /// finds no foreground work to stop, so without retraction the prompt would start
    /// right after the user interrupted it. Retracting it returns the draft to the composer
    /// as a cancel of started work does, through the unsent copy [`Self::retract`] describes.
    /// The caller discards queued follow-ups when it commits Stop.
    ///
    /// A paused queue starts nothing, so it has no such prompt. An automatic prompt waiting
    /// there is one an earlier Stop held, such as a steer that Stop found unclaimed, and it
    /// already shows as a queue entry. A cancel with nothing running leaves it in place.
    pub(crate) fn retract_unclaimed_submission(
        &self,
        operation_id: &str,
    ) -> Result<Option<InputUpdate>> {
        let mut retained = self.state.lock().map_err(|_| {
            crate::error::HarnessError::Rejected("input queue lock poisoned".to_owned())
        })?;
        let Some(index) = Self::unclaimed_submission(&retained.snapshot) else {
            return Ok(None);
        };
        let update = self.retract_at(&mut retained, index, Some(operation_id), true)?;
        drop(retained);
        self.changed.notify_one();
        Ok(Some(update))
    }

    fn unclaimed_submission(snapshot: &InputSnapshot) -> Option<usize> {
        if snapshot.suspended {
            return None;
        }
        snapshot.messages.iter().rposition(|message| {
            matches!(message.purpose, InputPurpose::User)
                && message.intent == InputIntent::Auto
                && message.delivery() == InputDelivery::Queued
                && message.reservation().is_none()
                && message.submission_id().is_none()
        })
    }

    /// Retire a retracted input while its original authority still matches.
    ///
    /// Keep an unsent user prompt in this editor's queue until its composer adopts the draft.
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
        let mut retained = self.state.lock().map_err(|_| {
            crate::error::HarnessError::Rejected("input queue lock poisoned".to_owned())
        })?;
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
            InputPurpose::User | InputPurpose::Compact => {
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
            | InputPurpose::ChildResults { .. }
            | InputPurpose::Clarification { .. }
            | InputPurpose::Question { .. }
            | InputPurpose::ExplicitQuestionContinuation { .. }
            | InputPurpose::QuestionContinuation { .. }
            | InputPurpose::TaskEntry { .. }
            | InputPurpose::TaskNotice { .. }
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
        let mut retained = self.state.lock().map_err(|_| {
            crate::error::HarnessError::Rejected("input queue lock poisoned".to_owned())
        })?;
        let snapshot = &retained.snapshot;
        if retained.retired || self.is_provisional() {
            return Ok(None);
        }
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
            snapshot.messages[..index].iter().any(|previous| {
                let input_precedes_task = matches!(
                    previous.purpose,
                    InputPurpose::TaskEntry { .. } | InputPurpose::TaskContinuation { .. }
                ) && (message.is_direct_prompt()
                    || previous.error().is_some() && message.purpose.is_composer_input()
                    || matches!(
                        message.purpose,
                        InputPurpose::Question { .. }
                            | InputPurpose::Clarification { .. }
                            | InputPurpose::QuestionContinuation { .. }
                            | InputPurpose::ExplicitQuestionContinuation { .. }
                    ));
                let user_precedes_result =
                    matches!(previous.purpose, InputPurpose::CheckResult { .. })
                        && (message.purpose.is_composer_input()
                            || matches!(
                                message.purpose,
                                InputPurpose::Question { .. } | InputPurpose::Clarification { .. }
                            ));
                let previous_is_paused =
                    snapshot.suspended && !previous.purpose.runs_while_queue_paused();
                let task_precedes_follow_up = matches!(
                    message.purpose,
                    InputPurpose::TaskEntry { .. } | InputPurpose::TaskContinuation { .. }
                ) && previous.purpose.is_composer_input()
                    && (previous.intent == InputIntent::Queue
                        || previous.error().is_some()
                        || previous.reservation().is_some());
                !(input_precedes_task
                    || user_precedes_result
                    || previous_is_paused
                    || task_precedes_follow_up
                    || previous.is_stop_return()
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
        update.upsert.push(claimed.clone());
        Ok(Some(InputClaim {
            update: Some(update),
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
        self.delivery_matching(id, None, delivery, submission_id, error, None)?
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
        self.delivery_matching(id, Some(guard), delivery, submission_id, error, None)
    }

    /// Restore an unsent steer as an independent follow-up under its existing input identity.
    pub(crate) fn follow_up_if_current(
        &self,
        id: &str,
        guard: InputDeliveryGuard<'_>,
    ) -> Result<Option<InputUpdate>> {
        self.delivery_matching(
            id,
            Some(guard),
            Some(InputDelivery::Queued),
            None,
            None,
            Some(InputIntent::Queue),
        )
    }

    /// Check authority and commit the queue mutation within the same journal lock.
    fn delivery_matching(
        &self,
        id: &str,
        guard: Option<InputDeliveryGuard<'_>>,
        delivery: Option<InputDelivery>,
        submission_id: Option<String>,
        error: Option<String>,
        intent: Option<InputIntent>,
    ) -> Result<Option<InputUpdate>> {
        let mut retained = self.state.lock().map_err(|_| {
            crate::error::HarnessError::Rejected("input queue lock poisoned".to_owned())
        })?;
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
            if let Some(intent) = intent {
                message.intent = intent;
            }
            message.set_delivery(delivery, submission_id, error)?;
            message.revision += 1;
            update.upsert.push(message.clone());
            // A failed user prompt stays first and blocks every later follow-up until it is
            // retried, so the queue is paused and says so, as restart recovery leaves it. A newer
            // automatic prompt enters ahead of it and resumes the queue, as after an interrupt.
            if delivery == InputDelivery::Failed && message.purpose.is_composer_input() {
                mutation.set_suspended(true);
            }
        } else {
            mutation.remove_with_submission(index, submission_id);
            update.removed.push(id.into());
        }
        mutation.advance(&mut update);
        self.commit(mutation, None, None)?;
        drop(retained);
        self.changed.notify_one();
        Ok(Some(update))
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

#[derive(Default)]
struct InputState {
    snapshot: InputSnapshot,
    submitted: std::collections::HashSet<String>,
    operation: HashMap<String, (String, InputUpdate)>,
    provisional_stops: HashMap<String, (crate::session::command::CancelExchangeRequest, bool)>,
    retired: bool,
}

#[cfg(test)]
mod tests;

#[cfg(test)]
pub(crate) use tests::has_admitted_input;
