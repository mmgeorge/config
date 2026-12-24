//! Track each submitted input until the queue and provider have settled it.

use std::{
    collections::{HashMap, hash_map::Entry},
    sync::Arc,
};

use forge_provider_api::SubmissionId;
use futures_util::StreamExt;

use crate::session::{command::InputRevision, services::SessionServices};
use crate::session::provider::submission::{SubmissionStatus, Submission, SubmissionRetirement};
use super::{
    InputStatus, InputMatch, InputMessage, InputKind, InputKindExt as _,
    InputRoute, InputUpdate,
};

/// Describe how a live provider send finished.
#[derive(Clone)]
pub(crate) enum InputSendResult {
    /// Execution returned without an error; acceptance still requires receipt evidence.
    Completed,
    /// Execution was intentionally cancelled; send evidence still determines consumption.
    Cancelled,
    /// Execution failed with a concrete diagnostic.
    Failed(String),
    /// Prompt admission refused the input before any provider work, for this reason. The
    /// prepared receipt was never sent, so the entry stays failed with the reason and its task
    /// keeps running.
    Refused(String),
}

/// Explain why a prepared input no longer needs its selected dispatch.
#[derive(Clone, Copy)]
pub(crate) enum InputAbandonment {
    /// Intentional cancellation stopped this selected input before dispatch.
    Cancelled,
    /// The question/task revision no longer owns the input.
    Superseded,
    /// A native turn ended before dispatching the user steer.
    FollowUp,
    /// Host admission retracted the input before native dispatch, or the provider confirmed
    /// retraction of its output-free native history.
    Retracted,
    /// Return the input to its queue after a proven non-dispatch.
    ReturnToQueue,
}

impl InputAbandonment {
    fn returns_to_queue(self) -> bool {
        match self {
            Self::FollowUp | Self::ReturnToQueue => true,
            Self::Cancelled | Self::Superseded | Self::Retracted => false,
        }
    }
}

pub(in crate::session) enum InputOutcome {
    Acceptance,
    Settled {
        result: InputSendResult,
        unsent_steer: bool,
    },
    Abandoned(InputAbandonment),
}

/// Track late provider acceptance even after the sending task exits.
#[derive(Default)]
pub(in crate::session) struct InputSubmissions {
    pending: HashMap<SubmissionId, TrackedSubmission>,
}

/// Notify the session of new receipt evidence after the original send returns.
pub(in crate::session) enum SubmissionUpdate {
    /// The receipt watch changed; read its durable journal before applying it.
    Evidence(SubmissionId),
    /// The receipt watch ended without proving any new send state.
    Unavailable(SubmissionId),
}

impl InputSubmissions {
    /// Find the submission for the claimed input revision.
    pub(super) fn registered_input(&self, input: &InputRevision) -> Option<SubmissionId> {
        self.pending
            .iter()
            .find(|(_, tracked)| {
                tracked.input.id == input.id && tracked.input.revision == input.revision
            })
            .map(|(id, _)| id.clone())
    }

    /// Revalidate the exact input and receipt before authorizing a new foreground invocation.
    pub(in crate::session) fn message_for_send(
        &self,
        input: &InputRevision,
        submission: &SubmissionId,
        services: &SessionServices,
    ) -> Result<crate::session::input::InputMessage, InputSubmissionError> {
        let tracked = self
            .pending
            .get(submission)
            .ok_or(InputSubmissionError::Unknown)?;
        if tracked.input.id != input.id || tracked.input.revision != input.revision {
            return Err(InputSubmissionError::StaleInput);
        }
        if !matches!(
            tracked
                .submission
                .record()
                .map_err(InputSubmissionError::Receipt)?
                .send_state,
            SubmissionStatus::Prepared
        ) {
            return Err(InputSubmissionError::NotPrepared);
        }
        let message = match &tracked.source {
            InputSource::Direct(message) | InputSource::Pending(message) => message.clone(),
            InputSource::Queue(_) => services
                .observer.input
                .sending_message(input.id.as_str(), InputMatch::Receipt(submission))
                .map_err(InputSubmissionError::Queue)?
                .ok_or(InputSubmissionError::StaleInput)?,
        };
        if !services.can_send(&message, tracked.source.is_direct())
            .map_err(InputSubmissionError::Queue)?
        {
            return Err(InputSubmissionError::StaleInput);
        }
        Ok(message)
    }

    /// Await independent receipt evidence even after the original input worker returns.
    pub(in crate::session) async fn next(&self) -> SubmissionUpdate {
        let mut waiting = futures_util::stream::FuturesUnordered::new();
        for (id, tracked) in &self.pending {
            if !tracked.watching {
                continue;
            }
            // A cancelled select or a ready sibling must not consume the owner's watch version.
            let awaiting_append = matches!(tracked.progress, SubmissionProgress::AwaitingInputAppend);
            let mut watch = if awaiting_append {
                tracked.submission.input_appended()
            } else {
                tracked.acceptance.clone()
            };
            waiting.push(async move {
                let evidence = if awaiting_append {
                    watch.wait_for(|recorded| *recorded).await.map(drop)
                } else {
                    watch.changed().await
                };
                match evidence {
                    Ok(()) => SubmissionUpdate::Evidence(id.clone()),
                    Err(_) => SubmissionUpdate::Unavailable(id.clone()),
                }
            });
        }
        match waiting.next().await {
            Some(wake) => wake,
            None => std::future::pending().await,
        }
    }

    /// Retain failed evidence without repeatedly polling a closed or uncommittable observation.
    pub(in crate::session) fn suspend_watch(&mut self, id: &SubmissionId) {
        if let Some(tracked) = self.pending.get_mut(id) {
            tracked.watching = false;
        }
    }
    /// Keep a submission until both the provider and the input queue agree on its status.
    pub(in crate::session) fn apply(
        &mut self,
        id: &SubmissionId,
        outcome: InputOutcome,
        services: &SessionServices,
    ) -> Result<Option<InputUpdate>, InputSubmissionError> {
        let tracked = self.pending.get_mut(id).ok_or(InputSubmissionError::Unknown)?;
        tracked.record_acceptance(services)?;
        let update = match outcome {
            InputOutcome::Acceptance => tracked.accept(services),
            outcome if tracked.source.is_direct() => tracked.finish_direct(outcome, services),
            _ if tracked.retired_by_stop()? => {
                self.pending.remove(id);
                return Ok(None);
            }
            InputOutcome::Settled { result, unsent_steer } => {
                tracked.finish(result, unsent_steer, services).map(Some)
            }
            InputOutcome::Abandoned(reason) => {
                // Propagate a failed queue change so cleanup can retry it.
                let update = tracked.abandon(reason, services)?;
                Ok(Some(update))
            }
        };
        match update {
            // Stop may already have restored or removed this input.
            Err(InputSubmissionError::StaleInput) => {
                self.pending.remove(id);
                Ok(None)
            }
            Ok(update) => {
                if matches!(tracked.progress, SubmissionProgress::Finished) {
                    self.pending.remove(id);
                }
                Ok(update)
            }
            Err(error) => Err(error),
        }
    }

    /// Apply receipt evidence before terminal foreground reducers can inspect task progress.
    pub(in crate::session) fn record_acceptance(
        &mut self,
        services: &SessionServices,
    ) -> Result<(), InputSubmissionError> {
        for tracked in self.pending.values_mut() {
            tracked.record_acceptance(services)?;
        }
        Ok(())
    }

    /// Register only a receipt for this session and the exact claimed input content.
    pub(super) fn register(
        &mut self,
        input: InputRevision,
        submission: Arc<Submission>,
        direct: Option<(InputMessage, InputRoute)>,
        services: &SessionServices,
    ) -> Result<Option<InputUpdate>, InputSubmissionError> {
        let record = submission.record().map_err(InputSubmissionError::Receipt)?;
        if record.request.scope.session_id.as_str() != services.observer.session_id()
            || record.input_message_id.as_deref() != Some(input.id.as_str())
        {
            return Err(InputSubmissionError::IdentityMismatch);
        }
        let Entry::Vacant(entry) = self.pending.entry(submission.receipt_id().clone()) else {
            return Err(InputSubmissionError::AlreadyRegistered);
        };
        let (source, route) = if let Some((message, route)) = direct {
            if message.id != input.id || message.revision != input.revision {
                return Err(InputSubmissionError::StaleInput);
            }
            (InputSource::Direct(message), route)
        } else {
            let message = services
                .observer.input
                .sending_message(input.id.as_str(), InputMatch::Claimed(input.revision))
                .map_err(InputSubmissionError::Queue)?
                .ok_or(InputSubmissionError::StaleInput)?;
            let route = message.route().ok_or(InputSubmissionError::StaleInput)?;
            (InputSource::Queue(message.kind), route)
        };
        let acceptance = submission.acceptance();
        let task_permit = match record.task_receipt.clone() {
            Some(permit) => Some(permit),
            None => task_permit_for_input(source.kind(), services)?,
        };
        if source.is_direct() && task_permit.is_none() && source.kind().task_receipt().is_some() {
            return Err(InputSubmissionError::StaleInput);
        }
        if let Some(permit) = &task_permit {
            submission
                .bind_task_receipt(permit.clone())
                .map_err(InputSubmissionError::Receipt)?;
        }
        let source = match source {
            InputSource::Direct(message) if services.observer.input.pending.contains(input.id.as_str()) => {
                InputSource::Pending(message)
            }
            source => source,
        };
        // Keep the receipt even when task activation or queue binding cannot commit.
        let tracked = entry.insert(TrackedSubmission {
            input,
            source,
            task_permit,
            route,
            submission,
            queue_bound: false,
            acceptance,
            watching: true,
            progress: SubmissionProgress::Running,
            accepted: false,
        });
        tracked.record_acceptance(services)?;
        if tracked.source.is_direct() {
            return Ok(None);
        }
        tracked
            .set_status(services, Some(InputStatus::Sending), None)
            .map(Some)
    }

    /// Report whether acceptance of this receipt also acknowledges task entry or continuation
    /// input, which changes task state that clients read from the session snapshot.
    pub(in crate::session) fn carries_task_input(&self, id: &SubmissionId) -> bool {
        self.pending
            .get(id)
            .is_some_and(|tracked| tracked.task_permit.is_some())
    }
}

/// Capture the task revision before the provider accepts its input.
fn task_permit_for_input(
    kind: &InputKind,
    services: &SessionServices,
) -> Result<Option<crate::session::tasks::TaskReceiptPermit>, InputSubmissionError> {
    let Some((_, revision, _)) = kind.task_receipt() else {
        return Ok(None);
    };
    Ok(services
        .tasks
        .current()
        .map_err(InputSubmissionError::Task)?
        .filter(|task| &task.revision == revision)
        .map(|task| task.permit().receipt()))
}

/// Distinguish the records a send can settle after provider acceptance.
enum InputSource {
    Queue(InputKind),
    Direct(InputMessage),
    Pending(InputMessage),
}

impl InputSource {
    fn kind(&self) -> &InputKind {
        match self {
            Self::Queue(kind) => kind,
            Self::Direct(message) | Self::Pending(message) => &message.kind,
        }
    }

    fn is_direct(&self) -> bool {
        matches!(self, Self::Direct(_) | Self::Pending(_))
    }
}

/// Retain the exact input selected before native dispatch.
struct TrackedSubmission {
    input: InputRevision,
    source: InputSource,
    task_permit: Option<crate::session::tasks::TaskReceiptPermit>,
    route: InputRoute,
    submission: Arc<Submission>,
    queue_bound: bool,
    acceptance: tokio::sync::watch::Receiver<bool>,
    // A closed watch or failed receipt commit must not repeatedly wake the session.
    watching: bool,
    progress: SubmissionProgress,
    accepted: bool,
}

/// Keep tracking an unconfirmed send after its worker exits.
enum SubmissionProgress {
    Running,
    AwaitingAcceptance,
    AwaitingInputAppend,
    Finished,
}

impl TrackedSubmission {
    fn accept(&mut self, services: &SessionServices) -> Result<Option<InputUpdate>, InputSubmissionError> {
        if !self.accepted {
            return Err(InputSubmissionError::AcceptanceUnconfirmed);
        }
        let running = matches!(self.progress, SubmissionProgress::Running);
        if self.source.is_direct() {
            self.acceptance.borrow_and_update();
            if !running {
                self.progress = SubmissionProgress::Finished;
            }
            return Ok(None);
        }
        let wait_for_append = !running && self.awaiting_input_append()?;
        let status = (running || wait_for_append).then_some(InputStatus::Accepted);
        let update = self.set_status(services, status, None)?;
        if !running {
            self.progress = if wait_for_append {
                SubmissionProgress::AwaitingInputAppend
            } else {
                SubmissionProgress::Finished
            };
        }
        self.acceptance.borrow_and_update();
        self.watching = true;
        Ok(Some(update))
    }

    fn finish_direct(
        &mut self,
        outcome: InputOutcome,
        services: &SessionServices,
    ) -> Result<Option<InputUpdate>, InputSubmissionError> {
        let requeue = match &outcome {
            InputOutcome::Abandoned(InputAbandonment::Cancelled) => matches!(
                self.source.kind(),
                InputKind::Question { .. } | InputKind::Clarification { .. }
            ),
            InputOutcome::Abandoned(reason) => reason.returns_to_queue(),
            _ => false,
        };
        let retirement = self.retire(requeue, services)?;
        if retirement == SubmissionRetirement::Sending
            || retirement == SubmissionRetirement::Cancelled
                && matches!(outcome, InputOutcome::Settled {
                    result: InputSendResult::Failed(_) | InputSendResult::Refused(_),
                    ..
                })
        {
            fail_direct_source(services, self.source.kind(), self.input.id.as_str())?;
        }
        self.wait_for_acceptance(retirement)?;
        Ok(None)
    }

    fn finish(
        &mut self,
        result: InputSendResult,
        unsent_steer: bool,
        services: &SessionServices,
    ) -> Result<InputUpdate, InputSubmissionError> {
        let result = if let InputSendResult::Failed(reason) = result {
            let submission = &self.submission;
            submission
                .failed(reason.clone())
                .map_err(InputSubmissionError::Receipt)?;
            let reason = submission
                .record()
                .map_err(InputSubmissionError::Receipt)?
                .error.clone()
                .unwrap_or(reason);
            InputSendResult::Failed(reason)
        } else {
            result
        };
        let retirement = self.retire(false, services)?;
        let update = match retirement {
            SubmissionRetirement::Accepted if self.awaiting_input_append()? => {
                return self.wait_for_append(services);
            }
            SubmissionRetirement::Accepted => {
                let error = matches!(result, InputSendResult::Failed(_) | InputSendResult::Refused(_))
                    .then(|| "Input execution failed after message acceptance".into());
                self.set_status(services, None, error)?
            }
            SubmissionRetirement::Cancelled if matches!(result, InputSendResult::Cancelled) => {
                self.restore_input(services)?
            }
            SubmissionRetirement::Cancelled if unsent_steer => {
                self.set_status(services, Some(InputStatus::Queued), None)?
            }
            SubmissionRetirement::Cancelled | SubmissionRetirement::Sending => {
                if !matches!(result, InputSendResult::Refused(_)) {
                    self.pause_task(services)?;
                }
                let error = match result {
                    InputSendResult::Failed(reason) | InputSendResult::Refused(reason) => reason,
                    _ => "Provider did not confirm message acceptance".into(),
                };
                self.set_status(services, Some(InputStatus::Failed), Some(error))?
            }
        };
        self.wait_for_acceptance(retirement)?;
        Ok(update)
    }

    fn abandon(
        &mut self,
        reason: InputAbandonment,
        services: &SessionServices,
    ) -> Result<InputUpdate, InputSubmissionError> {
        let requeue = reason.returns_to_queue();
        let retirement = self.retire(requeue, services)?;
        let status = match retirement {
            SubmissionRetirement::Accepted => None,
            SubmissionRetirement::Sending => Some(InputStatus::Failed),
            SubmissionRetirement::Cancelled => requeue.then_some(InputStatus::Queued),
        };
        // A confirmed undo restores the user's text even if the provider accepted it earlier.
        let retracted = match reason {
            InputAbandonment::Cancelled => retirement == SubmissionRetirement::Cancelled,
            InputAbandonment::Retracted => matches!(
                retirement,
                SubmissionRetirement::Cancelled | SubmissionRetirement::Accepted
            ),
            InputAbandonment::FollowUp
            | InputAbandonment::ReturnToQueue
            | InputAbandonment::Superseded => false,
        };
        if retirement == SubmissionRetirement::Accepted
            && !retracted
            && self.awaiting_input_append()?
        {
            return self.wait_for_append(services);
        }
        let update = if retracted {
            self.restore_input(services)?
        } else if matches!(reason, InputAbandonment::FollowUp)
            && retirement == SubmissionRetirement::Cancelled
        {
            services
                .observer.input
                .follow_up_if_current(self.input.id.as_str(), self.guard())
                .map_err(InputSubmissionError::Queue)?
                .ok_or(InputSubmissionError::StaleInput)?
        } else {
            self.set_status(
                services,
                status,
                (retirement == SubmissionRetirement::Sending)
                    .then(|| "Provider send ended before acceptance.".into()),
            )?
        };
        self.wait_for_acceptance(retirement)?;
        Ok(update)
    }

    fn retire(
        &mut self,
        requeue: bool,
        services: &SessionServices,
    ) -> Result<SubmissionRetirement, InputSubmissionError> {
        let retirement = if requeue {
            self.submission.retire_prepared_for_queue()
        } else {
            self.submission.retire_prepared()
        }
        .map_err(|error| InputSubmissionError::Receipt(error.into()))?;
        if retirement == SubmissionRetirement::Accepted || self.source.is_direct() {
            self.record_acceptance(services)?;
        }
        Ok(retirement)
    }

    fn wait_for_append(&mut self, services: &SessionServices) -> Result<InputUpdate, InputSubmissionError> {
        let update = self.set_status(services, Some(InputStatus::Accepted), None)?;
        self.progress = SubmissionProgress::AwaitingInputAppend;
        Ok(update)
    }

    fn wait_for_acceptance(
        &mut self,
        retirement: SubmissionRetirement,
    ) -> Result<(), InputSubmissionError> {
        self.progress = if retirement == SubmissionRetirement::Sending && self.can_acknowledge()? {
            SubmissionProgress::AwaitingAcceptance
        } else {
            SubmissionProgress::Finished
        };
        Ok(())
    }

    /// Keep an unresolved handoff observable until its original attempt is accepted or retired.
    fn can_acknowledge(&self) -> Result<bool, InputSubmissionError> {
        let record = self
            .submission
            .record()
            .map_err(InputSubmissionError::Receipt)?;
        Ok(!record.retired_for_stop()
            && matches!(
                record.send_state,
                SubmissionStatus::Sending { .. } | SubmissionStatus::Accepted { .. }
            ))
    }

    /// A transport worker can finish after Stop has retired its queue authority.
    fn retired_by_stop(&self) -> Result<bool, InputSubmissionError> {
        match self.source.kind() {
            // A Stop removes a task input it retired, so no queue entry is left to settle.
            InputKind::User
            | InputKind::TaskEntry { .. }
            | InputKind::TaskContinuation { .. } => Ok(self
                .submission
                .record()
                .map_err(InputSubmissionError::Receipt)?
                .retired_for_stop()),
            _ => Ok(false),
        }
    }

    /// Keep the queue copy until the exchange owns the accepted user's text.
    fn awaiting_input_append(&self) -> Result<bool, InputSubmissionError> {
        if self.route != InputRoute::Steering || !matches!(self.source.kind(), InputKind::User) {
            return Ok(false);
        }
        let record = self
            .submission
            .record()
            .map_err(InputSubmissionError::Receipt)?;
        Ok(record.current_steering_attempt().is_some()
            && !*self.submission.input_appended().borrow())
    }

    /// Atomically reject a stale worker before it can overwrite a newer input attempt.
    fn set_status(
        &mut self,
        services: &SessionServices,
        status: Option<InputStatus>,
        error: Option<String>,
    ) -> Result<InputUpdate, InputSubmissionError> {
        let update = services
            .observer.input
            .set_status_if_current(
                self.input.id.as_str(),
                self.guard(),
                status,
                Some(self.submission.id().into()),
                error,
            )
            .map_err(InputSubmissionError::Queue)?
            .ok_or(InputSubmissionError::StaleInput)?;
        self.queue_bound = true;
        Ok(update)
    }

    /// Keep an unsent user prompt in the queue for retry.
    fn restore_input(
        &mut self,
        services: &SessionServices,
    ) -> Result<InputUpdate, InputSubmissionError> {
        let update = services
            .observer.input
            .restore_unsent(self.input.id.as_str(), self.guard(), None)
            .map_err(InputSubmissionError::Queue)?
            .ok_or(InputSubmissionError::StaleInput)?;
        self.queue_bound = true;
        Ok(update)
    }

    /// Match the queue revision until the first update links this submission to the message.
    fn guard(&self) -> InputMatch<'_> {
        if self.queue_bound {
            InputMatch::Receipt(self.submission.receipt_id())
        } else {
            InputMatch::Claimed(self.input.revision)
        }
    }

    /// Commit task activation before exposing native acceptance to host reducers.
    fn record_acceptance(
        &mut self,
        services: &SessionServices,
    ) -> Result<(), InputSubmissionError> {
        if self.accepted
            || !matches!(
                self.submission
                    .record()
                    .map_err(InputSubmissionError::Receipt)?
                    .send_state,
                SubmissionStatus::Accepted { .. }
            )
        {
            return Ok(());
        }
        if matches!(self.source, InputSource::Pending(_)) && self.route == InputRoute::Steering {
            let id = self.input.id.as_str();
            services.history
                .exclusive(|_| services.observer.input.pending.remove_with_view(id))
                .map_err(|error| InputSubmissionError::Queue(error.into()))?;
        }
        if let InputSource::Direct(message) = &self.source {
            match &message.kind {
                InputKind::QuestionContinuation { exchange_id } => services
                    .observer.questions
                    .chat_continuation_admitted(exchange_id)
                    .map_err(InputSubmissionError::Queue)?,
                InputKind::ExplicitQuestionContinuation { .. } => services
                    .observer.questions
                    .commands
                    .retire_question_continuation(Some(self.input.id.as_str())),
                _ => {}
            }
        }
        let acknowledgement = self.source.kind().task_receipt();
        if let Some((kind, revision, id)) = acknowledgement {
            let now = now_ms()?;
            // The acknowledgement commits through the history writer, after every write queued
            // before it.
            services
                .history
                .exclusive(|store| {
                    services.tasks.acknowledge_input(
                        store,
                        kind,
                        revision,
                        id,
                        self.task_permit.as_ref(),
                        now,
                    )
                })
                .map_err(crate::HarnessError::from)
                .and_then(|acknowledged| acknowledged)
                .map_err(InputSubmissionError::Task)?;
        }
        self.accepted = true;
        Ok(())
    }

    /// Pause only the task that owns this entry or continuation.
    fn pause_task(&self, services: &SessionServices) -> Result<(), InputSubmissionError> {
        Self::pause_task_input(services, self.source.kind())
    }

    fn pause_task_input(
        services: &SessionServices,
        kind: &InputKind,
    ) -> Result<(), InputSubmissionError> {
        let Some((_, revision, _)) = kind.task_receipt() else {
            return Ok(());
        };
        services
            .history
            .exclusive(|store| match services.tasks.pause(store, revision, now_ms()?) {
                Ok(_) => Ok(()),
                Err(error) if matches!(error.kind(), crate::error::HarnessError::StaleTaskError(_)) => {
                    Ok(())
                }
                Err(error) => Err(InputSubmissionError::Task(error)),
            })
            .map_err(|error| InputSubmissionError::Task(error.into()))?
    }
}

/// Prevent an automatic retry after a failed send, even before receipt creation.
pub(super) fn fail_direct_source(
    services: &SessionServices,
    kind: &InputKind,
    id: &str,
) -> Result<(), InputSubmissionError> {
    match kind {
        InputKind::QuestionContinuation { exchange_id } => services
            .observer.questions
            .chat_continuation_admitted(exchange_id)
            .map_err(InputSubmissionError::Queue),
        InputKind::ExplicitQuestionContinuation { .. } => {
            services.observer.questions.commands.retire_question_continuation(Some(id));
            Ok(())
        }
        _ => TrackedSubmission::pause_task_input(services, kind),
    }
}

/// Distinguish invalid receipt authority, unavailable observation, and failed durable host commits.
#[derive(Debug, thiserror::Error)]
pub(crate) enum InputSubmissionError {
    /// The provider already processed this input or a stop cancelled it.
    #[error("input is no longer available to send")]
    NotPrepared,
    /// This owner has no registered dispatch for the given receipt.
    #[error("input submission is not registered with this session")]
    Unknown,
    /// A producer tried to replace an already-bound receipt.
    #[error("input receipt is already registered")]
    AlreadyRegistered,
    /// Native receipt authority does not match this session and input.
    #[error("input receipt identity does not match the selected session input")]
    IdentityMismatch,
    /// Input changed before preparation could bind its receipt.
    #[error("input changed before receipt registration")]
    StaleInput,
    /// Notification alone does not certify acceptance.
    #[error("input acceptance is not confirmed by its durable receipt")]
    AcceptanceUnconfirmed,
    /// The existing receipt journal could not supply durable evidence.
    #[error("input receipt evidence is unavailable")]
    Receipt(#[source] crate::error::HarnessError),
    /// A queue commit failed; the owner retains the registered receipt for reconciliation.
    #[error("could not save the input status")]
    Queue(#[source] crate::error::HarnessError),
    /// A revision-scoped task acknowledgment or failure settlement did not commit.
    #[error("input task state could not be committed")]
    Task(#[source] crate::error::HarnessError),
    /// The host clock cannot produce the persisted event timestamp.
    #[error("input receipt timestamp is unavailable")]
    Clock,
}

impl From<InputSubmissionError> for crate::error::HarnessError {
    fn from(error: InputSubmissionError) -> Self {
        Self::External(Box::new(error))
    }
}

impl InputSubmissionError {
    /// Block new provider work when durable receipt or host state cannot be established.
    pub(in crate::session) fn blocks_provider_work(&self) -> bool {
        match self {
            Self::Receipt(_) | Self::Queue(_) | Self::Task(_) | Self::Clock => true,
            Self::Unknown
            | Self::AlreadyRegistered
            | Self::IdentityMismatch
            | Self::StaleInput
            | Self::AcceptanceUnconfirmed
            | Self::NotPrepared => false,
        }
    }
}

/// Create the checked host timestamp used by existing task journal reducers.
fn now_ms() -> Result<i64, InputSubmissionError> {
    let elapsed = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map_err(|_| InputSubmissionError::Clock)?;
    i64::try_from(elapsed.as_millis()).map_err(|_| InputSubmissionError::Clock)
}
