//! Send queued input as a prompt or steering, and record how the provider received it.

mod payload;
mod prepare;
mod progress;
mod queued_input;
mod settlement;
mod steering;

pub(in crate::session) use progress::{
    InputCleanup, InputPermissions, InputSendEvent, InputSendProgress,
};
pub(in crate::session) use steering::SteeringRoute;

use std::sync::Arc;

use crate::session::EditorUpdate;
use tokio::sync::{OwnedSemaphorePermit, oneshot};

use crate::session::{
    command::{InputRevision, SessionConfigurationPatch, normalize_model},
    failure::OperationError,
    provider::ProviderReadGuard,
    services::SessionServices,
    turn_stop::{SessionLocks, StopEvent, StopProgress, StoppedWork, TurnStatus, TurnStop},
};
use prepare::{PreparedInput, prepare_input};
use progress::{PromptStart, SteeringResult, TurnResult};
use queued_input::QueuedInput;
use steering::SteeringSend;

use super::submissions::{
    InputAbandonment, InputOutcome, InputSendResult, InputSubmissionError, InputSubmissions,
};
use super::{InputKind, InputKindExt as _, InputMatch, InputMessage, InputStatus, InputUpdate};
use crate::session::{
    ExchangeResult, InputRequest, Session,
    provider::submission::{Submission, SubmissionStatus},
    provider_slot::ProviderPermit,
    updates::{self, SessionUpdateStream},
};

enum InputDestination {
    Prompt {
        check_scope_id: Option<crate::session::provider::ExchangeId>,
    },
    Steering {
        target: SteeringRoute,
        order: Option<OwnedSemaphorePermit>,
    },
}

/// Track a claimed input until the session records the provider response.
pub(in crate::session) struct InputSend {
    pub(in crate::session) queued: Arc<QueuedInput>,
    /// Applies settings and stops the previous turn. It keeps their locks until the send starts.
    preparation: Option<TurnStop<PreparedInput>>,
    stage: SendStage,
    event_pending: bool,
    provider_permit: Option<ProviderPermit>,
    terminal_events: Vec<EditorUpdate>,
    destination: InputDestination,
}

impl InputSend {
    /// Claim the right to start a turn with the selected message.
    pub(in crate::session) fn start(
        message: InputMessage,
        provider_permit: ProviderPermit,
        command_permit: OwnedSemaphorePermit,
        check_scope_id: Option<crate::session::provider::ExchangeId>,
        services: &SessionServices,
    ) -> Self {
        Self::start_with_destination(
            message,
            Some(provider_permit),
            command_permit,
            services,
            InputDestination::Prompt { check_scope_id },
        )
    }

    /// Send the selected message to an already-running turn.
    pub(in crate::session) fn start_steering(
        message: InputMessage,
        command_permit: OwnedSemaphorePermit,
        order: OwnedSemaphorePermit,
        target: SteeringRoute,
        services: &SessionServices,
    ) -> Self {
        Self::start_with_destination(
            message,
            None,
            command_permit,
            services,
            InputDestination::Steering {
                target,
                order: Some(order),
            },
        )
    }

    /// Validate queued settings, then prepare the input in the background.
    fn start_with_destination(
        message: InputMessage,
        provider_permit: Option<ProviderPermit>,
        command_permit: OwnedSemaphorePermit,
        services: &SessionServices,
        destination: InputDestination,
    ) -> Self {
        let pending = if message.kind != InputKind::Compact && message.route().is_none() {
            services.view.input.pending.get(message.id.as_str())
        } else {
            None
        };
        let settings = settings_patch(&message);
        let queued = Arc::new(QueuedInput {
            input: InputRevision::from(&message),
            message,
            pending,
            steering: matches!(destination, InputDestination::Steering { .. }),
        });
        let (preparation, stage) = match settings {
            Ok(settings) => {
                let input = queued.clone();
                let locks = SessionLocks::new(services);
                let job = TurnStop::prepare_input(queued.input.clone(), |steps| {
                    prepare_input(steps, locks, input, settings, command_permit)
                });
                (Some(job), SendStage::Preparing)
            }
            Err(error) => (None, SendStage::Rejected(Some(error))),
        };
        Self {
            queued,
            preparation,
            stage,
            event_pending: false,
            provider_permit,
            terminal_events: Vec::new(),
            destination,
        }
    }

    /// Hold session changes until the provider send starts.
    pub(in crate::session) fn blocks_session_changes(&self) -> bool {
        !matches!(
            self.stage,
            SendStage::Prompt { .. } | SendStage::Steering(_) | SendStage::Consumed
        )
    }

    /// Find an ordinary user prompt whose first dispatch has yet to start.
    pub(in crate::session) fn unsent_user_prompt(&self) -> Option<&InputRevision> {
        (self.blocks_session_changes()
            && self.queued.message.is_direct_prompt()
            && matches!(self.destination, InputDestination::Prompt { .. }))
        .then_some(&self.queued.input)
    }

    /// Prevent later input from overtaking this input's initial native handoff.
    pub(in crate::session) fn blocks_next_send(&self) -> bool {
        self.blocks_session_changes()
            || matches!(
                self.stage,
                SendStage::Prompt {
                    submission: Some(_),
                    confirmed: false,
                    ..
                }
            )
    }

    /// Wait for the input's worker or turn result while the session keeps polling provider events.
    pub(in crate::session) async fn next(&mut self, status: TurnStatus) -> InputSendEvent {
        if self.event_pending {
            return std::future::pending().await;
        }
        let event = self.poll_next(status).await;
        // The owner can buffer this event while applying other ready facts.
        // Its completed worker must stay unpolled until the event is applied.
        self.event_pending = true;
        event
    }

    /// Observe the current stage once without changing its owner-applied state.
    async fn poll_next(&mut self, status: TurnStatus) -> InputSendEvent {
        match &mut self.stage {
            SendStage::Preparing => InputSendEvent::Prepared(
                self.preparation
                    .as_mut()
                    .expect("the input is still being prepared")
                    .next(status)
                    .await,
            ),
            SendStage::Prompt {
                submission: None,
                confirmed: true,
                ..
            } => InputSendEvent::Ready,
            SendStage::Prompt { response, .. } => InputSendEvent::Prompt(response.await),
            SendStage::Steering(send) => send.next().await,
            SendStage::Applied | SendStage::Rejected(_) => InputSendEvent::Ready,
            SendStage::Consumed => std::future::pending().await,
        }
    }

    /// Record handoff only for the request started by this input.
    pub(in crate::session) fn confirm_input_send(&mut self, id: uuid::Uuid) {
        if let SendStage::Prompt {
            work, confirmed, ..
        } = &mut self.stage
            && *work == id
        {
            *confirmed = true;
        }
    }

    /// Apply one send event before permitting the next stage to run.
    pub(in crate::session) fn update(
        &mut self,
        event: InputSendEvent,
        status: TurnStatus,
        session: &mut Session,
        services: &SessionServices,
        submissions: &mut InputSubmissions,
        admission: InputPermissions,
    ) -> Result<InputSendProgress, OperationError> {
        self.event_pending = false;
        match event {
            InputSendEvent::Prepared(event) => {
                self.update_preparation(event, status, session, services, submissions, admission)
            }
            InputSendEvent::Prompt(result) => self.finish_turn(
                result,
                session,
                services,
                submissions,
                admission.storage_available,
            ),
            InputSendEvent::SteeringQueued(result) => {
                if result.is_ok() {
                    self.release_steering_order(services);
                }
                Ok(InputSendProgress::waiting())
            }
            InputSendEvent::Steered(result) => {
                self.finish_steering(result, session, services, submissions, admission)
            }
            InputSendEvent::Ready => self.finish_local(services, admission.storage_available),
        }
    }

    /// Transfer all uncertain jobs and capabilities rather than detaching timed-out work.
    pub(in crate::session) fn retain(
        self,
        failure: OperationError,
        submission_error: Option<InputSubmissionError>,
    ) -> InputCleanup {
        let mut terminal_events = self.terminal_events;
        let stops_request = self.preparation.as_ref().is_some_and(TurnStop::began);
        let mut work = self
            .preparation
            .map(TurnStop::into_stopped_work)
            .unwrap_or_else(|| StoppedWork::configuration(None));
        match self.stage {
            SendStage::Steering(send) => send.retain(&mut work),
            SendStage::Preparing
            | SendStage::Prompt {
                submission: Some(_),
                ..
            }
            | SendStage::Applied
            | SendStage::Rejected(_)
            | SendStage::Consumed => {}
            SendStage::Prompt {
                response,
                submission: None,
                ..
            } => {
                terminal_events.extend(take_terminal_events(response));
            }
        }
        InputCleanup {
            input: self.queued.input.clone(),
            failure,
            submission_error,
            stops_request,
            work,
            provider_permit: self.provider_permit,
            terminal_events,
        }
    }

    fn update_preparation(
        &mut self,
        event: StopEvent<PreparedInput>,
        status: TurnStatus,
        session: &mut Session,
        services: &SessionServices,
        submissions: &mut InputSubmissions,
        admission: InputPermissions,
    ) -> Result<InputSendProgress, OperationError> {
        let job = self
            .preparation
            .as_mut()
            .expect("the event came from this preparation");
        if !admission.storage_available {
            job.keep(event);
            return Err(OperationError::StorageUncommitted);
        }
        job.close_session(admission.session_closing);
        match job.update(event, status, session, services)? {
            StopProgress::Waiting { events } => Ok(InputSendProgress::Waiting {
                events,
                updates: job.take_updates(),
                input: None,
            }),
            StopProgress::Finished(prepared) => {
                self.stage = SendStage::Consumed;
                match prepared {
                    PreparedInput::Abandon(reason) => self.finish_interrupted(reason, services),
                    PreparedInput::Applied => {
                        self.stage = SendStage::Applied;
                        Ok(InputSendProgress::waiting())
                    }
                    PreparedInput::Resume(request, updates) => {
                        Ok(self.handoff_turn(*request, updates, None, None))
                    }
                    PreparedInput::Send {
                        attachments,
                        provider,
                        _permit,
                    } => self.prepare_submission(
                        attachments,
                        &provider,
                        session,
                        services,
                        submissions,
                        admission,
                    ),
                }
            }
        }
    }

    fn prepare_submission(
        &mut self,
        attachments: Vec<crate::attachment::InputAttachment>,
        provider: &ProviderReadGuard,
        session: &mut Session,
        services: &SessionServices,
        submissions: &mut InputSubmissions,
        admission: InputPermissions,
    ) -> Result<InputSendProgress, OperationError> {
        if let Some(reason) = self
            .queued
            .interruption(services, admission.session_closing)?
        {
            return self.finish_interrupted(reason, services);
        }
        if let Some(pending) = &self.queued.pending
            && !services.view.input.pending.contains(&pending.id)
        {
            return self.finish_interrupted(InputAbandonment::Superseded, services);
        }
        let input = payload::provider_input(
            &self.queued.message,
            self.queued.pending.as_deref(),
            attachments,
        )?;
        let request = session
            .input_submission_request(input, crate::session::provider::PromptMode::Chat)
            .map_err(OperationError::Domain)?;
        if matches!(self.destination, InputDestination::Steering { .. }) {
            payload::validate_steering_prompt(&self.queued.message, &request)?;
        }
        let queued = &self.queued;
        let policy = queued
            .message
            .kind
            .submission_policy(queued.input.id.clone());
        let submission = services.submissions.prepare_input_request(&request, policy);
        self.send_input(submission, provider, session, services, submissions)
    }

    fn send_input(
        &mut self,
        submission: Result<Arc<Submission>, crate::session::provider::ProviderError>,
        provider: &ProviderReadGuard,
        session: &mut Session,
        services: &SessionServices,
        submissions: &mut InputSubmissions,
    ) -> Result<InputSendProgress, OperationError> {
        let submission = submission.map_err(|error| {
            OperationError::Validation(
                crate::error::HarnessError::from(error)
                    .context(crate::session::command::CommandError::SubmissionReceiptFailed),
            )
        })?;
        let record = submission.record().map_err(OperationError::Domain)?;
        if matches!(record.send_state, SubmissionStatus::Accepted) {
            // The send this input retried arrived after all.
            self.preparation = None;
            self.provider_permit = None;
            self.stage = SendStage::Applied;
            return Ok(InputSendProgress::waiting());
        }
        let direct = self.queued.direct_source().then(|| {
            let route = match self.destination {
                InputDestination::Steering { .. } => super::InputRoute::Steering,
                InputDestination::Prompt { .. } => super::InputRoute::Turn,
            };
            (self.queued.message.clone(), route)
        });
        let input = submissions
            .register(
                self.queued.input.clone(),
                submission.clone(),
                direct,
                services,
            )
            .map_err(|error| OperationError::Domain(error.into()))?;
        let message = submissions
            .message_for_send(&self.queued.input, submission.receipt_id(), services)
            .map_err(|error| OperationError::Domain(error.into()))?;
        if let InputDestination::Steering { target, .. } = &self.destination {
            let send = SteeringSend::start(target, provider, submission, message.text);
            self.stage = SendStage::Steering(send);
            return Ok(InputSendProgress::Waiting {
                events: Vec::new(),
                updates: Vec::new(),
                input,
            });
        }
        let (sink, stream) = updates::channel();
        let InputDestination::Prompt { check_scope_id } = &self.destination else {
            unreachable!("steering has its own state");
        };
        let request = session
            .begin_queued_turn(
                message,
                submission.clone(),
                record.request.input.attachments().to_vec(),
                sink,
                check_scope_id.clone(),
            )
            .map_err(OperationError::Domain)?;
        let progress = self.handoff_turn(request, stream, Some(submission), input);
        services.cancellation.arm();
        Ok(progress)
    }

    fn finish_turn(
        &mut self,
        result: TurnResult,
        session: &Session,
        services: &SessionServices,
        submissions: &mut InputSubmissions,
        storage_available: bool,
    ) -> Result<InputSendProgress, OperationError> {
        let SendStage::Prompt { submission, .. } =
            std::mem::replace(&mut self.stage, SendStage::Consumed)
        else {
            unreachable!("request result belongs to its input")
        };
        let Some(submission) = submission else {
            if let Ok(Ok(result)) = result {
                self.terminal_events.extend(result.event);
            }
            return Err(OperationError::SendUnconfirmed);
        };
        let result = result.map_err(|error| OperationError::Domain(error.into()))?;
        if !storage_available {
            return Err(OperationError::StorageUncommitted);
        }
        let (send_result, events) = match result {
            Ok(result) => {
                let error = result.response.as_ref().err();
                let reason = match error.map(|error| error.code.as_str()) {
                    Some("turn_reconfigured" | "provider_session_lost") => {
                        Some(InputAbandonment::ReturnToQueue)
                    }
                    _ => None,
                };
                if let Some(reason) = reason {
                    let input = submissions
                        .apply(
                            submission.receipt_id(),
                            InputOutcome::Abandoned(reason),
                            services,
                        )
                        .map_err(|error| OperationError::Domain(error.into()))?;
                    return Ok(InputSendProgress::Finished {
                        events: result.event,
                        input,
                    });
                }
                let send_result = match error {
                    None => InputSendResult::Completed,
                    Some(error) if error.code == "turn_cancelled" => InputSendResult::Cancelled,
                    Some(error) if error.code == "prompt_refused" => {
                        InputSendResult::Refused(error.message.clone())
                    }
                    Some(error) => InputSendResult::Failed(error.message.clone()),
                };
                (send_result, result.event)
            }
            Err(error)
                if matches!(
                    error.kind(),
                    crate::error::HarnessError::TurnCancelledError(_)
                ) =>
            {
                (InputSendResult::Cancelled, Vec::new())
            }
            Err(error) => (InputSendResult::Failed(error.to_string()), Vec::new()),
        };
        self.settle(
            &submission,
            send_result,
            events,
            None,
            session,
            services,
            submissions,
        )
    }

    fn finish_steering(
        &mut self,
        result: SteeringResult,
        session: &Session,
        services: &SessionServices,
        submissions: &mut InputSubmissions,
        admission: InputPermissions,
    ) -> Result<InputSendProgress, OperationError> {
        let storage_available = admission.storage_available;
        let SendStage::Steering(send) = std::mem::replace(&mut self.stage, SendStage::Consumed)
        else {
            unreachable!("steering result retains its receipt until owner settlement")
        };
        let outcome = result.map_err(OperationError::WorkerFailed)?;
        if !storage_available {
            return Err(OperationError::StorageUncommitted);
        }
        self.release_steering_order(services);
        let send_state = &send
            .submission
            .record()
            .map_err(OperationError::Domain)?
            .send_state;
        let retired_parent = !send.target_is_open();
        let user_cancelled = *services.cancellation.subscribe().borrow();
        let returned_follow_up = matches!(
            (&outcome, send_state),
            (
                Err(crate::session::provider::ProviderError::InputNotConsumed(
                    None
                )),
                SubmissionStatus::Prepared
            )
        ) && (matches!(self.queued.message.kind, InputKind::User)
            || self.queued.message.kind.result_exchange_id().is_some());
        // Collection can retire a staged steer before the native stop closes its lane.
        // The suspended queue preserves the text while that stop finishes.
        let collecting = !user_cancelled
            && (admission.session_closing
                || services
                    .view
                    .input
                    .is_suspended()
                    .map_err(OperationError::Domain)?);
        let unsent = match send_state {
            SubmissionStatus::Prepared => {
                returned_follow_up || collecting || retired_parent || user_cancelled
            }
            SubmissionStatus::Cancelled => collecting || retired_parent && !user_cancelled,
            SubmissionStatus::Sending
            | SubmissionStatus::Accepted
            | SubmissionStatus::Discarded => false,
        };
        if outcome.is_err() && unsent {
            let input = submissions
                .apply(
                    send.submission.receipt_id(),
                    InputOutcome::Abandoned(if returned_follow_up {
                        InputAbandonment::FollowUp
                    } else {
                        InputAbandonment::ReturnToQueue
                    }),
                    services,
                )
                .map_err(|error| OperationError::Domain(error.into()))?;
            return Ok(InputSendProgress::Finished {
                events: Vec::new(),
                input,
            });
        }
        let (send_result, failure) = match outcome {
            Ok(()) => (InputSendResult::Completed, None),
            Err(error) if error.is_clean_cancellation() => (InputSendResult::Cancelled, None),
            Err(error) => (InputSendResult::Failed(error.to_string()), Some(error)),
        };
        self.settle(
            &send.submission,
            send_result,
            Vec::new(),
            failure,
            session,
            services,
            submissions,
        )
    }

    /// Record how the send ended before publishing task acceptance.
    #[allow(clippy::too_many_arguments)]
    fn settle(
        &self,
        submission: &Submission,
        result: InputSendResult,
        mut events: Vec<EditorUpdate>,
        steering_failure: Option<crate::session::provider::ProviderError>,
        session: &Session,
        services: &SessionServices,
        submissions: &mut InputSubmissions,
    ) -> Result<InputSendProgress, OperationError> {
        let record = submission.record().map_err(OperationError::Domain)?;
        let unsent_steer = matches!(record.send_state, SubmissionStatus::Prepared)
            && matches!(&self.destination, InputDestination::Steering { target, .. } if !target.is_open());
        // A stopped or unsent steer can settle without a failure notice.
        if let Some(error) = steering_failure
            && !record.retired_for_stop()
            && !unsent_steer
        {
            events.push(settlement::steering_failed(services, &error));
        }
        let input = submissions
            .apply(
                submission.receipt_id(),
                InputOutcome::Settled {
                    result,
                    unsent_steer,
                },
                services,
            )
            .map_err(|error| OperationError::Domain(error.into()))?;
        if matches!(record.send_state, SubmissionStatus::Accepted)
            && self.queued.message.kind.task_input().is_some()
            && let Some(event) = settlement::task_accepted(session, services)
        {
            events.push(event);
        }
        Ok(InputSendProgress::Finished { events, input })
    }

    fn finish_local(
        &mut self,
        services: &SessionServices,
        storage_available: bool,
    ) -> Result<InputSendProgress, OperationError> {
        if !storage_available {
            return Err(OperationError::StorageUncommitted);
        }
        match &mut self.stage {
            SendStage::Rejected(error) => Err(error
                .take()
                .expect("input preflight rejection is consumed once")),
            SendStage::Applied
            | SendStage::Prompt {
                submission: None,
                confirmed: true,
                ..
            } => {
                let input = services
                    .view
                    .input
                    .set_status_if_current(
                        self.queued.input.id.as_str(),
                        InputMatch::Claimed(self.queued.input.revision),
                        None,
                        None,
                        None,
                    )
                    .map_err(OperationError::Domain)?;
                let events = match std::mem::replace(&mut self.stage, SendStage::Consumed) {
                    SendStage::Prompt { response, .. } => take_terminal_events(response),
                    _ => Vec::new(),
                };
                Ok(InputSendProgress::Finished { events, input })
            }
            SendStage::Preparing
            | SendStage::Prompt { .. }
            | SendStage::Steering(_)
            | SendStage::Consumed => {
                unreachable!("only synchronous input stages produce ready facts")
            }
        }
    }

    fn handoff_turn(
        &mut self,
        request: InputRequest,
        updates: SessionUpdateStream,
        submission: Option<Arc<Submission>>,
        input: Option<InputUpdate>,
    ) -> InputSendProgress {
        let id = uuid::Uuid::new_v4();
        let receipt = submission
            .as_ref()
            .map(|submission| submission.receipt_id().clone());
        let (reply, response) = oneshot::channel();
        self.stage = SendStage::Prompt {
            work: id,
            response,
            submission,
            confirmed: false,
        };
        self.preparation = None;
        InputSendProgress::Prompt(PromptStart {
            id,
            receipt,
            request,
            updates,
            provider_permit: self
                .provider_permit
                .take()
                .expect("input holds the provider slot"),
            reply,
            input,
        })
    }

    /// Retire or release a claimed input when it is interrupted before dispatch.
    fn finish_interrupted(
        &mut self,
        reason: InputAbandonment,
        services: &SessionServices,
    ) -> Result<InputSendProgress, OperationError> {
        let input = if self.queued.direct_source() {
            None
        } else {
            let store = &services.view.input;
            let guard = InputMatch::Claimed(self.queued.input.revision);
            match reason {
                InputAbandonment::Cancelled => {
                    store.restore_unsent(self.queued.input.id.as_str(), guard, None)
                }
                InputAbandonment::FollowUp => {
                    store.follow_up_if_current(self.queued.input.id.as_str(), guard)
                }
                InputAbandonment::ReturnToQueue => store.set_status_if_current(
                    self.queued.input.id.as_str(),
                    guard,
                    Some(InputStatus::Queued),
                    None,
                    None,
                ),
                InputAbandonment::Superseded => store.set_status_if_current(
                    self.queued.input.id.as_str(),
                    guard,
                    None,
                    None,
                    None,
                ),
            }
            .map_err(OperationError::Domain)?
        };
        self.release_steering_order(services);
        self.preparation = None;
        Ok(InputSendProgress::Finished {
            events: Vec::new(),
            input,
        })
    }

    /// Release ordering at queue handoff while retaining native receipt and transport ownership.
    fn release_steering_order(&mut self, services: &SessionServices) {
        if let InputDestination::Steering { order, .. } = &mut self.destination
            && order.take().is_some()
        {
            services.view.input.changed.notify_one();
        }
    }
}

enum SendStage {
    Preparing,
    Prompt {
        work: uuid::Uuid,
        response: oneshot::Receiver<crate::error::Result<ExchangeResult>>,
        /// Compaction continuations settle the input at handoff, without a new receipt.
        submission: Option<Arc<Submission>>,
        confirmed: bool,
    },
    Steering(SteeringSend),
    /// The input has nothing left to send.
    Applied,
    Rejected(Option<OperationError>),
    Consumed,
}

/// Get the settings queued with an input, or `None` if it keeps the session's.
fn settings_patch(
    message: &InputMessage,
) -> Result<Option<SessionConfigurationPatch>, OperationError> {
    let Some(mut settings) = message.config.clone() else {
        return Ok(None);
    };
    normalize_model(&mut settings).map_err(|error| OperationError::Validation(error.into()))?;
    if settings == forge_exchange::input::InputConfig::default() {
        return Ok(None);
    }
    SessionConfigurationPatch::queued_model(settings)
        .map(Some)
        .map_err(|error| OperationError::Validation(error.into()))
}

fn take_terminal_events(
    mut response: oneshot::Receiver<crate::error::Result<ExchangeResult>>,
) -> Vec<EditorUpdate> {
    // Stop accepting new replies before taking an already buffered one. Later sends keep
    // their result so the session loop can send its events directly.
    response.close();
    match response.try_recv() {
        Ok(Ok(result)) => result.event,
        _ => Vec::new(),
    }
}
