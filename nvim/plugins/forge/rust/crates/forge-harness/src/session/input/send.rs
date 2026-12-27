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
use tokio::sync::OwnedSemaphorePermit;

use crate::session::{
    command::{InputRevision, SessionConfigurationPatch, normalize_model},
    error::OperationError,
    provider::ProviderReadGuard,
    services::SessionServices,
    turn_stop::{StopEvent, StoppedWork, TurnStatus},
};
use prepare::{InputClaim, Preparation, PreparedInput};
use progress::SteeringResult;
use queued_input::QueuedInput;
use steering::SteeringSend;

use super::submissions::{
    InputAbandonment, InputOutcome, InputSendResult, InputSubmissionError, InputSubmissions,
};
use super::{InputKind, InputKindExt as _, InputMatch, InputMessage, InputStatus, InputUpdate};
use crate::session::{
    ExchangeResult, InputRequest, Session,
    exchange::{PromptFailure, QueuedTurn},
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
    pub(in crate::session) queued: QueuedInput,
    stage: SendStage,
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

    /// Acquire the provider read lease without blocking the session loop.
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
        let queued = QueuedInput {
            input: InputRevision::from(&message),
            message,
            pending,
            steering: matches!(destination, InputDestination::Steering { .. }),
        };
        let provider = services.provider.clone();
        let claim = Box::pin(async move {
            Ok(InputClaim {
                settings: settings?,
                provider: provider.read().await,
                permit: command_permit,
            })
        });
        Self {
            queued,
            stage: SendStage::Claiming(claim),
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
        match &mut self.stage {
            SendStage::Claiming(claim) => InputSendEvent::Claimed(claim.await),
            SendStage::Preparing(preparation) => InputSendEvent::Prepared(preparation.next(status).await),
            SendStage::Prompt {
                submission: None,
                confirmed: true,
                ..
            } => InputSendEvent::ContinuationSent,
            SendStage::Prompt { completion, .. } => match completion.take() {
                Some(result) => InputSendEvent::Prompt(result),
                None => std::future::pending().await,
            },
            SendStage::Steering(send) => send.next().await,
            SendStage::Consumed => std::future::pending().await,
        }
    }

    /// Get the identity of the turn still responsible for this prompt.
    pub(in crate::session) fn turn_id(&self) -> Option<uuid::Uuid> {
        match &self.stage {
            SendStage::Prompt { work, completion: None, .. } => Some(*work),
            _ => None,
        }
    }

    /// Settle at the next input step, after the loop has processed priority commands.
    pub(in crate::session) fn complete_turn(&mut self, mut result: crate::error::Result<Box<ExchangeResult>>) {
        let SendStage::Prompt { submission, completion, .. } = &mut self.stage else {
            unreachable!("only a prompt can own a turn");
        };
        // A continuation can finish on send confirmation before its turn ends.
        if submission.is_none() && let Ok(result) = &mut result {
            self.terminal_events.append(&mut result.events);
        }
        *completion = Some(result);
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

    /// Apply the selected event before polling this send again.
    pub(in crate::session) fn update(
        &mut self,
        event: InputSendEvent,
        status: TurnStatus,
        session: &mut Session,
        services: &SessionServices,
        submissions: &mut InputSubmissions,
        admission: InputPermissions,
    ) -> Result<InputSendProgress, OperationError> {
        match event {
            InputSendEvent::Claimed(claim) => {
                if !admission.storage_available {
                    return Err(OperationError::StorageUncommitted);
                }
                let claim = claim?;
                if let Some(reason) = self.queued.interruption(services, admission.session_closing)? {
                    return self.finish_interrupted(reason, services);
                }
                self.dispatch(claim, status, session, services, submissions)
            }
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
            InputSendEvent::ContinuationSent => {
                if !admission.storage_available {
                    return Err(OperationError::StorageUncommitted);
                }
                self.finish_local(services)
            }
        }
    }

    /// Transfer all uncertain jobs and capabilities rather than detaching timed-out work.
    pub(in crate::session) fn retain(
        self,
        failure: OperationError,
        submission_error: Option<InputSubmissionError>,
    ) -> InputCleanup {
        let (stops_request, work) = match self.stage {
            SendStage::Preparing(preparation) => {
                let paused = preparation.change.stop.began();
                (paused, preparation.change.into_stopped_work())
            }
            stage => {
                let mut work = StoppedWork::configuration(None);
                if let SendStage::Steering(send) = stage {
                    send.retain(&mut work);
                }
                (false, work)
            }
        };
        InputCleanup {
            input: self.queued.input,
            failure,
            submission_error,
            stops_request,
            work,
            provider_permit: self.provider_permit,
            terminal_events: self.terminal_events,
        }
    }

    /// Start a plain prompt or steer directly. A waiting exchange can still own a native turn
    /// even when its provider slot is free, so collect it before resuming.
    fn dispatch(
        &mut self,
        claim: InputClaim,
        status: TurnStatus,
        session: &mut Session,
        services: &SessionServices,
        submissions: &mut InputSubmissions,
    ) -> Result<InputSendProgress, OperationError> {
        let input = &self.queued;
        let changes_session = claim.settings.is_some() || matches!(input.message.kind, InputKind::Compact);
        if !changes_session && !input.has_content() {
            return self.finish_local(services);
        }
        if !changes_session && (input.steering
            || matches!(status, TurnStatus::Idle)
                && crate::session::exchange::open_exchange::current_exchange(session).map_err(OperationError::Domain)?.is_none())
        {
            return self.prepare_submission(&claim.provider, session, services, submissions);
        }
        self.stage = SendStage::Preparing(Box::new(Preparation::start(input, claim)));
        Ok(InputSendProgress::waiting())
    }

    fn update_preparation(
        &mut self,
        event: StopEvent,
        status: TurnStatus,
        session: &mut Session,
        services: &SessionServices,
        submissions: &mut InputSubmissions,
        admission: InputPermissions,
    ) -> Result<InputSendProgress, OperationError> {
        if !admission.storage_available {
            return Err(OperationError::StorageUncommitted);
        }
        let SendStage::Preparing(preparation) = &mut self.stage else {
            unreachable!("only preparation can produce a pause or settings event")
        };
        let mut events = Vec::new();
        let prepared = preparation.update(
            &self.queued, event, status, session, services, &mut events, admission.session_closing,
        )?;
        let Some(prepared) = prepared else {
            return Ok(InputSendProgress::Waiting {
                events,
                updates: preparation.change.stop.take_updates(),
                input: None,
            });
        };
        match prepared {
            PreparedInput::Abandon(reason) => self.finish_interrupted(reason, services),
            PreparedInput::Applied => self.finish_local(services),
            PreparedInput::Resume(request, updates) => Ok(self.handoff_turn(*request, updates, None, None)),
            PreparedInput::Send => {
                let provider = preparation.change.provider.take().expect("input holds a provider lease");
                let _permit = preparation.change.permit.take();
                if let Some(reason) = self.queued.interruption(services, admission.session_closing)? {
                    return self.finish_interrupted(reason, services);
                }
                self.prepare_submission(&provider, session, services, submissions)
            }
        }
    }

    fn prepare_submission(
        &mut self,
        provider: &ProviderReadGuard,
        session: &mut Session,
        services: &SessionServices,
        submissions: &mut InputSubmissions,
    ) -> Result<InputSendProgress, OperationError> {
        if let Some(pending) = &self.queued.pending
            && !services.view.input.pending.contains(&pending.id)
        {
            return self.finish_interrupted(InputAbandonment::Superseded, services);
        }
        let input = payload::provider_input(
            &self.queued.message,
            self.queued.pending.as_deref(),
            services.view.input.workspace(),
        )?;
        let request = crate::session::provider_request::input_submission_request(session, input, crate::session::provider::PromptMode::Chat)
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
            self.provider_permit = None;
            return self.finish_local(services);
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
        let request = crate::session::exchange::start::begin_queued_turn(session,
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
        result: crate::error::Result<Box<ExchangeResult>>,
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
            return Err(OperationError::SendUnconfirmed);
        };
        if !storage_available {
            return Err(OperationError::StorageUncommitted);
        }
        let (send_result, events) = match result {
            Ok(result) => {
                let disposition = match result.response {
                    Ok(()) => InputSendResult::Completed,
                    Err(PromptFailure::ReturnToQueue(_)) => {
                        let input = submissions.apply(
                            submission.receipt_id(),
                            InputOutcome::Abandoned(InputAbandonment::ReturnToQueue),
                            services,
                        ).map_err(|error| OperationError::Domain(error.into()))?;
                        return Ok(InputSendProgress::Finished { events: result.events, input });
                    }
                    Err(PromptFailure::Cancelled(_)) => InputSendResult::Cancelled,
                    Err(PromptFailure::Refused(reason)) => InputSendResult::Refused(reason),
                    Err(error) => InputSendResult::Failed(error.to_string()),
                };
                (disposition, result.events)
            }
            Err(error) if matches!(error.kind(), crate::HarnessError::TurnCancelledError(_)) => {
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

    fn finish_local(&mut self, services: &SessionServices) -> Result<InputSendProgress, OperationError> {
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
        self.stage = SendStage::Consumed;
        Ok(InputSendProgress::Finished {
            events: std::mem::take(&mut self.terminal_events),
            input,
        })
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
        self.stage = SendStage::Prompt {
            work: id,
            completion: None,
            submission,
            confirmed: false,
        };
        InputSendProgress::Prompt {
            turn: QueuedTurn {
                id,
                request,
                updates,
                provider_permit: self.provider_permit.take().expect("input holds the provider slot"),
            },
            receipt,
            input,
        }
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
    Claiming(futures_util::future::BoxFuture<'static, Result<InputClaim, OperationError>>),
    /// Retain the pause and settings leases until the send starts or collection takes over.
    Preparing(Box<Preparation>),
    Prompt {
        work: uuid::Uuid,
        completion: Option<crate::error::Result<Box<ExchangeResult>>>,
        /// Compaction continuations settle the input at handoff, without a new receipt.
        submission: Option<Arc<Submission>>,
        confirmed: bool,
    },
    Steering(SteeringSend),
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
