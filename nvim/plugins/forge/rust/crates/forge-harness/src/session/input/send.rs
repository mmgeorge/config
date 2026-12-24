//! Apply queued settings, send input or steering, and settle provider receipts.

mod payload;
mod progress;
mod settlement;
mod steering;

pub(in crate::session) use progress::{
    InputCleanup, InputPermissions, InputSendEvent, InputSendProgress, PendingTurnReply,
};
pub(in crate::session) use steering::SteeringRoute;

use std::sync::Arc;

use forge_protocol::message::SessionEvent;
use tokio::{
    sync::{OwnedSemaphorePermit, oneshot},
    task::JoinHandle,
};

use crate::session::{
    command::{InputRevision, normalize_model},
    compaction::{CompactionEvent, CompactionProgress, ContextCompactionRun},
    failure::OperationError,
    provider::ProviderReadGuard,
    services::SessionServices,
    settings::{SettingsEvent, SettingsProgress, SettingsRun},
    exchange_stop::{
        CheckCollectionPolicy, ExchangeStop, StoppedWork, StopEvent,
        StopOutcome, StopProgress, TurnStatus,
    },
};
use progress::{
    AttachmentResult, InputForegroundStart, SubmissionResult, SteeringResult,
    TurnResult,
};
use settlement::SendSettlement;
use steering::SteeringSend;

use super::submissions::{
    InputAbandonment, InputOutcome, InputSendResult, InputSubmissionError, InputSubmissions,
};
use super::{InputStatus, InputMatch, InputMessage, InputKindExt as _, InputUpdate};
use crate::session::{
    ForegroundResult, ForegroundTurn, Session,
    provider::submission::{Submission, SubmissionStatus},
    provider_slot::ProviderPermit,
    updates::{self, SessionUpdate, SessionUpdateStream},
};

enum InputDestination {
    Foreground {
        check_scope_id: Option<crate::session::provider::ExchangeId>,
    },
    Steering {
        target: SteeringRoute,
        order: Option<OwnedSemaphorePermit>,
    },
}

/// Track a claimed input until the session records the provider response.
pub(in crate::session) struct InputSend {
    pub(in crate::session) input: InputRevision,
    message: InputMessage,
    pending: Option<Arc<crate::history::pending_messages::PendingMessage>>,
    kind: SendKind,
    change: Option<SettingsOrCompaction>,
    stage: SendStage,
    event_pending: bool,
    stop: Option<ExchangeStop>,
    selected: Option<crate::session::provider::ExchangeId>,
    collected: bool,
    provider_permit: Option<ProviderPermit>,
    control: Option<OwnedSemaphorePermit>,
    provider_guard: Option<ProviderReadGuard>,
    terminal_events: Vec<SessionEvent>,
    destination: InputDestination,
}

impl InputSend {
    fn direct_source(&self) -> bool {
        self.pending.is_some()
            || self.message.route().is_none()
                && (self.message.kind.task_receipt().is_some()
                    || matches!(
                        self.message.kind,
                        super::InputKind::QuestionContinuation { .. }
                            | super::InputKind::ExplicitQuestionContinuation { .. }
                            | super::InputKind::Clarification { .. }
                            | super::InputKind::Question { .. }
                            | super::InputKind::TaskNotice { .. }
                    ))
    }

    /// Fail the original attempt if registered, or the input revision claimed before sending.
    pub(in crate::session) fn record_failure(
        &self,
        reason: String,
        submissions: &mut InputSubmissions,
        services: &SessionServices,
    ) -> Result<Option<InputUpdate>, InputSubmissionError> {
        if let Some(id) = submissions.registered_input(&self.input) {
            return submissions.apply(
                &id,
                InputOutcome::Settled {
                    result: InputSendResult::Failed(reason),
                    unsent_steer: false,
                },
                services,
            );
        }
        let update = services.observer.input
            .set_status_if_current(
                self.input.id.as_str(),
                InputMatch::Claimed(self.input.revision),
                Some(InputStatus::Failed),
                None,
                Some(reason),
            )
            .map_err(InputSubmissionError::Queue)?;
        if self.direct_source() {
            super::submissions::fail_direct_source(
                services,
                &self.message.kind,
                self.input.id.as_str(),
            )?;
        }
        Ok(update)
    }

    /// Claim the right to start a turn with the selected message.
    pub(in crate::session) fn start(
        message: InputMessage,
        provider_permit: ProviderPermit,
        control: OwnedSemaphorePermit,
        check_scope_id: Option<crate::session::provider::ExchangeId>,
        services: &SessionServices,
    ) -> Self {
        Self::start_with_destination(
            message,
            Some(provider_permit),
            control,
            services,
            InputDestination::Foreground { check_scope_id },
        )
    }

    /// Send the selected message to an already-running turn.
    pub(in crate::session) fn start_steering(
        message: InputMessage,
        control: OwnedSemaphorePermit,
        order: OwnedSemaphorePermit,
        target: SteeringRoute,
        services: &SessionServices,
    ) -> Self {
        Self::start_with_destination(
            message,
            None,
            control,
            services,
            InputDestination::Steering {
                target,
                order: Some(order),
            },
        )
    }

    /// Validate queued settings and lock the provider before sending.
    fn start_with_destination(
        message: InputMessage,
        provider_permit: Option<ProviderPermit>,
        control: OwnedSemaphorePermit,
        services: &SessionServices,
        destination: InputDestination,
    ) -> Self {
        let input = InputRevision::from(&message);
        let compact = matches!(
            message.kind,
            crate::session::input::InputKind::Compact
        );
        let pending = if !compact && message.route().is_none() {
            services.observer.input.pending.get(message.id.as_str())
        } else {
            None
        };
        let kind = if compact {
            SendKind::Compact
        } else if pending.is_some() {
            SendKind::Prompt
        } else if message.text.trim().is_empty() && message.attachments.is_empty() {
            SendKind::ConfigurationOnly
        } else {
            SendKind::Prompt
        };
        let configured = message
            .config
            .clone()
            .map(|mut settings| {
                normalize_model(&mut settings)?;
                Ok::<_, crate::session::command::CommandDecodeError>(settings)
            })
            .transpose()
            .map_err(|error| OperationError::Validation(error.into()))
            .and_then(|selection| {
                selection
                    .filter(|settings| settings != &forge_exchange::input::InputConfig::default())
                    .map(SettingsRun::for_input)
                    .transpose()
                    .map_err(|error| OperationError::Validation(error.into()))
            });
        let (change, stage) = match configured {
            Ok(settings) => {
                (
                    settings.map(|run| SettingsOrCompaction::Settings(Box::new(run))),
                    SendStage::ReadingProvider { task: services.provider.start_read() },
                )
            }
            Err(error) => (None, SendStage::Rejected(Some(error))),
        };
        Self {
            input,
            message,
            pending,
            kind,
            change,
            stage,
            event_pending: false,
            stop: None,
            selected: None,
            collected: false,
            provider_permit,
            control: Some(control),
            provider_guard: None,
            terminal_events: Vec::new(),
            destination,
        }
    }

    /// Check whether this input still needs control of session settings before native dispatch.
    pub(in crate::session) fn needs_session_control(&self) -> bool {
        !matches!(
            self.stage,
            SendStage::Foreground { .. }
                | SendStage::Settling(_)
                | SendStage::Steering(_)
                | SendStage::Consumed
        )
    }

    /// Find an ordinary user prompt whose first dispatch has yet to start.
    pub(in crate::session) fn unsent_user_prompt(&self) -> Option<&InputRevision> {
        (self.needs_session_control()
            && self.message.is_direct_prompt()
            && matches!(self.destination, InputDestination::Foreground { .. }))
        .then_some(&self.input)
    }

    /// Prevent later input from overtaking this input's initial native handoff.
    pub(in crate::session) fn blocks_next_send(&self) -> bool {
        self.needs_session_control()
            || matches!(
                self.stage,
                SendStage::Foreground {
                    submission: Some(_),
                    confirmed: false,
                    ..
                }
            )
    }

    /// Wait for the input's worker or turn result while the session keeps polling provider events.
    pub(in crate::session) async fn next(&mut self, foreground: TurnStatus) -> InputSendEvent {
        if self.event_pending {
            return std::future::pending().await;
        }
        let event = self.poll_next(foreground).await;
        // The owner can buffer this event while applying other ready facts.
        // Its completed worker must stay unpolled until the event is applied.
        self.event_pending = true;
        event
    }

    /// Observe the current stage once without changing its owner-applied state.
    async fn poll_next(&mut self, foreground: TurnStatus) -> InputSendEvent {
        match &mut self.stage {
            SendStage::ReadingProvider { task } => InputSendEvent::ProviderRead(task.await),
            SendStage::ChangingSession => {
                match self.change.as_mut().expect("pending session change") {
                    SettingsOrCompaction::Settings(run) => {
                        InputSendEvent::Settings(run.next().await)
                    }
                    SettingsOrCompaction::Compaction(run) => {
                        InputSendEvent::Compaction(run.next().await)
                    }
                }
            }
            SendStage::Collecting => InputSendEvent::Stop(
                self.stop
                    .as_mut()
                    .expect("input is waiting for Stop")
                    .next(foreground)
                    .await,
            ),
            SendStage::Attachments { task } => InputSendEvent::Attachments(task.await),
            SendStage::Submission { task, .. } => InputSendEvent::Submission(task.await),
            SendStage::Foreground {
                submission: None,
                confirmed: true,
                ..
            } => InputSendEvent::Ready,
            SendStage::Foreground { response, .. } => {
                InputSendEvent::Foreground(response.await)
            }
            SendStage::Steering(send) => send.next().await,
            SendStage::Settling(_) => InputSendEvent::SendSettled,
            SendStage::Local | SendStage::Closing | SendStage::Rejected(_) => {
                InputSendEvent::Ready
            }
            SendStage::Consumed => std::future::pending().await,
        }
    }

    /// Record handoff only for the foreground started by this input.
    pub(in crate::session) fn confirm_input_send(&mut self, id: uuid::Uuid) {
        if let SendStage::Foreground {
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
        foreground: TurnStatus,
        session: &mut Session,
        services: &SessionServices,
        submissions: &mut InputSubmissions,
        admission: InputPermissions,
    ) -> Result<InputSendProgress, OperationError> {
        self.event_pending = false;
        match event {
            InputSendEvent::ProviderRead(result) => {
                self.provider_read(result, services, submissions, admission)
            }
            InputSendEvent::Settings(event) => {
                self.apply_settings(event, session, services, submissions, admission)
            }
            InputSendEvent::Compaction(event) => {
                self.apply_compaction(event, session, services, submissions, admission)
            }
            InputSendEvent::Stop(event) => {
                self.apply_collection(event, foreground, session, services, admission)
            }
            InputSendEvent::Attachments(result) => {
                self.prepare_submission(result, session, services, submissions, admission)
            }
            InputSendEvent::Submission(result) => {
                self.send_input(result, session, services, submissions, admission)
            }
            InputSendEvent::Foreground(result) => {
                self.finish_turn(result, services, submissions, admission.storage_available)
            }
            InputSendEvent::SteeringQueued(result) => {
                if result.is_ok() {
                    self.release_steering_order(services);
                }
                Ok(InputSendProgress::waiting())
            }
            InputSendEvent::Steered(result) => {
                self.finish_steering(result, services, submissions, admission)
            }
            InputSendEvent::SendSettled => {
                self.settle_send(session, services, submissions, admission.storage_available)
            }
            InputSendEvent::Ready => self.finish_local(services, submissions, admission.storage_available),
        }
    }

    /// Transfer all uncertain jobs and capabilities rather than detaching timed-out work.
    pub(in crate::session) fn retain(
        self,
        failure: OperationError,
        submission_error: Option<InputSubmissionError>,
    ) -> InputCleanup {
        let mut reply = None;
        let collects_foreground = self.stop.is_some();
        let mut retained = self
            .stop
            .map(ExchangeStop::into_retained)
            .unwrap_or_else(|| StoppedWork::configuration(self.control));
        retained.retain_provider(self.provider_guard);
        match self.change {
            Some(SettingsOrCompaction::Settings(run)) => {
                if let Some(job) = (*run).into_collection_job() {
                    retained.retain_job(job);
                }
            }
            Some(SettingsOrCompaction::Compaction(run)) => run.retain(&mut retained),
            None => {}
        }
        match self.stage {
            SendStage::ReadingProvider { task, .. } => retained.retain_worker(task),
            SendStage::Attachments { task, .. } => retained.retain_worker(task),
            SendStage::Submission { task, .. } => retained.retain_worker(task),
            SendStage::Steering(send) => send.retain(&mut retained),
            SendStage::ChangingSession
            | SendStage::Collecting
            | SendStage::Foreground {
                submission: Some(_),
                ..
            }
            | SendStage::Settling(_)
            | SendStage::Local
            | SendStage::Closing
            | SendStage::Rejected(_)
            | SendStage::Consumed => {}
            SendStage::Foreground {
                work,
                response,
                submission: None,
                ..
            } => {
                reply = Some(PendingTurnReply { work, response })
            }
        }
        InputCleanup {
            input: self.input,
            failure,
            submission_error,
            collects_foreground,
            retained,
            provider_permit: self.provider_permit,
            reply,
            terminal_events: self.terminal_events,
        }
    }

    fn provider_read(
        &mut self,
        result: Result<ProviderReadGuard, tokio::task::JoinError>,
        services: &SessionServices,
        submissions: &mut InputSubmissions,
        admission: InputPermissions,
    ) -> Result<InputSendProgress, OperationError> {
        let storage_available = admission.storage_available;
        self.stage = SendStage::Consumed;
        self.provider_guard = Some(result.map_err(OperationError::WorkerFailed)?);
        if !storage_available {
            return Err(OperationError::StorageUncommitted);
        }
        if let Some(reason) = self.interruption(services, admission.session_closing)? {
            return self.finish_interrupted(reason, None, submissions, services);
        }
        if self.change.is_some() {
            self.stage = SendStage::ChangingSession;
        } else {
            self.after_settings(services);
        }
        Ok(InputSendProgress::waiting())
    }

    fn apply_settings(
        &mut self,
        event: SettingsEvent,
        session: &mut Session,
        services: &SessionServices,
        submissions: &mut InputSubmissions,
        admission: InputPermissions,
    ) -> Result<InputSendProgress, OperationError> {
        let storage_available = admission.storage_available;
        let Some(SettingsOrCompaction::Settings(run)) = &mut self.change else {
            unreachable!("settings event requires a pending settings change")
        };
        if admission.session_closing && storage_available && run.can_abandon_before_apply(&event) {
            return self.finish_interrupted(
                InputAbandonment::ReturnToQueue,
                None,
                submissions,
                services,
            );
        }
        match run.update(event, session, storage_available)? {
            SettingsProgress::Waiting => Ok(InputSendProgress::waiting()),
            SettingsProgress::Collect(checks) => {
                self.collect(checks, services);
                Ok(InputSendProgress::waiting())
            }
            SettingsProgress::WriteScope => {
                unreachable!("queued model settings cannot change access")
            }
            SettingsProgress::Committed { mut updates } => {
                let configured = session
                    .finish_configuration(None, None, None)
                    .map_err(OperationError::Domain)?;
                updates.extend(configured.updates.into_updates());
                self.change = None;
                if admission.session_closing {
                    self.stage = match self.kind {
                        SendKind::ConfigurationOnly => SendStage::Local,
                        SendKind::Prompt | SendKind::Compact => {
                            SendStage::Closing
                        }
                    };
                } else {
                    self.after_settings(services);
                }
                Ok(InputSendProgress::Waiting {
                    events: Vec::new(),
                    updates,
                    input: None,
                })
            }
        }
    }

    fn apply_compaction(
        &mut self,
        event: CompactionEvent,
        session: &mut Session,
        services: &SessionServices,
        submissions: &mut InputSubmissions,
        admission: InputPermissions,
    ) -> Result<InputSendProgress, OperationError> {
        let storage_available = admission.storage_available;
        let Some(SettingsOrCompaction::Compaction(run)) = &mut self.change else {
            unreachable!("compaction fact belongs to queued compaction")
        };
        if admission.session_closing && storage_available && run.can_cancel_before_start(&event) {
            return self.finish_interrupted(
                InputAbandonment::ReturnToQueue,
                None,
                submissions,
                services,
            );
        }
        match run.update(event, session, storage_available, self.selected.as_ref())? {
            CompactionProgress::Collect(checks) => {
                self.collect(checks, services);
                Ok(InputSendProgress::waiting())
            }
            CompactionProgress::Waiting { updates } => Ok(InputSendProgress::Waiting {
                events: Vec::new(),
                updates,
                input: None,
            }),
            CompactionProgress::Settled => {
                run.outcome().map_err(OperationError::from)?;
                let configuration = session
                    .finish_configuration(None, self.selected.as_ref(), None)
                    .map_err(OperationError::Domain)?;
                let updates = configuration.updates.into_updates();
                if !admission.session_closing
                    && let Some(prompt) = configuration.resume
                {
                    let (publication, stream) = updates::channel();
                    if let Some(transaction) = session
                        .begin_continuation(
                            self.selected
                                .as_ref()
                                .expect("resumed compaction retains its selected exchange"),
                            prompt,
                            None,
                            publication,
                        )
                        .map_err(OperationError::Domain)?
                    {
                        return Ok(
                            self.handoff_turn(transaction, stream, None, updates, None)
                        );
                    }
                }
                self.stage = SendStage::Local;
                Ok(InputSendProgress::Waiting {
                    events: Vec::new(),
                    updates,
                    input: None,
                })
            }
        }
    }

    fn apply_collection(
        &mut self,
        event: StopEvent,
        foreground: TurnStatus,
        session: &mut Session,
        services: &SessionServices,
        admission: InputPermissions,
    ) -> Result<InputSendProgress, OperationError> {
        let storage_available = admission.storage_available;
        let progress = self
            .stop
            .as_mut()
            .expect("input collection retains its state")
            .update(event, foreground, session, services)?;
        if !storage_available {
            return Err(OperationError::StorageUncommitted);
        }
        match progress {
            StopProgress::Waiting { events, input } => {
                Ok(InputSendProgress::Waiting {
                    events,
                    updates: Vec::new(),
                    input: input.map(|input| *input),
                })
            }
            StopProgress::Finished {
                outcome: StopOutcome::Reconfigured { exchange },
                events,
            } => {
                self.selected = exchange.or_else(|| self.selected.take());
                self.collected = true;
                if admission.session_closing {
                    self.stage = SendStage::Closing;
                } else {
                    match &mut self.change {
                        Some(change) => {
                            match change {
                                SettingsOrCompaction::Settings(run) => run.collected(),
                                SettingsOrCompaction::Compaction(run) => run.collected(),
                            }
                            self.stage = SendStage::ChangingSession;
                        }
                        None => self.after_settings(services),
                    }
                }
                Ok(InputSendProgress::Waiting {
                    events,
                    updates: Vec::new(),
                    input: None,
                })
            }
            StopProgress::Finished {
                outcome: StopOutcome::Cancelled,
                ..
            } => unreachable!("input collection does not issue user cancellation"),
        }
    }

    fn prepare_submission(
        &mut self,
        result: AttachmentResult,
        session: &Session,
        services: &SessionServices,
        submissions: &mut InputSubmissions,
        admission: InputPermissions,
    ) -> Result<InputSendProgress, OperationError> {
        let storage_available = admission.storage_available;
        self.stage = SendStage::Consumed;
        if admission.session_closing && storage_available {
            return self.finish_interrupted(
                InputAbandonment::ReturnToQueue,
                None,
                submissions,
                services,
            );
        }
        let attachments = result
            .map_err(OperationError::WorkerFailed)?
            .map_err(|error| {
                OperationError::Validation(
                    error.context(crate::session::command::CommandError::AttachmentUnavailable),
                )
            })?;
        if !storage_available {
            return Err(OperationError::StorageUncommitted);
        }
        if let Some(reason) = self.interruption(services, admission.session_closing)? {
            return self.finish_interrupted(reason, None, submissions, services);
        }
        let provider = self
            .provider_guard
            .as_ref()
            .expect("input send holds its provider read lock")
            .provider
            .descriptor()
            .kind
            .clone();
        if let Some(pending) = &self.pending && !services.observer.input.pending.contains(&pending.id) {
            return self.finish_interrupted(InputAbandonment::Superseded, None, submissions, services);
        }
        let (input, attachments) = payload::provider_input(
            &self.message,
            self.pending.as_deref(),
            attachments,
        )?;
        let request = session
            .input_submission_request(input, crate::session::provider::PromptMode::Chat)
            .map_err(OperationError::Domain)?;
        if matches!(self.destination, InputDestination::Steering { .. }) {
            payload::validate_steering_prompt(&self.message, &request)?;
        }
        let policy = self
            .message
            .kind
            .submission_policy(self.input.id.clone());
        let store = services.submissions.clone();
        let task = tokio::spawn(async move {
            store.prepare_input_request(&request, provider, policy)
        });
        self.stage = SendStage::Submission { task, attachments };
        Ok(InputSendProgress::waiting())
    }

    fn send_input(
        &mut self,
        result: SubmissionResult,
        session: &mut Session,
        services: &SessionServices,
        submissions: &mut InputSubmissions,
        admission: InputPermissions,
    ) -> Result<InputSendProgress, OperationError> {
        let storage_available = admission.storage_available;
        let SendStage::Submission { attachments, .. } =
            std::mem::replace(&mut self.stage, SendStage::Consumed)
        else {
            unreachable!("receipt result requires resolved attachments")
        };
        let result = result.map_err(OperationError::WorkerFailed)?;
        let submission = match result {
            Ok(submission) => submission,
            Err(_) if admission.session_closing && storage_available => {
                return self.finish_interrupted(
                    InputAbandonment::ReturnToQueue,
                    None,
                    submissions,
                    services,
                );
            }
            Err(error) => {
                return Err(OperationError::Validation(
                    crate::error::HarnessError::from(error)
                        .context(crate::session::command::CommandError::SubmissionReceiptFailed),
                ));
            }
        };
        if !storage_available {
            return Err(OperationError::StorageUncommitted);
        }
        if admission.session_closing
            && !*services.cancellation.subscribe().borrow()
            && matches!(
                submission
                    .record()
                    .map_err(OperationError::Domain)?
                    .send_state,
                SubmissionStatus::Prepared | SubmissionStatus::Cancelled
            )
            && submission
                .retire_prepared_for_queue()
                .map_err(OperationError::InputObservation)?
                == crate::session::provider::submission::SubmissionRetirement::Cancelled
        {
            // Capture no new queue binding before retiring an attempt the adapter never saw.
            return self.finish_interrupted(
                InputAbandonment::ReturnToQueue,
                None,
                submissions,
                services,
            );
        }
        let direct = self.direct_source().then(|| {
            let route = match self.destination {
                InputDestination::Steering { .. } => super::InputRoute::Steering,
                InputDestination::Foreground { .. } => super::InputRoute::Turn,
            };
            (self.message.clone(), route)
        });
        let input = submissions
            .register(self.input.clone(), submission.clone(), direct, services)
            .map_err(|error| OperationError::Domain(error.into()))?;
        if matches!(
            submission
                .record()
                .map_err(OperationError::Domain)?
                .send_state,
            SubmissionStatus::Accepted { .. }
        ) {
            self.begin_settlement(
                submission,
                InputSendResult::Completed,
                Vec::new(),
                None,
            );
            self.release_input_guards();
            self.provider_permit.take();
            return Ok(InputSendProgress::Waiting {
                events: Vec::new(),
                updates: Vec::new(),
                input,
            });
        }
        if let Some(reason) = self.interruption(services, admission.session_closing)? {
            return self.finish_interrupted(reason, Some(&submission), submissions, services);
        }
        let message = submissions
            .message_for_send(&self.input, submission.receipt_id(), services)
            .map_err(|error| OperationError::Domain(error.into()))?;
        if let InputDestination::Steering { target, .. } = &self.destination {
            let provider_guard = self
                .provider_guard
                .as_ref()
                .expect("steering holds its provider read lock");
            let send = SteeringSend::start(target, provider_guard, submission, message, attachments)?;
            self.stage = SendStage::Steering(send);
            self.control.take();
            return Ok(InputSendProgress::Waiting {
                events: Vec::new(),
                updates: Vec::new(),
                input,
            });
        }
        let (publication, stream) = updates::channel();
        let InputDestination::Foreground { check_scope_id } = &self.destination else {
            unreachable!("steering has its own state");
        };
        let transaction = session
            .begin_queued_turn(
                message,
                submission.clone(),
                attachments,
                publication,
                check_scope_id.clone(),
            )
            .map_err(OperationError::Domain)?;
        let progress = self.handoff_turn(
            transaction,
            stream,
            Some(submission),
            Vec::new(),
            input,
        );
        services.cancellation.arm();
        Ok(progress)
    }

    fn finish_turn(
        &mut self,
        result: TurnResult,
        services: &SessionServices,
        submissions: &mut InputSubmissions,
        storage_available: bool,
    ) -> Result<InputSendProgress, OperationError> {
        let SendStage::Foreground { submission, .. } =
            std::mem::replace(&mut self.stage, SendStage::Consumed)
        else {
            unreachable!("foreground result belongs to its input")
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
                    Some("turn_retracted") => Some(InputAbandonment::Retracted),
                    Some("turn_reconfigured" | "provider_session_lost") => {
                        Some(InputAbandonment::ReturnToQueue)
                    }
                    _ => None,
                };
                if let Some(reason) = reason {
                    let input = submissions
                        .apply(submission.receipt_id(), InputOutcome::Abandoned(reason), services)
                        .map_err(|error| OperationError::Domain(error.into()))?;
                    return Ok(InputSendProgress::Finished {
                        events: result.event,
                        input,
                        reply: None,
                    });
                }
                let send_result = match error {
                    None => InputSendResult::Completed,
                    Some(error) if error.code == "turn_cancelled" => {
                        InputSendResult::Cancelled
                    }
                    Some(error) if error.code == "prompt_refused" => {
                        InputSendResult::Refused(error.message.clone())
                    }
                    Some(error) => InputSendResult::Failed(error.message.clone()),
                };
                (send_result, result.event)
            }
            Err(error)
                if matches!(error.kind(), crate::error::HarnessError::TurnCancelledError(_)) =>
            {
                (InputSendResult::Cancelled, Vec::new())
            }
            Err(error) => (InputSendResult::Failed(error.to_string()), Vec::new()),
        };
        self.begin_settlement(submission, send_result, events, None);
        Ok(InputSendProgress::waiting())
    }

    fn finish_steering(
        &mut self,
        result: SteeringResult,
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
        let send_state = &send.submission.record().map_err(OperationError::Domain)?.send_state;
        let retired_parent = !send.target_is_open();
        let user_cancelled = *services.cancellation.subscribe().borrow();
        let returned_follow_up =
            matches!(
                (&outcome, send_state),
                (
                    Err(crate::session::provider::ProviderError::InputNotConsumed(
                        None
                    )),
                    SubmissionStatus::Prepared
                )
            ) && (matches!(
                self.message.kind,
                crate::session::input::InputKind::User
            ) || self.message.kind.result_exchange_id().is_some());
        // Collection can retire a staged steer before the native stop closes its lane.
        // The suspended queue preserves the text while that stop finishes.
        let collecting = !user_cancelled
            && (admission.session_closing
                || services
                    .observer.input
                    .is_suspended()
                    .map_err(OperationError::Domain)?);
        let unsent = match send_state {
            SubmissionStatus::Prepared => {
                returned_follow_up || collecting || retired_parent || user_cancelled
            }
            SubmissionStatus::Cancelled => collecting || retired_parent && !user_cancelled,
            SubmissionStatus::Sending { .. }
            | SubmissionStatus::Accepted { .. }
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
                reply: None,
            });
        }
        let (send_result, failure) = match outcome {
            Ok(()) => (InputSendResult::Completed, None),
            Err(error) if error.is_clean_cancellation() => {
                (InputSendResult::Cancelled, None)
            }
            Err(error) => (InputSendResult::Failed(error.to_string()), Some(error)),
        };
        self.begin_settlement(send.submission, send_result, Vec::new(), failure);
        Ok(InputSendProgress::waiting())
    }

    fn settle_send(
        &mut self,
        session: &Session,
        services: &SessionServices,
        submissions: &mut InputSubmissions,
        storage_available: bool,
    ) -> Result<InputSendProgress, OperationError> {
        let SendStage::Settling(settlement) = std::mem::replace(&mut self.stage, SendStage::Consumed)
        else {
            unreachable!("settlement belongs to completed input work")
        };
        if !storage_available {
            return Err(OperationError::StorageUncommitted);
        }
        settlement.apply(
            &self.destination, self.message.kind.task_receipt().is_some(), session, services, submissions,
        )
    }

    fn finish_local(
        &mut self,
        services: &SessionServices,
        submissions: &mut InputSubmissions,
        storage_available: bool,
    ) -> Result<InputSendProgress, OperationError> {
        if !storage_available {
            return Err(OperationError::StorageUncommitted);
        }
        match &mut self.stage {
            SendStage::Closing => self.finish_interrupted(
                InputAbandonment::ReturnToQueue,
                None,
                submissions,
                services,
            ),
            SendStage::Rejected(error) => Err(error
                .take()
                .expect("input preflight rejection is consumed once")),
            SendStage::Local
            | SendStage::Foreground {
                submission: None,
                confirmed: true,
                ..
            } => {
                let input = services
                    .observer.input
                    .set_status_if_current(
                        self.input.id.as_str(),
                        InputMatch::Claimed(self.input.revision),
                        None,
                        None,
                        None,
                    )
                    .map_err(OperationError::Domain)?;
                let reply = if let SendStage::Foreground { work, response, .. } =
                    std::mem::replace(&mut self.stage, SendStage::Consumed)
                {
                    Some(PendingTurnReply { work, response })
                } else {
                    None
                };
                Ok(InputSendProgress::Finished {
                    events: Vec::new(),
                    input,
                    reply,
                })
            }
            SendStage::ReadingProvider { .. }
            | SendStage::ChangingSession
            | SendStage::Collecting
            | SendStage::Attachments { .. }
            | SendStage::Submission { .. }
            | SendStage::Foreground { .. }
            | SendStage::Steering(_)
            | SendStage::Settling(_)
            | SendStage::Consumed => {
                unreachable!("only synchronous input stages produce ready facts")
            }
        }
    }

    fn handoff_turn(
        &mut self,
        transaction: ForegroundTurn,
        updates: SessionUpdateStream,
        submission: Option<Arc<Submission>>,
        committed: Vec<SessionUpdate>,
        input: Option<InputUpdate>,
    ) -> InputSendProgress {
        let id = uuid::Uuid::new_v4();
        let receipt = submission.as_ref().map(|submission| submission.receipt_id().clone());
        let (reply, response) = oneshot::channel();
        self.stage = SendStage::Foreground {
            work: id,
            response,
            submission,
            confirmed: false,
        };
        self.release_input_guards();
        InputSendProgress::Foreground(InputForegroundStart {
            id,
            receipt,
            transaction,
            updates,
            provider_permit: self.provider_permit.take().expect("input holds the provider slot"),
            reply,
            committed,
            input,
        })
    }

    /// Detect steering deferral without failing or discarding a provably unsent draft.
    fn steering_block_reason(
        &self,
        services: &SessionServices,
        direct: bool,
    ) -> Result<Option<InputAbandonment>, OperationError> {
        if !services.can_send(&self.message, direct)
            .map_err(OperationError::Domain)?
        {
            return Ok(Some(InputAbandonment::Superseded));
        }
        let suspended = !direct
            && !self.message.kind.runs_while_queue_paused()
            && services
                .observer.input
                .is_suspended()
                .map_err(OperationError::Domain)?;
        Ok((suspended
            || *services.cancellation.subscribe().borrow()
            || services.observer.session_cache.configuration_is_uncertain())
        .then_some(InputAbandonment::ReturnToQueue))
    }

    /// Retire or release a claimed input when it is interrupted before dispatch.
    fn finish_interrupted(
        &mut self,
        reason: InputAbandonment,
        submission: Option<&Arc<Submission>>,
        submissions: &mut InputSubmissions,
        services: &SessionServices,
    ) -> Result<InputSendProgress, OperationError> {
        let input = if let Some(submission) = submission {
            submissions
                .apply(submission.receipt_id(), InputOutcome::Abandoned(reason), services)
                .map_err(|error| OperationError::Domain(error.into()))?
        } else if self.direct_source() {
            None
        } else {
            let store = &services.observer.input;
            let guard = InputMatch::Claimed(self.input.revision);
            match reason {
                InputAbandonment::Cancelled | InputAbandonment::Retracted => {
                    store.restore_unsent(self.input.id.as_str(), guard, None)
                }
                InputAbandonment::FollowUp => {
                    store.follow_up_if_current(self.input.id.as_str(), guard)
                }
                InputAbandonment::ReturnToQueue => store.set_status_if_current(
                    self.input.id.as_str(),
                    guard,
                    Some(InputStatus::Queued),
                    None,
                    None,
                ),
                InputAbandonment::Superseded => {
                    store.set_status_if_current(self.input.id.as_str(), guard, None, None, None)
                }
            }
            .map_err(OperationError::Domain)?
        };
        self.release_steering_order(services);
        self.release_input_guards();
        Ok(InputSendProgress::Finished {
            events: Vec::new(),
            input,
            reply: None,
        })
    }

    /// Check whether the session can still send this input.
    fn interruption(
        &self,
        services: &SessionServices,
        session_closing: bool,
    ) -> Result<Option<InputAbandonment>, OperationError> {
        let direct = self.direct_source();
        let steering = matches!(self.destination, InputDestination::Steering { .. });
        if steering && let Some(reason) = self.steering_block_reason(services, direct)? {
            return Ok(Some(reason));
        }
        let suspended = if direct {
            false
        } else {
            let (status, suspended) = services.observer.input.status(self.input.id.as_str())
                .map_err(OperationError::Domain)?;
            if status != Some(InputStatus::Sending) {
                return Ok(Some(InputAbandonment::Superseded));
            }
            suspended
        };
        if *services.cancellation.subscribe().borrow() {
            return Ok(Some(InputAbandonment::Cancelled));
        }
        if session_closing
            || suspended && !self.message.kind.runs_while_queue_paused()
        {
            return Ok(Some(InputAbandonment::ReturnToQueue));
        }
        if !steering && !services.can_send(&self.message, direct)
            .map_err(OperationError::Domain)?
        {
            return Ok(Some(InputAbandonment::Superseded));
        }
        Ok(None)
    }

    /// Collect the current turn without waiting for this unsent input.
    fn collect(&mut self, checks: CheckCollectionPolicy, services: &SessionServices) {
        let control = self.control.take().or_else(|| {
            self.stop
                .as_mut()
                .and_then(ExchangeStop::take_control)
        });
        self.stop = Some(ExchangeStop::for_input(
            self.input.clone(),
            checks,
            services,
            self.provider_guard.clone(),
            control,
        ));
        self.stage = SendStage::Collecting;
    }

    /// Select local compaction or capture attachments after queued settings have committed.
    fn after_settings(&mut self, services: &SessionServices) {
        match self.kind {
            SendKind::Compact => {
                self.change = Some(SettingsOrCompaction::Compaction(ContextCompactionRun::new()));
                self.stage = SendStage::ChangingSession;
            }
            SendKind::ConfigurationOnly => self.stage = SendStage::Local,
            SendKind::Prompt => {
                if matches!(self.destination, InputDestination::Foreground { .. })
                    && !self.collected
                {
                    self.collect(CheckCollectionPolicy::Preserve, services);
                    return;
                }
                let workspace = services.observer.input.workspace().to_owned();
                let attachments = self.message.attachments.clone();
                self.stage = SendStage::Attachments {
                    task: tokio::spawn(async move {
                        crate::attachment::resolve_selections(&workspace, attachments)
                    }),
                };
            }
        }
    }

    /// Hold terminal send evidence until the owner can publish its settlement.
    fn begin_settlement(
        &mut self,
        submission: Arc<Submission>,
        result: InputSendResult,
        events: Vec<SessionEvent>,
        steering_failure: Option<crate::session::provider::ProviderError>,
    ) {
        self.stage = SendStage::Settling(SendSettlement {
            submission,
            result,
            events,
            steering_failure,
        });
    }

    /// Release ordering at queue handoff while retaining native receipt and transport ownership.
    fn release_steering_order(&mut self, services: &SessionServices) {
        if let InputDestination::Steering { order, .. } = &mut self.destination
            && order.take().is_some()
        {
            services.observer.input.changed.notify_one();
        }
    }

    /// Release collection and settings guards after the send owns its invocation.
    fn release_input_guards(&mut self) {
        self.stop.take();
        self.control.take();
        self.provider_guard.take();
    }
}

enum SendKind {
    Prompt,
    ConfigurationOnly,
    Compact,
}

enum SettingsOrCompaction {
    Settings(Box<SettingsRun>),
    Compaction(ContextCompactionRun),
}

enum SendStage {
    ReadingProvider {
        task: JoinHandle<ProviderReadGuard>,
    },
    ChangingSession,
    Collecting,
    Attachments {
        task: JoinHandle<crate::error::Result<Vec<crate::attachment::InputAttachment>>>,
    },
    Submission {
        task: JoinHandle<Result<Arc<Submission>, crate::session::provider::ProviderError>>,
        attachments: Vec<crate::attachment::InputAttachment>,
    },
    Foreground {
        work: uuid::Uuid,
        response: oneshot::Receiver<crate::error::Result<ForegroundResult>>,
        /// Compaction continuations settle the input at handoff, without a new receipt.
        submission: Option<Arc<Submission>>,
        confirmed: bool,
    },
    Steering(SteeringSend),
    Settling(SendSettlement),
    Local,
    /// Publish committed changes before returning the unsent input to the queue.
    Closing,
    Rejected(Option<OperationError>),
    Consumed,
}
