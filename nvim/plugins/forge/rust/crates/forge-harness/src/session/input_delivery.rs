//! Apply queued settings, send input or steering, and settle provider receipts.

use crate::session::input::InputPurposeExt as _;
use std::sync::Arc;

use forge_protocol::{message::SessionEvent, outbound::MessageSender};
use tokio::{
    sync::{OwnedSemaphorePermit, oneshot},
    task::JoinHandle,
};

use super::{
    command::{InputId, InputRevision, QueuedModelSettings},
    compaction::{CompactionEvent, CompactionProgress, ContextCompactionRun},
    failure::OperationFailure,
    input_receipts::{
        InputAbandonment, InputDispatchActivity, InputExecutionResult, InputOutcome, PendingInputs,
    },
    services::{ExecutionServices, GenerationGuard},
    settings::{SettingsEvent, SettingsProgress, SettingsRun},
    transition::{
        CheckCollectionPolicy, ExchangeStop, RetainedTransition, TransitionEvent,
        TransitionOutcome, TransitionProgress, TurnStatus,
    },
};
use crate::{
    session::input::{InputDelivery, InputDeliveryGuard, InputMessage, InputUpdate},
    session::provider::submission::{SendAttemptState, Submission},
    session::receipts::ExecutionPermit,
    session::state::{
        ForegroundResult, SessionState, TurnTransaction,
        publication::{SessionUpdate, SessionUpdateStream},
    },
};

/// Keep steering addressed to the same turn while settings and attachments load.
#[derive(Clone)]
pub(super) struct SteeringRoute {
    parent: crate::session::provider::SteeringTarget,
    registry: Arc<crate::session::provider::session_execution::ThreadRegistry>,
    owner: crate::session::provider::ThreadOwner,
}

impl SteeringRoute {
    /// Capture one active parent receiver, retaining the corresponding execution registry.
    pub(super) fn parent(
        target: crate::session::provider::SteeringTarget,
        registry: Arc<crate::session::provider::session_execution::ThreadRegistry>,
        owner: crate::session::provider::ThreadOwner,
    ) -> Self {
        Self {
            parent: target,
            registry,
            owner,
        }
    }

    /// Deliver to the captured receiver while retaining its execution owner.
    async fn steer(
        &self,
        generation: &GenerationGuard,
        input: crate::session::provider::SteeringInput,
    ) -> Result<(), crate::session::provider::ProviderError> {
        if !self.registry.matches(generation.provider()) {
            return Err(crate::session::provider::ProviderError::from(
                forge_provider_api::ProviderFailure::new(
                    forge_provider_api::ProviderOperation::TurnStart,
                    forge_provider_api::ProviderFailureKind::Protocol,
                ),
            ));
        }
        let _owner = self.registry.owner(self.owner.clone()).await?;
        self.parent.steer(input).await
    }
}

enum InputDestination {
    Foreground {
        check_owner: Option<crate::session::provider::ExchangeId>,
    },
    Steering {
        target: SteeringRoute,
        order: Option<OwnedSemaphorePermit>,
    },
}

impl InputDestination {
    /// Query exact activity only when a prepared receipt could safely reenter the queue.
    fn receipt_activity(&self, delivery: &SendAttemptState) -> InputDispatchActivity {
        if !matches!(delivery, SendAttemptState::Prepared) {
            return InputDispatchActivity::Active;
        }
        match self {
            Self::Foreground { .. } => InputDispatchActivity::Active,
            Self::Steering { target, .. } => {
                if target.parent.is_open() {
                    InputDispatchActivity::Active
                } else {
                    InputDispatchActivity::Idle
                }
            }
        }
    }
}

/// Own a claimed input through provider dispatch and receipt settlement.
pub(super) struct InputSend {
    pub(super) input: InputRevision,
    pub(super) messages: Option<MessageSender>,
    message: InputMessage,
    pending: Option<Arc<crate::history::pending_messages::PendingMessage>>,
    kind: DeliveryKind,
    change: Option<SettingsOrCompaction>,
    stage: DeliveryStage,
    event_pending: bool,
    transition: Option<ExchangeStop>,
    selected: Option<crate::session::provider::ExchangeId>,
    collected: bool,
    execution: Option<ExecutionPermit>,
    control: Option<OwnedSemaphorePermit>,
    generation: Option<GenerationGuard>,
    terminal_events: Vec<SessionEvent>,
    destination: InputDestination,
}

impl InputSend {
    pub(super) fn direct_task(&self) -> bool {
        self.message.route().is_none() && self.message.purpose.task_receipt().is_some()
    }

    fn direct_source(&self) -> bool {
        self.pending.is_some()
            || self.direct_task()
            || self.message.route().is_none()
                && matches!(
                    self.message.purpose,
                    crate::session::input::InputPurpose::QuestionContinuation { .. }
                        | crate::session::input::InputPurpose::ExplicitQuestionContinuation { .. }
                        | crate::session::input::InputPurpose::Clarification { .. }
                        | crate::session::input::InputPurpose::Question { .. }
                        | crate::session::input::InputPurpose::TaskNotice { .. }
                )
    }

    pub(super) fn fail_direct_source(
        &self,
        services: &ExecutionServices,
    ) -> Result<(), super::input_receipts::InputReceiptError> {
        if self.direct_source() {
            super::input_receipts::fail_direct_source(
                services,
                &self.message.purpose,
                self.input.id.as_str(),
            )?;
        }
        Ok(())
    }

    /// Claim the right to start a turn with the selected message.
    pub(super) fn start(
        message: InputMessage,
        execution: ExecutionPermit,
        control: OwnedSemaphorePermit,
        messages: Option<MessageSender>,
        check_owner: Option<crate::session::provider::ExchangeId>,
        services: &ExecutionServices,
    ) -> Self {
        Self::start_with_destination(
            message,
            Some(execution),
            control,
            messages,
            services,
            InputDestination::Foreground { check_owner },
        )
    }

    /// Send the selected message to an already-running turn.
    pub(super) fn start_steering(
        message: InputMessage,
        control: OwnedSemaphorePermit,
        order: OwnedSemaphorePermit,
        target: SteeringRoute,
        messages: MessageSender,
        services: &ExecutionServices,
    ) -> Self {
        Self::start_with_destination(
            message,
            None,
            control,
            Some(messages),
            services,
            InputDestination::Steering {
                target,
                order: Some(order),
            },
        )
    }

    /// Validate queued settings and acquire the provider generation before sending.
    fn start_with_destination(
        message: InputMessage,
        execution: Option<ExecutionPermit>,
        control: OwnedSemaphorePermit,
        messages: Option<MessageSender>,
        services: &ExecutionServices,
        destination: InputDestination,
    ) -> Self {
        let input = InputRevision {
            id: InputId::new(message.id.clone()).expect("accepted input identities are nonempty"),
            revision: message.revision,
        };
        let compact = matches!(
            message.purpose,
            crate::session::input::InputPurpose::Compact
        );
        let pending = if !compact && message.route().is_none() {
            services.pending.get(&message.id)
        } else {
            None
        };
        let kind = if compact {
            DeliveryKind::Compact
        } else if pending.is_some() {
            DeliveryKind::Prompt
        } else if message.text.trim().is_empty() && message.attachments.is_empty() {
            DeliveryKind::ConfigurationOnly
        } else {
            DeliveryKind::Prompt
        };
        let configured = message
            .config
            .clone()
            .map(QueuedModelSettings::try_from)
            .transpose()
            .map_err(|error| OperationFailure::Validation(error.into()))
            .and_then(|selection| {
                selection
                    .filter(|settings| !settings.is_empty())
                    .map(SettingsRun::for_input)
                    .transpose()
                    .map_err(|error| OperationFailure::Validation(error.into()))
            });
        let (change, stage) = match configured {
            Ok(settings) => {
                let provider = services.provider.clone();
                (
                    settings.map(|run| SettingsOrCompaction::Settings(Box::new(run))),
                    DeliveryStage::Observation {
                        task: tokio::spawn(
                            async move { GenerationGuard::observe(&provider).await },
                        ),
                    },
                )
            }
            Err(error) => (None, DeliveryStage::Rejected(Some(error))),
        };
        Self {
            input,
            messages,
            message,
            pending,
            kind,
            change,
            stage,
            event_pending: false,
            transition: None,
            selected: None,
            collected: false,
            execution,
            control: Some(control),
            generation: None,
            terminal_events: Vec::new(),
            destination,
        }
    }

    /// Check whether this input still needs control of session settings before native dispatch.
    pub(super) fn needs_session_control(&self) -> bool {
        !matches!(
            self.stage,
            DeliveryStage::Foreground { .. }
                | DeliveryStage::Settling { .. }
                | DeliveryStage::Steering { .. }
                | DeliveryStage::Replacement { .. }
                | DeliveryStage::Consumed
        )
    }

    /// Find an ordinary user prompt whose first dispatch has yet to start.
    pub(super) fn unsent_user_prompt(&self) -> Option<&InputRevision> {
        (self.needs_session_control()
            && self.message.is_direct_prompt()
            && matches!(self.destination, InputDestination::Foreground { .. }))
        .then_some(&self.input)
    }

    /// Prevent later input from overtaking this input's initial native handoff.
    pub(super) fn blocks_next_send(&self) -> bool {
        self.needs_session_control()
            || matches!(
                self.stage,
                DeliveryStage::Foreground {
                    confirmed: false,
                    ..
                }
            )
    }

    /// Await owned I/O or foreground completion without blocking owner intake and native events.
    pub(super) async fn next(&mut self, foreground: TurnStatus) -> InputDeliveryEvent {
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
    async fn poll_next(&mut self, foreground: TurnStatus) -> InputDeliveryEvent {
        match &mut self.stage {
            DeliveryStage::Observation { task } => InputDeliveryEvent::Observation(task.await),
            DeliveryStage::ChangingSession => {
                match self.change.as_mut().expect("pending session change") {
                    SettingsOrCompaction::Settings(run) => {
                        InputDeliveryEvent::Settings(run.next().await)
                    }
                    SettingsOrCompaction::Compaction(run) => {
                        InputDeliveryEvent::Compaction(run.next().await)
                    }
                }
            }
            DeliveryStage::Collecting => InputDeliveryEvent::Transition(
                self.transition
                    .as_mut()
                    .expect("input collection retains its transition")
                    .next(foreground)
                    .await,
            ),
            DeliveryStage::Attachments { task } => InputDeliveryEvent::Attachments(task.await),
            DeliveryStage::Receipt { task, .. } => InputDeliveryEvent::Receipt(task.await),
            DeliveryStage::Foreground { response, .. } => {
                InputDeliveryEvent::Foreground(response.await)
            }
            DeliveryStage::Steering { task, queued, .. } => tokio::select! {
                result = task => InputDeliveryEvent::Steered(result),
                handoff = async { match queued {
                    Some(queued) => { let mut observed = queued.clone(); observed.wait_for(|queued| *queued).await.map(drop) },
                    None => std::future::pending().await,
                }} => InputDeliveryEvent::SteeringQueued(handoff),
            },
            DeliveryStage::Settling { .. } => InputDeliveryEvent::SendSettled,
            DeliveryStage::Replacement {
                response,
                confirmed,
                ..
            } => {
                if *confirmed {
                    return InputDeliveryEvent::Ready;
                }
                InputDeliveryEvent::Foreground(response.await)
            }
            DeliveryStage::Local | DeliveryStage::Closing | DeliveryStage::Rejected(_) => {
                InputDeliveryEvent::Ready
            }
            DeliveryStage::Consumed => std::future::pending().await,
        }
    }

    /// Record handoff only for the foreground started by this input.
    pub(super) fn observe_dispatch(&mut self, id: uuid::Uuid) {
        if let DeliveryStage::Replacement {
            work, confirmed, ..
        }
        | DeliveryStage::Foreground {
            work, confirmed, ..
        } = &mut self.stage
            && *work == id
        {
            *confirmed = true;
        }
    }

    /// Apply facts and authorize the next input effect only inside the persistent lifecycle owner.
    pub(super) fn update(
        &mut self,
        event: InputDeliveryEvent,
        foreground: TurnStatus,
        session_state: &mut SessionState,
        services: &ExecutionServices,
        receipts: &mut PendingInputs,
        admission: InputEffectAdmission,
    ) -> Result<InputDeliveryProgress, OperationFailure> {
        let can_commit = admission.can_commit;
        self.event_pending = false;
        match event {
            InputDeliveryEvent::Observation(result) => {
                self.stage = DeliveryStage::Consumed;
                self.generation = Some(result.map_err(OperationFailure::JobObservationLost)?);
                if !can_commit {
                    return Err(OperationFailure::StorageUncommitted);
                }
                if let Some(reason) = self.interruption(services, admission.owner_closed)? {
                    return self.finish_interrupted(reason, None, receipts, services);
                }
                if self.change.is_some() {
                    self.stage = DeliveryStage::ChangingSession;
                } else {
                    self.after_settings(services);
                }
                Ok(InputDeliveryProgress::waiting())
            }
            InputDeliveryEvent::Settings(event) => {
                let Some(SettingsOrCompaction::Settings(run)) = &mut self.change else {
                    unreachable!("settings event requires a pending settings change")
                };
                if admission.owner_closed && can_commit && run.can_abandon_before_apply(&event) {
                    return self.finish_interrupted(
                        InputAbandonment::Shutdown,
                        None,
                        receipts,
                        services,
                    );
                }
                match run.update(event, session_state, can_commit)? {
                    SettingsProgress::Waiting => Ok(InputDeliveryProgress::waiting()),
                    SettingsProgress::Collect(checks) => {
                        self.collect(checks, services);
                        Ok(InputDeliveryProgress::waiting())
                    }
                    SettingsProgress::WriteScope => {
                        unreachable!("queued model settings cannot change access")
                    }
                    SettingsProgress::Committed { mut updates } => {
                        let configured = session_state
                            .owner_finish_configuration(None, None, None)
                            .map_err(OperationFailure::Domain)?;
                        updates.extend(configured.delivery.into_updates());
                        self.change = None;
                        if admission.owner_closed {
                            self.stage = match self.kind {
                                DeliveryKind::ConfigurationOnly => DeliveryStage::Local,
                                DeliveryKind::Prompt | DeliveryKind::Compact => {
                                    DeliveryStage::Closing
                                }
                            };
                        } else {
                            self.after_settings(services);
                        }
                        Ok(InputDeliveryProgress::Waiting {
                            events: Vec::new(),
                            updates,
                            input: None,
                        })
                    }
                }
            }
            InputDeliveryEvent::Compaction(event) => {
                let Some(SettingsOrCompaction::Compaction(run)) = &mut self.change else {
                    unreachable!("compaction fact belongs to queued compaction")
                };
                if admission.owner_closed && can_commit && run.can_abandon_before_dispatch(&event) {
                    return self.finish_interrupted(
                        InputAbandonment::Shutdown,
                        None,
                        receipts,
                        services,
                    );
                }
                match run.update(event, session_state, can_commit, self.selected.as_ref())? {
                    CompactionProgress::Collect(checks) => {
                        self.collect(checks, services);
                        Ok(InputDeliveryProgress::waiting())
                    }
                    CompactionProgress::Waiting { updates } => Ok(InputDeliveryProgress::Waiting {
                        events: Vec::new(),
                        updates,
                        input: None,
                    }),
                    CompactionProgress::Unsuccessful { .. } => match run.outcome() {
                        Err(unsuccessful) => Err(unsuccessful.into()),
                        Ok(_) => unreachable!("an unsuccessful compaction reports its failure"),
                    },
                    CompactionProgress::Committed { mut updates } => {
                        let completed = session_state
                            .owner_finish_configuration(None, self.selected.as_ref(), None)
                            .map_err(OperationFailure::Domain)?;
                        updates.extend(completed.delivery.into_updates());
                        if !admission.owner_closed
                            && let Some(prompt) = completed.resume
                        {
                            let (publication, stream) =
                                crate::session::state::publication::channel();
                            if let Some(transaction) = session_state
                                .begin_selected_continuation_dispatch(
                                    self.selected
                                        .as_ref()
                                        .expect("resumed compaction retains its selected exchange"),
                                    prompt,
                                    None,
                                    publication,
                                )
                                .map_err(OperationFailure::Domain)?
                            {
                                let id = uuid::Uuid::new_v4();
                                let (completion, response) = oneshot::channel();
                                self.stage = DeliveryStage::Replacement {
                                    work: id,
                                    response,
                                    confirmed: false,
                                };
                                self.release_input_guards();
                                return Ok(InputDeliveryProgress::Foreground(
                                    InputForegroundStart {
                                        id,
                                        source: InputForegroundSource::Continuation,
                                        transaction,
                                        updates: stream,
                                        execution: self
                                            .execution
                                            .take()
                                            .expect("queued compaction retains root execution"),
                                        completion,
                                        committed: updates,
                                        input: None,
                                    },
                                ));
                            }
                        }
                        self.stage = DeliveryStage::Local;
                        Ok(InputDeliveryProgress::Waiting {
                            events: Vec::new(),
                            updates,
                            input: None,
                        })
                    }
                }
            }
            InputDeliveryEvent::Transition(event) => {
                let progress = self
                    .transition
                    .as_mut()
                    .expect("input collection retains its state")
                    .update(event, foreground, session_state, services)?;
                if !can_commit {
                    return Err(OperationFailure::StorageUncommitted);
                }
                match progress {
                    TransitionProgress::Waiting { events, input } => {
                        Ok(InputDeliveryProgress::Waiting {
                            events,
                            updates: Vec::new(),
                            input: input.map(|input| *input),
                        })
                    }
                    TransitionProgress::Finished {
                        outcome: TransitionOutcome::Reconfigured { exchange },
                        events,
                    } => {
                        self.selected = exchange.or_else(|| self.selected.take());
                        self.collected = true;
                        if admission.owner_closed {
                            self.stage = DeliveryStage::Closing;
                        } else {
                            match &mut self.change {
                                Some(change) => {
                                    match change {
                                        SettingsOrCompaction::Settings(run) => run.collected(),
                                        SettingsOrCompaction::Compaction(run) => run.collected(),
                                    }
                                    self.stage = DeliveryStage::ChangingSession;
                                }
                                None => self.after_settings(services),
                            }
                        }
                        Ok(InputDeliveryProgress::Waiting {
                            events,
                            updates: Vec::new(),
                            input: None,
                        })
                    }
                    TransitionProgress::Finished {
                        outcome: TransitionOutcome::Cancelled,
                        ..
                    } => unreachable!("input collection does not issue user cancellation"),
                }
            }
            InputDeliveryEvent::Attachments(result) => {
                self.stage = DeliveryStage::Consumed;
                if admission.owner_closed && can_commit {
                    return self.finish_interrupted(
                        InputAbandonment::Shutdown,
                        None,
                        receipts,
                        services,
                    );
                }
                let attachments = result
                    .map_err(OperationFailure::JobObservationLost)?
                    .map_err(|error| {
                        OperationFailure::Validation(
                            error.context(super::command::CommandFailure::AttachmentUnavailable),
                        )
                    })?;
                if !can_commit {
                    return Err(OperationFailure::StorageUncommitted);
                }
                if let Some(reason) = self.interruption(services, admission.owner_closed)? {
                    return self.finish_interrupted(reason, None, receipts, services);
                }
                let provider = self
                    .generation
                    .as_ref()
                    .expect("input send owns its provider generation")
                    .provider()
                    .descriptor()
                    .kind
                    .clone();
                let (input, attachments) = if let Some(pending) = &self.pending {
                    if !services.pending.contains(&pending.id) {
                        return self.finish_interrupted(
                            InputAbandonment::Superseded,
                            None,
                            receipts,
                            services,
                        );
                    }
                    let (input, _) = pending
                        .decode()
                        .and_then(|payload| payload.into_input_and_source())
                        .map_err(|error| OperationFailure::Domain(error.into()))?;
                    let attachments = input.attachments().to_vec();
                    (input, attachments)
                } else {
                    let input = match &self.message.purpose {
                        crate::session::input::InputPurpose::ChildResults { .. } => {
                            return Err(OperationFailure::ExecutionUnavailable);
                        }
                        crate::session::input::InputPurpose::Question {
                            reply,
                            additional_replies,
                            ..
                        } => crate::session::provider::ProviderInput::question_replies(
                            reply,
                            additional_replies,
                        )
                        .with_attachments(attachments.clone()),
                        crate::session::input::InputPurpose::Compact => {
                            unreachable!("compaction has no prompt attachments")
                        }
                        crate::session::input::InputPurpose::Clarification { .. }
                        | crate::session::input::InputPurpose::User
                        | crate::session::input::InputPurpose::CheckResult { .. }
                        | crate::session::input::InputPurpose::QuestionContinuation { .. }
                        | crate::session::input::InputPurpose::ExplicitQuestionContinuation {
                            ..
                        }
                        | crate::session::input::InputPurpose::TaskNotice { .. }
                        | crate::session::input::InputPurpose::TaskEntry { .. }
                        | crate::session::input::InputPurpose::TaskContinuation { .. } => {
                            crate::session::provider::ProviderInput::from_message(&self.message)
                                .with_attachments(attachments.clone())
                        }
                    };
                    (input, attachments)
                };
                let request = session_state
                    .input_submission_request(input, crate::session::provider::PromptMode::Chat)
                    .map_err(OperationFailure::Domain)?;
                if matches!(self.destination, InputDestination::Steering { .. })
                    && matches!(
                        self.message.purpose,
                        crate::session::input::InputPurpose::User
                    )
                    && matches!(
                        request.input.turn().kind(),
                        forge_provider_api::forge::TurnKind::UserMessage { .. }
                            | forge_provider_api::forge::TurnKind::PlanDiscussion { .. }
                    )
                    && request.input.authored_prompt_id().is_none()
                {
                    return Err(OperationFailure::Domain(
                        crate::error::HarnessError::Rejected(
                            "user steering requires its original authored prompt before dispatch"
                                .to_string(),
                        ),
                    ));
                }
                let policy = self
                    .message
                    .purpose
                    .submission_policy(self.input.id.clone());
                let journal = services.submissions.clone();
                let task = tokio::spawn(async move {
                    journal.prepare_input_request(&request, provider, policy)
                });
                self.stage = DeliveryStage::Receipt { task, attachments };
                Ok(InputDeliveryProgress::waiting())
            }
            InputDeliveryEvent::Receipt(result) => {
                let DeliveryStage::Receipt { attachments, .. } =
                    std::mem::replace(&mut self.stage, DeliveryStage::Consumed)
                else {
                    unreachable!("receipt result requires resolved attachments")
                };
                let result = result.map_err(OperationFailure::JobObservationLost)?;
                let submission = match result {
                    Ok(submission) => submission,
                    Err(_) if admission.owner_closed && can_commit => {
                        return self.finish_interrupted(
                            InputAbandonment::Shutdown,
                            None,
                            receipts,
                            services,
                        );
                    }
                    Err(error) => {
                        return Err(OperationFailure::Validation(
                            crate::error::HarnessError::from(error)
                                .context(super::command::CommandFailure::SubmissionReceiptFailed),
                        ));
                    }
                };
                if !can_commit {
                    return Err(OperationFailure::StorageUncommitted);
                }
                if admission.owner_closed
                    && !*services.cancellation.subscribe().borrow()
                    && matches!(
                        submission
                            .record()
                            .map_err(OperationFailure::Domain)?
                            .delivery,
                        SendAttemptState::Prepared | SendAttemptState::Cancelled
                    )
                    && submission
                        .retire_prepared_for_queue()
                        .map_err(OperationFailure::InputObservation)?
                        == crate::session::provider::submission::SubmissionRetirement::Cancelled
                {
                    // Capture no new queue binding before retiring an attempt the adapter never saw.
                    return self.finish_interrupted(
                        InputAbandonment::Shutdown,
                        None,
                        receipts,
                        services,
                    );
                }
                let input = if self.direct_source() {
                    receipts.register_direct(
                        self.input.clone(),
                        submission.clone(),
                        self.message.clone(),
                        if matches!(self.destination, InputDestination::Steering { .. }) {
                            crate::session::input::InputRoute::Steering
                        } else {
                            crate::session::input::InputRoute::Turn
                        },
                        services,
                    )
                } else {
                    receipts.register(self.input.clone(), submission.clone(), None, services)
                }
                .map_err(|error| OperationFailure::Domain(error.into()))?;
                if matches!(
                    submission
                        .record()
                        .map_err(OperationFailure::Domain)?
                        .delivery,
                    SendAttemptState::Accepted { .. }
                ) {
                    self.begin_settlement(
                        submission,
                        InputExecutionResult::Completed,
                        Vec::new(),
                        None,
                    );
                    self.release_input_guards();
                    self.execution.take();
                    return Ok(InputDeliveryProgress::Waiting {
                        events: Vec::new(),
                        updates: Vec::new(),
                        input,
                    });
                }
                if let Some(reason) = self.interruption(services, admission.owner_closed)? {
                    return self.finish_interrupted(reason, Some(&submission), receipts, services);
                }
                let message = receipts
                    .capture_dispatch(&self.input, submission.receipt_id(), services)
                    .map_err(|error| OperationFailure::Domain(error.into()))?;
                if let InputDestination::Steering { target, .. } = &self.destination {
                    let flight = Arc::new(SteeringFlight {
                        target: target.clone(),
                        generation: self
                            .generation
                            .as_ref()
                            .expect("steering owns its provider generation")
                            .clone(),
                        _receipt: submission.begin_steering().map_err(|error| {
                            OperationFailure::InputObservation(
                                crate::session::provider::submission::journal_failure(error),
                            )
                        })?,
                    });
                    let steering = match &message.purpose {
                        crate::session::input::InputPurpose::ChildResults { .. } => {
                            return Err(OperationFailure::ExecutionUnavailable);
                        }
                        crate::session::input::InputPurpose::Compact => {
                            unreachable!("compaction cannot steer a turn")
                        }
                        crate::session::input::InputPurpose::TaskEntry {
                            start: Some(start),
                            ..
                        } => crate::session::provider::SteeringInput::TaskEntry {
                            start: start.clone(),
                            text: message.text,
                            submission: submission.clone(),
                        },
                        crate::session::input::InputPurpose::TaskNotice { .. } => {
                            crate::session::provider::SteeringInput::TaskNotice {
                                text: message.text,
                                submission: submission.clone(),
                            }
                        }
                        crate::session::input::InputPurpose::TaskEntry { start: None, .. }
                        | crate::session::input::InputPurpose::Clarification { .. }
                        | crate::session::input::InputPurpose::User
                        | crate::session::input::InputPurpose::CheckResult { .. }
                        | crate::session::input::InputPurpose::Question { .. }
                        | crate::session::input::InputPurpose::QuestionContinuation { .. }
                        | crate::session::input::InputPurpose::ExplicitQuestionContinuation {
                            ..
                        }
                        | crate::session::input::InputPurpose::TaskContinuation { .. } => {
                            crate::session::provider::SteeringInput::User {
                                text: message.text,
                                attachments,
                                submission: Some(submission.clone()),
                            }
                        }
                    };
                    let transport = flight.clone();
                    let queued = submission.steering_queued();
                    self.stage = DeliveryStage::Steering {
                        task: tokio::spawn(async move {
                            transport
                                .target
                                .steer(&transport.generation, steering)
                                .await
                        }),
                        submission,
                        queued: Some(queued),
                        flight,
                    };
                    self.control.take();
                    return Ok(InputDeliveryProgress::Waiting {
                        events: Vec::new(),
                        updates: Vec::new(),
                        input,
                    });
                }
                let (publication, stream) = crate::session::state::publication::channel();
                let InputDestination::Foreground { check_owner } = &self.destination else {
                    unreachable!("steering retains its own delivery stage");
                };
                let transaction = session_state
                    .begin_queued_input_dispatch(
                        message,
                        submission.clone(),
                        attachments,
                        publication,
                        check_owner.clone(),
                    )
                    .map_err(OperationFailure::Domain)?;
                let id = uuid::Uuid::new_v4();
                let receipt = submission.receipt_id().clone();
                let (completion, response) = oneshot::channel();
                self.stage = DeliveryStage::Foreground {
                    work: id,
                    response,
                    submission,
                    confirmed: false,
                };
                self.release_input_guards();
                services.cancellation.arm();
                Ok(InputDeliveryProgress::Foreground(InputForegroundStart {
                    id,
                    source: InputForegroundSource::Input(receipt),
                    transaction,
                    updates: stream,
                    execution: self
                        .execution
                        .take()
                        .expect("claimed root input retains execution until foreground transfer"),
                    completion,
                    committed: Vec::new(),
                    input,
                }))
            }
            InputDeliveryEvent::Foreground(result) => {
                if matches!(self.stage, DeliveryStage::Replacement { .. }) {
                    self.stage = DeliveryStage::Consumed;
                    if let Ok(Ok(result)) = result {
                        self.terminal_events.extend(result.event);
                    }
                    return Err(OperationFailure::DispatchLost);
                }
                let DeliveryStage::Foreground { submission, .. } =
                    std::mem::replace(&mut self.stage, DeliveryStage::Consumed)
                else {
                    unreachable!("foreground completion belongs to its input")
                };
                let result = result.map_err(|error| OperationFailure::Domain(error.into()))?;
                if !can_commit {
                    return Err(OperationFailure::StorageUncommitted);
                }
                let (execution, events) = match result {
                    Ok(result) => {
                        let error = result.response.error();
                        let reason = match error.map(|error| error.code.as_str()) {
                            Some("turn_retracted") => Some(InputAbandonment::Retracted),
                            Some("turn_reconfigured" | "provider_session_lost") => {
                                Some(InputAbandonment::ReturnToQueue)
                            }
                            _ => None,
                        };
                        if let Some(reason) = reason {
                            let input = receipts
                                .apply(
                                    InputOutcome::Abandoned {
                                        submission: submission.receipt_id().clone(),
                                        reason,
                                    },
                                    services,
                                )
                                .map_err(|error| OperationFailure::Domain(error.into()))?;
                            return Ok(InputDeliveryProgress::Finished {
                                events: result.event,
                                input,
                                completion: None,
                            });
                        }
                        let execution = match error {
                            None => InputExecutionResult::Completed,
                            Some(error) if error.code == "turn_cancelled" => {
                                InputExecutionResult::Cancelled
                            }
                            Some(error) if error.code == "prompt_refused" => {
                                InputExecutionResult::Refused(error.message.clone())
                            }
                            Some(error) => InputExecutionResult::Failed(error.message.clone()),
                        };
                        (execution, result.event)
                    }
                    Err(error)
                        if matches!(error.kind(), crate::error::HarnessError::TurnCancelled(_)) =>
                    {
                        (InputExecutionResult::Cancelled, Vec::new())
                    }
                    Err(error) => (InputExecutionResult::Failed(error.to_string()), Vec::new()),
                };
                self.begin_settlement(submission, execution, events, None);
                Ok(InputDeliveryProgress::waiting())
            }
            InputDeliveryEvent::SteeringQueued(result) => {
                let DeliveryStage::Steering { queued, .. } = &mut self.stage else {
                    unreachable!("handoff belongs to its retained steering worker")
                };
                // Observe handoff once; the native acknowledgment and actual worker remain owned.
                queued.take();
                if result.is_ok() {
                    self.release_steering_order(services);
                }
                Ok(InputDeliveryProgress::waiting())
            }
            InputDeliveryEvent::Steered(result) => {
                let DeliveryStage::Steering {
                    submission, flight, ..
                } = std::mem::replace(&mut self.stage, DeliveryStage::Consumed)
                else {
                    unreachable!("steering result retains its receipt until owner settlement")
                };
                let outcome = result.map_err(OperationFailure::JobObservationLost)?;
                if !can_commit {
                    return Err(OperationFailure::StorageUncommitted);
                }
                self.release_steering_order(services);
                let delivery = submission
                    .record()
                    .map_err(OperationFailure::Domain)?
                    .delivery;
                let retired_parent = !flight.target.parent.is_open();
                let user_cancelled = *services.cancellation.subscribe().borrow();
                let returned_follow_up =
                    matches!(
                        (&outcome, &delivery),
                        (
                            Err(crate::session::provider::ProviderError::InputNotConsumed(
                                None
                            )),
                            SendAttemptState::Prepared
                        )
                    ) && (matches!(
                        self.message.purpose,
                        crate::session::input::InputPurpose::User
                    ) || self.message.purpose.deliverable_exchange().is_some());
                // Collection can retire a staged steer before the native stop closes its lane.
                // The suspended queue preserves the text while that stop finishes.
                let collecting = !user_cancelled
                    && (admission.owner_closed
                        || services
                            .input
                            .snapshot()
                            .map_err(OperationFailure::Domain)?
                            .suspended);
                let undispatched = match delivery {
                    SendAttemptState::Prepared => {
                        returned_follow_up || collecting || retired_parent || user_cancelled
                    }
                    SendAttemptState::Cancelled => collecting || retired_parent && !user_cancelled,
                    SendAttemptState::Sending { .. }
                    | SendAttemptState::Accepted { .. }
                    | SendAttemptState::Discarded => false,
                };
                if outcome.is_err() && undispatched {
                    let input = receipts
                        .apply(
                            InputOutcome::Abandoned {
                                submission: submission.receipt_id().clone(),
                                reason: if returned_follow_up {
                                    InputAbandonment::FollowUp
                                } else if admission.owner_closed {
                                    InputAbandonment::Shutdown
                                } else {
                                    InputAbandonment::Paused
                                },
                            },
                            services,
                        )
                        .map_err(|error| OperationFailure::Domain(error.into()))?;
                    return Ok(InputDeliveryProgress::Finished {
                        events: Vec::new(),
                        input,
                        completion: None,
                    });
                }
                let (execution, failure) = match outcome {
                    Ok(()) => (InputExecutionResult::Completed, None),
                    Err(error) if error.is_clean_cancellation() => {
                        (InputExecutionResult::Cancelled, None)
                    }
                    Err(error) => (InputExecutionResult::Failed(error.to_string()), Some(error)),
                };
                self.begin_settlement(submission, execution, Vec::new(), failure);
                Ok(InputDeliveryProgress::waiting())
            }
            InputDeliveryEvent::SendSettled => {
                let DeliveryStage::Settling {
                    submission,
                    result: execution,
                    mut events,
                    steering_failure,
                    ..
                } = std::mem::replace(&mut self.stage, DeliveryStage::Consumed)
                else {
                    unreachable!("settlement belongs to completed input work")
                };
                if !can_commit {
                    return Err(OperationFailure::StorageUncommitted);
                }
                let record = submission.record().map_err(OperationFailure::Domain)?;
                let activity = self.destination.receipt_activity(&record.delivery);
                // Stop already retired these sends, so their later failures need no notice.
                if let Some(error) = steering_failure
                    && !record.retired_for_stop()
                    && !(matches!(record.delivery, SendAttemptState::Prepared)
                        && matches!(activity, InputDispatchActivity::Idle))
                {
                    events.push(
                        SessionEvent::new(
                            services.observer.session_id().into(),
                            forge_protocol::contract::SessionEventName::ProviderEvent,
                            crate::session::notification::ProviderDiagnostic {
                                code: Some("input_steering_failed"),
                                text: &error.to_string(),
                                data: None,
                            },
                        )
                        .expect("provider diagnostic is serializable"),
                    );
                }
                let input = receipts
                    .apply(
                        InputOutcome::Settled {
                            submission: submission.receipt_id().clone(),
                            result: execution,
                            activity,
                        },
                        services,
                    )
                    .map_err(|error| OperationFailure::Domain(error.into()))?;
                if matches!(record.delivery, SendAttemptState::Accepted { .. })
                    && self.message.purpose.task_receipt().is_some()
                {
                    match services.observer.publish_resident(session_state) {
                        Ok(snapshot) => events.push(
                            SessionEvent::new(
                                services.observer.session_id().into(),
                                forge_protocol::contract::SessionEventName::SessionChanged,
                                crate::session::notification::Notification::Session {
                                    snapshot: &snapshot,
                                },
                            )
                            .expect("session notification is serializable"),
                        ),
                        Err(error) => {
                            tracing::warn!(%error, "failed to publish accepted task input")
                        }
                    }
                }
                Ok(InputDeliveryProgress::Finished {
                    events,
                    input,
                    completion: None,
                })
            }
            InputDeliveryEvent::Ready => {
                if !can_commit {
                    return Err(OperationFailure::StorageUncommitted);
                }
                match &mut self.stage {
                    DeliveryStage::Closing => self.finish_interrupted(
                        InputAbandonment::Shutdown,
                        None,
                        receipts,
                        services,
                    ),
                    DeliveryStage::Rejected(error) => Err(error
                        .take()
                        .expect("input preflight rejection is consumed once")),
                    DeliveryStage::Local
                    | DeliveryStage::Replacement {
                        confirmed: true, ..
                    } => {
                        let input = services
                            .input
                            .delivery_if_current(
                                self.input.id.as_str(),
                                InputDeliveryGuard::Claimed(self.input.revision),
                                None,
                                None,
                                None,
                            )
                            .map_err(OperationFailure::Domain)?;
                        let completion =
                            if let DeliveryStage::Replacement { work, response, .. } =
                                std::mem::replace(&mut self.stage, DeliveryStage::Consumed)
                            {
                                Some(InputDeliveryCompletion { work, response })
                            } else {
                                None
                            };
                        Ok(InputDeliveryProgress::Finished {
                            events: Vec::new(),
                            input,
                            completion,
                        })
                    }
                    DeliveryStage::Observation { .. }
                    | DeliveryStage::ChangingSession
                    | DeliveryStage::Collecting
                    | DeliveryStage::Attachments { .. }
                    | DeliveryStage::Receipt { .. }
                    | DeliveryStage::Foreground { .. }
                    | DeliveryStage::Steering { .. }
                    | DeliveryStage::Settling { .. }
                    | DeliveryStage::Replacement { .. }
                    | DeliveryStage::Consumed => {
                        unreachable!("only synchronous input stages produce ready facts")
                    }
                }
            }
        }
    }

    /// Transfer all uncertain jobs and capabilities rather than detaching timed-out work.
    pub(super) fn retain(
        self,
        failure: OperationFailure,
        receipt_failure: Option<super::input_receipts::InputReceiptError>,
    ) -> InputCleanup {
        let mut completion = None;
        let collects_foreground = self.transition.is_some();
        let mut retained = self
            .transition
            .map(ExchangeStop::into_retained)
            .unwrap_or_else(|| RetainedTransition::configuration(self.control));
        retained.retain_generation(self.generation);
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
            DeliveryStage::Observation { task, .. } => retained.retain_worker(task),
            DeliveryStage::Attachments { task, .. } => retained.retain_worker(task),
            DeliveryStage::Receipt { task, .. } => retained.retain_worker(task),
            DeliveryStage::Steering { task, .. } => {
                retained.retain_job(tokio::spawn(async move {
                    task.await
                        .map_err(|_| crate::session::provider::ProviderError::MutationUnconfirmed)?
                }));
            }
            DeliveryStage::ChangingSession
            | DeliveryStage::Collecting
            | DeliveryStage::Foreground { .. }
            | DeliveryStage::Settling { .. }
            | DeliveryStage::Local
            | DeliveryStage::Closing
            | DeliveryStage::Rejected(_)
            | DeliveryStage::Consumed => {}
            DeliveryStage::Replacement { work, response, .. } => {
                completion = Some(InputDeliveryCompletion { work, response })
            }
        }
        InputCleanup {
            input: self.input,
            failure,
            receipt_failure,
            collects_foreground,
            messages: self.messages,
            retained,
            execution: self.execution,
            completion,
            terminal_events: self.terminal_events,
        }
    }

    /// Detect steering deferral without failing or discarding a provably unsent draft.
    fn steering_block_reason(
        &self,
        services: &ExecutionServices,
    ) -> Result<Option<InputAbandonment>, OperationFailure> {
        if matches!(self.destination, InputDestination::Foreground { .. }) {
            return Ok(None);
        }
        if !super::question_input::delivery_is_current(
            services,
            &self.message,
            self.direct_source(),
        )
        .map_err(OperationFailure::Domain)?
        {
            return Ok(Some(InputAbandonment::Superseded));
        }
        let suspended = !self.direct_source()
            && !self.message.purpose.runs_while_queue_paused()
            && services
                .input
                .snapshot()
                .map_err(OperationFailure::Domain)?
                .suspended;
        Ok((suspended
            || *services.cancellation.subscribe().borrow()
            || services.tasks.configuration_is_uncertain())
        .then_some(InputAbandonment::Paused))
    }

    /// Retire or release a claimed input when it is interrupted before dispatch.
    fn finish_interrupted(
        &mut self,
        reason: InputAbandonment,
        submission: Option<&Arc<Submission>>,
        receipts: &mut PendingInputs,
        services: &ExecutionServices,
    ) -> Result<InputDeliveryProgress, OperationFailure> {
        let input = if let Some(submission) = submission {
            receipts
                .apply(
                    InputOutcome::Abandoned {
                        submission: submission.receipt_id().clone(),
                        reason,
                    },
                    services,
                )
                .map_err(|error| OperationFailure::Domain(error.into()))?
        } else if self.direct_source() {
            None
        } else {
            let store = &services.input;
            let guard = InputDeliveryGuard::Claimed(self.input.revision);
            match reason {
                InputAbandonment::Cancelled | InputAbandonment::Retracted => {
                    store.retract(self.input.id.as_str(), guard)
                }
                InputAbandonment::FollowUp => {
                    store.follow_up_if_current(self.input.id.as_str(), guard)
                }
                InputAbandonment::Paused
                | InputAbandonment::ReturnToQueue
                | InputAbandonment::Shutdown => store.delivery_if_current(
                    self.input.id.as_str(),
                    guard,
                    Some(InputDelivery::Queued),
                    None,
                    None,
                ),
                InputAbandonment::Superseded => {
                    store.delivery_if_current(self.input.id.as_str(), guard, None, None, None)
                }
            }
            .map_err(OperationFailure::Domain)?
        };
        self.release_steering_order(services);
        self.release_input_guards();
        Ok(InputDeliveryProgress::Finished {
            events: Vec::new(),
            input,
            completion: None,
        })
    }

    /// Classify owner-observed interruption before issuing another input effect.
    fn interruption(
        &self,
        services: &ExecutionServices,
        owner_closed: bool,
    ) -> Result<Option<InputAbandonment>, OperationFailure> {
        if let Some(reason) = self.steering_block_reason(services)? {
            return Ok(Some(reason));
        }
        let snapshot = (!self.direct_source())
            .then(|| services.input.snapshot())
            .transpose()
            .map_err(OperationFailure::Domain)?;
        if snapshot.as_ref().is_some_and(|snapshot| {
            !snapshot.messages.iter().any(|message| {
                message.id == self.input.id.as_str()
                    && message.delivery() == InputDelivery::Delivering
            })
        }) {
            return Ok(Some(InputAbandonment::Superseded));
        }
        if *services.cancellation.subscribe().borrow() {
            return Ok(Some(InputAbandonment::Cancelled));
        }
        if owner_closed {
            return Ok(Some(InputAbandonment::Shutdown));
        }
        if snapshot.is_some_and(|snapshot| snapshot.suspended)
            && !self.message.purpose.runs_while_queue_paused()
        {
            return Ok(Some(InputAbandonment::Paused));
        }
        if !super::question_input::delivery_is_current(
            services,
            &self.message,
            self.direct_source(),
        )
        .map_err(OperationFailure::Domain)?
        {
            return Ok(Some(InputAbandonment::Superseded));
        }
        Ok(None)
    }

    /// Collect the current turn without waiting for this unsent input.
    fn collect(&mut self, checks: CheckCollectionPolicy, services: &ExecutionServices) {
        let control = self.control.take().or_else(|| {
            self.transition
                .as_mut()
                .and_then(ExchangeStop::take_control)
        });
        self.transition = Some(ExchangeStop::for_input(
            self.input.clone(),
            checks,
            services,
            self.generation.clone(),
            control,
        ));
        self.stage = DeliveryStage::Collecting;
    }

    /// Select local compaction or capture attachments after queued settings have committed.
    fn after_settings(&mut self, services: &ExecutionServices) {
        match self.kind {
            DeliveryKind::Compact => {
                self.change = Some(SettingsOrCompaction::Compaction(ContextCompactionRun::new()));
                self.stage = DeliveryStage::ChangingSession;
            }
            DeliveryKind::ConfigurationOnly => self.stage = DeliveryStage::Local,
            DeliveryKind::Prompt => {
                if matches!(self.destination, InputDestination::Foreground { .. })
                    && !self.collected
                {
                    self.collect(CheckCollectionPolicy::Preserve, services);
                    return;
                }
                let workspace = services.input.workspace().to_owned();
                let attachments = self.message.attachments.clone();
                self.stage = DeliveryStage::Attachments {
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
        result: InputExecutionResult,
        events: Vec<SessionEvent>,
        steering_failure: Option<crate::session::provider::ProviderError>,
    ) {
        self.stage = DeliveryStage::Settling {
            submission,
            result,
            events,
            steering_failure,
        };
    }

    /// Release ordering at queue handoff while retaining native receipt and transport ownership.
    fn release_steering_order(&mut self, services: &ExecutionServices) {
        if let InputDestination::Steering { order, .. } = &mut self.destination
            && order.take().is_some()
        {
            services.input.changed.notify_one();
        }
    }

    /// Release collection and settings guards after the send owns its invocation.
    fn release_input_guards(&mut self) {
        self.transition.take();
        self.control.take();
        self.generation.take();
    }
}

/// Retain failed internal input work until actual collection and owner-side fact application.
pub(super) struct InputCleanup {
    pub(super) input: InputRevision,
    pub(super) failure: OperationFailure,
    pub(super) receipt_failure: Option<super::input_receipts::InputReceiptError>,
    pub(super) collects_foreground: bool,
    pub(super) messages: Option<MessageSender>,
    pub(super) retained: RetainedTransition,
    pub(super) execution: Option<ExecutionPermit>,
    pub(super) completion: Option<InputDeliveryCompletion>,
    pub(super) terminal_events: Vec<SessionEvent>,
}

/// Retain response-only publications after an internal replacement's dispatch is confirmed.
pub(super) struct InputDeliveryCompletion {
    pub(super) work: uuid::Uuid,
    pub(super) response: oneshot::Receiver<crate::error::Result<ForegroundResult>>,
}

impl InputDeliveryCompletion {
    /// Retain terminal publications independently of the completed input's dispatch wait and UI delivery.
    pub(super) async fn forward(
        self,
        publications: Arc<super::publication::SessionPublications>,
        messages: Option<MessageSender>,
    ) -> (uuid::Uuid, Result<(), super::publication::PublicationError>) {
        let outcome = async {
            if let Ok(Ok(result)) = self.response.await {
                for event in result.event {
                    publications.publish(event, messages.as_ref())?;
                }
            }
            Ok(())
        }
        .await;
        (self.work, outcome)
    }
}

/// Transfer a prepared foreground with its output and exclusive execution lifetime.
pub(super) struct InputForegroundStart {
    pub(super) id: uuid::Uuid,
    /// Distinguish original input dispatch from a continuation after local compaction.
    pub(super) source: InputForegroundSource,
    pub(super) transaction: TurnTransaction,
    pub(super) updates: SessionUpdateStream,
    pub(super) execution: ExecutionPermit,
    pub(super) completion: oneshot::Sender<crate::error::Result<ForegroundResult>>,
    pub(super) committed: Vec<SessionUpdate>,
    pub(super) input: Option<InputUpdate>,
}

/// Identify whether prepared foreground work carries a new input acceptance obligation.
pub(super) enum InputForegroundSource {
    /// Original input's durable receipt must match its confirmed handoff.
    Input(forge_provider_api::SubmissionId),
    /// Compaction resumed existing work without submitting a new input.
    Continuation,
}

/// Describe the committed publications, foreground handoff, or terminal input effect of one update.
pub(super) enum InputDeliveryProgress {
    Waiting {
        events: Vec<SessionEvent>,
        updates: Vec<SessionUpdate>,
        input: Option<InputUpdate>,
    },
    Foreground(InputForegroundStart),
    Finished {
        events: Vec<SessionEvent>,
        input: Option<InputUpdate>,
        completion: Option<InputDeliveryCompletion>,
    },
}

impl InputDeliveryProgress {
    /// Advance an internal phase without manufacturing an outward state change.
    fn waiting() -> Self {
        Self::Waiting {
            events: Vec::new(),
            updates: Vec::new(),
            input: None,
        }
    }
}

/// Capture the owner fences before applying one input effect's result.
pub(super) struct InputEffectAdmission {
    pub(super) owner_closed: bool,
    pub(super) can_commit: bool,
}

/// Report the next fact from a send, its session changes, or its receipt.
pub(super) enum InputDeliveryEvent {
    Observation(Result<GenerationGuard, tokio::task::JoinError>),
    Settings(SettingsEvent),
    Compaction(CompactionEvent),
    Transition(TransitionEvent),
    Attachments(
        Result<
            crate::error::Result<Vec<crate::attachment::InputAttachment>>,
            tokio::task::JoinError,
        >,
    ),
    Receipt(
        Result<
            Result<Arc<Submission>, crate::session::provider::ProviderError>,
            tokio::task::JoinError,
        >,
    ),
    Foreground(Result<crate::error::Result<ForegroundResult>, oneshot::error::RecvError>),
    /// Observe steering completion independently of its selected queue's earlier handoff.
    Steered(Result<Result<(), crate::session::provider::ProviderError>, tokio::task::JoinError>),
    /// Release serial admission once the captured queue owns this steering input.
    SteeringQueued(Result<(), tokio::sync::watch::error::RecvError>),
    SendSettled,
    Ready,
}

enum DeliveryKind {
    Prompt,
    ConfigurationOnly,
    Compact,
}

enum SettingsOrCompaction {
    Settings(Box<SettingsRun>),
    Compaction(ContextCompactionRun),
}

/// Retain the actual send's generation and receipt flight, independently of any waiting observer.
struct SteeringFlight {
    target: SteeringRoute,
    generation: GenerationGuard,
    _receipt: crate::session::provider::submission::DispatchGuard,
}

enum DeliveryStage {
    Observation {
        task: JoinHandle<GenerationGuard>,
    },
    ChangingSession,
    Collecting,
    Attachments {
        task: JoinHandle<crate::error::Result<Vec<crate::attachment::InputAttachment>>>,
    },
    Receipt {
        task: JoinHandle<Result<Arc<Submission>, crate::session::provider::ProviderError>>,
        attachments: Vec<crate::attachment::InputAttachment>,
    },
    Foreground {
        work: uuid::Uuid,
        response: oneshot::Receiver<crate::error::Result<ForegroundResult>>,
        submission: Arc<Submission>,
        confirmed: bool,
    },
    Steering {
        task: JoinHandle<Result<(), crate::session::provider::ProviderError>>,
        submission: Arc<Submission>,
        queued: Option<tokio::sync::watch::Receiver<bool>>,
        flight: Arc<SteeringFlight>,
    },
    Settling {
        submission: Arc<Submission>,
        result: InputExecutionResult,
        events: Vec<SessionEvent>,
        steering_failure: Option<crate::session::provider::ProviderError>,
    },
    Replacement {
        work: uuid::Uuid,
        response: oneshot::Receiver<crate::error::Result<ForegroundResult>>,
        confirmed: bool,
    },
    Local,
    /// Publish committed changes before returning the unsent input to the queue.
    Closing,
    Rejected(Option<OperationFailure>),
    Consumed,
}
