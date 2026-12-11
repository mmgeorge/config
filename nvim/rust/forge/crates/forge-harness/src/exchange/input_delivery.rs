//! Own queued input preparation, captured steering, native work, and receipt settlement in the driver.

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
        InputAbandonment, InputDispatchActivity, InputExecutionResult, InputReceiptFact,
        InputReceipts,
    },
    services::{OwnerServices, ProviderGenerationPermit},
    settings::{SettingsEvent, SettingsProgress, SettingsRun},
    transition::{
        ChildCollectionPolicy, ExchangeStop, RetainedTransition, TransitionEvent,
        TransitionOutcome, TransitionProgress, TurnStatus,
    },
};
use crate::{
    broker::{
        DispatchResult, HarnessBroker, TurnTransaction,
        publication::{SessionUpdate, SessionUpdateStream},
    },
    command::ExecutionPermit,
    input::{InputDelivery, InputDeliveryGuard, InputMessage, InputUpdate},
    provider::submission::{SendAttemptState, Submission, SubmissionOrigin},
};

/// Retain owner-acquired root capabilities until a queue claim installs its delivery stages.
pub(crate) struct InputDeliveryOffer {
    /// Exact queued revision selected at the owner mutation boundary.
    pub(crate) input: InputRevision,
    /// Pending work selected directly from its owning domain state.
    pub(crate) direct: Option<Box<InputMessage>>,
    /// Exclude overlapping root execution before the owner claims the input.
    pub(crate) execution: ExecutionPermit,
    /// Preserve control-before-generation lock order during the remaining migration.
    pub(crate) control: OwnedSemaphorePermit,
}

/// Retain owner-acquired steering capabilities until its claimed input is installed.
pub(crate) struct SteeringDeliveryOffer {
    /// Exact queued revision selected at the owner mutation boundary.
    pub(crate) input: InputRevision,
    pub(crate) direct: Option<Box<InputMessage>>,
    /// Preserve control-before-generation ordering throughout preparation.
    pub(crate) control: OwnedSemaphorePermit,
    /// Keep admission ordered until the selected queue owns this steering message.
    pub(crate) order: OwnedSemaphorePermit,
}

/// Capture a steering destination without selecting a newer invocation after asynchronous preparation.
#[derive(Clone)]
pub(super) struct SteeringDispatchTarget {
    parent: crate::provider::SteeringTarget,
    registry: Arc<crate::provider::session_execution::SessionExecutionRegistry>,
    owner: crate::provider::ThreadOwner,
    engine: Arc<tokio::sync::OnceCell<Arc<crate::provider::session_execution::SessionExecution>>>,
}

impl SteeringDispatchTarget {
    /// Capture one active parent receiver, retaining the corresponding execution registry.
    pub(super) fn parent(
        target: crate::provider::SteeringTarget,
        registry: Arc<crate::provider::session_execution::SessionExecutionRegistry>,
        owner: crate::provider::ThreadOwner,
    ) -> Self {
        Self {
            parent: target,
            registry,
            owner,
            engine: Default::default(),
        }
    }

    /// Deliver to the captured receiver/scope using one retained engine for dispatch and collection.
    async fn steer(
        &self,
        generation: &ProviderGenerationPermit,
        input: crate::provider::SteeringInput,
    ) -> Result<(), crate::provider::ProviderError> {
        self.execution(generation).await?;
        self.parent.steer(input).await
    }

    /// Fence the exact engine captured before dispatch, rather than looking up its replacement.
    async fn fence(
        &self,
        generation: &ProviderGenerationPermit,
    ) -> Result<(), crate::provider::ProviderError> {
        self.execution(generation).await?.close().await
    }

    /// Get one immutable engine binding under the admitted provider generation.
    async fn execution(
        &self,
        generation: &ProviderGenerationPermit,
    ) -> Result<
        &Arc<crate::provider::session_execution::SessionExecution>,
        crate::provider::ProviderError,
    > {
        if !self.registry.matches(generation.provider()) {
            return Err(crate::provider::ProviderError::Failure(
                forge_provider_api::ProviderFailure::new(
                    forge_provider_api::ProviderOperation::TurnStart,
                    forge_provider_api::ProviderFailureKind::Protocol,
                ),
            ));
        }
        self.engine
            .get_or_try_init(|| self.registry.owner(self.owner.clone()))
            .await
    }
}

enum InputDestination {
    Foreground {
        check_owner: Option<crate::provider::ExchangeId>,
    },
    Steering {
        target: SteeringDispatchTarget,
        order: Option<OwnedSemaphorePermit>,
    },
}

impl InputDestination {
    /// Query exact activity only when a prepared receipt could safely reenter the queue.
    fn receipt_activity(
        &self,
        delivery: &SendAttemptState,
    ) -> Result<InputDispatchActivity, OperationFailure> {
        if !matches!(delivery, SendAttemptState::Prepared) {
            return Ok(InputDispatchActivity::Active);
        }
        Ok(match self {
            Self::Foreground { .. } => InputDispatchActivity::Active,
            Self::Steering { target, .. } => {
                if target.parent.is_open() {
                    InputDispatchActivity::Active
                } else {
                    InputDispatchActivity::Idle
                }
            }
        })
    }
}

/// Retain one claimed input from preparation through its final receipt application.
pub(super) struct InputDeliveryRun {
    pub(super) input: InputRevision,
    pub(super) messages: Option<MessageSender>,
    message: InputMessage,
    pending: Option<Arc<crate::storage::pending_messages::PendingMessage>>,
    kind: DeliveryKind,
    work: PreparationWork,
    stage: DeliveryStage,
    observation: InputObservation,
    transition: Option<ExchangeStop>,
    selected: Option<crate::provider::ExchangeId>,
    collected: bool,
    execution: Option<ExecutionPermit>,
    control: Option<OwnedSemaphorePermit>,
    generation: Option<ProviderGenerationPermit>,
    terminal_events: Vec<SessionEvent>,
    destination: InputDestination,
}

impl InputDeliveryRun {
    pub(super) fn direct_task(&self) -> bool {
        self.message.route().is_none()
            && matches!(
                self.message.purpose,
                crate::input::InputPurpose::TaskEntry { .. }
                    | crate::input::InputPurpose::TaskContinuation { .. }
            )
    }

    fn direct_source(&self) -> bool {
        self.pending.is_some()
            || self.direct_task()
            || self.message.route().is_none()
                && matches!(
                    self.message.purpose,
                    crate::input::InputPurpose::QuestionContinuation { .. }
                        | crate::input::InputPurpose::ExplicitQuestionContinuation { .. }
                        | crate::input::InputPurpose::Clarification { .. }
                        | crate::input::InputPurpose::Question { .. }
                )
    }

    pub(super) fn fail_direct_source(
        &self,
        services: &OwnerServices,
    ) -> Result<(), super::input_receipts::InputReceiptError> {
        // A steered task input is a task-change notice; the task's entry is still pending.
        if self.direct_task() && matches!(self.destination, InputDestination::Steering { .. }) {
            return Ok(());
        }
        if self.direct_source() {
            super::input_receipts::fail_direct_source(
                services,
                &self.message.purpose,
                self.input.id.as_str(),
            )?;
        }
        Ok(())
    }

    /// Install identified delivery and owned capabilities before starting preparation I/O.
    pub(super) fn start(
        message: InputMessage,
        execution: ExecutionPermit,
        control: OwnedSemaphorePermit,
        messages: Option<MessageSender>,
        check_owner: Option<crate::provider::ExchangeId>,
        services: &OwnerServices,
    ) -> Self {
        Self::start_preparation(
            message,
            Some(execution),
            control,
            messages,
            services,
            InputDestination::Foreground { check_owner },
        )
    }

    /// Install steering under the same owner preparation and native receipt pipeline as queued prompts.
    pub(super) fn start_steering(
        message: InputMessage,
        control: OwnedSemaphorePermit,
        order: OwnedSemaphorePermit,
        target: SteeringDispatchTarget,
        messages: MessageSender,
        services: &OwnerServices,
    ) -> Self {
        Self::start_preparation(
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

    /// Retain one input's preparation resources before any asynchronous work begins.
    fn start_preparation(
        message: InputMessage,
        execution: Option<ExecutionPermit>,
        control: OwnedSemaphorePermit,
        messages: Option<MessageSender>,
        services: &OwnerServices,
        destination: InputDestination,
    ) -> Self {
        let input = InputRevision {
            id: InputId::new(message.id.clone()).expect("accepted input identities are nonempty"),
            revision: message.revision,
        };
        let compact = matches!(message.purpose, crate::input::InputPurpose::Compact);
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
            .map(QueuedModelSettings::decode)
            .transpose()
            .map_err(|error| OperationFailure::Validation(error.into()))
            .and_then(|selection| {
                selection
                    .filter(|settings| !settings.is_empty())
                    .map(SettingsRun::for_input)
                    .transpose()
                    .map_err(|error| OperationFailure::Validation(error.into()))
            });
        let (work, stage) = match configured {
            Ok(settings) => {
                let observation = services.clone();
                (
                    settings
                        .map(|run| PreparationWork::Settings(Box::new(run)))
                        .unwrap_or(PreparationWork::None),
                    DeliveryStage::Observation {
                        task: tokio::spawn(async move {
                            observation.observe_provider_generation().await
                        }),
                    },
                )
            }
            Err(error) => (PreparationWork::None, DeliveryStage::Rejected(Some(error))),
        };
        Self {
            input,
            messages,
            message,
            pending,
            kind,
            work,
            stage,
            observation: InputObservation::Waiting,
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

    /// Keep configuration effects exclusive only through finite preparation, never through the answer.
    pub(super) fn preparing(&self) -> bool {
        !matches!(
            self.stage,
            DeliveryStage::Foreground { .. }
                | DeliveryStage::Settling { .. }
                | DeliveryStage::Steering { .. }
                | DeliveryStage::Replacement { .. }
                | DeliveryStage::Consumed
        )
    }

    /// Capture an ordinary opening prompt whose preparation has not reached native delivery.
    pub(super) fn preparing_user_prompt(&self) -> Option<&InputRevision> {
        (self.preparing()
            && self.message.is_direct_prompt()
            && matches!(self.destination, InputDestination::Foreground { .. }))
        .then_some(&self.input)
    }

    /// Prevent later input from overtaking this input's initial native handoff.
    pub(super) fn blocks_input_admission(&self) -> bool {
        self.preparing()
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
        if matches!(self.observation, InputObservation::Pending) {
            return std::future::pending().await;
        }
        let event = self.poll_next(foreground).await;
        // The owner can buffer this event while applying other ready facts.
        // Its completed worker must stay unpolled until the event is applied.
        self.observation = InputObservation::Pending;
        event
    }

    /// Observe the current stage once without changing its owner-applied state.
    async fn poll_next(&mut self, foreground: TurnStatus) -> InputDeliveryEvent {
        match &mut self.stage {
            DeliveryStage::Observation { task } => InputDeliveryEvent::Observation(task.await),
            DeliveryStage::Work => match &mut self.work {
                PreparationWork::Settings(run) => InputDeliveryEvent::Settings(run.next().await),
                PreparationWork::Compaction(run) => {
                    InputDeliveryEvent::Compaction(run.next().await)
                }
                PreparationWork::None => InputDeliveryEvent::Ready,
            },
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

    /// Release preparation only after this input's exact foreground work confirms native handoff.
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
        broker: &mut HarnessBroker,
        services: &OwnerServices,
        receipts: &mut InputReceipts,
        admission: InputEffectAdmission,
    ) -> Result<InputDeliveryProgress, OperationFailure> {
        let can_commit = admission.can_commit;
        self.observation = InputObservation::Waiting;
        match event {
            InputDeliveryEvent::Observation(result) => {
                self.stage = DeliveryStage::Consumed;
                self.generation = Some(result.map_err(OperationFailure::JobObservationLost)?);
                if !can_commit {
                    return Err(OperationFailure::StorageUncommitted);
                }
                if let Some(reason) = self.steering_block_reason(services)? {
                    return self.finish_unprepared_steering(reason, services);
                }
                if let Some(reason) = self.interruption(services, admission.owner_closed)? {
                    return self.finish_interrupted(reason, None, receipts, services);
                }
                self.stage = DeliveryStage::Work;
                if matches!(self.work, PreparationWork::None) {
                    self.after_settings(services);
                }
                Ok(InputDeliveryProgress::waiting())
            }
            InputDeliveryEvent::Settings(event) => {
                let PreparationWork::Settings(run) = &mut self.work else {
                    unreachable!("settings fact belongs to input settings preparation")
                };
                if admission.owner_closed && can_commit && run.can_abandon_before_apply(&event) {
                    return self.finish_interrupted(
                        InputAbandonment::Shutdown,
                        None,
                        receipts,
                        services,
                    );
                }
                match run.update(event, broker, can_commit)? {
                    SettingsProgress::Waiting => Ok(InputDeliveryProgress::waiting()),
                    SettingsProgress::Collect(children) => {
                        self.collect(children, services);
                        Ok(InputDeliveryProgress::waiting())
                    }
                    SettingsProgress::WriteScope => {
                        unreachable!("queued model settings cannot change access")
                    }
                    SettingsProgress::Committed { mut updates } => {
                        let configured = broker
                            .owner_finish_configuration(None, None, None)
                            .map_err(OperationFailure::Domain)?;
                        updates.extend(configured.delivery.into_updates());
                        self.work = PreparationWork::None;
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
                let PreparationWork::Compaction(run) = &mut self.work else {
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
                match run.update(event, broker, can_commit, self.selected.as_ref())? {
                    CompactionProgress::Collect(children) => {
                        self.collect(children, services);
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
                        let completed = broker
                            .owner_finish_configuration(None, self.selected.as_ref(), None)
                            .map_err(OperationFailure::Domain)?;
                        updates.extend(completed.delivery.into_updates());
                        if !admission.owner_closed
                            && let Some(prompt) = completed.resume
                        {
                            let (publication, stream) = crate::broker::publication::channel();
                            if let Some(transaction) = broker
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
                                self.release_preparation();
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
                    .update(event, foreground, broker, services)?;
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
                            match &mut self.work {
                                PreparationWork::Settings(run) => run.collected(),
                                PreparationWork::Compaction(run) => run.collected(),
                                PreparationWork::None => self.after_settings(services),
                            }
                            if !matches!(self.work, PreparationWork::None) {
                                self.stage = DeliveryStage::Work;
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
                    } => unreachable!("input preparation does not issue user cancellation"),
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
                if let Some(reason) = self.steering_block_reason(services)? {
                    return self.finish_unprepared_steering(reason, services);
                }
                if let Some(reason) = self.interruption(services, admission.owner_closed)? {
                    return self.finish_interrupted(reason, None, receipts, services);
                }
                let provider = self
                    .generation
                    .as_ref()
                    .expect("input preparation owns its generation")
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
                        .map_err(OperationFailure::Domain)?;
                    let attachments = input.attachments().to_vec();
                    (input, attachments)
                } else {
                    let input = match &self.message.purpose {
                        crate::input::InputPurpose::Question {
                            reply,
                            additional_replies,
                            ..
                        } => crate::provider::ProviderInput::question_replies(
                            reply,
                            additional_replies,
                        )
                        .with_attachments(attachments.clone()),
                        crate::input::InputPurpose::Compact => {
                            unreachable!("compaction has no prompt attachments")
                        }
                        crate::input::InputPurpose::Clarification { .. }
                        | crate::input::InputPurpose::User
                        | crate::input::InputPurpose::CheckResult { .. }
                        | crate::input::InputPurpose::ChildResults { .. }
                        | crate::input::InputPurpose::QuestionContinuation { .. }
                        | crate::input::InputPurpose::ExplicitQuestionContinuation { .. }
                        | crate::input::InputPurpose::TaskEntry { .. }
                        | crate::input::InputPurpose::TaskContinuation { .. } => {
                            crate::provider::ProviderInput::from_message(&self.message)
                                .with_attachments(attachments.clone())
                        }
                    };
                    (input, attachments)
                };
                let request = broker
                    .input_submission_request(input, crate::provider::PromptMode::Chat)
                    .map_err(OperationFailure::Domain)?;
                let origin = match &self.message.purpose {
                    crate::input::InputPurpose::TaskEntry { id, .. }
                    | crate::input::InputPurpose::TaskContinuation { id, .. } => {
                        SubmissionOrigin::TaskInput(id.clone())
                    }
                    crate::input::InputPurpose::QuestionContinuation { .. }
                    | crate::input::InputPurpose::ExplicitQuestionContinuation { .. }
                    | crate::input::InputPurpose::Clarification { .. }
                    | crate::input::InputPurpose::Question { .. }
                        if self.direct_source() =>
                    {
                        SubmissionOrigin::QuestionInput(self.input.id.clone())
                    }
                    crate::input::InputPurpose::Compact => {
                        unreachable!("compaction has no prompt submission")
                    }
                    crate::input::InputPurpose::Clarification { .. }
                    | crate::input::InputPurpose::User
                    | crate::input::InputPurpose::CheckResult { .. }
                    | crate::input::InputPurpose::ChildResults { .. }
                    | crate::input::InputPurpose::Question { .. }
                    | crate::input::InputPurpose::QuestionContinuation { .. }
                    | crate::input::InputPurpose::ExplicitQuestionContinuation { .. } => {
                        SubmissionOrigin::QueuedInput(self.input.id.clone())
                    }
                };
                let journal = services.submissions.clone();
                let task = tokio::spawn(async move {
                    journal
                        .persist_input_request(request, provider, origin)
                        .await
                });
                self.stage = DeliveryStage::Receipt { task, attachments };
                Ok(InputDeliveryProgress::waiting())
            }
            InputDeliveryEvent::Receipt(result) => {
                let DeliveryStage::Receipt { attachments, .. } =
                    std::mem::replace(&mut self.stage, DeliveryStage::Consumed)
                else {
                    unreachable!("receipt result belongs to its attachment preparation")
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
                            anyhow::Error::new(error)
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
                        == crate::provider::submission::SubmissionRetirement::Cancelled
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
                            crate::input::InputRoute::Steering
                        } else {
                            crate::input::InputRoute::Turn
                        },
                        services,
                    )
                } else {
                    receipts.apply(
                        InputReceiptFact::Prepared {
                            input: self.input.clone(),
                            submission: submission.clone(),
                        },
                        services,
                    )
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
                    self.release_preparation();
                    self.execution.take();
                    return Ok(InputDeliveryProgress::Waiting {
                        events: Vec::new(),
                        updates: Vec::new(),
                        input,
                    });
                }
                if matches!(self.destination, InputDestination::Steering { .. })
                    && let Some(reason) = self.steering_block_reason(services)?
                {
                    let changed = receipts
                        .apply(
                            InputReceiptFact::Abandoned {
                                submission: submission.receipt_id().clone(),
                                reason,
                            },
                            services,
                        )
                        .map_err(|error| OperationFailure::Domain(error.into()))?;
                    self.release_steering_order(services);
                    return Ok(InputDeliveryProgress::Finished {
                        events: Vec::new(),
                        input: changed,
                        completion: None,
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
                            .expect("steering preparation owns a provider generation")
                            .clone(),
                        _receipt: submission.begin_steering().map_err(|error| {
                            OperationFailure::InputObservation(
                                crate::provider::submission::journal_failure(error),
                            )
                        })?,
                    });
                    let steering = match &message.purpose {
                        crate::input::InputPurpose::Compact => {
                            unreachable!("compaction cannot steer a turn")
                        }
                        crate::input::InputPurpose::TaskEntry {
                            start: Some(start), ..
                        } => crate::provider::SteeringInput::TaskEntry {
                            start: start.clone(),
                            text: message.text,
                            submission: submission.clone(),
                        },
                        crate::input::InputPurpose::TaskEntry { start: None, .. } => {
                            crate::provider::SteeringInput::User {
                                text: message.text,
                                attachments: Vec::new(),
                                submission: Some(submission.clone()),
                            }
                        }
                        crate::input::InputPurpose::Clarification { .. }
                        | crate::input::InputPurpose::User
                        | crate::input::InputPurpose::CheckResult { .. }
                        | crate::input::InputPurpose::ChildResults { .. }
                        | crate::input::InputPurpose::Question { .. }
                        | crate::input::InputPurpose::QuestionContinuation { .. }
                        | crate::input::InputPurpose::ExplicitQuestionContinuation { .. }
                        | crate::input::InputPurpose::TaskContinuation { .. } => {
                            crate::provider::SteeringInput::User {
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
                let (publication, stream) = crate::broker::publication::channel();
                let InputDestination::Foreground { check_owner } = &self.destination else {
                    unreachable!("steering retains its own delivery stage");
                };
                let transaction = broker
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
                self.release_preparation();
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
                    Ok(result)
                        if result.response.error().is_some_and(|error| {
                            matches!(error.code.as_str(), "turn_retracted" | "turn_reconfigured")
                        }) =>
                    {
                        let input = receipts
                            .apply(
                                InputReceiptFact::Abandoned {
                                    submission: submission.receipt_id().clone(),
                                    reason: if result
                                        .response
                                        .error()
                                        .is_some_and(|error| error.code == "turn_reconfigured")
                                    {
                                        InputAbandonment::Reconfigured
                                    } else {
                                        InputAbandonment::Retracted
                                    },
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
                    Ok(result) => (
                        match result.response.error() {
                            None => InputExecutionResult::Completed,
                            Some(error) if error.code == "turn_cancelled" => {
                                InputExecutionResult::Cancelled
                            }
                            Some(error) if error.code == "prompt_refused" => {
                                InputExecutionResult::Refused(error.message.clone())
                            }
                            Some(error) => InputExecutionResult::Failed(error.message.clone()),
                        },
                        result.event,
                    ),
                    Err(error) if error.is::<crate::broker::TurnCancelled>() => {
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
                result.map_err(|_| {
                    OperationFailure::InputObservation(crate::provider::ProviderError::Observation(
                        forge_provider_api::ObservationFailure::LifecycleUnavailable,
                    ))
                })?;
                self.release_steering_order(services);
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
                            Err(crate::provider::ProviderError::NotConsumed),
                            SendAttemptState::Prepared
                        )
                    ) && (matches!(self.message.purpose, crate::input::InputPurpose::User)
                        || self.message.purpose.deliverable_exchange().is_some());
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
                            InputReceiptFact::Abandoned {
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
                let activity = self.destination.receipt_activity(&record.delivery)?;
                // Stop already retired these sends, so their later failures need no notice.
                if let Some(error) = steering_failure
                    && !record.retired_for_stop()
                    && !(matches!(record.delivery, SendAttemptState::Prepared)
                        && matches!(activity, InputDispatchActivity::Idle))
                {
                    events.push(SessionEvent { session_id: services.observer.session_id().into(), event: "provider_event".into(),
                        payload: serde_json::json!({"kind":"error","code":"input_steering_failed","text":error.to_string()}) });
                }
                let input = receipts
                    .apply(
                        InputReceiptFact::Settled {
                            submission: submission.receipt_id().clone(),
                            result: execution,
                            activity,
                        },
                        services,
                    )
                    .map_err(|error| OperationFailure::Domain(error.into()))?;
                if matches!(record.delivery, SendAttemptState::Accepted { .. })
                    && matches!(
                        self.message.purpose,
                        crate::input::InputPurpose::TaskEntry { .. }
                            | crate::input::InputPurpose::TaskContinuation { .. }
                    )
                {
                    events.push(SessionEvent {
                        session_id: services.observer.session_id().into(),
                        event: "session_changed".into(),
                        payload: serde_json::json!({"snapshot":
                            services
                                .observer
                                .publish_resident(broker)
                                .map_err(OperationFailure::Domain)?
                        }),
                    });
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
                            match std::mem::replace(&mut self.stage, DeliveryStage::Consumed) {
                                DeliveryStage::Local => None,
                                DeliveryStage::Replacement { work, response, .. } => {
                                    Some(InputDeliveryCompletion { work, response })
                                }
                                DeliveryStage::Observation { .. }
                                | DeliveryStage::Work
                                | DeliveryStage::Collecting
                                | DeliveryStage::Attachments { .. }
                                | DeliveryStage::Receipt { .. }
                                | DeliveryStage::Foreground { .. }
                                | DeliveryStage::Steering { .. }
                                | DeliveryStage::Settling { .. }
                                | DeliveryStage::Closing
                                | DeliveryStage::Rejected(_)
                                | DeliveryStage::Consumed => unreachable!(
                                    "only local or confirmed replacement input completes here"
                                ),
                            };
                        Ok(InputDeliveryProgress::Finished {
                            events: Vec::new(),
                            input,
                            completion,
                        })
                    }
                    DeliveryStage::Work => {
                        if admission.owner_closed {
                            return self.finish_interrupted(
                                InputAbandonment::Shutdown,
                                None,
                                receipts,
                                services,
                            );
                        }
                        self.after_settings(services);
                        Ok(InputDeliveryProgress::waiting())
                    }
                    DeliveryStage::Observation { .. }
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
    pub(super) fn retain(self) -> RetainedInput {
        let mut completion = None;
        // A consumed send result must not erase the engine needed after a later commit failure.
        let settled_steering = match (&self.destination, &self.stage) {
            (InputDestination::Steering { target, .. }, stage)
                if !matches!(stage, DeliveryStage::Steering { .. }) =>
            {
                target.engine.get().cloned()
            }
            (InputDestination::Foreground { .. }, _) | (InputDestination::Steering { .. }, _) => {
                None
            }
        };
        let mut retained = self
            .transition
            .map(ExchangeStop::into_retained)
            .unwrap_or_else(|| RetainedTransition::configuration(self.control));
        retained.retain_generation(self.generation);
        if let Some(engine) = settled_steering {
            retained.retain_job(tokio::spawn(async move { engine.close().await }));
        }
        match self.work {
            PreparationWork::Settings(run) => {
                if let Some(job) = (*run).into_collection_job() {
                    retained.retain_job(job);
                }
            }
            PreparationWork::Compaction(run) => run.retain(&mut retained),
            PreparationWork::None => {}
        }
        match self.stage {
            DeliveryStage::Observation { task, .. } => {
                retained.retain_job(tokio::spawn(async move {
                    task.await
                        .map(drop)
                        .map_err(|_| crate::provider::ProviderError::MutationUnconfirmed)
                }))
            }
            DeliveryStage::Attachments { task, .. } => {
                retained.retain_job(tokio::spawn(async move {
                    task.await
                        .map(drop)
                        .map_err(|_| crate::provider::ProviderError::MutationUnconfirmed)
                }))
            }
            DeliveryStage::Receipt { task, .. } => retained.retain_job(tokio::spawn(async move {
                task.await
                    .map(drop)
                    .map_err(|_| crate::provider::ProviderError::MutationUnconfirmed)
            })),
            DeliveryStage::Steering { task, flight, .. } => {
                // Fence the captured engine before joining an overdue native send that may need cancellation.
                retained.retain_job(tokio::spawn(async move {
                    let collected = flight.target.fence(&flight.generation).await;
                    let joined = task.await;
                    match (collected, joined) {
                        (Ok(()), Ok(_)) => Ok(()),
                        (Err(error), _) => Err(error),
                        (Ok(()), Err(_)) => {
                            Err(crate::provider::ProviderError::MutationUnconfirmed)
                        }
                    }
                }));
            }
            DeliveryStage::Work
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
        RetainedInput {
            input: self.input,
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
        services: &OwnerServices,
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

    /// Preserve an unsent draft or retire obsolete authority only at its original claim revision.
    fn finish_unprepared_steering(
        &mut self,
        reason: InputAbandonment,
        services: &OwnerServices,
    ) -> Result<InputDeliveryProgress, OperationFailure> {
        let delivery = match reason {
            InputAbandonment::FollowUp
            | InputAbandonment::Paused
            | InputAbandonment::Retracted
            | InputAbandonment::Reconfigured
            | InputAbandonment::Shutdown => Some(InputDelivery::Queued),
            InputAbandonment::Cancelled | InputAbandonment::Superseded => None,
        };
        let input = if self.direct_source() {
            None
        } else {
            services
                .input
                .delivery_if_current(
                    self.input.id.as_str(),
                    InputDeliveryGuard::Claimed(self.input.revision),
                    delivery,
                    None,
                    None,
                )
                .map_err(OperationFailure::Domain)?
        };
        self.release_steering_order(services);
        Ok(InputDeliveryProgress::Finished {
            events: Vec::new(),
            input,
            completion: None,
        })
    }

    /// Settle deliberate preparation interruption without classifying it as failed acceptance.
    fn finish_interrupted(
        &mut self,
        reason: InputAbandonment,
        submission: Option<&Arc<Submission>>,
        receipts: &mut InputReceipts,
        services: &OwnerServices,
    ) -> Result<InputDeliveryProgress, OperationFailure> {
        let input = if let Some(submission) = submission {
            receipts
                .apply(
                    InputReceiptFact::Abandoned {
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
                | InputAbandonment::Reconfigured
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
        self.release_preparation();
        Ok(InputDeliveryProgress::Finished {
            events: Vec::new(),
            input,
            completion: None,
        })
    }

    /// Classify owner-observed interruption before issuing another input effect.
    fn interruption(
        &self,
        services: &OwnerServices,
        owner_closed: bool,
    ) -> Result<Option<InputAbandonment>, OperationFailure> {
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

    /// Reuse root collection without waiting for this input preparation to collect itself.
    fn collect(&mut self, children: ChildCollectionPolicy, services: &OwnerServices) {
        let control = self.control.take().or_else(|| {
            self.transition
                .as_mut()
                .and_then(ExchangeStop::take_control)
        });
        self.transition = Some(ExchangeStop::for_input(
            self.input.clone(),
            children,
            services,
            self.generation.clone(),
            control,
        ));
        self.stage = DeliveryStage::Collecting;
    }

    /// Select local compaction or capture attachments after queued settings have committed.
    fn after_settings(&mut self, services: &OwnerServices) {
        match self.kind {
            DeliveryKind::Compact => {
                self.work = PreparationWork::Compaction(ContextCompactionRun::new());
                self.stage = DeliveryStage::Work;
            }
            DeliveryKind::ConfigurationOnly => self.stage = DeliveryStage::Local,
            DeliveryKind::Prompt => {
                if matches!(self.destination, InputDestination::Foreground { .. })
                    && !self.collected
                {
                    self.collect(ChildCollectionPolicy::Preserve, services);
                    return;
                }
                let workspace = services.input.workspace().to_owned();
                let attachments = self.message.attachments.clone();
                self.stage = DeliveryStage::Attachments {
                    task: tokio::spawn(async move {
                        let selections = attachments
                            .into_iter()
                            .map(serde_json::from_value)
                            .collect::<serde_json::Result<_>>()?;
                        crate::attachment::resolve_selections(&workspace, selections)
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
        steering_failure: Option<crate::provider::ProviderError>,
    ) {
        self.stage = DeliveryStage::Settling {
            submission,
            result,
            events,
            steering_failure,
        };
    }

    /// Release ordering at queue handoff while retaining native receipt and transport ownership.
    fn release_steering_order(&mut self, services: &OwnerServices) {
        if let InputDestination::Steering { order, .. } = &mut self.destination
            && order.take().is_some()
        {
            services.input.changed.notify_one();
        }
    }

    /// Release preparation-only gates before native foreground or continuation dispatch.
    fn release_preparation(&mut self) {
        self.transition.take();
        self.control.take();
        self.generation.take();
    }
}

/// Retain failed internal input work until actual collection and owner-side fact application.
pub(super) struct RetainedInput {
    pub(super) input: InputRevision,
    pub(super) messages: Option<MessageSender>,
    pub(super) retained: RetainedTransition,
    pub(super) execution: Option<ExecutionPermit>,
    pub(super) completion: Option<InputDeliveryCompletion>,
    pub(super) terminal_events: Vec<SessionEvent>,
}

/// Retain response-only publications after an internal replacement's dispatch is confirmed.
pub(super) struct InputDeliveryCompletion {
    pub(super) work: uuid::Uuid,
    pub(super) response: oneshot::Receiver<anyhow::Result<DispatchResult>>,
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
    pub(super) completion: oneshot::Sender<anyhow::Result<DispatchResult>>,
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

/// Correlate a retained input job or preparation stage with its unique delivery owner.
pub(super) enum InputDeliveryEvent {
    Observation(Result<ProviderGenerationPermit, tokio::task::JoinError>),
    Settings(SettingsEvent),
    Compaction(CompactionEvent),
    Transition(TransitionEvent),
    Attachments(
        Result<anyhow::Result<Vec<crate::attachment::InputAttachment>>, tokio::task::JoinError>,
    ),
    Receipt(
        Result<Result<Arc<Submission>, crate::provider::ProviderError>, tokio::task::JoinError>,
    ),
    Foreground(Result<anyhow::Result<DispatchResult>, oneshot::error::RecvError>),
    /// Observe steering completion independently of its selected queue's earlier handoff.
    Steered(Result<Result<(), crate::provider::ProviderError>, tokio::task::JoinError>),
    /// Release serial admission once the captured queue owns this steering input.
    SteeringQueued(Result<(), tokio::sync::watch::error::RecvError>),
    SendSettled,
    Ready,
}

impl InputDeliveryEvent {
    /// Get a finite event name without input text, settings values, or native tokens.
    pub(super) fn name(&self) -> &'static str {
        match self {
            Self::Observation(_) => "input_generation_observed",
            Self::Settings(event) => event.name(),
            Self::Compaction(event) => event.name(),
            Self::Transition(event) => event.name(),
            Self::Attachments(_) => "input_attachments_prepared",
            Self::Receipt(_) => "input_receipt_prepared",
            Self::Foreground(_) => "input_foreground_settled",
            Self::Steered(_) => "input_steering_settled",
            Self::SteeringQueued(_) => "input_steering_queued",
            Self::SendSettled => "input_send_settled",
            Self::Ready => "input_preparation_ready",
        }
    }
}

enum DeliveryKind {
    Prompt,
    ConfigurationOnly,
    Compact,
}

enum InputObservation {
    Waiting,
    Pending,
}
enum PreparationWork {
    Settings(Box<SettingsRun>),
    Compaction(ContextCompactionRun),
    None,
}

/// Retain the actual send's generation and receipt flight, independently of any waiting observer.
struct SteeringFlight {
    target: SteeringDispatchTarget,
    generation: ProviderGenerationPermit,
    _receipt: crate::provider::submission::SubmissionFlight,
}

enum DeliveryStage {
    Observation {
        task: JoinHandle<ProviderGenerationPermit>,
    },
    Work,
    Collecting,
    Attachments {
        task: JoinHandle<anyhow::Result<Vec<crate::attachment::InputAttachment>>>,
    },
    Receipt {
        task: JoinHandle<Result<Arc<Submission>, crate::provider::ProviderError>>,
        attachments: Vec<crate::attachment::InputAttachment>,
    },
    Foreground {
        work: uuid::Uuid,
        response: oneshot::Receiver<anyhow::Result<DispatchResult>>,
        submission: Arc<Submission>,
        confirmed: bool,
    },
    Steering {
        task: JoinHandle<Result<(), crate::provider::ProviderError>>,
        submission: Arc<Submission>,
        queued: Option<tokio::sync::watch::Receiver<bool>>,
        flight: Arc<SteeringFlight>,
    },
    Settling {
        submission: Arc<Submission>,
        result: InputExecutionResult,
        events: Vec<SessionEvent>,
        steering_failure: Option<crate::provider::ProviderError>,
    },
    Replacement {
        work: uuid::Uuid,
        response: oneshot::Receiver<anyhow::Result<DispatchResult>>,
        confirmed: bool,
    },
    Local,
    /// Publish retained preparation facts before returning the unsent input to the queue.
    Closing,
    Rejected(Option<OperationFailure>),
    Consumed,
}
