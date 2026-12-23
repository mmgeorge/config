//! Select messages and claim delivery from the session queue.

use super::*;
use crate::session::input::{
    InputIntent, InputMessage, InputPurpose, InputRoute, SteeringInputKind,
};
use crate::session::receipts::ExecutionPermit;
use tokio::sync::OwnedSemaphorePermit;

/// Retain a selected input and its control permit until the runner claims it.
pub(super) struct SelectedMessage {
    /// The exact revision rechecked before dispatch.
    pub(super) input: InputRevision,
    /// Input taken from a question, task or check outside the composer queue.
    pub(super) direct: Option<InputMessage>,
    /// Keep control ahead of provider generation acquisition.
    pub(super) control: OwnedSemaphorePermit,
}

impl Session {
    /// Select and claim a message using the current session state.
    pub(super) async fn schedule_next_message(
        &mut self,
        messages: &MessageSender,
        env: &RunnerContext,
        state: &mut RunnerState,
        step: u64,
    ) -> Result<ScheduleResult, ScheduleError> {
        let session_state = &env.session_state;
        let checks_pending = state.checks_pending();
        let context = env.context(step);
        let OwnerUpdateContext {
            services,
            session,
            step,
        } = context;
        use crate::session::input::{InputQueuePolicy, PendingInput, select_pending_input};
        // Preserve caller command ordering before acquiring an internal delivery lane.
        if self.message_delivery_blocked(state, services) || !foreground_accepts_steering(state) {
            return Ok(ScheduleResult::Waiting);
        }
        let Ok(control) = services.control.clone().try_acquire_owned() else {
            return Ok(ScheduleResult::Waiting);
        };

        // Consume normalized observations before selecting from the current queue.
        let mut session_state = session_state.lock().await;
        let view = session_state
            .owner_control_view()
            .map_err(ScheduleError::Queue)?;
        for event in view.events {
            if let Err(error) = retain_publication(event, Some(messages), services, session, step) {
                tracing::warn!(session, step, %error, "owner control publication failed");
            }
        }
        let ready = services
            .observer
            .input_readiness()
            .map_err(ScheduleError::Queue)?;
        let receiver_open = session_state
            .parent_input
            .capture()
            .is_some_and(|parent| parent.is_open());
        let checks_running =
            checks_pending || ready.checks_running || view.waiting_for_deliverables;
        let policy =
            if checks_running || services.execution.available_permits() == 0 && receiver_open {
                InputQueuePolicy::AllowSteering
            } else {
                InputQueuePolicy::Ordered
            };
        let at_task_boundary =
            matches!(policy, InputQueuePolicy::Ordered) && view.selection.is_none();
        let reply_scope = if receiver_open
            && services.execution.available_permits() == 0
            && services
                .observer
                .native_steer_supported()
                .map_err(ScheduleError::Queue)?
        {
            view.steering_scope.as_ref()
        } else {
            None
        };
        let snapshot = services.input.snapshot().map_err(ScheduleError::Queue)?;
        let queued = select_pending_input(&snapshot, &services.questions, policy)?;
        let queue_empty = matches!(queued, PendingInput::Empty);
        let queued = match queued {
            PendingInput::Ready(message) => Some(message),
            PendingInput::Empty | PendingInput::Waiting => None,
            PendingInput::WaitExecution if reply_scope.is_some() => None,
            PendingInput::WaitExecution
                if services.execution.available_permits() > 0 && view.selection.is_some() =>
            {
                None
            }
            PendingInput::WaitExecution if checks_running => {
                return Ok(ScheduleResult::Waiting);
            }
            PendingInput::WaitExecution => return Ok(ScheduleResult::WaitForTurn),
        };
        let after_steers = queued.is_none_or(|message| {
            message.purpose.is_composer_input() && !message.is_direct_prompt()
        });
        let reply_turn_available = !checks_running && services.execution.available_permits() > 0;
        let reply = if after_steers && (reply_scope.is_some() || reply_turn_available) {
            let reply =
                crate::session::question_input::pending_reply(services, reply_scope, |id| {
                    self.inputs
                        .steering
                        .keys()
                        .any(|input| input.as_str() == id)
                })
                .map_err(ScheduleError::Queue)?;
            if reply.is_none() && reply_turn_available {
                crate::session::question_input::pending_clarification(services)
                    .map_err(ScheduleError::Queue)?
            } else {
                reply
            }
        } else {
            None
        };
        let direct = if reply.is_some() {
            reply
        } else if at_task_boundary && after_steers {
            let continuation =
                crate::session::question_input::pending_continuation(services, &snapshot)
                    .map_err(ScheduleError::Queue)?;
            if continuation.is_some() {
                continuation
            } else {
                let current = services.tasks.current().map_err(ScheduleError::Queue)?;
                crate::session::task_input::pending(services, current.as_ref(), &snapshot)?
            }
        } else {
            None
        };
        let Some(message) = direct.as_ref().or(queued) else {
            return Ok(if queue_empty {
                ScheduleResult::QueueEmpty
            } else {
                ScheduleResult::Waiting
            });
        };
        if !crate::session::question_input::delivery_is_current(services, message, direct.is_some())
            .map_err(ScheduleError::Queue)?
        {
            return Ok(ScheduleResult::Waiting);
        }
        let input = crate::session::command::InputRevision {
            id: crate::session::command::InputId::new(message.id.clone())
                .map_err(|error| ScheduleError::Queue(error.into()))?,
            revision: message.revision,
        };

        // Use a turn when execution is free and a steer when the current turn can accept one.
        let execution = match services.execution.clone().try_acquire_owned() {
            Ok(execution) => {
                let gates = crate::session::input::InputReadiness {
                    checks_running,
                    ..ready
                };
                if !gates.can_start_turn(message) {
                    return Ok(ScheduleResult::Waiting);
                }
                if message.purpose.is_composer_input()
                    && !(view.waiting_for_deliverables
                        && message.steering_kind()
                            == Some(crate::session::input::SteeringInputKind::User))
                    && session_state
                        .exchange_waits_for_deliverables()
                        .map_err(ScheduleError::Queue)?
                {
                    return Ok(ScheduleResult::Waiting);
                }
                Some(execution)
            }
            Err(tokio::sync::TryAcquireError::Closed) => return Ok(ScheduleResult::Waiting),
            Err(tokio::sync::TryAcquireError::NoPermits) => {
                if !receiver_open || !steering_input_eligible(message, services, direct.is_some())?
                {
                    return Ok(ScheduleResult::WaitForTurn);
                }
                None
            }
        };
        drop(session_state);
        let selected = SelectedMessage {
            input,
            direct,
            control,
        };
        let claimed = match execution {
            Some(execution) => {
                self.start_turn(selected, execution, messages, env, state, step)
                    .await?
            }
            None => {
                self.steer_turn(selected, messages, env, state, step)
                    .await?
            }
        };
        Ok(schedule_result(claimed))
    }

    /// Claim the selected message for a new turn after checking its current authority.
    pub(super) async fn start_turn(
        &mut self,
        selected: SelectedMessage,
        execution: ExecutionPermit,
        output: &MessageSender,
        env: &RunnerContext,
        state: &mut RunnerState,
        step: u64,
    ) -> Result<bool, ScheduleError> {
        let services = &env.services;
        let SelectedMessage {
            input,
            direct,
            control,
        } = selected;
        if self.message_delivery_blocked(state, services)
            || self.inputs.prompt.is_some()
            || !self.inputs.steering.is_empty()
        {
            return Ok(false);
        }
        let (message, check_owner) = if let Some(selected) = direct {
            let Some(current) = self
                .current_direct_message(&selected, &input, output, env, state, step)
                .await?
            else {
                return Ok(false);
            };
            (current, None)
        } else {
            let Some(claim) = self
                .claim_queued_message(&input, output, env, state, step)
                .await?
            else {
                return Ok(false);
            };
            claim
        };
        services.cancellation.arm();
        self.inputs.prompt = Some(InputSend::start(
            message,
            execution,
            control,
            Some(output.clone()),
            check_owner,
            services,
        ));
        Ok(true)
    }

    /// Claim the same queued revision once its route and authority are current.
    async fn claim_queued_message(
        &mut self,
        input: &InputRevision,
        output: &MessageSender,
        env: &RunnerContext,
        state: &mut RunnerState,
        step: u64,
    ) -> Result<Option<(InputMessage, Option<crate::session::provider::ExchangeId>)>, ScheduleError>
    {
        let RunnerContext {
            session_state,
            services,
            session_id: session,
        } = env;
        let snapshot = services.input.snapshot().map_err(ScheduleError::Queue)?;
        let Some(message) = snapshot
            .messages
            .iter()
            .find(|message| message.id == input.id.as_str() && message.revision == input.revision)
        else {
            return Ok(None);
        };
        if !crate::session::input::input_purpose_is_current(
            &services.tasks,
            &services.questions,
            &message.purpose,
            &services.root,
            services.observer.session_id(),
        )
        .map_err(ScheduleError::Authority)?
        {
            return Ok(None);
        }
        let ready = services
            .observer
            .input_readiness()
            .map_err(ScheduleError::Queue)?;
        if !ready.can_start_turn(message) {
            return Ok(None);
        }
        let check_owner = if message.purpose.is_composer_input() {
            match session_state
                .lock()
                .await
                .exchange_waiting_for_deliverables()
                .map_err(ScheduleError::Queue)?
            {
                None => None,
                Some(owner)
                    if state.foreground.is_none()
                        && message.steering_kind() == Some(SteeringInputKind::User) =>
                {
                    Some(owner)
                }
                Some(_) => return Ok(None),
            }
        } else {
            None
        };
        if message.intent == InputIntent::Queue {
            let view = session_state
                .lock()
                .await
                .owner_control_view()
                .map_err(ScheduleError::Queue)?;
            publish_input_events(view.events, Some(output), services, session, input, step);
        }
        let claim = if check_owner.is_some() {
            services
                .input
                .claim_steering_turn(input.id.as_str(), input.revision)
        } else {
            services
                .input
                .claim(input.id.as_str(), input.revision, InputRoute::Turn)
        }
        .map_err(ScheduleError::Queue)?;
        let Some(claim) = claim else {
            return Ok(None);
        };
        if let Some(update) = claim.update {
            publish_input_observation(update, Some(output), services, session, step);
        }
        Ok(Some((claim.message, check_owner)))
    }

    /// Re-read committed task, check, or question work after obtaining the turn permit.
    async fn current_direct_message(
        &mut self,
        selected: &InputMessage,
        input: &InputRevision,
        output: &MessageSender,
        env: &RunnerContext,
        state: &mut RunnerState,
        step: u64,
    ) -> Result<Option<InputMessage>, ScheduleError> {
        use crate::session::question_input;
        let RunnerContext {
            session_state,
            services,
            session_id: session,
        } = env;
        let mut session_state = session_state.lock().await;
        let view = session_state
            .owner_control_view()
            .map_err(ScheduleError::Queue)?;
        let open = view.selection.is_some();
        publish_input_events(view.events, Some(output), services, session, input, step);
        if !matches!(selected.purpose, InputPurpose::CheckResult { .. })
            && (state.checks_pending()
                || open
                    && !matches!(
                        selected.purpose,
                        InputPurpose::Question { .. } | InputPurpose::Clarification { .. }
                    ))
        {
            return Ok(None);
        }
        let snapshot = services.input.snapshot().map_err(ScheduleError::Queue)?;
        let current = match &selected.purpose {
            InputPurpose::CheckResult { exchange_id, .. } => {
                if session_state.waiting_exchange_id() != Some(exchange_id.as_str()) {
                    return Ok(None);
                }
                crate::session::deliverable::pending(services, exchange_id, None, |_| false)
                    .map_err(ScheduleError::Queue)?
            }
            InputPurpose::Question { .. } => {
                question_input::pending_reply(services, None, |_| false)
                    .map_err(ScheduleError::Queue)?
            }
            InputPurpose::Clarification { .. } => {
                question_input::pending_clarification(services).map_err(ScheduleError::Queue)?
            }
            InputPurpose::QuestionContinuation { .. }
            | InputPurpose::ExplicitQuestionContinuation { .. } => {
                question_input::pending_continuation(services, &snapshot)
                    .map_err(ScheduleError::Queue)?
            }
            _ => {
                let task = services.tasks.current().map_err(ScheduleError::Queue)?;
                crate::session::task_input::pending(services, task.as_ref(), &snapshot)?
            }
        };
        let Some(current) = current.filter(|current| current.id == selected.id) else {
            return Ok(None);
        };
        let is_current = question_input::delivery_is_current(services, &current, true)
            .map_err(ScheduleError::Queue)?;
        Ok(is_current.then_some(current))
    }

    /// Claim one message for the captured live turn.
    pub(super) async fn steer_turn(
        &mut self,
        selected: SelectedMessage,
        output: &MessageSender,
        env: &RunnerContext,
        state: &mut RunnerState,
        step: u64,
    ) -> Result<bool, ScheduleError> {
        let RunnerContext {
            session_state,
            services,
            session_id: session,
        } = env;
        let SelectedMessage {
            input,
            direct,
            control,
        } = selected;
        if self.message_delivery_blocked(state, services)
            || !foreground_accepts_steering(state)
            || self.inputs.steering.len() >= crate::session::provider::SteeringLane::CAPACITY
            || self.inputs.steering.contains_key(&input.id)
        {
            return Ok(false);
        }
        let Ok(order) = self.inputs.order.clone().try_acquire_owned() else {
            return Ok(false);
        };
        let store = &services.input;
        let snapshot = store.snapshot().map_err(ScheduleError::Queue)?;
        let outbox_reply = direct.is_some();
        let Some(message) = direct.or_else(|| {
            snapshot.messages.into_iter().find(|message| {
                message.id == input.id.as_str() && message.revision == input.revision
            })
        }) else {
            return Ok(false);
        };
        if !steering_input_eligible(&message, services, outbox_reply)?
            || snapshot.suspended
                && !outbox_reply
                && !matches!(
                    message.purpose,
                    InputPurpose::Question { .. } | InputPurpose::Clarification { .. }
                )
            || *services.cancellation.subscribe().borrow()
        {
            return Ok(false);
        }
        if !crate::session::question_input::delivery_is_current(services, &message, outbox_reply)
            .map_err(ScheduleError::Queue)?
        {
            return Ok(false);
        }
        let mut session_state = session_state.lock().await;
        let Some(parent) = session_state
            .parent_input
            .capture()
            .filter(crate::session::provider::SteeringTarget::is_open)
        else {
            return Ok(false);
        };
        if let InputPurpose::CheckResult { exchange_id, .. } = &message.purpose
            && parent
                .exchange()
                .is_none_or(|owner| owner.as_str() != exchange_id)
        {
            return Ok(false);
        }
        let view = session_state
            .owner_control_view()
            .map_err(ScheduleError::Queue)?;
        publish_input_events(view.events, Some(output), services, session, &input, step);
        let target = SteeringRoute::parent(
            parent,
            session_state.execution_registry(),
            crate::session::provider::ThreadOwner::root(session),
        );
        let (message, update) = if outbox_reply {
            (message, None)
        } else {
            let Some(claim) = store
                .claim(input.id.as_str(), input.revision, InputRoute::Steering)
                .map_err(ScheduleError::Queue)?
            else {
                return Ok(false);
            };
            (claim.message, claim.update)
        };
        self.inputs.steering.insert(
            input.id.clone(),
            InputSend::start_steering(message, control, order, target, output.clone(), services),
        );
        if let Some(update) = update {
            publish_input_observation(update, Some(output), services, session, step);
        }
        Ok(true)
    }

    /// Check whether command ownership or retained delivery blocks accepting a message.
    pub(super) fn message_delivery_blocked(
        &self,
        state: &RunnerState,
        services: &ExecutionServices,
    ) -> bool {
        state.command.is_some()
            || state.staged_turn.is_some()
            || self.inbox.receiver.is_closed()
            || self.inbox.commands.has_pending()
            || services.binding_lost()
            || services.tasks.configuration_is_uncertain()
            || self.inbox.commands.storage_unavailable()
            || self
                .inputs
                .prompt
                .as_ref()
                .is_some_and(InputSend::blocks_next_send)
            || !matches!(self.execution_state, ExecutionState::Ready)
    }
}

fn schedule_result(started: bool) -> ScheduleResult {
    if started {
        ScheduleResult::Started
    } else {
        ScheduleResult::Waiting
    }
}

fn foreground_accepts_steering(state: &RunnerState) -> bool {
    state
        .foreground
        .as_ref()
        .is_none_or(|turn| turn.transaction.accepts_steering())
}

/// Verify that the message can join a running turn.
fn steering_input_eligible(
    message: &InputMessage,
    services: &ExecutionServices,
    outbox_reply: bool,
) -> Result<bool, ScheduleError> {
    use crate::session::input::InputDelivery;
    if message.steering_kind().is_none()
        || message.delivery() != InputDelivery::Queued
        || message.reservation().is_some()
    {
        return Ok(false);
    }
    Ok(match &message.purpose {
        InputPurpose::User => true,
        InputPurpose::CheckResult { .. } => services
            .observer
            .native_steer_supported()
            .map_err(ScheduleError::Queue)?,
        InputPurpose::Question { task_id, .. } => {
            let task = services.tasks.current().map_err(ScheduleError::Queue)?;
            outbox_reply && task_id.is_none()
                || task.as_ref().map(|task| task.id.as_str()) == task_id.as_deref()
        }
        _ => false,
    })
}
