//! Select queued input and claim its current revision before sending.

use super::*;
use futures_util::StreamExt;
use crate::session::input::{
    InputIntent, InputMessage, InputKind, InputRoute,
};
use crate::session::provider_slot::ProviderPermit;
use forge_exchange::input::SteeringPriority;
use tokio::sync::OwnedSemaphorePermit;

/// Keep the command permit until the session claims this input.
pub(super) struct SelectedMessage {
    /// Input revision to recheck before sending.
    pub(super) input: InputRevision,
    /// Input taken from a question, task or check outside the composer queue.
    pub(super) direct: Option<InputMessage>,
    /// Hold the command permit before requesting a provider slot.
    pub(super) command_permit: OwnedSemaphorePermit,
}

impl SessionLoop {
    /// Select and claim the next eligible input.
    pub(super) async fn schedule_next_message(
        &mut self,
        env: &SessionContext,
        step: u64,
    ) -> Result<ScheduleResult, ScheduleError> {
        let SessionContext {
            live,
            services,
            session_id: session,
        } = env;
        let view = &services.view;
        use crate::session::input::{InputQueuePolicy, PendingInput, select_pending_input};
        // Accept queued commands before claiming input.
        if self.input_blocked(services) || !accepts_steering(self) {
            return Ok(ScheduleResult::Waiting);
        }
        let Ok(command_permit) = services.command_lock.clone().try_acquire_owned() else {
            return Ok(ScheduleResult::Waiting);
        };

        // Apply provider events before selecting the next input.
        let mut live = live.lock().await;
        let events = live.drain_session_events().map_err(ScheduleError::Queue)?;
        let exchange = live.current_exchange().map_err(ScheduleError::Queue)?;
        let waiting_for_checks = live.waiting_for_checks(exchange.as_deref()).map_err(ScheduleError::Queue)?;
        for event in events {
            if let Err(error) = services.editor.send(event) {
                tracing::warn!(session, step, %error, "failed to publish pending session event");
            }
        }
        let ready = view
            .input_readiness()
            .map_err(ScheduleError::Queue)?;
        let receiver_open = live
            .parent_input
            .capture()
            .is_some_and(|parent| parent.is_open());
        let checks_running = ready.checks_running || waiting_for_checks;
        let policy =
            if checks_running || services.provider_slot.available_permits() == 0 && receiver_open {
                InputQueuePolicy::AllowSteering
            } else {
                InputQueuePolicy::Ordered
            };
        let at_task_boundary =
            matches!(policy, InputQueuePolicy::Ordered) && exchange.is_none();
        let reply_scope = if receiver_open
            && services.provider_slot.available_permits() == 0
            && view
                .native_steer_supported()
                .map_err(ScheduleError::Queue)?
        {
            exchange.as_ref().filter(|_| !waiting_for_checks)
                .and_then(|exchange| exchange.turn.last())
                .map(|turn| &turn.provider().scope)
        } else {
            None
        };
        let snapshot = view.input.snapshot().map_err(ScheduleError::Queue)?;
        let queued = select_pending_input(&snapshot, &view.questions, policy)?;
        let queue_empty = matches!(queued, PendingInput::Empty);
        let queued = match queued {
            PendingInput::Ready(message) => Some(message),
            PendingInput::Empty | PendingInput::Waiting => None,
            PendingInput::WaitExecution if reply_scope.is_some() => None,
            PendingInput::WaitExecution
                if services.provider_slot.available_permits() > 0 && exchange.is_some() =>
            {
                None
            }
            PendingInput::WaitExecution if checks_running => {
                return Ok(ScheduleResult::Waiting);
            }
            PendingInput::WaitExecution => return Ok(ScheduleResult::WaitForTurn),
        };
        let after_steers = queued.is_none_or(|message| {
            message.kind.is_composer_input() && !message.is_direct_prompt()
        });
        let reply_turn_available = !checks_running && services.provider_slot.available_permits() > 0;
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
            let follow_up =
                crate::session::question_input::pending_follow_up(services, &snapshot)
                    .map_err(ScheduleError::Queue)?;
            if follow_up.is_some() {
                follow_up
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
        if !services.can_send(message, direct.is_some())
            .map_err(ScheduleError::Queue)?
        {
            return Ok(ScheduleResult::Waiting);
        }
        let input = InputRevision::from(message);

        // Use a turn when execution is free and a steer when the current turn can accept one.
        let provider_permit = match services.provider_slot.try_acquire() {
            Ok(provider_permit) => {
                let gates = crate::session::input::InputReadiness {
                    checks_running,
                    ..ready
                };
                if !gates.can_start_turn(message) {
                    return Ok(ScheduleResult::Waiting);
                }
                if message.kind.is_composer_input()
                    && !(waiting_for_checks
                        && message.steering_priority() == Some(SteeringPriority::User))
                    && live
                        .exchange_awaiting_checks()
                        .map_err(ScheduleError::Queue)?
                        .is_some()
                {
                    return Ok(ScheduleResult::Waiting);
                }
                Some(provider_permit)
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
        drop(exchange);
        drop(live);
        let selected = SelectedMessage {
            input,
            direct,
            command_permit,
        };
        let claimed = match provider_permit {
            Some(provider_permit) => {
                self.start_turn(selected, provider_permit, env, step)
                    .await?
            }
            None => {
                self.steer_turn(selected, env, step)
                    .await?
            }
        };
        Ok(schedule_result(claimed))
    }

    /// Claim the message only if its task, question or prompt is still current.
    pub(super) async fn start_turn(
        &mut self,
        selected: SelectedMessage,
        provider_permit: ProviderPermit,
        env: &SessionContext,
        step: u64,
    ) -> Result<bool, ScheduleError> {
        let services = &env.services;
        let SelectedMessage {
            input,
            direct,
            command_permit,
        } = selected;
        if self.input_blocked(services)
            || self.inputs.prompt.is_some()
            || !self.inputs.steering.is_empty()
        {
            return Ok(false);
        }
        let (message, check_scope_id) = if let Some(selected) = direct {
            let Some(current) = self
                .current_direct_message(&selected, &input, env, step)
                .await?
            else {
                return Ok(false);
            };
            (current, None)
        } else {
            let Some(claim) = self
                .claim_queued_message(&input, env, step)
                .await?
            else {
                return Ok(false);
            };
            claim
        };
        services.cancellation.arm();
        self.inputs.prompt = Some(InputSend::start(
            message,
            provider_permit,
            command_permit,
            check_scope_id,
            services,
        ));
        Ok(true)
    }

    /// Claim the same queued revision once its turn can start.
    async fn claim_queued_message(
        &mut self,
        input: &InputRevision,
        env: &SessionContext,
        step: u64,
    ) -> Result<Option<(InputMessage, Option<crate::session::provider::ExchangeId>)>, ScheduleError>
    {
        let SessionContext {
            live,
            services,
            session_id: session,
        } = env;
        let snapshot = services.view.input.snapshot().map_err(ScheduleError::Queue)?;
        let Some(message) = snapshot
            .messages
            .iter()
            .find(|message| message.id == input.id && message.revision == input.revision)
        else {
            return Ok(None);
        };
        if !services.can_send(message, false).map_err(ScheduleError::Input)?
        {
            return Ok(None);
        }
        let ready = services
            .view
            .input_readiness()
            .map_err(ScheduleError::Queue)?;
        if !ready.can_start_turn(message) {
            return Ok(None);
        }
        let check_scope_id = if message.kind.is_composer_input() {
            match live
                .lock()
                .await
                .exchange_awaiting_checks()
                .map_err(ScheduleError::Queue)?
            {
                None => None,
                Some(selected_exchange)
                    if self.scheduled_input.is_none()
                        && message.steering_priority() == Some(SteeringPriority::User) =>
                {
                    Some(selected_exchange)
                }
                Some(_) => return Ok(None),
            }
        } else {
            None
        };
        if message.intent == InputIntent::Queue {
            let events = live
                .lock()
                .await
                .drain_session_events()
                .map_err(ScheduleError::Queue)?;
            if let Err(error) = services.editor.send_batch(events) {
                tracing::warn!(session, step, revision = input.revision, %error, "could not send events before scheduling input");
            }
        }
        let claim = if check_scope_id.is_some() {
            services.view
                .input
                .claim_steering_turn(input.id.as_str(), input.revision)
        } else {
            services.view
                .input
                .claim(input.id.as_str(), input.revision, InputRoute::Turn)
        }
        .map_err(ScheduleError::Queue)?;
        let Some(claim) = claim else {
            return Ok(None);
        };
        if let Some(update) = claim.update {
            if let Err(error) = services.editor.send_input_update(&update) {
                tracing::warn!(session, step, %error, "could not send input queue change");
            }
        }
        Ok(Some((claim.message, check_scope_id)))
    }

    /// Recheck the task, check or question after acquiring the turn permit.
    async fn current_direct_message(
        &mut self,
        selected: &InputMessage,
        input: &InputRevision,
        env: &SessionContext,
        step: u64,
    ) -> Result<Option<InputMessage>, ScheduleError> {
        use crate::session::question_input;
        let SessionContext {
            live,
            services,
            session_id: session,
        } = env;
        let mut live = live.lock().await;
        let events = live.drain_session_events().map_err(ScheduleError::Queue)?;
        let open = live.current_exchange().map_err(ScheduleError::Queue)?.is_some();
        if let Err(error) = services.editor.send_batch(events) {
            tracing::warn!(session, step, revision = input.revision, %error, "could not send events before scheduling input");
        }
        if !matches!(selected.kind, InputKind::CheckResult { .. })
            && open
            && !matches!(
                selected.kind,
                InputKind::Question { .. } | InputKind::Clarification { .. }
            )
        {
            return Ok(None);
        }
        let snapshot = services.view.input.snapshot().map_err(ScheduleError::Queue)?;
        let current = match &selected.kind {
            InputKind::CheckResult { exchange_id, .. } => {
                if live.waiting_exchange_id() != Some(exchange_id.as_str()) {
                    return Ok(None);
                }
                services.pending_check_result(exchange_id, None, |_| false)
                    .map_err(ScheduleError::Queue)?
            }
            InputKind::Question { .. } => {
                question_input::pending_reply(services, None, |_| false)
                    .map_err(ScheduleError::Queue)?
            }
            InputKind::Clarification { .. } => {
                question_input::pending_clarification(services).map_err(ScheduleError::Queue)?
            }
            InputKind::QuestionFollowUp { .. } => {
                question_input::pending_follow_up(services, &snapshot)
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
        let is_current = services.can_send(&current, true)
            .map_err(ScheduleError::Queue)?;
        Ok(is_current.then_some(current))
    }

    /// Ask the provider to wrap up if it accepts steering. The new goal stays queued either way.
    pub(super) async fn ask_provider_to_wrap_up(
        &mut self,
        env: &SessionContext,
        message: InputMessage,
        permit: OwnedSemaphorePermit,
    ) {
        let services = &env.services;
        if !services.editor.is_attached()
            || !matches!(self.provider_state, ProviderState::Ready)
            || !services.view.native_steer_supported().unwrap_or(false)
        {
            return;
        }
        let Some(order) = self.inputs.steering_permit(&message.id) else {
            return;
        };
        let Some(target) = env.live.lock().await.steering_route(&message.kind) else {
            return;
        };
        self.inputs.steering.insert(
            message.id.clone(),
            InputSend::start_steering(message, permit, order, target, services),
        );
    }

    /// Claim one message for the captured live turn.
    pub(super) async fn steer_turn(
        &mut self,
        selected: SelectedMessage,
        env: &SessionContext,
        step: u64,
    ) -> Result<bool, ScheduleError> {
        let SessionContext {
            live,
            services,
            session_id: session,
        } = env;
        let SelectedMessage {
            input,
            direct,
            command_permit,
        } = selected;
        if self.input_blocked(services) || !accepts_steering(self) {
            return Ok(false);
        }
        let Some(order) = self.inputs.steering_permit(&input.id) else {
            return Ok(false);
        };
        let store = &services.view.input;
        let snapshot = store.snapshot().map_err(ScheduleError::Queue)?;
        let outbox_reply = direct.is_some();
        let Some(message) = direct.or_else(|| {
            snapshot.messages.into_iter().find(|message| {
                message.id == input.id && message.revision == input.revision
            })
        }) else {
            return Ok(false);
        };
        if !steering_input_eligible(&message, services, outbox_reply)?
            || snapshot.suspended
                && !outbox_reply
                && !matches!(
                    message.kind,
                    InputKind::Question { .. } | InputKind::Clarification { .. }
                )
            || *services.cancellation.subscribe().borrow()
        {
            return Ok(false);
        }
        if !services.can_send(&message, outbox_reply)
            .map_err(ScheduleError::Queue)?
        {
            return Ok(false);
        }
        let mut live = live.lock().await;
        let Some(target) = live.steering_route(&message.kind) else {
            return Ok(false);
        };
        let events = live.drain_session_events().map_err(ScheduleError::Queue)?;
        if let Err(error) = services.editor.send_batch(events) {
            tracing::warn!(session, step, revision = input.revision, %error, "could not send events before scheduling input");
        }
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
            input.id,
            InputSend::start_steering(message, command_permit, order, target, services),
        );
        if let Some(update) = update {
            if let Err(error) = services.editor.send_input_update(&update) {
                tracing::warn!(session, step, %error, "could not send input queue change");
            }
        }
        Ok(true)
    }

    /// Check whether pending work or a closed session prevents another send.
    pub(super) fn input_blocked(
        &self,
        services: &SessionServices,
    ) -> bool {
        self.command.is_some()
            || self.queued_input.is_some()
            || self.queue.receiver.is_closed()
            || self.queue.commands.has_pending()
            || services.binding_lost()
            || services.view.session_cache.configuration_is_uncertain()
            || self.queue.commands.storage_unavailable()
            || self
                .inputs
                .prompt
                .as_ref()
                .is_some_and(InputSend::blocks_next_send)
            || !matches!(self.provider_state, ProviderState::Ready)
    }
}

impl Inputs {
    fn steering_permit(&self, input: &InputId) -> Option<OwnedSemaphorePermit> {
        if self.steering.len() >= crate::session::provider::SteeringLane::CAPACITY
            || self.steering.contains_key(input)
        {
            return None;
        }
        self.order.clone().try_acquire_owned().ok()
    }
}

impl Session {
    fn steering_route(&self, input: &InputKind) -> Option<SteeringRoute> {
        let parent = self.parent_input.capture().filter(crate::session::provider::SteeringTarget::is_open)?;
        if let InputKind::CheckResult { exchange_id, .. } = input
            && parent.exchange().is_none_or(|exchange| exchange.as_str() != exchange_id)
        {
            return None;
        }
        Some(SteeringRoute::parent(
            parent,
            self.provider_threads(),
            crate::session::provider::SessionId::from(self.info.id.as_str()),
        ))
    }
}

fn schedule_result(started: bool) -> ScheduleResult {
    if started {
        ScheduleResult::Started
    } else {
        ScheduleResult::Waiting
    }
}

fn accepts_steering(session: &SessionLoop) -> bool {
    session
        .scheduled_input
        .as_ref()
        .is_none_or(|turn| turn.request.as_ref().is_some_and(InputRequest::accepts_steering))
}

/// Verify that the message can join a running turn.
fn steering_input_eligible(
    message: &InputMessage,
    services: &SessionServices,
    outbox_reply: bool,
) -> Result<bool, ScheduleError> {
    use crate::session::input::InputStatus;
    if message.steering_priority().is_none()
        || message.status() != InputStatus::Queued
        || message.reservation().is_some()
    {
        return Ok(false);
    }
    Ok(match &message.kind {
        InputKind::User => true,
        InputKind::CheckResult { .. } => services
            .view
            .native_steer_supported()
            .map_err(ScheduleError::Queue)?,
        InputKind::Question { task_id, .. } => {
            let task = services.tasks.current().map_err(ScheduleError::Queue)?;
            outbox_reply && task_id.is_none()
                || task.as_ref().map(|task| task.id.as_str()) == task_id.as_deref()
        }
        _ => false,
    })
}

/// Wait for one steering stage without consuming any ready sibling's join handle.
pub(super) async fn next_steering(
    runs: &mut HashMap<InputId, InputSend>,
    status: TurnStatus,
) -> (InputId, InputSendEvent) {
    let mut waiting = futures_util::stream::FuturesUnordered::new();
    for (id, run) in runs {
        let status = status.clone();
        waiting.push(async move { (id, run.next(status).await) });
    }
    match waiting.next().await {
        Some((id, event)) => (id.clone(), event),
        None => std::future::pending().await,
    }
}
