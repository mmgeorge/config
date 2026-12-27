//! Select queued input and claim its current revision before sending.

use super::*;
use crate::session::input::{can_send, InputKind, InputMessage, InputRoute};
use crate::session::provider_slot::ProviderPermit;
use forge_exchange::input::SteeringPriority;
use futures_util::StreamExt;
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

/// Select and claim the next eligible input.
pub(super) async fn schedule_next_message(
    runner: &mut SessionLoop,
    env: &SessionContext,
    step: u64,
) -> Result<InputDelivery, ScheduleError> {
    let SessionContext {
        live,
        services,
        session_id: session,
    } = env;
    let view = &services.view;
    use crate::session::input::{InputQueuePolicy, PendingInput, select_pending_input};
    // Accept queued commands before claiming input.
    if input_blocked(runner, services) || !accepts_steering(runner) {
        return Ok(InputDelivery::WaitForChange);
    }
    let Ok(command_permit) = services.command_lock.clone().try_acquire_owned() else {
        return Ok(InputDelivery::WaitForChange);
    };

    // Apply provider events before selecting the next input.
    let mut live = live.lock().await;
    let events = crate::session::provider_events::drain_session_events(&mut live).map_err(ScheduleError::Queue)?;
    let exchange = crate::session::exchange::open_exchange::current_exchange(&live).map_err(ScheduleError::Queue)?;
    let waiting_for_checks = crate::session::exchange::open_exchange::waiting_for_checks(&live, exchange.as_deref())
        .map_err(ScheduleError::Queue)?;
    for event in events {
        if let Err(error) = services.editor.send(event) {
            tracing::warn!(session, step, %error, "failed to publish pending session event");
        }
    }
    let ready = view.input_readiness().map_err(ScheduleError::Queue)?;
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
    let at_task_boundary = matches!(policy, InputQueuePolicy::Ordered) && exchange.is_none();
    let reply_scope = if receiver_open
        && services.provider_slot.available_permits() == 0
        && view
            .native_steer_supported()
            .map_err(ScheduleError::Queue)?
    {
        exchange
            .as_ref()
            .filter(|_| !waiting_for_checks)
            .and_then(|exchange| exchange.turn.last())
            .map(|turn| &turn.provider().scope)
    } else {
        None
    };
    let snapshot = view.input.snapshot().map_err(ScheduleError::Queue)?;
    let queued = select_pending_input(&snapshot, &view.questions, policy)?;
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
            return Ok(InputDelivery::WaitForChange);
        }
        PendingInput::WaitExecution => return Ok(InputDelivery::WaitForTurn),
    };
    let after_steers = queued
        .is_none_or(|message| message.kind.is_composer_input() && !message.is_direct_prompt());
    let reply_turn_available =
        !checks_running && services.provider_slot.available_permits() > 0;
    let reply = if after_steers && (reply_scope.is_some() || reply_turn_available) {
        let reply =
            crate::session::question_input::pending_reply(services, reply_scope, |id| {
                runner.inputs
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
        let runtime = view.session_cache.runtime().map_err(ScheduleError::Queue)?;
        crate::session::task_input::pending(services, runtime.active_task.as_ref(), &snapshot)?
    } else {
        None
    };
    let Some(message) = direct.as_ref().or(queued) else {
        return Ok(InputDelivery::WaitForChange);
    };
    if !can_send(&services.view, message, direct.is_some())
        .map_err(ScheduleError::Queue)?
    {
        return Ok(InputDelivery::WaitForChange);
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
                return Ok(InputDelivery::WaitForChange);
            }
            if message.kind.is_composer_input()
                && !(waiting_for_checks
                    && message.steering_priority() == Some(SteeringPriority::User))
                && crate::session::exchange::open_exchange::exchange_awaiting_checks(&live)
                    .map_err(ScheduleError::Queue)?
                    .is_some()
            {
                return Ok(InputDelivery::WaitForChange);
            }
            Some(provider_permit)
        }
        Err(tokio::sync::TryAcquireError::Closed) => return Ok(InputDelivery::WaitForChange),
        Err(tokio::sync::TryAcquireError::NoPermits) => {
            if !receiver_open || !steering_input_eligible(message, services, direct.is_some())?
            {
                return Ok(InputDelivery::WaitForTurn);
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
            start_turn(runner, selected, provider_permit, env, step)
                .await?
        }
        None => steer_turn(runner, selected, env, step).await?,
    };
    Ok(if claimed { InputDelivery::Ready } else { InputDelivery::WaitForChange })
}

/// Claim the message only if its task, question or prompt is still current.
pub(super) async fn start_turn(
    runner: &mut SessionLoop,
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
    if input_blocked(runner, services)
        || runner.inputs.prompt.is_some()
        || !runner.inputs.steering.is_empty()
    {
        return Ok(false);
    }
    let (message, check_scope_id) = if let Some(selected) = direct {
        let Some(current) = current_direct_message(&selected, &input, env, step)
            .await?
        else {
            return Ok(false);
        };
        (current, None)
    } else {
        let Some(claim) = claim_queued_message(runner, &input, env, step).await? else {
            return Ok(false);
        };
        claim
    };
    services.cancellation.arm();
    runner.inputs.prompt = Some(InputSend::start(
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
    runner: &mut SessionLoop,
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
    let snapshot = services
        .view
        .input
        .snapshot()
        .map_err(ScheduleError::Queue)?;
    let Some(message) = snapshot
        .messages
        .iter()
        .find(|message| message.id == input.id && message.revision == input.revision)
    else {
        return Ok(None);
    };
    if !can_send(&services.view, message, false)
        .map_err(ScheduleError::Input)?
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
        match crate::session::exchange::open_exchange::exchange_awaiting_checks(&*live.lock().await)
            .map_err(ScheduleError::Queue)?
        {
            None => None,
            Some(selected_exchange)
                if runner.running_input.is_none()
                    && message.steering_priority() == Some(SteeringPriority::User) =>
            {
                Some(selected_exchange)
            }
            Some(_) => return Ok(None),
        }
    } else {
        None
    };
    if !message.can_steer {
        let events = crate::session::provider_events::drain_session_events(&mut *live.lock().await)
            .map_err(ScheduleError::Queue)?;
        if let Err(error) = services.editor.send_batch(events) {
            tracing::warn!(session, step, revision = input.revision, %error, "could not send events before scheduling input");
        }
    }
    let claim = if check_scope_id.is_some() {
        services
            .view
            .input
            .claim_steering_turn(input.id.as_str(), input.revision)
    } else {
        services
            .view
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
    let events = crate::session::provider_events::drain_session_events(&mut live).map_err(ScheduleError::Queue)?;
    let open = crate::session::exchange::open_exchange::current_exchange(&live)
        .map_err(ScheduleError::Queue)?
        .is_some();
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
    let current = match &selected.kind {
        InputKind::CheckResult { exchange_id, .. } => {
            if crate::session::exchange::open_exchange::waiting_exchange_id(&live) != Some(exchange_id.as_str()) {
                return Ok(None);
            }
            services
                .pending_check_result(exchange_id, None, |_| false)
                .map_err(ScheduleError::Queue)?
        }
        InputKind::Question { .. } => question_input::pending_reply(services, None, |_| false)
            .map_err(ScheduleError::Queue)?,
        InputKind::Clarification { .. } => {
            question_input::pending_clarification(services).map_err(ScheduleError::Queue)?
        }
        _ => {
            let runtime = services.view.session_cache.runtime().map_err(ScheduleError::Queue)?;
            let snapshot = services.view.input.snapshot().map_err(ScheduleError::Queue)?;
            crate::session::task_input::pending(services, runtime.active_task.as_ref(), &snapshot)?
        }
    };
    let Some(current) = current.filter(|current| current.id == selected.id) else {
        return Ok(None);
    };
    let is_current = can_send(&services.view, &current, true)
        .map_err(ScheduleError::Queue)?;
    Ok(is_current.then_some(current))
}

/// Ask the provider to wrap up if it accepts steering. The new goal stays queued either way.
pub(super) async fn ask_provider_to_wrap_up(
    runner: &mut SessionLoop,
    env: &SessionContext,
    message: InputMessage,
    permit: OwnedSemaphorePermit,
) {
    let services = &env.services;
    if !services.editor.is_attached()
        || !runner.provider.ready()
        || !services.view.native_steer_supported().unwrap_or(false)
    {
        return;
    }
    let Some(order) = runner.inputs.steering_permit(&message.id) else {
        return;
    };
    let Some(target) = steering_route(&*env.live.lock().await, &message.kind) else {
        return;
    };
    runner.inputs.steering.insert(
        message.id.clone(),
        InputSend::start_steering(message, permit, order, target, services),
    );
}

/// Claim one message for the captured live turn.
pub(super) async fn steer_turn(
    runner: &mut SessionLoop,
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
    if input_blocked(runner, services) || !accepts_steering(runner) {
        return Ok(false);
    }
    let Some(order) = runner.inputs.steering_permit(&input.id) else {
        return Ok(false);
    };
    let store = &services.view.input;
    let snapshot = store.snapshot().map_err(ScheduleError::Queue)?;
    let outbox_reply = direct.is_some();
    let Some(message) = direct.or_else(|| {
        snapshot
            .messages
            .into_iter()
            .find(|message| message.id == input.id && message.revision == input.revision)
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
    if !can_send(&services.view, &message, outbox_reply)
        .map_err(ScheduleError::Queue)?
    {
        return Ok(false);
    }
    let mut live = live.lock().await;
    let Some(target) = steering_route(&live, &message.kind) else {
        return Ok(false);
    };
    let events = crate::session::provider_events::drain_session_events(&mut live).map_err(ScheduleError::Queue)?;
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
    runner.inputs.steering.insert(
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
pub(super) fn input_blocked(runner: &SessionLoop, services: &SessionServices) -> bool {
    runner.command.is_some()
        || runner.queued_turn.is_some()
        || runner.queue.receiver.is_closed()
        || runner.queue.commands.has_pending()
        || services.binding_lost()
        || services.view.session_cache.configuration_is_uncertain()
        || runner.queue.commands.storage_unavailable()
        || runner
            .inputs
            .prompt
            .as_ref()
            .is_some_and(InputSend::blocks_next_send)
        || !runner.provider.ready()
}

fn steering_route(session: &Session, input: &InputKind) -> Option<SteeringRoute> {
    let parent = session
        .parent_input
        .capture()
        .filter(crate::session::provider::SteeringTarget::is_open)?;
    if let InputKind::CheckResult { exchange_id, .. } = input
        && parent
            .exchange()
            .is_none_or(|exchange| exchange.as_str() != exchange_id)
    {
        return None;
    }
    Some(SteeringRoute::parent(
        parent,
        session.provider_threads(),
        crate::session::provider::SessionId::from(session.info.id.as_str()),
    ))
}

fn accepts_steering(session: &SessionLoop) -> bool {
    session.running_input.as_ref().is_none_or(|turn| {
        turn.request
            .as_ref()
            .is_some_and(InputRequest::accepts_steering)
    })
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
            let runtime = services.view.session_cache.runtime().map_err(ScheduleError::Queue)?;
            outbox_reply && task_id.is_none()
                || runtime.active_task.as_ref().map(|task| task.id.as_str()) == task_id.as_deref()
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
