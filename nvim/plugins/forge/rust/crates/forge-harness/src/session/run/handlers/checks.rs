//! Schedule tool checks and send results to the exchange that requested them.

use {
  super::super::{checks::pending_check_result, messages::SelectedMessage, *},
  crate::session::{
    checks::tool_runs::{CheckRequest, CheckRequestError},
    input::InputStatus,
  },
  forge_exchange::input::SteeringPriority,
};

/// Send the next pending result to the exchange that requested its check.
pub(in crate::session::run) fn send_pending_check_result(
  runner: &mut SessionLoop,
  env: &SessionState,
  step: u64,
) -> Result<()> {
  let pending = &env.inputs.pending;
  if pending.is_empty() {
    return Ok(());
  }
  let active_scope = runner
    .running_input
    .as_ref()
    .and_then(|input| input.request.as_ref())
    .map_or(Ok(None), InputRequest::invocation_scope)?;
  let exchange_id = if let Some(scope) = &active_scope {
    Some(scope.exchange_id.as_str().to_owned())
  }
  else {
    crate::session::exchange::open_exchange::waiting_exchange_id(&runner.live).map(str::to_owned)
  };
  let Some(exchange_id) = exchange_id
  else {
    return Ok(());
  };
  if active_scope.is_none() {
    let input = env.inputs.snapshot()?;
    if !input.suspended
      && input.messages.iter().any(|message| {
        message.steering_priority() == Some(SteeringPriority::User)
          && message.status() == InputStatus::Queued
          && message.reservation().is_none()
      })
    {
      // The queued prompt goes first. Its running turn can then take the
      // result.
      return Ok(());
    }
  }
  let Some(message) = pending_check_result(
    pending,
    &env.submissions,
    env.session_id(),
    &exchange_id,
    active_scope.as_ref(),
    |id| runner.inputs.steering.keys().any(|input| input.as_str() == id),
  )?
  else {
    return Ok(());
  };
  if runner.drained
    || messages::input_blocked(runner, env)
    || !env.output.is_attached()
    || env.input_readiness()?.has_approval
  {
    return Ok(());
  }
  let Ok(command_permit) = env.command_lock.clone().try_acquire_owned()
  else {
    return Ok(());
  };
  let selected = SelectedMessage {
    input: InputRevision::from(&message),
    direct: Some(message),
    command_permit,
  };
  match env.provider_slot.try_acquire() {
    Ok(provider_permit) => {
      messages::start_turn(runner, selected, provider_permit, env, step)?;
    },
    Err(_) => {
      if !env.native_steer_supported()? {
        return Ok(());
      }
      messages::steer_turn(runner, selected, env, step)?;
    },
  }
  Ok(())
}

pub(in crate::session::run) fn start_checks(runner: &mut SessionLoop, env: &SessionState) {
  let open = scheduling::allowed_work(runner, env).open_check_tools;
  if let Some(request) = runner.checks.pending.pop_front() {
    if !open {
      request.reject(CheckRequestError::Unavailable);
    }
    else {
      start_check(runner, request, env);
    }
  }
  if runner.drained
    && let Err(error) = runner.checks.runs.cancel_all()
  {
    tracing::warn!(%error, "could not cancel pending checks");
  }
  runner.checks.advance(open);
}

fn start_check(
  runner: &mut SessionLoop,
  request: CheckRequest,
  env: &SessionState,
) {
  let events = match crate::session::provider_events::drain_session_events(&mut runner.live) {
    Ok(current) => current,
    Err(error) => return request.reject(CheckRequestError::Worker(error)),
  };
  for event in events {
    if env.output.send(event).is_err() {
      runner.provider.fail(env, SESSION_FAILED);
      return request.reject(CheckRequestError::Unavailable);
    }
  }
  // A check can arrive on its own channel before the session sees the turn
  // start.
  let scope =
    crate::session::exchange::open_exchange::current_exchange(&runner.live).and_then(|exchange| {
      crate::session::exchange::open_exchange::steering_scope(&runner.live, exchange.as_deref())
    });
  let scope = match scope {
    Ok(scope) => scope,
    Err(error) => return request.reject(CheckRequestError::Worker(error)),
  };
  if scope.as_ref() != Some(request.scope()) {
    let Some(input) = runner
      .running_input
      .as_ref()
      .and_then(|input| input.request.as_ref())
      .filter(|input| input.running().is_some())
    else {
      return request.reject(CheckRequestError::StaleScope);
    };
    match input.invocation_scope() {
      Ok(Some(scope)) if &scope == request.scope() => {},
      Ok(_) => return request.reject(CheckRequestError::StaleScope),
      Err(error) => return request.reject(CheckRequestError::Worker(error.into())),
    }
  }
  runner.checks.runs.accept(request);
}

/// Apply one collected tool check run.
pub(in crate::session::run) fn finish_check(
  checks: &mut CheckWork,
  env: &SessionState,
  step: u64,
  wake: Option<crate::session::checks::tool_runs::CheckRunResult>,
) {
  let session_id = env.session_id();
  let Some(result) = wake
  else {
    return;
  };
  let run_id = &result.run_id;
  if let Err(error) = &result.outcome {
    tracing::warn!(session_id, step, run_id, ?error, "check result failed");
  }
  if !checks.runs.settle(&result) {
    tracing::error!(session_id, step, run_id, "check collection remains unconfirmed");
    return;
  }
  env.inputs.changed.notify_one();
}
