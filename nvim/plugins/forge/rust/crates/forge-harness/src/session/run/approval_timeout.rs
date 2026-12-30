//! Start a turn when an approval expires and no other input can carry the
//! feedback.

use super::{editor_updates::send_updates, *};

/// Check whether an expired approval may start its own turn now.
pub(super) fn ready(runner: &SessionLoop, env: &SessionState) -> Result<bool> {
  Ok(scheduling::allowed_work(runner, env).start_approval_timeout && waiting(env)?)
}

/// Start a feedback turn only if the provider is available and the approval
/// still needs one.
pub(super) async fn start(
  runner: &mut SessionLoop,
  env: &SessionState,
  step: u64,
) -> Result<()> {
  if !ready(runner, env)? {
    return Ok(());
  }
  // A prompt that acquires the provider first carries the feedback itself.
  let Ok(provider_permit) = env.provider_slot.try_acquire()
  else {
    return Ok(());
  };
  let (sink, updates) = crate::session::updates::channel();
  let (request, pending) = runner.live.with_update_sink(&sink, |session| {
    crate::session::exchange::start::approval_timeout::begin_timeout_turn(session, sink.clone())
  })?;
  send_updates(&mut runner.commands, pending.into_updates(), env, step).await;
  if let Some(request) = request {
    runner.queued_turn = Some(QueuedTurn {
      id: uuid::Uuid::new_v4(),
      request,
      updates,
      provider_permit,
    });
  }
  Ok(())
}

/// Check for expired approvals that neither Stop nor an open plan question
/// holds back.
pub(super) fn waiting(env: &SessionState) -> Result<bool> {
  let root = crate::session::provider::ThreadIdentity::root(env.session_id());
  if env.cancellation.is_requested() || !env.approvals.has_timeout_feedback(&root)? {
    return Ok(false);
  }
  let cache = env.committed.task_state()?;
  let plan = cache.active_plan();
  Ok(!plan.is_some_and(|plan| plan.review_questions().is_some()))
}
