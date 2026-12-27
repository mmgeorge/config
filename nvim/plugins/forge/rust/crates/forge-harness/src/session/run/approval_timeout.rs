//! Start a turn when an approval expires and no other input can carry the feedback.

use super::editor_updates::send_updates;
use super::*;

/// Check whether an expired approval may start its own turn now.
pub(super) fn ready(runner: &SessionLoop, services: &SessionServices) -> Result<bool> {
    Ok(scheduling::allowed_work(runner, services).start_approval_timeout
        && waiting(services)?)
}

/// Start a feedback turn only if the provider is available and the approval still needs one.
pub(super) async fn start(
    runner: &mut SessionLoop,
    env: &SessionContext,
    step: u64,
    waiting_for_state: &mut bool,
) -> Result<()> {
    if !ready(runner, &env.services)? {
        return Ok(());
    }
    // A prompt that acquires the provider first carries the feedback itself.
    let Ok(provider_permit) = env.services.provider_slot.try_acquire() else {
        return Ok(());
    };
    let Ok(mut session) = env.live.try_lock() else {
        *waiting_for_state = true;
        return Ok(());
    };
    let (sink, updates) = crate::session::updates::channel();
    let (request, pending) =
        session.with_update_sink(&sink, |session| crate::session::exchange::start::approval_timeout::begin_timeout_turn(session, sink.clone()))?;
    drop(session);
    send_updates(
        &mut runner.queue.commands,
        pending.into_updates(),
        &env.services,
        step,
    )
    .await;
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

/// Check for expired approvals that neither Stop nor an open plan question holds back.
pub(super) fn waiting(services: &SessionServices) -> Result<bool> {
    let view = &services.view;
    let root = crate::session::provider::ThreadIdentity::root(view.session_id());
    if services.cancellation.is_requested() || !view.approvals.has_timeout_feedback(&root)? {
        return Ok(false);
    }
    let cache = view.session_cache.runtime()?;
    let plan = cache.active_plan();
    Ok(!plan.is_some_and(|plan| plan.review_questions().is_some()))
}
