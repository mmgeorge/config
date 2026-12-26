//! Start a turn when an approval expires and no other input can carry the feedback.

use super::editor_updates::send_updates;
use super::*;

impl SessionLoop {
    /// Check whether an expired approval may start its own turn now.
    pub(super) fn approval_timeout_ready(&self, services: &SessionServices) -> Result<bool> {
        Ok(self.allowed_work(services).start_approval_timeout
            && approval_timeout_waiting(services)?)
    }

    pub(super) async fn start_approval_timeout(
        &mut self,
        env: &SessionContext,
        step: u64,
        waiting_for_state: &mut bool,
    ) -> Result<()> {
        if !self.approval_timeout_ready(&env.services)? {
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
            session.with_update_sink(&sink, |session| session.begin_timeout_turn(sink.clone()))?;
        drop(session);
        send_updates(
            &mut self.queue.commands,
            pending.into_updates(),
            &env.services,
            step,
        )
        .await;
        if let Some(request) = request {
            self.queued_input = Some(QueuedInput {
                id: uuid::Uuid::new_v4(),
                request,
                reply: None,
                updates,
                provider_permit,
            });
        }
        Ok(())
    }
}

/// Check for expired approvals that neither Stop nor an open plan question holds back.
pub(super) fn approval_timeout_waiting(services: &SessionServices) -> Result<bool> {
    let view = &services.view;
    let root = crate::session::provider::ThreadIdentity::root(view.session_id());
    if services.cancellation.is_requested() || !view.approvals.has_timeout_feedback(&root)? {
        return Ok(false);
    }
    let cache = view.session_cache.runtime()?;
    let plan = cache.active_plan();
    Ok(!plan.is_some_and(|plan| plan.review_questions().is_some()))
}
