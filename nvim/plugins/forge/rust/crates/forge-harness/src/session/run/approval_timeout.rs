//! Start a turn when an approval expires and no other input can carry the feedback.

use super::*;

impl SessionLoop {
    pub(super) async fn start_approval_timeout(
        &mut self,
        env: &SessionContext,
        step: u64,
        waiting_for_state: &mut bool,
    ) -> Result<()> {
        let Some(revision) = self.pending_approval_timeout else {
            return Ok(());
        };
        if !self.allowed_work(&env.services).start_approval_timeout {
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
        self.pending_approval_timeout = None;
        if !session.approval_timeout_ready(revision)? {
            return Ok(());
        }
        let (sink, updates) = crate::session::updates::channel();
        let (transaction, pending) = session.with_publication_sink(&sink, |session| {
            session.begin_timeout_turn(sink.clone())
        })?;
        drop(session);
        publish_updates(
            &mut self.deferred_publications,
            &mut self.queue.commands,
            pending.into_updates(),
            &env.services,
            step,
        )
        .await;
        if let Some(transaction) = transaction {
            self.staged_turn = Some(QueuedTurn {
                id: uuid::Uuid::new_v4(),
                transaction,
                reply: TurnReply::Retained {
                    publications: env.services.publications.clone(),
                },
                updates: Some(updates),
                provider_permit,
            });
        }
        Ok(())
    }
}
