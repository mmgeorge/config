//! Close session admission after a history write or publication failure.

use super::{
    ActiveTurn, EVENT_BUDGET, ForegroundInput, ForegroundRetirement, ProviderState, SessionContext,
    SessionLoop, Wake, collect_failed_foreground, publish_updates, staged_turn_reject,
};
use crate::session::{
    ForegroundSignal,
    provider::ProviderError,
    question_tool::QuestionToolAdmission,
};

impl SessionLoop {
    /// Fence the session once a write-behind save for it failed.
    ///
    /// Content already shown was not saved, so no later command can certify its outcome.
    pub(super) fn handle_history_error(&mut self, env: &SessionContext, step: u64) {
        if self.queue.commands.storage_unavailable() {
            return;
        }
        let scope = crate::history::writer::WriteScope::Session(env.session_id.clone());
        let Some(failure) = env.services.history.failure(&scope) else {
            return;
        };
        tracing::error!(session_id = %env.session_id, step, ?failure, "session history write failed");
        self.queue.commands.retention_failed(&env.session_id, step);
        env.services.provider_slot.close();
    }

    /// Reject new work and retain outstanding operations for cleanup after storage fails.
    pub(super) async fn handle_storage_error(&mut self, env: &SessionContext, step: u64) {
        if self.queue.commands.storage_unavailable() {
            self.stop_after_storage_failure(env, step).await;
        }
        if self.queue.drained || self.queue.commands.storage_unavailable() {
            for _ in 0..EVENT_BUDGET {
                let Some(request) = self.question_tools.pop_front() else {
                    break;
                };
                request.apply(
                    QuestionToolAdmission::Closed,
                    &env.services,
                    &mut self.question_waits,
                );
            }
        }
    }

    async fn stop_after_storage_failure(&mut self, env: &SessionContext, step: u64) {
        let SessionContext { session_id, services, .. } = env;
        if let Some(command) = self.command.as_mut() {
            self.queue.commands.lose_observation(command.queued_mut(), session_id, step);
        }
        if let Some(mut turn) = self.foreground.take() {
            self.retain_failed_turn_wake(env, step, &mut turn).await;
            self.begin_stop(services);
            self.tasks.failed_turns.spawn(collect_failed_foreground(
                Some(turn),
                crate::error::HarnessError::Rejected(
                    "foreground state cannot be committed after owner storage failure".to_owned(),
                ),
                ForegroundRetirement::Interrupt,
                services.observer.approvals.clone(),
                session_id.clone(),
            ));
        }
        services.provider_slot.close();
        // Uncollected sends can still reach the provider. Leave an idle thread available for shutdown.
        if self.provider_state == ProviderState::Ready
            && (self.inputs.prompt.is_some()
                || !self.inputs.steering.is_empty()
                || !self.tasks.input_stops.is_empty())
        {
            self.fail_session(services);
        }
        staged_turn_reject(
            &mut self.staged_turn,
            "foreground admission is unavailable after owner storage failure",
            session_id,
            step,
        );
    }

    /// Keep a selected wake with the failed turn, so it cannot reach a later invocation.
    async fn retain_failed_turn_wake(
        &mut self,
        env: &SessionContext,
        step: u64,
        turn: &mut ActiveTurn,
    ) {
        let Some(Wake::Foreground(input)) = self.pending_wake.take_if(|wake| {
            matches!(wake, Wake::Foreground(_))
        }) else {
            return;
        };
        match input {
            ForegroundInput::Update(update) => {
                publish_updates(
                    &mut self.deferred_publications,
                    &mut self.queue.commands,
                    vec![*update],
                    &env.services,
                    step,
                )
                .await;
            }
            ForegroundInput::Signal(signal, _) => match *signal {
                ForegroundSignal::ToolCallback(request) => request.reject(ProviderError::MutationUnconfirmed),
                signal => turn.uncommitted_signals.push(signal),
            },
            ForegroundInput::PublicationClosed => {}
        }
    }
}
