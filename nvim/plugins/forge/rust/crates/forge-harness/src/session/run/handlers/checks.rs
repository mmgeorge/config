//! Schedule tool checks and send results to the exchange that requested them.

use super::super::messages::SelectedMessage;
use super::super::*;
use crate::session::checks::tool_runs::{CheckRequest, CheckRequestError};
use crate::session::input::InputStatus;
use forge_exchange::input::SteeringPriority;

impl SessionLoop {
    /// Send the next pending result to the exchange that requested its check.
    pub(in crate::session::run) async fn send_pending_check_result(
        &mut self,
        env: &SessionContext,
        step: u64,
    ) -> Result<()> {
        let services = &env.services;
        let observer = &services.observer;
        if observer.input.pending.is_empty() {
            return Ok(());
        }
        let active_scope = match &self.foreground {
            Some(foreground) => foreground.transaction.invocation_scope()?,
            None => None,
        };
        let exchange_id = if let Some(scope) = &active_scope {
            Some(scope.exchange_id.as_str().to_owned())
        } else {
            env.live
                .lock()
                .await
                .waiting_exchange_id()
                .map(str::to_owned)
        };
        let Some(exchange_id) = exchange_id else {
            return Ok(());
        };
        if active_scope.is_none() {
            let input = observer.input.snapshot()?;
            if !input.suspended
                && input.messages.iter().any(|message| {
                    message.steering_priority() == Some(SteeringPriority::User)
                        && message.status() == InputStatus::Queued
                        && message.reservation().is_none()
                })
            {
                // Prompt admission attaches the same ready results to the user turn.
                return Ok(());
            }
        }
        let Some(message) = services.pending_check_result(
            &exchange_id,
            active_scope.as_ref(),
            |id| {
                self.inputs
                    .steering
                    .keys()
                    .any(|input| input.as_str() == id)
            },
        )?
        else {
            return Ok(());
        };
        if self.queue.drained
            || self.input_blocked(services)
            || observer.input_readiness()?.has_approval
        {
            return Ok(());
        }
        if self.command_messages.is_none() {
            return Ok(());
        }
        let Ok(control) = services.control.clone().try_acquire_owned() else {
            return Ok(());
        };
        let selected = SelectedMessage {
            input: InputRevision::from(&message),
            direct: Some(message),
            control,
        };
        match services.provider_slot.try_acquire() {
            Ok(provider_permit) => {
                self.start_turn(selected, provider_permit, env, step)
                    .await?;
            }
            Err(_) => {
                if !observer.native_steer_supported()? {
                    return Ok(());
                }
                self.steer_turn(selected, env, step).await?;
            }
        }
        Ok(())
    }

    /// Allow cancellation even when waiting runs fill all available slots.
    pub(in crate::session::run) fn queue_check(&mut self, request: Option<CheckRequest>) -> WakeEnd {
        let Some(request) = request else { return WakeEnd::Finished };
        let queued = match &request {
            CheckRequest::Run { .. } => self.check_runs.queued_count(),
            CheckRequest::Cancel { .. } => 0,
        };
        if self.pending_checks.len() + queued < SESSION_QUEUE_CAPACITY {
            self.pending_checks.push_back(request);
        } else {
            request.reject(CheckRequestError::Unavailable);
        }
        WakeEnd::Finished
    }

    pub(in crate::session::run) fn start_checks(
        &mut self,
        env: &SessionContext,
        step: u64,
        waiting_for_state: &mut bool,
    ) {
        let open = self.allowed_work(&env.services).open_check_tools;
        if let Some(request) = self.pending_checks.pop_front() {
            if !open {
                request.reject(CheckRequestError::Unavailable);
            } else if let Ok(mut session) = env.live.try_lock() {
                self.start_check(request, &mut session, env, step);
            } else {
                self.pending_checks.push_front(request);
                *waiting_for_state = true;
            }
        }
        if self.queue.drained && let Err(error) = self.check_runs.cancel_all() {
            tracing::warn!(%error, "could not cancel pending checks");
        }
        self.check_runs.advance_queue(open);
        if let Err(error) = self.check_runs.publish_queue() {
            tracing::warn!(%error, "could not publish the check queue");
        }
    }

    fn start_check(
        &mut self,
        request: CheckRequest,
        session: &mut Session,
        env: &SessionContext,
        step: u64,
    ) {
        let (events, turn) = match session.drain_events_and_read_turn() {
            Ok(current) => current,
            Err(error) => return request.reject(CheckRequestError::Worker(error)),
        };
        for event in events {
            if retain_publication(event, &env.services, &env.session_id, step).is_err() {
                self.fail_session(&env.services);
                return request.reject(CheckRequestError::Unavailable);
            }
        }
        // A check can arrive on its own channel before the session sees the turn start.
        if turn.steering_scope() != Some(request.scope()) {
            let Some(turn) = self.foreground.as_ref().filter(|turn| turn.transaction.running().is_some()) else {
                return request.reject(CheckRequestError::StaleScope);
            };
            match turn.transaction.invocation_scope() {
                Ok(Some(scope)) if &scope == request.scope() => {}
                Ok(_) => return request.reject(CheckRequestError::StaleScope),
                Err(error) => return request.reject(CheckRequestError::Worker(error.into())),
            }
        }
        if self.check_scope.as_ref() != Some(request.scope())
            && let Some(prior) = self.check_scope.replace(request.scope().clone())
            && let Err(error) = self.check_runs.retire_scope(&prior)
        {
            tracing::warn!(%error, "could not retire the previous turn's checks");
        }
        self.check_runs.accept(request);
    }

    /// Apply one collected tool check run.
    pub(in crate::session::run) fn finish_check(
        &mut self,
        env: &SessionContext,
        step: u64,
        wake: Option<crate::session::checks::tool_runs::CheckRunResult>,
    ) -> WakeEnd {
        let SessionContext {
            session_id,
            services,
            ..
        } = env;
        let Self {
            check_runs,
            check_scope,
            ..
        } = self;
        let Some(result) = wake else {
            return WakeEnd::Finished;
        };
        let run_id = &result.run_id;
        if let Err(error) = &result.outcome {
            tracing::warn!(session_id, step, run_id, ?error, "check result failed");
        }
        if !check_runs.settle(&result) {
            tracing::error!(
                session_id,
                step,
                run_id,
                "check collection remains unconfirmed"
            );
            return WakeEnd::Finished;
        }
        if check_scope.as_ref() != Some(&result.scope) {
            let _ = check_runs.retire_scope(&result.scope);
        }
        services.observer.input.changed.notify_one();
        WakeEnd::Finished
    }
}

impl SessionServices {
    /// Select a check result only while the requesting exchange is active.
    pub(in crate::session::run) fn pending_check_result(
        &self,
        exchange_id: &str,
        active: Option<&forge_provider_api::InvocationScope>,
        in_flight: impl Fn(&str) -> bool,
    ) -> Result<Option<crate::session::input::InputMessage>> {
        use crate::session::input::{InputDraft, InputIntent, InputKind, InputMessage};

        for (message, run_id) in self.observer.input.pending.check_results(exchange_id) {
            if in_flight(&message.id)
                || !self.submissions.can_send_pending(self.observer.session_id(), &message.id, active)?
            {
                continue;
            }
            let turn = message.input.turn();
            let input = InputMessage::queued(InputDraft {
                id: InputId::new(message.id.as_str())?,
                text: turn.label(),
                kind: InputKind::CheckResult { exchange_id: exchange_id.to_owned(), run_id },
                attachments: Vec::new(),
                config: None,
                intent: InputIntent::Auto,
            });
            return Ok(Some(input.with_turn(turn.clone())));
        }
        Ok(None)
    }
}
