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
        let view = &services.view;
        if view.input.pending.is_empty() {
            return Ok(());
        }
        let active_scope = self.scheduled_input.as_ref().and_then(|input| input.request.as_ref())
            .map_or(Ok(None), InputRequest::invocation_scope)?;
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
            let input = view.input.snapshot()?;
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
            || !services.editor.is_attached()
            || view.input_readiness()?.has_approval
        {
            return Ok(());
        }
        let Ok(command_permit) = services.command_lock.clone().try_acquire_owned() else {
            return Ok(());
        };
        let selected = SelectedMessage {
            input: InputRevision::from(&message),
            direct: Some(message),
            command_permit,
        };
        match services.provider_slot.try_acquire() {
            Ok(provider_permit) => {
                self.start_turn(selected, provider_permit, env, step)
                    .await?;
            }
            Err(_) => {
                if !view.native_steer_supported()? {
                    return Ok(());
                }
                self.steer_turn(selected, env, step).await?;
            }
        }
        Ok(())
    }

    /// Allow cancellation even when waiting runs fill all available slots.
    pub(in crate::session::run) fn queue_check(&mut self, request: Option<CheckRequest>) {
        let Some(request) = request else { return };
        let queued = match &request {
            CheckRequest::Run { .. } => self.check_runs.queued_count(),
            CheckRequest::Cancel { .. } => 0,
        };
        if self.pending_checks.len() + queued < SESSION_QUEUE_CAPACITY {
            self.pending_checks.push_back(request);
        } else {
            request.reject(CheckRequestError::Unavailable);
        }
    }

    pub(in crate::session::run) fn start_checks(
        &mut self,
        env: &SessionContext,
        waiting_for_state: &mut bool,
    ) {
        let open = self.allowed_work(&env.services).open_check_tools;
        if let Some(request) = self.pending_checks.pop_front() {
            if !open {
                request.reject(CheckRequestError::Unavailable);
            } else if let Ok(mut session) = env.live.try_lock() {
                self.start_check(request, &mut session, env);
            } else {
                self.pending_checks.push_front(request);
                *waiting_for_state = true;
            }
        }
        if self.queue.drained && let Err(error) = self.check_runs.cancel_all() {
            tracing::warn!(%error, "could not cancel pending checks");
        }
        self.check_runs.advance_queue(open);
        if let Err(error) = self.check_runs.refresh_queue() {
            tracing::warn!(%error, "could not publish the check queue");
        }
    }

    fn start_check(
        &mut self,
        request: CheckRequest,
        session: &mut Session,
        env: &SessionContext,
    ) {
        let events = match session.drain_session_events() {
            Ok(current) => current,
            Err(error) => return request.reject(CheckRequestError::Worker(error)),
        };
        for event in events {
            if env.services.editor.send(event).is_err() {
                self.fail_session(&env.services, SESSION_FAILED);
                return request.reject(CheckRequestError::Unavailable);
            }
        }
        // A check can arrive on its own channel before the session sees the turn start.
        let scope = session.current_exchange().and_then(|exchange| session.steering_scope(exchange.as_deref()));
        let scope = match scope {
            Ok(scope) => scope,
            Err(error) => return request.reject(CheckRequestError::Worker(error)),
        };
        if scope.as_ref() != Some(request.scope()) {
            let Some(input) = self.scheduled_input.as_ref().and_then(|input| input.request.as_ref())
                .filter(|input| input.running().is_some()) else {
                return request.reject(CheckRequestError::StaleScope);
            };
            match input.invocation_scope() {
                Ok(Some(scope)) if &scope == request.scope() => {}
                Ok(_) => return request.reject(CheckRequestError::StaleScope),
                Err(error) => return request.reject(CheckRequestError::Worker(error.into())),
            }
        }
        self.check_runs.accept(request);
    }

    /// Apply one collected tool check run.
    pub(in crate::session::run) fn finish_check(
        &mut self,
        env: &SessionContext,
        step: u64,
        wake: Option<crate::session::checks::tool_runs::CheckRunResult>,
    ) {
        let SessionContext {
            session_id,
            services,
            ..
        } = env;
        let Some(result) = wake else {
            return;
        };
        let run_id = &result.run_id;
        if let Err(error) = &result.outcome {
            tracing::warn!(session_id, step, run_id, ?error, "check result failed");
        }
        if !self.check_runs.settle(&result) {
            tracing::error!(
                session_id,
                step,
                run_id,
                "check collection remains unconfirmed"
            );
            return;
        }
        services.view.input.changed.notify_one();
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

        for (message, run_id) in self.view.input.pending.check_results(exchange_id) {
            if in_flight(&message.id)
                || !self.submissions.can_send_pending(self.view.session_id(), &message.id, active)?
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
