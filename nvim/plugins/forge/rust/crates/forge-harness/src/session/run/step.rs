//! Apply queued session work and decide when to wait for another event.

use super::editor_updates::{refresh_idle_status, send_activity, send_command_events};
use super::messages::next_steering;
use super::scheduling::CommandStart;
use super::*;

/// Select what the session loop does after applying current work.
pub(super) enum StepGate {
    /// Continue with the rest of this step.
    Proceed,
    /// Start the next step immediately.
    Restart,
    /// Shutdown is complete; the session exits.
    Exit,
}

impl SessionLoop {
    /// Run cleanup jobs, exit on shutdown, or start an idle step early.
    pub(super) fn finish_step(
        &mut self,
        env: &SessionContext,
        step: u64,
        ready_wake: &Option<Wake>,
    ) -> StepGate {
        let SessionContext {
            session_id,
            services,
            ..
        } = env;
        let shutdown_ready = self.queue.drained
            && ready_wake.is_none()
            && self.allowed_work(services).finish_shutdown;
        let start_command = ready_wake.is_none()
            && !shutdown_ready
            && self.running_input.is_none()
            && self.inputs.steering_ready.is_none()
            && self.select_command(services).is_some();
        // A stopped turn must still drain its running jobs.
        if let Some(turn) = self.running_input.as_mut() {
            turn.start_cleanup_jobs();
        }
        if shutdown_ready {
            self.queue.commands.close(session_id, step);
            return StepGate::Exit;
        }
        if start_command {
            return StepGate::Restart;
        }
        StepGate::Proceed
    }

    /// Refresh idle status when a manual compaction starts or stops waiting for session access.
    pub(super) async fn show_pending_compaction(&mut self, env: &SessionContext, step: u64) {
        let waiting = self
            .command
            .as_ref()
            .is_some_and(ActiveCommand::compaction_waiting)
            || self.queue.commands.has_pending_compaction();
        let view = &env.services.view;
        if view
            .compaction_waiting
            .swap(waiting, std::sync::atomic::Ordering::AcqRel)
            == waiting
        {
            return;
        }
        refresh_idle_status(
            &mut *env.live.lock().await,
            &env.services,
            &env.session_id,
            step,
            "compaction_wait",
        );
    }

    /// Start the next queued turn and run any jobs allowed after processing commands.
    pub(super) async fn advance_turn(
        &mut self,
        env: &SessionContext,
        step: u64,
        had_request: bool,
    ) {
        let SessionContext {
            live,
            session_id,
            services,
            ..
        } = env;
        if !had_request
            && self.queued_input.is_some()
            && self.allowed_work(services).start_turn
            && let Some(queued) = self.queued_input.take()
        {
            tracing::debug!(session_id, step, "starting queued turn");
            let mut input = queued.start(services.stop_resources());
            if self.queue.drained {
                input.stop_events.push_back(ExchangeEvent::JobFailed(
                    CommandError::SessionClosing.into(),
                ));
            }
            self.running_input = Some(input);
        }
        // Starting the turn can change which jobs may run.
        let allow_jobs =
            self.running_input.is_some() && self.allowed_work(services).start_turn_jobs;
        if let Some(input) = self.running_input.as_mut() {
            input
                .apply_pending_callback(live, allow_jobs && !services.binding_lost())
                .await;
            input.start_jobs(allow_jobs);
        }
    }

    /// Requeue a deferred settings change when its provider becomes available.
    pub(super) async fn retry_configuration(
        &mut self,
        env: &SessionContext,
        step: u64,
        waiting_for_state: &mut bool,
    ) {
        let SessionContext {
            live,
            session_id,
            services,
        } = env;
        let Some(refused) = self.settings_retry.refused.as_ref() else {
            return;
        };
        if !self.allowed_work(services).retry_deferred_configuration {
            return;
        }
        let availability = services
            .provider_events
            .current()
            .configuration_availability();
        if availability.is_none_or(|receipt| Some(receipt) == refused.after) {
            return;
        }
        let Ok(live) = live.try_lock() else {
            *waiting_for_state = true;
            return;
        };
        let patch = match live.retry_patch(&refused.patch) {
            Ok(Some(patch)) => patch,
            Ok(None) => {
                self.settings_retry.refused = None;
                return;
            }
            Err(error) => {
                tracing::error!(session_id, step, %error, "deferred configuration retention failed");
                self.queue.commands.retention_failed(session_id, step);
                return;
            }
        };
        let (reply, _response) = oneshot::channel();
        let request = CommandRequest {
            id: CommandId::new(uuid::Uuid::new_v4().to_string())
                .expect("generated retry command identity is nonempty"),
            command: Command::ConfigureSession(
                crate::session::command::ConfigurationChange::Settings(patch),
            ),
        };
        match self.queue.intake.submit(Arc::new(request), false, reply) {
            Ok(_) => self.settings_retry.refused = None,
            Err(ExecuteCommandError::QueueFull) => {}
            Err(error) => {
                tracing::warn!(session_id, step, %error, "deferred configuration submission failed");
                self.settings_retry.refused = None;
            }
        }
    }

    /// Close a waiting exchange once the command that planned to restart it has failed.
    pub(super) async fn close_interrupted_turn(&mut self, env: &SessionContext, step: u64) {
        if self.running_input.is_some()
            || self.queued_input.is_some()
            || self.command.is_some()
            || !self.cleanup.commands.is_empty()
        {
            return;
        }
        let Some(FailedRestart {
            command,
            reason,
            exchange,
        }) = self.cleanup.failed_restart.take()
        else {
            return;
        };
        let reason = reason.unwrap_or_else(|| {
            "The turn was stopped to apply a change that then failed, so it did not run again."
                .into()
        });
        let result = env
            .live
            .lock()
            .await
            .fail_waiting_exchange(&reason, exchange.as_ref());
        match result {
            Ok(events) => send_command_events(events, &env.services, step, &command),
            Err(error) => tracing::error!(step, %error, "failed to close interrupted exchange"),
        }
    }

    /// Start the first question tool with capacity, or reject the first callback after closure.
    pub(super) fn start_question_tools(&mut self, env: &SessionContext) {
        use crate::session::question_tool::QuestionToolAdmission;

        let services = &env.services;
        let open = self.allowed_work(services).open_question_tools;
        let Some(request) = self.questions.take_tool(open) else {
            return;
        };
        let admission = if open {
            let turn = self
                .running_input
                .as_ref()
                .and_then(|running_input| running_input.request.as_ref()?.running());
            let scope = turn
                .filter(|turn| !turn.turn.stopping() && !turn.turn.failing())
                .map(|turn| turn.turn.scope());
            QuestionToolAdmission::Open { scope }
        } else {
            QuestionToolAdmission::Closed
        };
        if request.apply(admission, services, &mut self.questions.waits) {
            self.questions.inputs.request();
            services.view.input.changed.notify_one();
        }
    }

    /// Start one queued command, giving a selected Stop priority over the head.
    pub(super) async fn start_command(
        &mut self,
        env: &SessionContext,
        step: u64,
        command_at_entry: bool,
    ) {
        let SessionContext {
            session_id,
            services,
            ..
        } = env;
        let Some(selected) = self.select_command(services) else {
            return;
        };
        let stop = match selected {
            CommandStart::Head => None,
            CommandStart::Stop(sequence) => Some(sequence),
        };
        if command_at_entry
            && (stop.is_none() || !self.command.as_ref().is_some_and(ActiveCommand::can_stop))
        {
            return;
        }
        let Some(queued) = self.queue.commands.start(stop, session_id, step) else {
            return;
        };
        if let Some(reason) = self.provider.failure_reason() {
            let failure = if matches!(queued.request.command, Command::CancelExchange(_)) {
                CommandError::ProviderFailed
            } else {
                CommandError::SessionUnavailable(reason.to_owned())
            };
            self.queue
                .commands
                .finish(queued, Err(failure), session_id, step);
            return;
        }
        if matches!(
            &queued.request.command,
            Command::ConfigureSession(crate::session::command::ConfigurationChange::Settings(_))
        ) {
            self.settings_retry = SettingsRetry {
                attempted: services
                    .provider_events
                    .current()
                    .configuration_availability(),
                refused: None,
            };
        }
        if !self.stop_target_matches(&queued, services) {
            self.queue.commands.finish(
                queued,
                Ok(CommandOutcome::Cancelled(
                    crate::session::command::CancellationOutcome::NoWork,
                )),
                session_id,
                step,
            );
            return;
        }
        if matches!(&queued.request.command, Command::CancelExchange(request) if request.steering.is_empty())
            || matches!(
                &queued.request.command,
                Command::Task(crate::session::command::TaskCommand::Pause(_))
            )
        {
            self.stop(env, queued, step).await;
            return;
        }
        self.command = Some(ActiveCommand::start(
            queued,
            services,
            self.running_input.is_some(),
        ));
    }

    /// Advance a provider restart once the session is idle.
    pub(super) async fn restart_provider(&mut self, env: &SessionContext, step: u64) {
        let SessionContext { live, services, .. } = env;
        let allowed = self.allowed_work(services);
        // A closed event stream cannot accept another prompt.
        if allowed.request_restart {
            if services.provider_events.current().binding_lost() {
                self.recover_after_binding_loss(env, step);
            } else {
                self.recover_after_failure(
                    env,
                    step,
                    FailedWork::StreamClosed,
                    FailureAction::ReplaceSession,
                );
            }
        }
        if !self.provider.restart.active() {
            if self.provider.state == ProviderState::Retiring && allowed.restart_idle {
                self.provider.resume(services);
            }
            return;
        }
        if self.queue.commands.storage_unavailable() {
            self.provider.restart.block(
                crate::session::provider_lifecycle::ProviderLifecycleError::StateUnavailable,
            );
            self.provider.fail(services, SESSION_FAILED);
            return;
        }
        if !allowed.restart_idle && !self.provider.restart.started() {
            return;
        }
        let progress = {
            let mut live = live.lock().await;
            self.provider
                .restart
                .advance(allowed.restart_idle, &mut live, services)
        };
        match progress {
            // Another restart may already have replaced the failed provider.
            Ok(true)
                if matches!(
                    self.provider.state,
                    ProviderState::Restarting | ProviderState::Retiring
                ) =>
            {
                self.restart_succeeded(env, step);
            }
            Ok(false)
                if self.provider.restart.started()
                    && !self.queue.commands.storage_unavailable() =>
            {
                self.provider.begin_restart(services);
            }
            Ok(_) => {}
            Err(error) => self.restart_failed(env, step, error),
        }
    }

    /// Advance question input, editor output, reconnect and pending steering.
    pub(super) async fn deliver_updates(&mut self, env: &SessionContext, step: u64) {
        let SessionContext {
            session_id,
            services,
            ..
        } = env;
        let steering_status = self.turn_status();
        if !self.queue.drained && !self.queue.commands.storage_unavailable() {
            if let Err(error) = self.questions.inputs.update(services) {
                tracing::warn!(session_id, step, %error, "question update failed");
            }
        }
        if let Err(error) = services.editor.drive(self.reconnect_requests.is_empty()) {
            tracing::warn!(session_id, step, %error, "editor output failed");
        }
        self.advance_reconnect(env, step).await;
        if self.inputs.steering_ready.is_none()
            && !matches!(
                &self.pending_wake,
                Some(Wake::InputSend(InputSendTarget::Steering(_), _))
            )
        {
            self.inputs.steering_ready =
                next_steering(&mut self.inputs.steering, steering_status).now_or_never();
        }
        // A cancelled restart cannot open the provider again. Mark it failed so shutdown can finish.
        if self.queue.drained
            && self.provider.restart.close_pending()
            && matches!(
                self.provider.state,
                ProviderState::Restarting | ProviderState::Retiring
            )
        {
            self.provider.fail(services, SESSION_FAILED);
        }
    }

    /// Drain a bounded batch unless an already selected wake needs to run first.
    pub(super) async fn receive_events(
        &mut self,
        env: &SessionContext,
        step: u64,
        continuing_ready_events: bool,
    ) -> bool {
        if continuing_ready_events || self.pending_wake.is_some() {
            return false;
        }
        let mut received = false;
        for _ in 0..EVENT_BUDGET {
            match self.queue.receiver.try_recv() {
                Ok(event) => {
                    received = true;
                    self.handle_event(event, env, step).await;
                }
                Err(mpsc::error::TryRecvError::Empty) => break,
                Err(mpsc::error::TryRecvError::Disconnected) => {
                    self.queue.drained = true;
                    break;
                }
            }
        }
        received
    }

    /// Publish session activity, start shutdown, and reconcile question waits.
    pub(super) fn begin_step(&mut self, env: &SessionContext, step: u64) {
        let SessionContext {
            session_id,
            services,
            ..
        } = env;
        if self.queue.commands.storage_unavailable() && !self.provider.failed() {
            self.provider.fail(
                services,
                "Session state could not be committed. Select the session in /sessions and press Enter to reopen it.",
            );
        }
        send_activity(
            self.activity(),
            self.running_input.as_ref().map(|turn| turn.id),
            self.provider.failure_reason(),
            services,
        );
        if self.queue.drained {
            // Explicit Stop can still be saving the closing checkpoint after its reply.
            if self.command.is_none()
                && self.shutdown.is_none()
                && self.cleanup.turns.is_empty()
                && !self.provider.restart.active()
            {
                self.shutdown = Some(crate::session::shutdown::SessionShutdown::start(services));
            }
            self.questions.waits.close();
            let _ = self.checks.runs.cancel_all();
        }
        if let Err(error) = self.questions.waits.update(&services.view.questions)
            && error.error().requires_storage_fence()
        {
            self.queue.commands.retention_failed(session_id, step);
            services.provider_slot.close();
        }
    }

    fn activity(&self) -> crate::session::ActivityPhase {
        use crate::session::ActivityPhase;

        match self.provider.state {
            ProviderState::Failed(_) => ActivityPhase::Unavailable,
            ProviderState::Retiring => ActivityPhase::Idle,
            ProviderState::Stopping | ProviderState::Restarting => ActivityPhase::Working,
            ProviderState::Ready
                if self.running_input.is_some()
                    || self.command.is_some()
                    || self.queued_input.is_some()
                    || self.queue.commands.has_pending()
                    || self.inputs.prompt.is_some()
                    || !self.inputs.steering.is_empty()
                    || !self.background_idle() =>
            {
                ActivityPhase::Working
            }
            ProviderState::Ready => ActivityPhase::Idle,
        }
    }
}
