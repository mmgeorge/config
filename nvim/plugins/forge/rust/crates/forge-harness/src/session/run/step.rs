//! Apply queued session work and decide when to wait for another event.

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
        let SessionContext { session_id, services, .. } = env;
        let shutdown_ready = ready_wake.is_none() && self.allowed_work(services).finish_shutdown;
        let start_command = ready_wake.is_none()
            && !shutdown_ready
            && self.deferred_publications.updates.is_empty()
            && self.foreground.is_none()
            && self.steering_ready.is_none()
            && self.select_command(services).is_some();
        // A stopped turn must still drain its running jobs.
        if let Some(turn) = self.foreground.as_mut() {
            turn.start_jobs(false);
        }
        if shutdown_ready {
            self.queue.commands.close(session_id, step);
            drop(self.retained_cancellation.take());
            return StepGate::Exit;
        }
        if start_command {
            return StepGate::Restart;
        }
        StepGate::Proceed
    }

    /// Refresh idle status when a manual compaction starts or stops waiting for session access.
    pub(super) async fn show_pending_compaction(
        &mut self,
        env: &SessionContext,
        step: u64,
    ) {
        let waiting = self
            .command
            .as_ref()
            .is_some_and(ActiveCommand::compaction_waiting)
            || self.queue.commands.has_pending_compaction();
        let observer = &env.services.observer;
        if observer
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
    #[allow(clippy::too_many_arguments)]
    pub(super) async fn advance_turn(
        &mut self,
        env: &SessionContext,
        step: u64,
        foreground_at_entry: bool,
    ) {
        let SessionContext {
            live,
            session_id,
            services,
            ..
        } = env;
        if !foreground_at_entry
            && self.allowed_work(services).start_turn
            && let Some(prepared) = self.staged_turn.take()
        {
            tracing::debug!(session_id, step, "starting queued turn");
            self.foreground = Some(if self.queue.drained {
                ActiveTurn::stopping(prepared, services.publications.clone())
            } else {
                ActiveTurn::new(prepared, services.publications.clone())
            });
        }
        // Starting the turn can change which jobs may run.
        let allow_jobs = self.allowed_work(services).start_turn_jobs;
        if let Some(runtime) = self.foreground.as_mut() {
            runtime.apply_pending_callback(live, allow_jobs && !services.binding_lost()).await;
            runtime.start_jobs(allow_jobs);
        }
    }

    /// Requeue a deferred settings change when its provider becomes available.
    pub(super) async fn retry_configuration(
        &mut self,
        env: &SessionContext,
        step: u64,
        waiting_for_state: &mut bool,
    ) {
        let SessionContext { live, session_id, services } = env;
        if !self.allowed_work(services).retry_deferred_configuration {
            return;
        }
        let Some(deferred) = self.deferred_configuration.as_ref() else {
            return;
        };
        let availability = services.observer.session_events().configuration_availability();
        if availability.is_none_or(|receipt| Some(receipt) == deferred.after) {
            return;
        }
        let Ok(live) = live.try_lock() else {
            *waiting_for_state = true;
            return;
        };
        let patch = match live.retry_patch(&deferred.patch) {
            Ok(Some(patch)) => patch,
            Ok(None) => {
                self.deferred_configuration = None;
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
        match self.queue.intake.submit(Arc::new(request), None, reply) {
            Ok(_) => self.deferred_configuration = None,
            Err(ExecuteCommandError::QueueFull) => {}
            Err(error) => {
                tracing::warn!(session_id, step, %error, "deferred configuration submission failed");
                self.deferred_configuration = None;
            }
        }
    }

    /// Close a waiting exchange once the command that planned to restart it has failed.
    pub(super) async fn close_interrupted_turn(&mut self, env: &SessionContext, step: u64) {
        if self.foreground.is_some() || self.staged_turn.is_some()
            || self.command.is_some() || !self.tasks.stops.is_empty()
        {
            return;
        }
        let Some(FailedRestart { command, reason, exchange }) = self.failed_restart.take() else {
            return;
        };
        let reason = reason.unwrap_or_else(|| {
            "The turn was stopped to apply a change that then failed, so it did not run again."
                .into()
        });
        let result = env.live.lock().await.fail_waiting_exchange(&reason, exchange.as_ref());
        match result {
            Ok(events) => publish_control(events, None, &env.services, step, &command),
            Err(error) => tracing::error!(step, %error, "failed to close interrupted exchange"),
        }
    }

    /// Start the first question tool with capacity, or reject the first callback after closure.
    pub(super) fn start_question_tools(&mut self, env: &SessionContext) {
        use crate::session::question_tool::QuestionToolAdmission;

        let services = &env.services;
        let open = self.allowed_work(services).open_question_tools;
        let Some(index) = self.question_tools.iter().position(|request| {
            !open || !request.waits_for_capacity(&self.question_waits)
        }) else {
            return;
        };
        let request = self.question_tools.remove(index).expect("selected question tool exists");
        let admission = if open {
            let turn = self.foreground.as_ref().and_then(|foreground| foreground.transaction.running());
            let scope = turn.filter(|turn| turn.collection.is_none() && !turn.failure_cleanup_active)
                .map(|turn| &turn.context.scope);
            QuestionToolAdmission::Open { scope }
        } else {
            QuestionToolAdmission::Closed
        };
        if request.apply(admission, services, &mut self.question_waits) {
            self.question_inputs.request();
            services.observer.input.changed.notify_one();
        }
    }

    /// Start one queued command, giving a selected Stop priority over the head.
    pub(super) async fn start_command(
        &mut self,
        env: &SessionContext,
        step: u64,
        command_at_entry: bool,
    ) {
        let SessionContext { session_id, services, .. } = env;
        let Some(selected) = self.select_command(services) else {
            return;
        };
        let stop = match selected {
            CommandStart::Head => None,
            CommandStart::Stop(sequence) => Some(sequence),
        };
        if command_at_entry && (stop.is_none() || !self.command.as_ref().is_some_and(ActiveCommand::can_stop)) {
            return;
        }
        let Some(queued) = self.queue.commands.start(stop, session_id, step) else {
            return;
        };
        if self.provider_state == ProviderState::Failed {
            let failure = if matches!(queued.request.command, Command::CancelExchange(_)) {
                CommandError::ProviderFailed
            } else {
                CommandError::SessionUnavailable(self.failure_reason.clone()
                    .expect("failed session retains its cause"))
            };
            self.queue.commands.finish(queued, Err(failure), session_id, step);
            return;
        }
        if matches!(&queued.request.command,
            Command::ConfigureSession(crate::session::command::ConfigurationChange::Settings(_))
        ) {
            self.deferred_configuration = None;
            self.configuration_attempt = Some(ConfigurationAttempt {
                command: queued.request.id.clone(),
                availability: services.observer.session_events().configuration_availability(),
            });
        }
        if !self.stop_target_matches(&queued, services) {
            self.queue.commands.finish(
                queued,
                Ok(CommandOutcome::Cancelled(crate::session::command::CancellationOutcome::NoWork)),
                session_id,
                step,
            );
            return;
        }
        if matches!(&queued.request.command, Command::CancelExchange(request) if request.steering.is_empty())
            || matches!(&queued.request.command, Command::Task(crate::session::command::TaskCommand::Pause(_)))
        {
            self.stop(env, queued, step).await;
            return;
        }
        self.command = Some(ActiveCommand::start(queued, services, self.foreground.is_some()));
    }

    /// Advance a provider restart once the session is idle.
    pub(super) async fn restart_provider(&mut self, env: &SessionContext, step: u64) {
        let SessionContext { live, services, .. } = env;
        let allowed = self.allowed_work(services);
        // A closed event stream cannot accept another prompt.
        if allowed.request_restart {
            if services.observer.session_events().binding_lost() {
                self.recover_after_binding_loss(env, step);
            } else {
                self.recover_after_failure(
                    env, step, FailedWork::StreamClosed, Recovery::ReplaceSession,
                );
            }
        }
        if !self.restart.active() {
            if self.provider_state == ProviderState::Retiring && allowed.restart_idle {
                self.resume_provider(services);
            }
            return;
        }
        if self.queue.commands.storage_unavailable() {
            self.restart.block(crate::session::provider_lifecycle::ProviderLifecycleError::StateUnavailable);
            self.fail_session(services);
            return;
        }
        if !allowed.restart_idle && !self.restart.started() {
            return;
        }
        let progress = {
            let mut live = live.lock().await;
            self.restart.advance(allowed.restart_idle, &mut live, services)
        };
        match progress {
            // Another restart may already have replaced the failed provider.
            Ok(true)
                if matches!(self.provider_state, ProviderState::Restarting | ProviderState::Retiring) =>
            {
                self.restart_succeeded(env, step);
            }
            Ok(false) if self.restart.started() && !self.queue.commands.storage_unavailable() => {
                self.begin_restart(services);
            }
            Ok(_) => {}
            Err(error) => self.restart_failed(env, step, error),
        }
    }

    /// Advance question input, publication delivery, reconnect, and the steering preview.
    pub(super) async fn deliver_updates(
        &mut self,
        env: &SessionContext,
        step: u64,
    ) {
        let SessionContext {
            session_id,
            services,
            ..
        } = env;
        let steering_status = self.turn_status();
        if !self.queue.drained && !self.queue.commands.storage_unavailable() {
            match self
                .question_inputs
                .update(services)
            {
                Ok(Some(progress)) => tracing::debug!(
                    session_id,
                    step,
                    revision = progress.revision,
                    "question input reconciled"
                ),
                Ok(None) => {}
                Err(error) => {
                    tracing::warn!(session_id, step, %error, "question input reconciliation failed")
                }
            }
        }
        let publication_transport = self
            .reconnect_requests
            .is_empty()
            .then_some(self.command_messages.as_ref())
            .flatten();
        use crate::session::publication::PublicationProgress;
        match self.publication_sender.update(&services.publications, publication_transport) {
            Ok(Some(PublicationProgress::Offering(sequence))) => tracing::debug!(
                session_id,
                step,
                sequence = sequence.get(),
                "offering publication"
            ),
            Ok(Some(PublicationProgress::Admitted(sequence))) => tracing::debug!(
                session_id,
                step,
                sequence = sequence.get(),
                "publication admitted"
            ),
            Ok(Some(PublicationProgress::Uncertain(sequence))) => tracing::warn!(
                session_id,
                step,
                sequence = sequence.get(),
                "publication delivery uncertain"
            ),
            Ok(None) => {}
            Err(error) => tracing::warn!(session_id, step, %error, "publication delivery failed"),
        }
        self.advance_reconnect(env, step).await;
        if self.steering_ready.is_none()
            && !matches!(
                &self.pending_wake,
                Some(Wake::InputSend(InputSendTarget::Steering(_), _))
            )
        {
            self.steering_ready =
                next_steering(&mut self.inputs.steering, steering_status).now_or_never();
        }
        // A cancelled restart cannot open the provider again. Mark it failed so shutdown can finish.
        if self.queue.drained
            && self.restart.close_pending()
            && matches!(
                self.provider_state,
                ProviderState::Restarting | ProviderState::Retiring
            )
        {
            self.fail_session(services);
        }
    }

    /// Retry publication storage recovery when due, then flush deferred publications.
    pub(super) async fn flush_updates(
        &mut self,
        env: &SessionContext,
        step: u64,
    ) {
        let SessionContext {
            session_id,
            services,
            ..
        } = env;
        let Self {
            publication_recovery_at,
            deferred_publications,
            ..
        } = self;
        if services.publications.retention_failed() {
            self.queue.commands.retention_failed(session_id, step);
        }
        if services.publications.has_retention_retries()
            && publication_recovery_at
                .is_none_or(|deadline| tokio::time::Instant::now() >= deadline)
        {
            if let Err(error) = services.publications.retry_retention() {
                tracing::warn!(session_id, step, %error, "required publication retention retry failed");
            }
            *publication_recovery_at = services
                .publications
                .has_retention_retries()
                .then(|| tokio::time::Instant::now() + std::time::Duration::from_millis(250));
        }
        if !deferred_publications.updates.is_empty() {
            publish_updates(
                deferred_publications,
                &mut self.queue.commands,
                Vec::new(),
                &env.services,
                step,
            )
            .await;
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
        let SessionContext { session_id, services, .. } = env;
        if self.queue.commands.storage_unavailable() && self.provider_state != ProviderState::Failed {
            self.failure_reason.get_or_insert_with(|| {
                "Session state could not be committed. Select the session in /sessions and press Enter to reopen it.".into()
            });
            self.fail_session(services);
        }
        publish_activity(
            self.activity(),
            self.foreground.as_ref().map(|turn| turn.id),
            self.failure_reason.clone(),
            services,
        );
        if self.queue.drained {
            if self.command.is_none() && self.shutdown.is_none() && !self.restart.active() {
                self.shutdown = Some(crate::session::shutdown::SessionShutdown::start(services));
            }
            self.question_waits.close();
            let _ = self.check_runs.cancel_all();
        }
        if let Err(error) = self.question_waits.update(&services.observer.questions)
            && error.error().requires_storage_fence()
        {
            self.queue.commands.retention_failed(session_id, step);
            services.provider_slot.close();
        }
    }

    fn activity(&self) -> crate::session::ActivityPhase {
        use crate::session::ActivityPhase;

        match self.provider_state {
            ProviderState::Failed => ActivityPhase::Unavailable,
            ProviderState::Retiring => ActivityPhase::Idle,
            ProviderState::Stopping | ProviderState::Restarting => ActivityPhase::Working,
            ProviderState::Ready if self.foreground.is_some()
                || self.command.is_some()
                || self.staged_turn.is_some()
                || self.queue.commands.has_pending()
                || self.inputs.prompt.is_some()
                || !self.inputs.steering.is_empty()
                || !self.tasks.input_stops.is_empty()
                || !self.tasks.failed_turns.is_empty()
                || !self.tasks.stops.is_empty()
                || !self.tasks.rollbacks.is_empty()
                || !self.check_runs.is_empty() => ActivityPhase::Working,
            ProviderState::Ready => ActivityPhase::Idle,
        }
    }
}
