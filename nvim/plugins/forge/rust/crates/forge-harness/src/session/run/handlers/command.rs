//! Apply command wakes for the session loop.

use super::super::editor_updates::{send_command_events, send_task_state, send_updates};
use super::super::*;
use crate::HarnessError;
use crate::session::{
    command::ConfigurationChange,
    command_records::CommandRecordError,
    input_command::InputCommandRun,
    rollback::{RollbackError, RollbackOutcome},
    turn_command::{TurnCommandEvent, TurnCommandRun},
    turn_stop::StopEvent,
};

impl SessionLoop {
    /// Apply one active-command fact.
    pub(in crate::session::run) async fn command_wake(
        &mut self,
        env: &SessionContext,
        step: u64,
        input_status: &TurnStatus,
        wake: CommandEvent,
    ) -> WakeEnd {
        let SessionContext {
            live,
            session_id,
            services,
            ..
        } = env;
        match wake {
            CommandEvent::Input(prepared) => {
                let run = match self.command.as_mut() {
                    Some(ActiveCommand::Turn(run)) => run
                        .handoff_input
                        .take()
                        .expect("input evidence belongs to the steering handoff"),
                    _ => {
                        let Some(ActiveCommand::Input(run)) = self.command.take() else {
                            unreachable!("input evidence belongs to the active input command")
                        };
                        run
                    }
                };
                self.finish_input(run, prepared, env, step).await;
            }
            CommandEvent::Configuration => {
                let Some(ActiveCommand::Configuration(queued)) = self.command.take() else {
                    unreachable!(
                        "configuration readiness belongs to the active configuration command"
                    )
                };
                if self.queue.commands.storage_unavailable() {
                    let mut queued = queued;
                    queued.fail_waiters(
                        crate::session::command::ExecuteCommandError::OutcomeUncommitted,
                    );
                } else {
                    let applied = crate::session::configuration::apply_configuration(
                        &queued,
                        services,
                        &mut *live.lock().await,
                    );
                    match applied {
                        Ok(outcome) => self.queue.commands.finish(
                            queued,
                            Ok(CommandOutcome::Configured(outcome)),
                            session_id,
                            step,
                        ),
                        Err(crate::session::configuration::ConfigurationCommitError::Settings(
                            error,
                        )) if crate::history::database::storage_busy(&error) => {
                            // Contention rolled the settings write back, so nothing is unknown.
                            self.queue.commands.finish(
                                queued,
                                Err(CommandError::StorageBusy),
                                session_id,
                                step,
                            );
                        }
                        Err(error) => {
                            self.queue.commands.fail_unrecorded(
                                queued,
                                CommandRecordError::UpdateFailed(Box::new(error)),
                                session_id,
                                step,
                            );
                        }
                    }
                }
            }
            CommandEvent::Task(event) => {
                let task_send = self.allowed_work(services).task_send;
                let Some(ActiveCommand::Task(mut run)) = self.command.take() else {
                    unreachable!("task facts belong to the retained active task command")
                };
                let id = run.command.request.id.clone();
                tracing::debug!(session_id, step, "updating task command");
                let progress = match self.inputs.submissions.record_acceptance(services) {
                    Ok(()) => run.update(
                        event,
                        input_status.clone(),
                        &mut *live.lock().await,
                        services,
                        !self.queue.commands.storage_unavailable(),
                        task_send == crate::session::task_command::TaskSendGate::Open,
                    ),
                    Err(error) => {
                        run.consume_completed_worker(&event);
                        Err(OperationError::Domain(error.into()))
                    }
                };
                let rejection = match &progress {
                    Err(error @ OperationError::Validation(_)) => Some(error.diagnostic()),
                    Err(error @ OperationError::Domain(source))
                        if !crate::session::failure::storage_failure(source) =>
                    {
                        Some(error.diagnostic())
                    }
                    Ok(TaskCommandProgress::Finished {
                        outcome: Err(error),
                        ..
                    }) => Some(error.to_string()),
                    _ => None,
                };
                if let Some(reason) = rejection
                    && let Err(error) = run.reject_recorded_acceptance(services, &reason)
                {
                    tracing::error!(session_id, step, %error, "task acceptance rejection could not be recorded");
                    self.queue.commands.retention_failed(session_id, step);
                }
                queue_stop_events(self.running_input.as_mut(), || run.take_turn_event());
                match progress {
                    Ok(TaskCommandProgress::SendInput { message, permits }) => {
                        services.cancellation.arm();
                        self.inputs.prompt = Some(InputSend::start(
                            *message,
                            permits.provider,
                            permits.command_permit,
                            None,
                            services,
                        ));
                        // Publish the new task revision before reporting its confirmed dispatch.
                        send_task_state(&env.live, services, Some(&id), step).await;
                        self.command = Some(ActiveCommand::Task(run));
                    }
                    Ok(TaskCommandProgress::GoalChanged { message, permit }) => {
                        self.ask_provider_to_wrap_up(env, *message, permit).await;
                        send_task_state(&env.live, services, Some(&id), step).await;
                        self.command = Some(ActiveCommand::Task(run));
                    }
                    Ok(TaskCommandProgress::Waiting { events }) => {
                        send_command_events(events, &env.services, step, &id);
                        self.command = Some(ActiveCommand::Task(run));
                    }
                    Ok(TaskCommandProgress::Finished { outcome, events }) => {
                        // A failed creation cannot become an implicit readiness retry after releasing its command slot.
                        if outcome.is_err()
                            && matches!(
                                run.checkpoint(),
                                Some(
                                    crate::session::command::TaskCommandCheckpoint::InputPending { .. }
                                )
                            )
                        {
                            let suspension = services.view.input.snapshot().and_then(|input| {
                                if input.suspended {
                                    Ok(None)
                                } else {
                                    services
                                        .view
                                        .input
                                        .suspend(true, Some(id.as_str()))
                                        .map(Some)
                                }
                            });
                            match suspension {
                                Ok(Some(update)) => {
                                    if let Err(error) = services.editor.send_input_update(&update) {
                                        tracing::warn!(session_id, step, %error, "could not send input queue change");
                                    }
                                }
                                Ok(None) => {}
                                Err(error) => {
                                    self.queue.commands.fail_unrecorded(
                                        run.command,
                                        CommandRecordError::UpdateFailed(Box::new(error)),
                                        session_id,
                                        step,
                                    );
                                    return WakeEnd::RestartStep;
                                }
                            }
                        }
                        // The command activated its task before scheduling the input that task
                        // depends on. With no dispatch, the task returns to paused in this step,
                        // so no snapshot shows a working task that has no turn.
                        if matches!(
                            &outcome,
                            Err(CommandError::TaskSynchronization {
                                failure: crate::session::command::TaskSynchronizationError::InputUnavailable,
                                ..
                            })
                        )
                            && let Err(error) = run.pause_after_send_failure(services) {
                                    self.queue.commands.fail_unrecorded(
                                        run.command,
                                        CommandRecordError::UpdateFailed(Box::new(error)),
                                        session_id,
                                        step,
                                    );
                                    return WakeEnd::RestartStep;
                            }
                        send_task_state(&env.live, services, Some(&id), step).await;
                        send_command_events(events, &env.services, step, &id);
                        self.queue.commands.finish(
                            run.command,
                            outcome.map(CommandOutcome::Task),
                            session_id,
                            step,
                        );
                    }
                    Err(OperationError::Stop(StopError::Rejected(failure))) => {
                        self.cleanup.failed_restart = Some(FailedRestart::new(id.clone()));
                        let (queued, work) = run.into_stopped_work();
                        drop(work);
                        self.queue
                            .commands
                            .finish(queued, Err(failure), session_id, step);
                    }
                    Err(error) => {
                        let mut failed_restart = FailedRestart::new(id.clone());
                        let checkpoint = run.checkpoint().cloned();
                        let task_update_timed_out = run.building_task_change()
                            && matches!(&error, OperationError::JobDeadline);
                        // A dispatch lost after the task change committed leaves the same working
                        // task with no turn that an input that never started does. A turn that failed
                        // before its send leaves it the same way: re-admitting the input would
                        // repeat a failure the host cannot yet explain, so the task pauses with
                        // that turn's cause for the user to resume.
                        let unsent = matches!(
                            &error,
                            OperationError::SendUnconfirmed | OperationError::InputSendRefused(_)
                        );
                        if let OperationError::InputSendRefused(cause) = &error {
                            failed_restart.reason = Some(format!(
                                "The turn was stopped to apply a task change, and the task's own turn failed before it started: {cause}"
                            ));
                        }
                        self.cleanup.failed_restart = Some(failed_restart);
                        if unsent {
                            let _ = run.pause_after_send_failure(services);
                        }
                        let (queued, work) = run.into_stopped_work();
                        self.provider.begin_stop(services);
                        if task_update_timed_out {
                            self.queue.commands.finish(
                                queued,
                                Err(CommandError::Task(
                                    crate::session::command::TaskCommandError::CommandTimedOut,
                                )),
                                session_id,
                                step,
                            );
                        } else if let Some(committed) = checkpoint.filter(|_| unsent) {
                            let failure = match &error {
                                OperationError::InputSendRefused(cause) => {
                                    crate::session::command::TaskSynchronizationError::InputSendRefused {
                                        cause: cause.clone(),
                                    }
                                }
                                _ => crate::session::command::TaskSynchronizationError::SendUnconfirmed,
                            };
                            self.queue.commands.finish(
                                queued,
                                Err(CommandError::TaskSynchronization { committed, failure }),
                                session_id,
                                step,
                            );
                        } else {
                            self.stopped_command_finish(env, step, queued, error);
                        }
                        self.cleanup.stop_command(id, work, services);
                    }
                }
                services.view.input.changed.notify_one();
            }
            CommandEvent::Turn(event) => {
                return self
                    .apply_turn_command(env, step, input_status, event)
                    .await;
            }
        }
        WakeEnd::Finished
    }

    async fn apply_turn_command(
        &mut self,
        env: &SessionContext,
        step: u64,
        turn: &TurnStatus,
        event: TurnCommandEvent,
    ) -> WakeEnd {
        let SessionContext {
            live,
            session_id,
            services,
            ..
        } = env;
        let Some(ActiveCommand::Turn(mut run)) = self.command.take() else {
            unreachable!("the event belongs to the active command")
        };
        if matches!(event, StopEvent::Replace(_)) && self.can_join_steering() {
            // The old turn has settled. Apply input that was already submitted first, in order,
            // so that the new turn carries it.
            run.hold(event);
            self.join_steering(env, step, run).await;
            return WakeEnd::RestartStep;
        }
        let id = run.command.request.id.clone();
        let stage = event.name();
        let mut events = Vec::new();
        let recorded = self.inputs.submissions.record_acceptance(services);
        let progress = match recorded {
            Ok(()) if !self.queue.commands.storage_unavailable() => run.update(
                event,
                turn.clone(),
                self.running_turn(),
                &mut *live.lock().await,
                services,
                &mut events,
            ),
            Ok(()) => {
                run.keep(event);
                Err(OperationError::StorageUncommitted)
            }
            Err(error) => {
                run.keep(event);
                Err(OperationError::Domain(error.into()))
            }
        };
        queue_stop_events(self.running_input.as_mut(), || run.take_turn_event());
        send_command_events(events, services, step, &id);
        send_updates(&mut self.queue.commands, run.take_updates(), services, step).await;
        if let Some(turn) = run.take_new_turn() {
            self.queued_input = Some(QueuedInput {
                id: turn.id,
                request: turn.request,
                reply: None,
                updates: turn.updates,
                provider_permit: turn.provider_permit,
            });
        }
        match progress {
            Ok(None) => self.command = Some(ActiveCommand::Turn(run)),
            Ok(Some(result)) => self.finish_turn_command(env, step, *run, result),
            Err(error) => {
                tracing::warn!(session_id, step, stage, storage = ?error.storage_cause(), %error, "turn command failed");
                self.fail_turn_command(env, step, *run, error);
            }
        }
        WakeEnd::Finished
    }

    /// Record the command's result, and keep collecting its work if a rollback did not recover.
    fn finish_turn_command(
        &mut self,
        env: &SessionContext,
        step: u64,
        run: TurnCommandRun,
        result: Result<CommandOutcome, CommandError>,
    ) {
        let SessionContext {
            session_id,
            services,
            ..
        } = env;
        if matches!(&result, Ok(outcome) if outcome.configuration_resume_failed()) {
            self.cleanup.failed_restart = Some(FailedRestart {
                command: run.command.request.id.clone(),
                reason: Some(CommandOutcome::CONFIGURATION_RESUME_FAILURE.into()),
                exchange: None,
            });
        }
        if matches!(
            &result,
            Ok(CommandOutcome::Rollback(RollbackOutcome::Restored))
        ) {
            services.editor.expedite_document();
        }
        let unrecovered = matches!(
            &result,
            Err(CommandError::Rollback(RollbackError::RecoveryRequired))
        );
        let (command, work) = run.into_stopped_work();
        if unrecovered {
            self.provider.begin_stop(services);
            self.cleanup
                .stop_command(command.request.id.clone(), work, services);
        }
        self.queue
            .commands
            .finish(command, result, session_id, step);
    }

    /// Check whether a prompt or Stop is waiting that must run before the steering turn opens.
    fn can_join_steering(&self) -> bool {
        let commands = &self.queue.commands;
        !self.queue.drained
            && !commands.storage_unavailable()
            && (!self.queue.receiver.is_empty()
                || commands.next_command().is_some_and(Command::is_prompt)
                || self.provider.ready() && commands.pending_stop().is_some())
    }

    async fn join_steering(
        &mut self,
        env: &SessionContext,
        step: u64,
        mut run: Box<TurnCommandRun>,
    ) {
        if let Ok(received) = self.queue.receiver.try_recv() {
            debug_assert!(self.pending_wake.is_none());
            self.pending_wake = Some(Wake::Event(Box::new(Some(received))));
            self.command = Some(ActiveCommand::Turn(run));
            return;
        }
        let commands = &mut self.queue.commands;
        if commands.next_command().is_some_and(Command::is_prompt)
            && let Some(input) = commands.start(None, &env.session_id, step)
        {
            let workspace = env.services.view.input.workspace();
            run.handoff_input = Some(InputCommandRun::start(input, workspace));
            self.command = Some(ActiveCommand::Turn(run));
            return;
        }
        self.command = Some(ActiveCommand::Turn(run));
        self.start_command(env, step, true).await;
    }

    /// Get the turn whose provider call has started.
    fn running_turn(&self) -> Option<uuid::Uuid> {
        let input = self.running_input.as_ref()?;
        input.request.as_ref()?.running()?;
        Some(input.id)
    }

    fn fail_turn_command(
        &mut self,
        env: &SessionContext,
        step: u64,
        run: TurnCommandRun,
        error: OperationError,
    ) {
        let SessionContext {
            session_id,
            services,
            ..
        } = env;
        let id = run.command.request.id.clone();
        match error {
            OperationError::Validation(error) => {
                self.retry_refused_settings(&run, &error);
                let reason = rejected_configuration(&error);
                self.queue.commands.finish(
                    run.command,
                    Err(CommandError::ConfigurationRejected(reason)),
                    session_id,
                    step,
                );
            }
            OperationError::Stop(StopError::Rejected(failure)) => {
                self.cleanup.failed_restart = Some(FailedRestart::new(id));
                self.queue
                    .commands
                    .finish(run.command, Err(failure), session_id, step);
            }
            error => {
                let mut failed_restart = FailedRestart::new(id.clone());
                self.provider.begin_stop(services);
                let (queued, work) = run.into_stopped_work();
                let error = match error {
                    OperationError::SteeringUnsent(error) => {
                        let target = queued.stop_target.as_ref();
                        failed_restart.exchange = target
                            .and_then(|target| target.invocation.as_ref())
                            .map(|scope| scope.exchange_id.clone());
                        failed_restart.reason =
                            Some("The original turn settled, but the steer was not sent.".into());
                        Ok(CommandError::SteeringReplacementFailed(format!(
                            "{error:#}"
                        )))
                    }
                    error => error.into_command_error(),
                };
                match error {
                    Ok(error) => self
                        .queue
                        .commands
                        .finish(queued, Err(error), session_id, step),
                    Err(error) => self.stopped_command_finish(env, step, queued, error),
                }
                self.cleanup.failed_restart = Some(failed_restart);
                self.cleanup.stop_command(id, work, services);
            }
        }
    }

    /// Send settings again later if the provider refused them only because a turn was active.
    fn retry_refused_settings(&mut self, run: &TurnCommandRun, error: &HarnessError) {
        let Command::ConfigureSession(ConfigurationChange::Settings(patch)) =
            &run.command.request.command
        else {
            return;
        };
        if matches!(error.kind(), HarnessError::ProviderError(error) if configuration_waits_for_turn(error))
        {
            self.settings_retry.refused = Some(RefusedSettings {
                patch: patch.clone(),
                after: self.settings_retry.attempted.take(),
            });
        }
    }

    /// Finish a command whose work had to be stopped, under the outcome its failure selects.
    pub(in crate::session::run) fn stopped_command_finish(
        &mut self,
        env: &SessionContext,
        step: u64,
        queued: crate::session::command_queue::QueuedCommand,
        failure: OperationError,
    ) {
        let SessionContext { session_id, .. } = env;
        let operation = queued.request.command.name();
        match failure.into_stopped_command(operation) {
            crate::session::failure::StoppedCommand::Failed(failure) => {
                self.queue
                    .commands
                    .finish(queued, Err(failure), session_id, step)
            }
            crate::session::failure::StoppedCommand::Uncommitted => {
                self.queue.commands.fail_unrecorded(
                    queued,
                    CommandRecordError::ResultUnrecorded,
                    session_id,
                    step,
                )
            }
        }
    }
}

fn rejected_configuration(error: &HarnessError) -> ConfigurationError {
    match error.kind() {
        HarnessError::ConfigurationError(reason) => reason.clone(),
        HarnessError::ProviderError(error) => ConfigurationError::provider(
            forge_provider_api::ProviderOperation::ThreadConfigure,
            error,
        ),
        _ => ConfigurationError::Unavailable,
    }
}

/// Retry only if the provider left settings unchanged because a turn was active.
fn configuration_waits_for_turn(error: &crate::session::provider::ProviderError) -> bool {
    match error.outcome() {
        crate::session::provider::ProviderError::Failure { failure, .. } => {
            failure.operation() == forge_provider_api::ProviderOperation::ThreadConfigure
                && failure.kind() == forge_provider_api::ProviderErrorKind::ExecutionActive
                && failure.disposition() == forge_provider_api::FailureDisposition::Unchanged
        }
        crate::session::provider::ProviderError::InputNotConsumed(Some(source)) => {
            configuration_waits_for_turn(source)
        }
        crate::session::provider::ProviderError::Combined { primary, secondary } => {
            configuration_waits_for_turn(primary)
                && secondary
                    .iter()
                    .all(crate::session::ProviderSettingsUpdate::unchanged_failure)
        }
        _ => false,
    }
}
