//! Apply command wakes for the session loop.

use super::super::*;

impl SessionLoop {
    /// Steer a task-change notice into the running root turn through the ordinary steering lane.
    ///
    /// Returns whether the steer was installed. A turn that cannot take one, because it is
    /// finishing, the provider has no native steering, or the lane is full, gets no notice; the
    /// new task's entry still runs as the next turn, so the change is never lost.
    pub(in crate::session::run) async fn steer_task_notice(
        &mut self,
        env: &SessionContext,
        start: crate::session::task_command::TaskSteerStart,
        has_output: bool,
    ) -> bool {
        if !has_output {
            return false;
        }
        if !matches!(self.provider_state, ProviderState::Ready)
            || self.inputs.steering.len() >= crate::session::provider::SteeringLane::CAPACITY
            || self.inputs.steering.contains_key(&start.message.id)
            || !env
                .services
                .observer
                .native_steer_supported()
                .unwrap_or(false)
        {
            return false;
        }
        let Ok(order) = self.inputs.order.clone().try_acquire_owned() else {
            return false;
        };
        let target = {
            let live = env.live.lock().await;
            let Some(parent) = live
                .parent_input
                .capture()
                .filter(crate::session::provider::SteeringTarget::is_open)
            else {
                return false;
            };
            SteeringRoute::parent(
                parent,
                live.provider_threads(),
                crate::session::provider::SessionId::from(env.session_id.as_str()),
            )
        };
        self.inputs.steering.insert(
            start.message.id.clone(),
            InputSend::start_steering(
                start.message,
                start.control,
                order,
                target,
                &env.services,
            ),
        );
        true
    }

    /// Apply one active-command fact.
    #[allow(clippy::too_many_arguments)]
    pub(in crate::session::run) async fn command_wake(
        &mut self,
        env: &SessionContext,
        step: u64,
        foreground_status: &TurnStatus,
        wake: CommandEvent,
    ) -> WakeEnd {
        let SessionContext {
            live,
            session_id,
            services,
            ..
        } = env;
        let task_send = self.allowed_work(services).task_send;
        match wake {
            CommandEvent::Input(prepared) => {
                let run = match self.command.as_mut() {
                    Some(ActiveCommand::NativeCommand(native)) => native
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
                self.finish_input(run, prepared, env, step)
                    .await;
            }
            CommandEvent::Configuration => {
                let Some(ActiveCommand::Configuration(queued)) = self.command.take() else {
                    unreachable!(
                        "configuration readiness belongs to the active configuration command"
                    )
                };
                if self.queue.commands.storage_unavailable() {
                    let mut queued = queued;
                    self.queue
                        .commands
                        .lose_observation(&mut queued, session_id, step);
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
                        Err(crate::session::configuration::ConfigurationCommitError::Rejected(
                            reason,
                        )) => {
                            self.queue.commands.finish(
                                queued,
                                Err(CommandError::ConfigurationRejected(reason)),
                                session_id,
                                step,
                            );
                        }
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
            CommandEvent::Rollback(event) => {
                let Some(ActiveCommand::Rollback(mut run)) = self.command.take() else {
                    unreachable!("rollback facts belong to the retained rollback command")
                };
                let id = run.command.request.id.clone();
                let (progress, catalog) = {
                    let mut live = live.lock().await;
                    let progress = run.update(
                        event,
                        foreground_status.clone(),
                        &mut live,
                        services,
                        !self.queue.commands.storage_unavailable(),
                    );
                    let catalog = if matches!(
                        &progress,
                        Ok(RollbackProgress::Finished { outcome: Ok(_), .. })
                    ) {
                        services.provider.replace(live.provider_handle());
                        Some(live.provider_session_settings())
                    } else {
                        None
                    };
                    (progress, catalog)
                };
                collection_signals_move(self.foreground.as_mut(), || run.take_collection_signal());
                if let Some(catalog) = catalog {
                    match catalog {
                        Ok(catalog) => {
                            services.provider.publish(catalog).await;
                        }
                        Err(error) => {
                            tracing::error!(session_id, step, %error, "configuration catalog refresh failed");
                            self.fail_session(services);
                        }
                    }
                }
                match progress {
                    Ok(RollbackProgress::Waiting { events, input }) => {
                        publish_control(events, input.as_deref(), &env.services, step, &id);
                        self.command = Some(ActiveCommand::Rollback(run));
                    }
                    Ok(RollbackProgress::Finished { outcome, events }) => {
                        if matches!(
                            &outcome,
                            Err(crate::session::rollback::RollbackError::RecoveryRequired)
                        ) {
                            self.begin_stop(services);
                            publish_control(events, None, &env.services, step, &id);
                            let (queued, recovery) = run.into_recovery();
                            self.queue.commands.finish(
                                queued,
                                outcome
                                    .map(CommandOutcome::Rollback)
                                    .map_err(CommandError::Rollback),
                                session_id,
                                step,
                            );
                            self.tasks.rollbacks.spawn(async move { (id, recovery.collect().await) });
                            return WakeEnd::RestartStep;
                        }
                        publish_control(events, None, &env.services, step, &id);
                        if matches!(
                            &outcome,
                            Ok(crate::session::rollback::RollbackOutcome::Restored)
                        ) {
                            services.publications.expedite_document();
                        }
                        self.queue.commands.finish(
                            run.command,
                            outcome
                                .map(CommandOutcome::Rollback)
                                .map_err(CommandError::Rollback),
                            session_id,
                            step,
                        );
                    }
                    Err(error) => {
                        let (queued, recovery) = run.into_recovery();
                        self.begin_stop(services);
                        self.stopped_command_finish(env, step, queued, error);
                        self.tasks.rollbacks.spawn(async move { (id, recovery.collect().await) });
                    }
                }
            }
            CommandEvent::Task(event) => {
                let Some(ActiveCommand::Task(mut run)) = self.command.take() else {
                    unreachable!("task facts belong to the retained active task command")
                };
                let id = run.command.request.id.clone();
                let source_plan = run.captured_plan();
                let task = run.captured_task();
                tracing::debug!(
                    session_id,
                    step,
                    has_plan = source_plan.is_some(),
                    has_task = task.is_some(),
                    "updating task command"
                );
                let progress = match self.inputs.submissions.record_acceptance(services) {
                    Ok(()) => run.update(
                        event,
                        foreground_status.clone(),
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
                collection_signals_move(self.foreground.as_mut(), || run.take_collection_signal());
                match progress {
                    Ok(TaskCommandProgress::SendInput(start)) => {
                        let start = *start;
                        services.cancellation.arm();
                        self.inputs.prompt = Some(InputSend::start(
                            start.message,
                            start.capabilities.provider,
                            start.capabilities.control,
                            None,
                            services,
                        ));
                        // Publish the new task revision before reporting its confirmed dispatch.
                        publish_task_state(env, &id, step).await;
                        self.command = Some(ActiveCommand::Task(run));
                    }
                    Ok(TaskCommandProgress::SteerInput(start)) => {
                        let input = start.message.id.clone();
                        let steered = self
                            .steer_task_notice(env, *start, self.command_messages.is_some())
                            .await;
                        tracing::debug!(
                            session_id,
                            step,
                            ?input,
                            steered,
                            "task steering resolved"
                        );
                        publish_task_state(env, &id, step).await;
                        self.command = Some(ActiveCommand::Task(run));
                    }
                    Ok(TaskCommandProgress::Waiting { events, input }) => {
                        publish_control(events, input.as_ref(), &env.services, step, &id);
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
                            let suspension = services.observer.input.snapshot().and_then(|input| {
                                if input.suspended {
                                    Ok(None)
                                } else {
                                    services.observer.input.suspend(true, Some(id.as_str())).map(Some)
                                }
                            });
                            match suspension {
                                Ok(Some(update)) => publish_input_update(
                                    &update,
                                    services,
                                    session_id,
                                    step,
                                ),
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
                        publish_task_state(env, &id, step).await;
                        publish_control(events, None, &env.services, step, &id);
                        self.queue.commands.finish(
                            run.command,
                            outcome.map(CommandOutcome::Task),
                            session_id,
                            step,
                        );
                    }
                    Err(OperationError::Stop(StopError::Rejected(failure))) => {
                        self.failed_restart = Some(FailedRestart::new(id.clone()));
                        let (queued, retained) = run.into_retained();
                        drop(retained);
                        self.queue
                            .commands
                            .finish(queued, Err(failure), session_id, step);
                    }
                    Err(error) => {
                        let mut failed_restart = FailedRestart::new(id.clone());
                        let checkpoint = run.checkpoint().cloned();
                        let task_update_timed_out =
                            run.building_task_change() && matches!(&error, OperationError::JobDeadline);
                        // A dispatch lost after the task change committed leaves the same working
                        // task with no turn that an unscheduled input does. A turn that failed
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
                        self.failed_restart = Some(failed_restart);
                        if unsent {
                            let _ = run.pause_after_send_failure(services);
                        }
                        let (queued, retained) = run.into_retained();
                        self.begin_stop(services);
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
                        stop_collect_spawn(&mut self.tasks.stops, id, retained, services);
                    }
                }
                services.observer.input.changed.notify_one();
            }
            CommandEvent::NativeCommand(event) => {
                let Some(ActiveCommand::NativeCommand(mut run)) = self.command.take() else {
                    unreachable!("native policy evidence belongs to the active policy command")
                };
                if !self.queue.drained
                    && !self.queue.commands.storage_unavailable()
                    && run.preparing_steering_replacement()
                    && matches!(
                        event,
                        crate::session::native_command::NativeCommandEvent::Ready
                    )
                {
                    // The native interrupt has settled. Apply already-admitted input before
                    // freezing the replacement, using the ordinary submit path and FIFO order.
                    if let Ok(received) = self.queue.receiver.try_recv() {
                        debug_assert!(self.pending_wake.is_none());
                        self.pending_wake = Some(Wake::Event(Box::new(Some(received))));
                        self.command = Some(ActiveCommand::NativeCommand(run));
                        return WakeEnd::RestartStep;
                    }
                    if self.queue.commands.next_command().is_some_and(Command::is_prompt)
                        && let Some(input) = self.queue.commands.start(None, session_id, step)
                    {
                        run.handoff_input = Some(InputCommandRun::start(input, services.observer.input.workspace()));
                        self.command = Some(ActiveCommand::NativeCommand(run));
                        return WakeEnd::RestartStep;
                    }
                    if self.provider_state == ProviderState::Ready
                        && self.queue.commands.pending_stop().is_some()
                    {
                        self.command = Some(ActiveCommand::NativeCommand(run));
                        self.start_command(env, step, true).await;
                        return WakeEnd::RestartStep;
                    }
                }
                let id = run.command.request.id.clone();
                let preparing_steering_replacement = run.preparing_steering_replacement()
                    && matches!(
                        &event,
                        crate::session::native_command::NativeCommandEvent::Ready
                    );
                let stage = if preparing_steering_replacement {
                    "preparing_steering_replacement"
                } else {
                    event.name()
                };
                let progress = match self.inputs.submissions.record_acceptance(services) {
                    Ok(()) => {
                        let mut live = live.lock().await;
                        let running = self.foreground.as_ref().and_then(|turn| {
                            turn.transaction.running()?;
                            Some((turn.id, turn.transaction.exchange()?))
                        });
                        run.update(
                            event,
                            foreground_status.clone(),
                            running,
                            &mut live,
                            services,
                            !self.queue.commands.storage_unavailable(),
                        )
                    }
                    Err(error) => {
                        match event {
                            crate::session::native_command::NativeCommandEvent::Stop(
                                event,
                            ) => run.retain_stop_event(event),
                            event => run.consume_completed_worker(&event),
                        }
                        Err(OperationError::Domain(error.into()))
                    }
                };
                collection_signals_move(self.foreground.as_mut(), || run.take_collection_signal());
                match progress {
                    Ok(NativeCommandProgress::Waiting { events, updates }) => {
                        publish_control(events, None, &env.services, step, &id);
                        publish_updates(
                            &mut self.deferred_publications,
                            &mut self.queue.commands,
                            updates,
                            &env.services,
                            step,
                        )
                        .await;
                        self.command = Some(ActiveCommand::NativeCommand(run));
                    }
                    Ok(NativeCommandProgress::Replacement(replacement)) => {
                        publish_control(replacement.events, None, &env.services, step, &id);
                        let (reply, response) = oneshot::channel::<Result<ForegroundResult>>();
                        let id = replacement.id;
                        let publications = services.publications.clone();
                        self.tasks.reply_jobs.spawn(async move {
                            let outcome = async {
                                if let Ok(Ok(result)) = response.await {
                                    for event in result.event {
                                        publications.publish(event)?;
                                    }
                                }
                                Ok::<(), crate::session::publication::PublicationError>(())
                            }
                            .await;
                            (id, outcome)
                        });
                        self.staged_turn = Some(QueuedTurn {
                            id,
                            transaction: replacement.transaction,
                            reply: TurnReply::Caller(reply),
                            updates: Some(replacement.updates),
                            provider_permit: replacement.provider_permit,
                        });
                        self.command = Some(ActiveCommand::NativeCommand(run));
                    }
                    Ok(NativeCommandProgress::Finished(outcome)) => {
                        if outcome.configuration_resume_failed() {
                            self.failed_restart = Some(FailedRestart {
                                command: id.clone(),
                                reason: Some(CommandOutcome::CONFIGURATION_RESUME_FAILURE.into()),
                                exchange: None,
                            });
                        }
                        let run = *run;
                        self.queue
                            .commands
                            .finish(run.command, Ok(outcome), session_id, step);
                    }
                    Ok(NativeCommandProgress::CompactionUnsuccessful(unsuccessful)) => {
                        // The stopped turn has already been handed back, so execution stays open.
                        let run = *run;
                        self.queue.commands.finish(
                            run.command,
                            Err(CommandError::Compaction(unsuccessful.failure)),
                            session_id,
                            step,
                        );
                    }
                    Err(error) => {
                        tracing::warn!(session_id, step, stage, storage = ?error.storage_cause(), %error, "native command failed");
                        let steering_unsent = matches!(&error, OperationError::SteeringUnsent(_));
                        if let OperationError::Validation(error) = error {
                            if matches!(error.kind(), crate::error::HarnessError::ProviderError(provider_error)
                                if configuration_waits_for_turn(provider_error))
                                && let Command::ConfigureSession(
                                    crate::session::command::ConfigurationChange::Settings(patch),
                                ) = &run.command.request.command
                                && let Some(attempt) = self
                                    .configuration_attempt
                                    .take()
                                    .filter(|attempt| attempt.command == id)
                            {
                                self.deferred_configuration = Some(DeferredConfiguration {
                                    patch: patch.clone(),
                                    after: attempt.availability,
                                });
                            }

                            let reason = match error.kind() {
                                crate::error::HarnessError::ConfigurationError(reason) => {
                                    reason.clone()
                                }
                                crate::error::HarnessError::ProviderError(provider_error) => {
                                    ConfigurationError::provider(
                                        forge_provider_api::ProviderOperation::ThreadConfigure,
                                        provider_error,
                                    )
                                }
                                _ => ConfigurationError::Unavailable,
                            };
                            self.queue.commands.finish(
                                run.command,
                                Err(CommandError::ConfigurationRejected(reason)),
                                session_id,
                                step,
                            );
                        } else if let OperationError::Stop(StopError::Rejected(
                            failure,
                        )) = error
                        {
                            self.failed_restart = Some(FailedRestart::new(id.clone()));
                            let (queued, _) = run.into_retained();
                            self.queue
                                .commands
                                .finish(queued, Err(failure), session_id, step);
                        } else {
                            let mut failed_restart = FailedRestart::new(id.clone());
                            self.begin_stop(services);
                            let (queued, retained) = run.into_retained();
                            let command_id = queued.request.id.clone();
                            match error {
                                OperationError::Compaction { failure, cause } => {
                                    tracing::warn!(session_id, step, %cause, "native command compaction failed");
                                    self.queue.commands.finish(
                                        queued,
                                        Err(CommandError::Compaction(failure)),
                                        session_id,
                                        step,
                                    );
                                }
                                OperationError::Reconciliation(error) => {
                                    let diagnostic =
                                        crate::session::provider::lifecycle_error::diagnostic(
                                            forge_provider_api::ProviderOperation::ThreadConfigure,
                                            &error,
                                        );
                                    self.queue.commands.finish(
                                        queued,
                                        Err(CommandError::ConfigurationReconcileFailed {
                                            kind: diagnostic.kind(),
                                            message: error.message().map(str::to_owned),
                                        }),
                                        session_id,
                                        step,
                                    );
                                }
                                OperationError::InputObservation(error) => {
                                    tracing::warn!(session_id, step, %error, "command input observation lost");
                                    self.queue.commands.finish(
                                        queued,
                                        Err(CommandError::StopFailed),
                                        session_id,
                                        step,
                                    );
                                }
                                OperationError::ProviderUnavailable => {
                                    self.queue.commands.finish(
                                        queued,
                                        Err(CommandError::ProviderBusy),
                                        session_id,
                                        step,
                                    )
                                }
                                OperationError::JobDeadline => self.queue.commands.finish(
                                    queued,
                                    Err(CommandError::ConfigurationTimedOut),
                                    session_id,
                                    step,
                                ),
                                OperationError::WorkerFailed(error) => {
                                    tracing::warn!(session_id, step, %error, "command worker observation lost");
                                    self.queue.commands.finish(
                                        queued,
                                        Err(CommandError::StopFailed),
                                        session_id,
                                        step,
                                    );
                                }
                                OperationError::Stop(StopError::Overdue) => {
                                    self.queue.commands.finish(
                                        queued,
                                        Err(CommandError::StopTimedOut),
                                        session_id,
                                        step,
                                    )
                                }
                                OperationError::Stop(
                                    StopError::Uncertain
                                    | StopError::UncertainProvider(_),
                                ) => self.queue.commands.finish(
                                    queued,
                                    Err(CommandError::StopFailed),
                                    session_id,
                                    step,
                                ),
                                OperationError::SteeringAcceptanceUnconfirmed => {
                                    self.queue.commands.finish(
                                        queued,
                                        Err(CommandError::SteeringAcceptanceUnconfirmed),
                                        session_id,
                                        step,
                                    )
                                }
                                OperationError::SendUnconfirmed
                                | OperationError::InputSendRefused(_) => {
                                    self.queue.commands.finish(
                                        queued,
                                        Err(CommandError::SendUnconfirmed),
                                        session_id,
                                        step,
                                    )
                                }
                                OperationError::SteeringUnsent(error)
                                | OperationError::Domain(error)
                                    if (steering_unsent || preparing_steering_replacement)
                                        && !crate::session::failure::storage_failure(&error) =>
                                {
                                    failed_restart.exchange = queued
                                        .stop_target
                                        .as_ref()
                                        .and_then(|target| target.invocation.as_ref())
                                        .map(|scope| scope.exchange_id.clone());
                                    failed_restart.reason = Some(
                                        "The original turn settled, but the steer was not sent."
                                            .into(),
                                    );
                                    self.queue.commands.finish(
                                        queued,
                                        Err(CommandError::SteeringReplacementFailed(
                                            format!("{error:#}"),
                                        )),
                                        session_id,
                                        step,
                                    );
                                }
                                failure @ (OperationError::Domain(_)
                                | OperationError::SteeringUnsent(_)
                                | OperationError::Stop(
                                    StopError::Domain(_),
                                )
                                | OperationError::StorageUncommitted) => {
                                    self.stopped_command_finish(env, step, queued, failure);
                                }
                                OperationError::Stop(StopError::Rejected(_)) => {
                                    unreachable!("safe rejection is handled separately")
                                }
                                OperationError::Validation(_) => unreachable!(
                                    "preflight rejection is handled without fencing execution"
                                ),
                            }
                            self.failed_restart = Some(failed_restart);
                            stop_collect_spawn(&mut self.tasks.stops, command_id, retained, services);
                        }
                    }
                }
            }
        }
        WakeEnd::Finished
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
            crate::session::failure::StoppedCommand::Uncommitted => self
                .queue
                .commands
                .fail_unrecorded(queued, CommandRecordError::ResultUnrecorded, session_id, step),
        }
    }
}
