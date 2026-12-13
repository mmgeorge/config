//! Apply command wakes for the exchange driver loop.

use super::super::*;

impl ExchangeDriver {
    /// Steer a task-change notice into the running root turn through the ordinary steering lane.
    ///
    /// Returns whether the steer was installed. A turn that cannot take one, because it is
    /// finishing, the provider has no native steering, or the lane is full, gets no notice; the
    /// new task's entry still runs as the next turn, so the change is never lost.
    pub(in crate::exchange::driver) async fn steer_task_notice(
        &mut self,
        env: &DriverEnv,
        start: crate::exchange::task_command::TaskSteerStart,
        output: Option<MessageSender>,
    ) -> bool {
        let Some(output) = output else {
            return false;
        };
        let Ok(input) = crate::exchange::command::InputId::new(start.message.id.clone()) else {
            return false;
        };
        if !matches!(self.execution_state, ExecutionState::Ready)
            || self.steering.len() >= crate::provider::SteeringLane::CAPACITY
            || self.steering.contains_key(&input)
            || !env
                .services
                .observer
                .native_steer_supported()
                .unwrap_or(false)
        {
            return false;
        }
        let Ok(order) = self.steering_order.clone().try_acquire_owned() else {
            return false;
        };
        let target = {
            let mut broker = env.broker.lock().await;
            let Some(parent) = broker
                .parent_input
                .capture()
                .filter(crate::provider::SteeringTarget::is_open)
            else {
                return false;
            };
            SteeringDispatchTarget::parent(
                parent,
                broker.execution_registry(),
                crate::provider::ThreadOwner::root(&env.session_id),
            )
        };
        self.steering.insert(
            input,
            InputDeliveryRun::start_steering(
                start.message,
                start.control,
                order,
                target,
                output,
                &env.services,
            ),
        );
        true
    }

    /// Apply one active-command fact.
    #[allow(clippy::too_many_arguments)]
    pub(in crate::exchange::driver) async fn command_wake(
        &mut self,
        env: &DriverEnv,
        state: &mut DriverState,
        step: u64,
        foreground_status: &TurnStatus,
        closed: &mut bool,
        wake: CommandEvent,
    ) -> WakeEnd {
        let DriverEnv {
            broker,
            trace,
            session_id,
            services,
            ..
        } = env;
        let task_delivery = self.admission(services, state, *closed).task_delivery;
        let DriverState {
            pending,
            foreground,
            command,
            command_messages,
            pending_wake,
            deferred_publications,
            tasks:
                RunningTasks {
                    stops: running_stops,
                    rollbacks: rollback_cleanup,
                    internal_completions,
                    ..
                },
            ..
        } = state;
        match wake {
            CommandEvent::Input(prepared) => {
                let run = match command.as_mut() {
                    Some(ActiveCommand::NativeCommand(native)) => native
                        .handoff_input
                        .take()
                        .expect("input evidence belongs to the steering handoff"),
                    _ => {
                        let Some(ActiveCommand::Input(run)) = command.take() else {
                            unreachable!("input evidence belongs to the active input command")
                        };
                        run
                    }
                };
                self.finish_input(
                    run,
                    prepared,
                    broker,
                    command_messages.as_ref(),
                    env.context(step),
                )
                .await;
            }
            CommandEvent::Configuration => {
                let Some(ActiveCommand::Configuration(queued)) = command.take() else {
                    unreachable!(
                        "configuration readiness belongs to the active configuration command"
                    )
                };
                if self.commands.storage_unavailable() {
                    let mut queued = queued;
                    self.commands
                        .lose_observation(&mut queued, trace, session_id, step);
                } else {
                    let applied = crate::exchange::configuration::apply_configuration(
                        &queued,
                        services,
                        &mut *broker.lock().await,
                    );
                    match applied {
                        Ok(outcome) => self.commands.finish(
                            queued,
                            Ok(CommandOutcome::Configured(outcome)),
                            trace,
                            session_id,
                            step,
                        ),
                        Err(
                            crate::exchange::configuration::ConfigurationCommitError::Rejected(
                                reason,
                            ),
                        ) => {
                            self.commands.finish(
                                queued,
                                Err(CommandFailure::ConfigurationRejected(reason)),
                                trace,
                                session_id,
                                step,
                            );
                        }
                        Err(
                            crate::exchange::configuration::ConfigurationCommitError::Settings(
                                error,
                            ),
                        ) if crate::storage::database::storage_busy(&error) => {
                            // Contention rolled the settings write back, so nothing is unknown.
                            trace.record(
                                session_id,
                                "exchange.configuration.commit_failed",
                                ExchangeTrace::StorageFailure {
                                    command_id: queued.record.request.id.as_str(),
                                    update_step: step,
                                    storage_cause: crate::storage::database::storage_cause(&error),
                                },
                            );
                            self.commands.finish(
                                queued,
                                Err(CommandFailure::StorageBusy),
                                trace,
                                session_id,
                                step,
                            );
                        }
                        Err(error) => {
                            trace.record(
                                session_id,
                                "exchange.configuration.commit_failed",
                                ExchangeTrace::CommandFailure {
                                    command_id: queued.record.request.id.as_str(),
                                    update_step: step,
                                    reason: error.to_string(),
                                },
                            );
                            self.commands.uncommitted(
                                queued,
                                CommandJournalError::DomainCommit,
                                trace,
                                session_id,
                                step,
                            );
                        }
                    }
                }
            }
            CommandEvent::Agent(event) => {
                let Some(ActiveCommand::Agent(run)) = command.take() else {
                    unreachable!("child coordinator facts belong to the active agent command")
                };
                let id = run.command.record.request.id.clone();
                match event {
                    crate::exchange::agent_command::AgentCommandEvent::Completed(outcome) => {
                        self.commands.finish(
                            run.command,
                            outcome.map(CommandOutcome::Agent),
                            trace,
                            session_id,
                            step,
                        );
                    }
                    crate::exchange::agent_command::AgentCommandEvent::ObservationDeadline => {
                        trace.record(
                            session_id,
                            "exchange.command.observation_deadline",
                            ExchangeTrace::AgentCommand {
                                command_id: id.as_str(),
                                sequence: run.command.record.sequence,
                                source: "agent",
                                update_step: step,
                            },
                        );
                        *command = Some(ActiveCommand::Agent(run));
                    }
                }
            }
            CommandEvent::Rollback(event) => {
                let Some(ActiveCommand::Rollback(mut run)) = command.take() else {
                    unreachable!("rollback facts belong to the retained rollback command")
                };
                let id = run.command.record.request.id.clone();
                trace.record(
                    session_id,
                    "exchange.command.event",
                    ExchangeTrace::Rollback {
                        command_id: id.as_str(),
                        sequence: run.command.record.sequence,
                        source: "rollback",
                        event: event.name(),
                        update_step: step,
                    },
                );
                let (progress, catalog) = {
                    let mut broker = broker.lock().await;
                    let progress = run.update(
                        event,
                        foreground_status.clone(),
                        &mut broker,
                        services,
                        !self.commands.storage_unavailable(),
                    );
                    let catalog = if matches!(
                        &progress,
                        Ok(RollbackProgress::Finished { outcome: Ok(_), .. })
                    ) {
                        *services
                            .provider
                            .write()
                            .unwrap_or_else(std::sync::PoisonError::into_inner) =
                            broker.provider_handle();
                        Some(broker.provider_catalog_request())
                    } else {
                        None
                    };
                    (progress, catalog)
                };
                collection_signals_move(foreground.as_mut(), || run.take_collection_signal());
                if let Some(catalog) = catalog {
                    match catalog {
                        Ok(catalog) => {
                            services.catalog_publish(catalog).await;
                        }
                        Err(error) => {
                            self.execution_fail(services);
                            trace.record(
                                session_id,
                                "exchange.rollback.catalog_failed",
                                ExchangeTrace::CommandFailure {
                                    command_id: id.as_str(),
                                    reason: error.to_string(),
                                    update_step: step,
                                },
                            );
                        }
                    }
                }
                match progress {
                    Ok(RollbackProgress::Waiting { events, input }) => {
                        publish_control(events, input.as_deref(), env.context(step), &id);
                        *command = Some(ActiveCommand::Rollback(run));
                    }
                    Ok(RollbackProgress::Finished { outcome, events }) => {
                        if matches!(
                            &outcome,
                            Err(crate::exchange::rollback::RollbackFailure::RecoveryRequired)
                        ) {
                            self.execution_stop_begin(services);
                            publish_control(events, None, env.context(step), &id);
                            let (queued, recovery) = run.into_recovery();
                            self.commands.finish(
                                queued,
                                outcome
                                    .map(CommandOutcome::Rollback)
                                    .map_err(CommandFailure::Rollback),
                                trace,
                                session_id,
                                step,
                            );
                            rollback_cleanup.spawn(async move { (id, recovery.collect().await) });
                            return WakeEnd::RestartStep;
                        }
                        publish_control(events, None, env.context(step), &id);
                        if matches!(
                            &outcome,
                            Ok(crate::exchange::rollback::RollbackOutcome::Restored)
                        ) {
                            services.publications.expedite_document();
                        }
                        self.commands.finish(
                            run.command,
                            outcome
                                .map(CommandOutcome::Rollback)
                                .map_err(CommandFailure::Rollback),
                            trace,
                            session_id,
                            step,
                        );
                    }
                    Err(error) => {
                        trace.record(
                            session_id,
                            "exchange.command.effect_failed",
                            ExchangeTrace::EffectFailure {
                                command_id: id.as_str(),
                                code: error.code(),
                                storage_cause: error.storage_cause(),
                                reason: error.diagnostic(),
                                update_step: step,
                            },
                        );
                        let (queued, recovery) = run.into_recovery();
                        self.execution_stop_begin(services);
                        self.stopped_command_finish(env, step, queued, error);
                        rollback_cleanup.spawn(async move { (id, recovery.collect().await) });
                    }
                }
            }
            CommandEvent::Task(event) => {
                let Some(ActiveCommand::Task(mut run)) = command.take() else {
                    unreachable!("task facts belong to the retained active task command")
                };
                let id = run.command.record.request.id.clone();
                let source_plan = run.captured_plan();
                let task = run.captured_task();
                trace.record(
                    session_id,
                    "exchange.event.read",
                    ExchangeTrace::TaskCommand {
                        source: "task_command",
                        command_id: id.as_str(),
                        sequence: run.command.record.sequence,
                        task_id: task.map(|task| task.id().as_str()),
                        task_revision: task.map(|task| task.revision().as_str()),
                        source_plan_id: source_plan.as_ref().map(|source| source.id().as_str()),
                        prepared_task_id: event.prepared_task().map(|task| task.id.as_str()),
                        prepared_plan_id: event.prepared_task().and_then(|task| {
                            match &task.workflow {
                                crate::task::WorkflowSnapshot::Plan { plan } => {
                                    Some(plan.artifact.id.as_str())
                                }
                                crate::task::WorkflowSnapshot::Goal { .. }
                                | crate::task::WorkflowSnapshot::Implement { .. } => None,
                            }
                        }),
                        event: event.name(),
                        update_step: step,
                    },
                );
                let was_preparing = run.preparing();
                let progress = match self.input_receipts.observe_acceptance(services) {
                    Ok(()) => run.update(
                        event,
                        foreground_status.clone(),
                        &mut *broker.lock().await,
                        services,
                        !self.commands.storage_unavailable(),
                        task_delivery == crate::exchange::task_command::TaskDeliveryGate::Open,
                    ),
                    Err(error) => {
                        run.consume_completed_worker(&event);
                        Err(OperationFailure::Domain(error.into()))
                    }
                };
                let rejection = match &progress {
                    Err(error @ OperationFailure::Validation(_)) => Some(error.diagnostic()),
                    Err(error @ OperationFailure::Domain(source))
                        if !crate::exchange::failure::storage_failure(source) =>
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
                    trace.record(
                        session_id,
                        "plan.acceptance_rejection_uncommitted",
                        ExchangeTrace::Failure {
                            reason: error.to_string(),
                        },
                    );
                    self.commands.retention_failed(trace, session_id, step);
                }
                if !was_preparing && run.preparing() {
                    trace.record(
                        session_id,
                        "exchange.command.effect_requested",
                        ExchangeTrace::Preparation {
                            command_id: id.as_str(),
                            effect: "task_creation_preparation",
                            update_step: step,
                        },
                    );
                }
                collection_signals_move(foreground.as_mut(), || run.take_collection_signal());
                match progress {
                    Ok(TaskCommandProgress::DeliverInput(start)) => {
                        let start = *start;
                        let output = command_messages.clone();
                        let from_queue = start.message.route().is_some();
                        let input = InputRevision {
                            id: crate::exchange::command::InputId::new(start.message.id.clone())
                                .expect("task input identity was validated before its claim"),
                            revision: start.message.revision,
                        };
                        services.cancellation.arm();
                        self.input_delivery = Some(InputDeliveryRun::start(
                            start.message,
                            start.capabilities.execution,
                            start.capabilities.control,
                            output.clone(),
                            None,
                            services,
                        ));
                        // Publish the new task revision before reporting its confirmed dispatch.
                        publish_task_state(env, &id, step).await;
                        if from_queue && let Ok(snapshot) = services.input.snapshot() {
                            publish_input_observation(
                                crate::input::InputUpdate {
                                    revision: snapshot.revision,
                                    suspended: snapshot.suspended,
                                    control_revision: snapshot.control_revision,
                                    snapshot: Some(snapshot),
                                    operation_id: Some(id.as_str().into()),
                                    upsert: Vec::new(),
                                    removed: Vec::new(),
                                    error: None,
                                    error_code: None,
                                    prepend: false,
                                    retracted: None,
                                },
                                output.as_ref(),
                                services,
                                trace,
                                session_id,
                                step,
                            );
                        }
                        trace.record(
                            session_id,
                            "exchange.command.effect_requested",
                            ExchangeTrace::TaskDelivery {
                                command_id: id.as_str(),
                                effect: "task_input_delivery",
                                input_id: input.id.as_str(),
                                input_revision: input.revision,
                                update_step: step,
                            },
                        );
                        *command = Some(ActiveCommand::Task(run));
                    }
                    Ok(TaskCommandProgress::SteerInput(start)) => {
                        let input = start.message.id.clone();
                        let steered = self
                            .steer_task_notice(env, *start, command_messages.clone())
                            .await;
                        trace.record(
                            session_id,
                            "exchange.command.effect_requested",
                            ExchangeTrace::Steering {
                                command_id: id.as_str(),
                                effect: "task_change_steer",
                                input_id: &input,
                                succeeded: steered,
                                update_step: step,
                            },
                        );
                        publish_task_state(env, &id, step).await;
                        *command = Some(ActiveCommand::Task(run));
                    }
                    Ok(TaskCommandProgress::Waiting { events, input }) => {
                        publish_control(events, input.as_ref(), env.context(step), &id);
                        *command = Some(ActiveCommand::Task(run));
                    }
                    Ok(TaskCommandProgress::Finished { outcome, events }) => {
                        // A failed creation cannot become an implicit readiness retry after releasing its command slot.
                        if outcome.is_err()
                            && matches!(
                                run.checkpoint(),
                                Some(
                                    crate::exchange::command::TaskCommandCheckpoint::InputPending { .. }
                                )
                            )
                        {
                            let suspension = services.input.snapshot().and_then(|input| {
                                if input.suspended {
                                    Ok(None)
                                } else {
                                    services.input.suspend(true, Some(id.as_str())).map(Some)
                                }
                            });
                            match suspension {
                                Ok(Some(update)) => publish_input_observation(
                                    update,
                                    command_messages.as_ref(),
                                    services,
                                    trace,
                                    session_id,
                                    step,
                                ),
                                Ok(None) => {}
                                Err(_) => {
                                    self.commands.uncommitted(
                                        run.command,
                                        CommandJournalError::DomainCommit,
                                        trace,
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
                            Err(CommandFailure::TaskSynchronization {
                                failure: crate::exchange::command::TaskSynchronizationFailure::InputPreparationUnavailable,
                                ..
                            })
                        ) {
                            match run.pause_undispatched_task(services) {
                                Ok(paused) => trace.record(session_id, "exchange.command.task_activation_undone", ExchangeTrace::ActivationUndone { command_id: id.as_str(), paused, update_step: step }),
                                Err(error) => {
                                    trace.record(session_id, "exchange.command.task_activation_undo_failed", ExchangeTrace::CommandFailure { command_id: id.as_str(), reason: error.to_string(), update_step: step });
                                    self.commands.uncommitted(
                                        run.command,
                                        CommandJournalError::DomainCommit,
                                        trace,
                                        session_id,
                                        step,
                                    );
                                    return WakeEnd::RestartStep;
                                }
                            }
                        }
                        publish_task_state(env, &id, step).await;
                        publish_control(events, None, env.context(step), &id);
                        match self.commands.committed(&id) {
                            Ok(Some(record)) if record.completion().is_some() => self
                                .commands
                                .complete(run.command, record, trace, session_id, step),
                            Ok(Some(_)) | Ok(None) => self.commands.finish(
                                run.command,
                                outcome.map(CommandOutcome::Task),
                                trace,
                                session_id,
                                step,
                            ),
                            Err(error) => self.commands.uncommitted(
                                run.command,
                                error,
                                trace,
                                session_id,
                                step,
                            ),
                        }
                    }
                    Err(OperationFailure::Transition(TransitionFailure::Rejected(failure))) => {
                        self.failed_parking_command = Some(id.clone());
                        let (queued, retained) = run.into_retained();
                        drop(retained);
                        self.commands
                            .finish(queued, Err(failure), trace, session_id, step);
                    }
                    Err(error) => {
                        self.failed_parking_command = Some(id.clone());
                        trace.record(
                            session_id,
                            "exchange.command.effect_failed",
                            ExchangeTrace::EffectFailure {
                                command_id: id.as_str(),
                                code: error.code(),
                                storage_cause: error.storage_cause(),
                                reason: error.diagnostic(),
                                update_step: step,
                            },
                        );
                        let checkpoint = run.checkpoint().cloned();
                        let preparation_overdue =
                            run.preparing() && matches!(&error, OperationFailure::JobDeadline);
                        // A dispatch lost after the task change committed leaves the same working
                        // task with no turn that an unscheduled input does. A turn that failed
                        // before its send leaves it the same way: re-admitting the input would
                        // repeat a failure the host cannot yet explain, so the task pauses with
                        // that turn's cause for the user to resume.
                        let undispatched = matches!(
                            &error,
                            OperationFailure::DispatchLost | OperationFailure::DispatchRefused(_)
                        );
                        if let OperationFailure::DispatchRefused(cause) = &error {
                            self.failed_parking_reason = Some(format!(
                                "The turn was stopped to apply a task change, and the task's own turn failed before it started: {cause}"
                            ));
                        }
                        if undispatched {
                            match run.pause_undispatched_task(services) {
                                Ok(paused) => trace.record(
                                    session_id,
                                    "exchange.command.task_activation_undone",
                                    ExchangeTrace::ActivationUndone {
                                        command_id: id.as_str(),
                                        paused,
                                        update_step: step,
                                    },
                                ),
                                Err(error) => {
                                    tracing::error!(session_id, %error, "could not pause a task whose dispatch was lost")
                                }
                            }
                        }
                        let (queued, retained) = run.into_retained();
                        self.execution_stop_begin(services);
                        if preparation_overdue {
                            self.commands.finish(
                                    queued,
                                    Err(CommandFailure::Task(
                                        crate::exchange::command::TaskCommandFailure::PreparationTimedOut,
                                    )),
                                    trace,
                                    session_id,
                                    step,
                                );
                        } else if let Some(committed) = checkpoint.filter(|_| undispatched) {
                            let failure = match &error {
                                OperationFailure::DispatchRefused(cause) => {
                                    crate::exchange::command::TaskSynchronizationFailure::DispatchRefused {
                                        cause: cause.clone(),
                                    }
                                }
                                _ => crate::exchange::command::TaskSynchronizationFailure::DispatchLost,
                            };
                            self.commands.finish(
                                queued,
                                Err(CommandFailure::TaskSynchronization { committed, failure }),
                                trace,
                                session_id,
                                step,
                            );
                        } else {
                            self.stopped_command_finish(env, step, queued, error);
                        }
                        stop_collect_spawn(running_stops, id, retained, services);
                    }
                }
                services.input.changed.notify_one();
            }
            CommandEvent::NativeCommand(event) => {
                let Some(ActiveCommand::NativeCommand(mut run)) = command.take() else {
                    unreachable!("native policy evidence belongs to the active policy command")
                };
                if !*closed
                    && !self.commands.storage_unavailable()
                    && run.preparing_steering_replacement()
                    && matches!(
                        event,
                        crate::exchange::native_command::NativeCommandEvent::Ready
                    )
                {
                    // The native interrupt has settled. Apply already-admitted input before
                    // freezing the replacement, using the ordinary submit path and FIFO order.
                    if let Ok(received) = self.receiver.try_recv() {
                        debug_assert!(pending_wake.is_none());
                        *pending_wake = Some(DriverWake::Event(Box::new(Some(received))));
                        *command = Some(ActiveCommand::NativeCommand(run));
                        return WakeEnd::RestartStep;
                    }
                    if self.commands.next_command().is_some_and(|command| matches!(command,
                        Command::Input(super::super::super::command::InputCommand::Submit(input))
                            if matches!(input.target, super::super::super::command::InputSubmissionTarget::Conversation
                                | super::super::super::command::InputSubmissionTarget::StatusDiff { .. })))
                        && let Some(input) = self.commands.start(None, trace, session_id, step)
                    {
                        run.handoff_input = Some(InputCommandRun::start(input, services));
                        *command = Some(ActiveCommand::NativeCommand(run));
                        return WakeEnd::RestartStep;
                    }
                    if self.execution_state == ExecutionState::Ready
                        && self.commands.pending_stop().is_some()
                    {
                        *command = Some(ActiveCommand::NativeCommand(run));
                        self.command_start(env, state, step, *closed, true).await;
                        return WakeEnd::RestartStep;
                    }
                }
                let id = run.command.record.request.id.clone();
                let preparing_steering_replacement = run.preparing_steering_replacement()
                    && matches!(
                        &event,
                        crate::exchange::native_command::NativeCommandEvent::Ready
                    );
                let stage = if preparing_steering_replacement {
                    "preparing_steering_replacement"
                } else {
                    event.name()
                };
                trace.record(
                    session_id,
                    "exchange.command.event",
                    ExchangeTrace::CommandEvent {
                        command_id: id.as_str(),
                        sequence: run.command.record.sequence,
                        event: event.name(),
                        update_step: step,
                        compaction_id: run.compaction_id().map(|id| id.as_str()),
                    },
                );
                let mut progress = match self.input_receipts.observe_acceptance(services) {
                    Ok(()) => {
                        let mut broker = broker.lock().await;
                        let running = foreground.as_ref().and_then(|turn| {
                            if !matches!(turn.transaction, TurnTransaction::Running { .. }) {
                                return None;
                            }
                            Some((turn.id, turn.transaction.resident_exchange()?))
                        });
                        run.update(
                            event,
                            foreground_status.clone(),
                            running,
                            &mut broker,
                            services,
                            !self.commands.storage_unavailable(),
                        )
                    }
                    Err(error) => {
                        match event {
                            crate::exchange::native_command::NativeCommandEvent::Transition(
                                event,
                            ) => run.retain_transition_event(event),
                            event => run.consume_completed_worker(&event),
                        }
                        Err(OperationFailure::Domain(error.into()))
                    }
                };
                if matches!(
                    &progress,
                    Ok(NativeCommandProgress::Finished(CommandOutcome::Configured(
                        _
                    )))
                ) {
                    let record = crate::exchange::core_log::CoreRecord::TransitionCommitted {
                        command: Some(id.clone()),
                        invocation: None,
                        kind: crate::exchange::core_log::CoreTransitionKind::ConfigurationCommitted,
                        outcome: crate::exchange::core_log::CoreOutcome::Succeeded,
                    };
                    if let Err(error) =
                        record_owner_core(&mut self.commands, record, trace, session_id, step)
                    {
                        progress = Err(OperationFailure::Transition(error));
                    }
                }
                collection_signals_move(foreground.as_mut(), || run.take_collection_signal());
                match progress {
                    Ok(NativeCommandProgress::Waiting { events, updates }) => {
                        publish_control(events, None, env.context(step), &id);
                        publish_updates(
                            deferred_publications,
                            &mut self.commands,
                            updates,
                            command_messages.as_ref(),
                            env.context(step),
                        )
                        .await;
                        *command = Some(ActiveCommand::NativeCommand(run));
                    }
                    Ok(NativeCommandProgress::Replacement(replacement)) => {
                        publish_control(replacement.events, None, env.context(step), &id);
                        let messages = command_messages.clone();
                        let (completion, response) = oneshot::channel::<Result<ForegroundResult>>();
                        let id = replacement.id;
                        let output = messages.clone();
                        let publications = services.publications.clone();
                        internal_completions.spawn(async move {
                            let outcome = async {
                                if let Ok(Ok(result)) = response.await {
                                    for event in result.event {
                                        publications.publish(event, output.as_ref())?;
                                    }
                                }
                                Ok::<(), crate::exchange::publication::PublicationError>(())
                            }
                            .await;
                            (id, outcome)
                        });
                        pending.push_back(QueuedTurn {
                            id,
                            transaction: replacement.transaction,
                            messages,
                            initial: None,
                            completion: ForegroundCompletion::Caller(completion),
                            updates: Some(replacement.updates),
                            execution: replacement.execution,
                        });
                        *command = Some(ActiveCommand::NativeCommand(run));
                    }
                    Ok(NativeCommandProgress::Finished(outcome)) => {
                        if outcome.configuration_resume_failed() {
                            self.failed_parking_command = Some(id.clone());
                            self.failed_parking_reason =
                                Some(CommandOutcome::CONFIGURATION_RESUME_FAILURE.into());
                        }
                        let run = *run;
                        self.commands
                            .finish(run.command, Ok(outcome), trace, session_id, step);
                    }
                    Ok(NativeCommandProgress::CompactionUnsuccessful(unsuccessful)) => {
                        // The stopped turn has already been handed back, so execution stays open.
                        trace.record(
                            session_id,
                            "exchange.compaction.failed",
                            ExchangeTrace::CommandRejected {
                                command_id: id.as_str(),
                                update_step: step,
                                code: unsuccessful.failure.code(),
                                reason: unsuccessful.cause.to_string(),
                            },
                        );
                        let run = *run;
                        self.commands.finish(
                            run.command,
                            Err(CommandFailure::Compaction(unsuccessful.failure)),
                            trace,
                            session_id,
                            step,
                        );
                    }
                    Err(error) => {
                        let steering_unsent = matches!(&error, OperationFailure::SteeringUnsent(_));
                        trace.record(
                            session_id,
                            "exchange.configuration.effect_failed",
                            ExchangeTrace::CommitError {
                                command_id: id.as_str(),
                                stage,
                                code: error.code(),
                                storage_cause: error.storage_cause(),
                                error: format!("{error:#}"),
                                update_step: step,
                            },
                        );
                        if let OperationFailure::Validation(error) = error {
                            if error
                                .downcast_ref::<crate::provider::ProviderError>()
                                .is_some_and(configuration_waits_for_child)
                                && let Command::ConfigureSession(
                                    crate::exchange::command::ConfigurationChange::Settings(patch),
                                ) = &run.command.record.request.command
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

                            let reason = error
                                .downcast_ref::<ConfigurationRejection>()
                                .cloned()
                                .or_else(|| {
                                    error.downcast_ref::<crate::provider::ProviderError>().map(
                                        |error| {
                                            ConfigurationRejection::provider(
                                            forge_provider_api::ProviderOperation::ThreadConfigure,
                                            error,
                                        )
                                        },
                                    )
                                })
                                .unwrap_or(ConfigurationRejection::Unavailable);
                            trace.record(
                                session_id,
                                "exchange.configuration.rejected",
                                ExchangeTrace::CommandFailure {
                                    command_id: id.as_str(),
                                    update_step: step,
                                    reason: reason.code().to_owned(),
                                },
                            );
                            self.commands.finish(
                                run.command,
                                Err(CommandFailure::ConfigurationRejected(reason)),
                                trace,
                                session_id,
                                step,
                            );
                        } else if let OperationFailure::Transition(TransitionFailure::Rejected(
                            failure,
                        )) = error
                        {
                            self.failed_parking_command = Some(id.clone());
                            let (queued, _) = run.into_retained();
                            self.commands
                                .finish(queued, Err(failure), trace, session_id, step);
                        } else {
                            self.failed_parking_command = Some(id.clone());
                            self.execution_stop_begin(services);
                            let (queued, retained) = run.into_retained();
                            let command_id = queued.record.request.id.clone();
                            match error {
                                OperationFailure::Compaction { failure, cause } => {
                                    trace.record(
                                        session_id,
                                        "exchange.compaction.failed",
                                        ExchangeTrace::CommandRejected {
                                            command_id: command_id.as_str(),
                                            update_step: step,
                                            code: failure.code(),
                                            reason: cause.to_string(),
                                        },
                                    );
                                    self.commands.finish(
                                        queued,
                                        Err(CommandFailure::Compaction(failure)),
                                        trace,
                                        session_id,
                                        step,
                                    );
                                }
                                OperationFailure::Reconciliation(error) => {
                                    let diagnostic = crate::provider::lifecycle_error::diagnostic(
                                        forge_provider_api::ProviderOperation::ThreadConfigure,
                                        &error,
                                    );
                                    trace.record(
                                        session_id,
                                        "exchange.configuration.reconciliation_failed",
                                        ExchangeTrace::ReconciliationFailure {
                                            command_id: command_id.as_str(),
                                            update_step: step,
                                            kind: diagnostic.kind(),
                                        },
                                    );
                                    self.commands.finish(
                                        queued,
                                        Err(CommandFailure::ConfigurationReconcileFailed {
                                            kind: diagnostic.kind(),
                                            message: error.message().map(str::to_owned),
                                        }),
                                        trace,
                                        session_id,
                                        step,
                                    );
                                }
                                OperationFailure::InputObservation(error) => {
                                    trace.record(
                                        session_id,
                                        "exchange.input.reconciliation_failed",
                                        ExchangeTrace::CommandFailure {
                                            command_id: command_id.as_str(),
                                            update_step: step,
                                            reason: error.to_string(),
                                        },
                                    );
                                    self.commands.finish(
                                        queued,
                                        Err(CommandFailure::StopFailed),
                                        trace,
                                        session_id,
                                        step,
                                    );
                                }
                                OperationFailure::ExecutionUnavailable => self.commands.finish(
                                    queued,
                                    Err(CommandFailure::OwnershipUnavailable),
                                    trace,
                                    session_id,
                                    step,
                                ),
                                OperationFailure::JobDeadline => self.commands.finish(
                                    queued,
                                    Err(CommandFailure::ConfigurationTimedOut),
                                    trace,
                                    session_id,
                                    step,
                                ),
                                OperationFailure::JobObservationLost(error) => {
                                    trace.record(
                                        session_id,
                                        "exchange.configuration.worker_lost",
                                        ExchangeTrace::CommandFailure {
                                            command_id: command_id.as_str(),
                                            update_step: step,
                                            reason: error.to_string(),
                                        },
                                    );
                                    self.commands.finish(
                                        queued,
                                        Err(CommandFailure::StopFailed),
                                        trace,
                                        session_id,
                                        step,
                                    );
                                }
                                OperationFailure::Transition(TransitionFailure::Overdue) => {
                                    self.commands.finish(
                                        queued,
                                        Err(CommandFailure::StopTimedOut),
                                        trace,
                                        session_id,
                                        step,
                                    )
                                }
                                OperationFailure::Transition(TransitionFailure::Uncertain) => {
                                    self.commands.finish(
                                        queued,
                                        Err(CommandFailure::StopFailed),
                                        trace,
                                        session_id,
                                        step,
                                    )
                                }
                                OperationFailure::SteeringAcceptanceUnconfirmed => {
                                    self.commands.finish(
                                        queued,
                                        Err(CommandFailure::SteeringAcceptanceUnconfirmed),
                                        trace,
                                        session_id,
                                        step,
                                    )
                                }
                                OperationFailure::DispatchLost
                                | OperationFailure::DispatchRefused(_) => self.commands.finish(
                                    queued,
                                    Err(CommandFailure::DispatchLost),
                                    trace,
                                    session_id,
                                    step,
                                ),
                                OperationFailure::SteeringUnsent(error)
                                | OperationFailure::Domain(error)
                                    if (steering_unsent || preparing_steering_replacement)
                                        && !crate::exchange::failure::storage_failure(&error) =>
                                {
                                    self.failed_steering_exchange = queued
                                        .stop_target
                                        .as_ref()
                                        .and_then(|target| target.invocation.as_ref())
                                        .map(|scope| scope.exchange_id.clone());
                                    self.failed_parking_reason = Some(
                                        "The original turn settled, but the steer was not sent."
                                            .into(),
                                    );
                                    self.commands.finish(
                                        queued,
                                        Err(CommandFailure::SteeringReplacementFailed(
                                            crate::provider::lifecycle_error::display(&error),
                                        )),
                                        trace,
                                        session_id,
                                        step,
                                    );
                                }
                                failure @ (OperationFailure::Domain(_)
                                | OperationFailure::SteeringUnsent(_)
                                | OperationFailure::Transition(
                                    TransitionFailure::Domain(_),
                                )
                                | OperationFailure::StorageUncommitted) => {
                                    trace.record(
                                        session_id,
                                        "exchange.configuration.commit_failed",
                                        ExchangeTrace::CommandFailure {
                                            command_id: command_id.as_str(),
                                            update_step: step,
                                            reason: failure.to_string(),
                                        },
                                    );
                                    self.stopped_command_finish(env, step, queued, failure);
                                }
                                OperationFailure::Transition(TransitionFailure::Rejected(_)) => {
                                    unreachable!("safe rejection is handled separately")
                                }
                                OperationFailure::Validation(_) => unreachable!(
                                    "preflight rejection is handled without fencing execution"
                                ),
                            }
                            stop_collect_spawn(running_stops, command_id, retained, services);
                        }
                    }
                }
            }
        }
        WakeEnd::Finished
    }

    /// Finish a command whose work had to be stopped, under the outcome its failure selects.
    pub(in crate::exchange::driver) fn stopped_command_finish(
        &mut self,
        env: &DriverEnv,
        step: u64,
        queued: crate::exchange::queue::QueuedCommand,
        failure: OperationFailure,
    ) {
        let DriverEnv {
            trace, session_id, ..
        } = env;
        let operation = queued.record.request.command.name();
        match failure.into_stopped_command(operation) {
            crate::exchange::failure::StoppedCommand::Failed(failure) => {
                self.commands
                    .finish(queued, Err(failure), trace, session_id, step)
            }
            crate::exchange::failure::StoppedCommand::Uncommitted => self.commands.uncommitted(
                queued,
                CommandJournalError::DomainCommit,
                trace,
                session_id,
                step,
            ),
        }
    }
}
