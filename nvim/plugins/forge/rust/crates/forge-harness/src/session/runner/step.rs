//! Run the driver's per-step phases between intake and wake selection.

use super::admission::CommandStart;
use super::*;
use crate::session::queue::QueuedCommand;

/// Report how the driver continues after a step phase.
pub(super) enum StepGate {
    /// Continue with the rest of this step.
    Proceed,
    /// Start the next step immediately.
    Restart,
    /// Shutdown is complete; the driver exits.
    Exit,
}

impl Session {
    /// Run collection effects, exit once shutdown is complete, or restart an idle step early.
    pub(super) fn step_finish_check(
        &mut self,
        env: &RunnerContext,
        state: &mut RunnerState,
        step: u64,
        closed: bool,
        ready_wake: &Option<Wake>,
    ) -> StepGate {
        let RunnerContext {
            session_id,
            services,
            ..
        } = env;
        let admission = self.admission(services, state, closed);
        let command_selected = self.select_command(services, state, closed).is_some();
        let RunnerState {
            foreground,
            deferred_publications,
            retained_cancellation,
            steering_ready,
            automatic_action,
            ..
        } = state;
        // Collection and terminal evidence must progress even when an ordinary effect phase is deferred.
        if let Some(runtime) = foreground.as_mut() {
            runtime.run_effects(ForegroundEffectGate::CollectionOnly);
        }
        if ready_wake.is_none() && admission.finish_shutdown {
            self.inbox.commands.close(session_id, step);
            drop(retained_cancellation.take());
            return StepGate::Exit;
        }
        // The effect phase that would consume a startable command or a finished check runs only
        // once deferred publications drain. Restarting the step for them before then repeats this
        // check without awaiting anything, so the driver waits for the publication retry instead.
        let effect_phase_ran = deferred_publications.updates.is_empty();
        if ready_wake.is_none()
            && effect_phase_ran
            && foreground.is_none()
            && steering_ready.is_none()
            && command_selected
        {
            return StepGate::Restart;
        }
        if ready_wake.is_none()
            && effect_phase_ran
            && matches!(
                automatic_action,
                Some(crate::session::state::OwnedCheckProgress::Ready(_))
            )
        {
            return StepGate::Restart;
        }
        StepGate::Proceed
    }

    /// Keep the observer's record of a waiting compaction current, and re-project an idle status
    /// whenever it changes.
    ///
    /// A `/compact` accepted while other owner work holds session control, such as a task's
    /// check run, waits for that control, and the work it waits for settles to an idle phase
    /// before the compaction starts. The idle status reads as a hand-off while such a
    /// compaction waits (`hand_off_phase`), and the status published before each change would
    /// otherwise stand until an unrelated event re-projected it.
    pub(super) async fn compaction_wait_publish(
        &mut self,
        env: &RunnerContext,
        state: &mut RunnerState,
        step: u64,
    ) {
        let waiting = state
            .command
            .as_ref()
            .is_some_and(ActiveCommand::compaction_waiting)
            || self.inbox.commands.has_pending_compaction();
        let observer = &env.services.observer;
        if observer
            .compaction_waiting
            .swap(waiting, std::sync::atomic::Ordering::AcqRel)
            == waiting
        {
            return;
        }
        refresh_idle_status(
            &mut *env.broker.lock().await,
            &env.services,
            &env.session_id,
            step,
            "compaction_wait",
        );
    }

    /// Start the next queued turn, then run the active turn's effects under the current gate.
    #[allow(clippy::too_many_arguments)]
    pub(super) async fn turns_advance(
        &mut self,
        env: &RunnerContext,
        state: &mut RunnerState,
        step: u64,
        closed: bool,
        foreground_at_entry: bool,
    ) {
        let RunnerContext {
            broker,
            session_id,
            services,
            ..
        } = env;
        if !foreground_at_entry
            && self.admission(services, state, closed).start_turn
            && let Some(prepared) = state.pending.pop_front()
        {
            tracing::debug!(session_id, step, "starting queued turn");
            state.foreground = Some(if closed {
                ActiveTurn::stopping(prepared, services.publications.clone())
            } else {
                ActiveTurn::new(prepared, services.publications.clone())
            });
        }
        // Read admission again, because the turn started above changes its facts.
        let run_turn_effects = self.admission(services, state, closed).run_turn_effects;
        let lost_binding = services.binding_lost();
        if let Some(runtime) = state.foreground.as_mut() {
            let gate = if run_turn_effects {
                ForegroundEffectGate::Open
            } else {
                ForegroundEffectGate::CollectionOnly
            };
            let live_gate = if lost_binding {
                ForegroundEffectGate::CollectionOnly
            } else {
                gate
            };
            runtime.dispatch_live_effects(broker, live_gate).await;
            runtime.run_effects(gate);
        }
    }

    /// Readmit a deferred settings change once the availability it waited on has changed.
    #[allow(clippy::too_many_arguments)]
    pub(super) async fn deferred_configuration_retry(
        &mut self,
        env: &RunnerContext,
        state: &mut RunnerState,
        step: u64,
        closed: bool,
        broker_deferred: &mut bool,
    ) {
        let RunnerContext {
            broker,
            session_id,
            services,
            ..
        } = env;
        if self
            .admission(services, state, closed)
            .retry_deferred_configuration
            && self
                .deferred_configuration
                .as_ref()
                .is_some_and(|deferred| {
                    services
                        .observer
                        .session_events()
                        .configuration_availability()
                        .is_some_and(|receipt| Some(receipt) != deferred.after)
                })
        {
            match broker.try_lock() {
                Ok(broker) => {
                    let retry = broker.pending_configuration_retry(
                        &self
                            .deferred_configuration
                            .as_ref()
                            .expect("deferred configuration selected above")
                            .patch,
                    );
                    match retry {
                        Ok(crate::session::state::PendingConfigurationRetry::Obsolete) => {
                            self.deferred_configuration = None;
                        }
                        Ok(crate::session::state::PendingConfigurationRetry::Ready(patch)) => {
                            let (reply, _response) = oneshot::channel();
                            let request = CommandRequest {
                                id: CommandId::new(uuid::Uuid::new_v4().to_string())
                                    .expect("generated retry command identity is nonempty"),
                                command: Command::ConfigureSession(
                                    crate::session::command::ConfigurationChange::Settings(patch),
                                ),
                                input_control: InputControl::AtExecution,
                            };
                            match self.inbox.intake.submit(request, None, reply) {
                                Ok(_) => self.deferred_configuration = None,
                                Err(ExecuteCommandError::QueueFull) => {}
                                Err(error) => {
                                    tracing::warn!(session_id, step, %error, "deferred configuration submission failed");
                                    self.deferred_configuration = None;
                                }
                            }
                        }
                        Err(error) => {
                            tracing::error!(session_id, step, %error, "deferred configuration retention failed");
                            self.inbox.commands.retention_failed(session_id, step);
                        }
                    }
                }
                Err(_) => *broker_deferred = true,
            }
        }
    }

    /// Settle the exchange a failed command parked once nothing else can still own it.
    ///
    /// The command's collection may park the exchange before or after its failure is known, and
    /// the stop it leaves retained may still be collecting, so the release waits until no turn,
    /// queued turn, command, or stop remains.
    pub(super) async fn failed_parking_release(
        &mut self,
        env: &RunnerContext,
        state: &mut RunnerState,
        step: u64,
    ) {
        if self.failed_parking_command.is_none()
            || state.foreground.is_some()
            || !state.pending.is_empty()
            || state.command.is_some()
            || !state.tasks.stops.is_empty()
        {
            return;
        }
        let command = self
            .failed_parking_command
            .take()
            .expect("failed parking command selected above");
        let reason = self.failed_parking_reason.take().unwrap_or_else(|| {
            "The turn was stopped to apply a change that then failed, so it did not run again."
                .into()
        });
        let target = self.failed_steering_exchange.take();
        let released = env
            .broker
            .lock()
            .await
            .owner_fail_parked_exchange(&reason, target.as_ref());
        if let Ok(events) = released {
            publish_control(events, None, env.context(step), &command);
        }
    }

    /// Admit the next waiting question tool when its gate is open.
    #[allow(clippy::too_many_arguments)]
    pub(super) async fn question_tools_admit(
        &mut self,
        env: &RunnerContext,
        state: &mut RunnerState,
        step: u64,
        closed: bool,
    ) {
        let RunnerContext {
            session_id,
            services,
            ..
        } = env;
        let question_gate_open = self.admission(services, state, closed).open_question_tools;
        let RunnerState { foreground, .. } = state;
        if let Some(index) = self.question_tools.iter().position(|request| {
            !question_gate_open || !request.waits_for_capacity(&self.question_waits)
        }) {
            let request = self
                .question_tools
                .remove(index)
                .expect("selected runnable question callback exists");
            let gate_open = question_gate_open;
            let live_scope = foreground
                .as_ref()
                .and_then(|runtime| match &runtime.transaction {
                    TurnTransaction::Running { transaction, .. }
                        if transaction.collection.is_none()
                            && !transaction.failure_cleanup_active =>
                    {
                        runtime
                            .transaction
                            .dispatch_observer()
                            .map(|(scope, _)| scope)
                    }
                    TurnTransaction::Running { .. }
                    | TurnTransaction::Admitting(_)
                    | TurnTransaction::Finalizing { .. }
                    | TurnTransaction::Done(_)
                    | TurnTransaction::Transitioning => None,
                });
            let admission = if gate_open {
                crate::session::question_tool::QuestionToolAdmission::Open {
                    scope: live_scope.as_ref(),
                }
            } else {
                crate::session::question_tool::QuestionToolAdmission::Closed
            };
            if request.apply(
                admission,
                services,
                &mut self.question_waits,
                session_id,
                step,
            ) {
                self.question_inputs.request();
                services.input.changed.notify_one();
            }
        }
    }

    /// Start the next queued command when no other work holds command admission.
    #[allow(clippy::too_many_arguments)]
    pub(super) async fn command_start(
        &mut self,
        env: &RunnerContext,
        state: &mut RunnerState,
        step: u64,
        closed: bool,
        command_at_entry: bool,
    ) {
        let RunnerContext {
            session_id,
            services,
            ..
        } = env;
        let selected = self.select_command(services, state, closed);
        let RunnerState {
            foreground,
            command,
            ..
        } = state;
        // Start only one command per update step, including immediate rejection.
        if let Some(selected) = selected
            && (!command_at_entry
                || matches!(&selected, CommandStart::Stop(_))
                    && command.as_ref().is_some_and(ActiveCommand::can_stop))
            && let Some(queued) = self.inbox.commands.start(
                match &selected {
                    CommandStart::Head => None,
                    CommandStart::Stop(id) => Some(id),
                },
                session_id,
                step,
            )
        {
            // A fatal owner never reopens execution, so every command fails at once with the
            // owner's failure instead of waiting for a recovery that will not come.
            if matches!(self.execution_state, ExecutionState::Failed) {
                let failure = if matches!(queued.record.request.command, Command::CancelExchange(_))
                {
                    CommandFailure::ProviderFailed
                } else {
                    CommandFailure::OwnerUnavailable(
                        self.failure_reason
                            .clone()
                            .expect("failed execution retains its cause"),
                    )
                };
                self.inbox
                    .commands
                    .finish(queued, Err(failure), session_id, step);
            } else {
                if matches!(
                    &queued.record.request.command,
                    Command::ConfigureSession(
                        crate::session::command::ConfigurationChange::Settings(_)
                    )
                ) {
                    self.deferred_configuration = None;
                    self.configuration_attempt = Some(ConfigurationAttempt {
                        command: queued.record.request.id.clone(),
                        availability: services
                            .observer
                            .session_events()
                            .configuration_availability(),
                    });
                }
                // Between collection and dispatch the original turn is no longer
                // foreground, but a Cancel addressed to it still owns the handoff.
                let cancels_handoff = foreground.is_none()
                    && matches!((&queued.record.request.command, command.as_ref()),
                            (Command::CancelExchange(request), Some(ActiveCommand::NativeCommand(run)))
                                if request.steering.is_empty() && matches!(request.foreground,
                                    crate::session::command::StopForeground::Exact(id) if run.steering_foreground() == Some(id)));
                let foreground_changed = matches!(
                    &queued.record.request.command,
                    Command::CancelExchange(request) if !request.foreground.admits(
                        foreground.as_ref().map(|turn| turn.id), &services.observer, &services.checks
                    )
                );
                let accepts_settled_foreground = matches!(
                    &queued.record.request.command,
                    Command::CancelExchange(request)
                        if matches!(request.foreground,
                            crate::session::command::StopForeground::Checks { .. }
                            | crate::session::command::StopForeground::ObservedIdle { .. }
                        )
                );
                let invocation_changed = (!accepts_settled_foreground || foreground.is_some())
                    && queued.stop_target.as_ref().is_some_and(|target| {
                        foreground.as_ref().is_none_or(|turn| {
                            turn.id != target.foreground
                                || target.invocation.as_ref().is_some_and(|scope| {
                                    turn.transaction.invocation_scope().ok().flatten().as_ref()
                                        != Some(scope)
                                })
                        })
                    });
                if !cancels_handoff && (foreground_changed || invocation_changed) {
                    self.inbox.commands.finish(
                        queued,
                        Ok(CommandOutcome::Cancelled(
                            crate::session::command::CancellationOutcome::NoWork,
                        )),
                        session_id,
                        step,
                    );
                    return;
                }
                if matches!(&queued.record.request.command, Command::CancelExchange(request) if request.steering.is_empty())
                    || matches!(
                        &queued.record.request.command,
                        Command::Task(crate::session::command::TaskCommand::Pause(_))
                    )
                {
                    self.commit_explicit_stop(env, state, queued, step).await;
                    return;
                }
                *command = Some(ActiveCommand::start(queued, services, foreground.is_some()));
            }
        }
    }

    /// Acknowledge explicit Stop once the exchange and input state are committed.
    async fn commit_explicit_stop(
        &mut self,
        env: &RunnerContext,
        state: &mut RunnerState,
        queued: QueuedCommand,
        step: u64,
    ) {
        use crate::session::command::{
            CancellationOutcome, CancelledInputPolicy, TaskCommand, TaskCommandFailure,
        };

        let RunnerContext {
            broker,
            services,
            session_id,
            ..
        } = env;
        let id = queued.record.request.id.clone();
        let (restore, pause) = match &queued.record.request.command {
            Command::CancelExchange(request) => (
                request.input == CancelledInputPolicy::RestoreIfUnconsumed
                    && request.steering.is_empty(),
                None,
            ),
            Command::Task(command @ TaskCommand::Pause(_)) => (false, Some(command)),
            _ => unreachable!("only explicit stop and task pause reach this boundary"),
        };
        let provider = broker.lock().await.provider_handle();
        let owner = crate::session::provider::ThreadOwner::root(session_id);
        let opening = provider.opening_pending(&owner).await;
        let mut provider_work = state.foreground.is_some()
            || self.inputs.prompt.is_some()
            || !self.inputs.steering.is_empty()
            || opening;
        let active = provider_work
            || !state.pending.is_empty()
            || !state.check_runs.is_empty()
            || state.automatic_checks.is_some()
            || state.automatic_repair.is_some()
            || !state.pending_automatic_checks.is_empty()
            || !state.pending_check_tools.is_empty()
            || state.check_runs.queued_count() > 0
            || !self.question_tools.is_empty()
            || !self.question_waits.is_idle()
            || self.pending_approval_timeout.is_some()
            || state.command.as_ref().is_some_and(ActiveCommand::can_stop);
        let mut broker = broker.lock().await;
        let mut stops_work = false;
        let mut collect_stop = false;
        let mut background_interrupt = None;
        // A Stop sends the provider's own interrupt and keeps the provider, in every state of
        // the turn: a command running or finished, a background terminal, a send the provider
        // has not answered, an unanswered steer, and an opening provider. What the interrupt
        // leaves behind is the provider's to end. Forge does not terminate and restart a
        // provider unless the interrupt fails or times out.
        let result = (|| -> crate::error::Result<_> {
            let mut observed = Vec::new();
            background_interrupt = match state.foreground.as_ref() {
                Some(runtime) => runtime
                    .transaction
                    .resident_exchange()
                    .and_then(crate::session::Exchange::background_interrupt_scope)
                    .cloned(),
                None => broker.owner_background_interrupt_scope()?,
            }
            .map(Box::new);
            provider_work |= background_interrupt.is_some();
            let task = services.tasks.current();
            if let Some(pause) = pause {
                let task = task
                    .as_ref()
                    .map_err(|error| crate::error::HarnessError::Rejected(format!("{error:#}")))?;
                pause.validate_target(task.as_ref())?;
            }
            let selected = task.as_ref().ok().and_then(Option::as_ref);
            let task_has_work = selected.is_some_and(|task| {
                matches!(
                    task.status(),
                    crate::session::tasks::TaskStatus::Ready
                        | crate::session::tasks::TaskStatus::Running
                )
            });
            let can_stop =
                pause.is_none() || selected.is_some_and(|task| !task.status().terminal());
            stops_work = can_stop
                && self.execution_state == ExecutionState::Ready
                && (active
                    || provider_work
                    || task_has_work
                    || broker.exchange_waits_for_deliverables()?);
            if stops_work && provider_work {
                services.cancellation.request();
                collect_stop = true;
            }
            let task = task?;
            let mut input = Vec::new();

            if !stops_work
                && pause.is_none()
                && matches!(
                    self.execution_state,
                    ExecutionState::Stopping
                        | ExecutionState::Retiring
                        | ExecutionState::Restarting
                )
            {
                let snapshot = services.input.snapshot()?;
                if !snapshot.suspended
                    && let Some(operation) = snapshot.control_operation_id
                    && let Some(prior) =
                        self.inbox.commands.committed(&CommandId::new(operation)?)?
                    && matches!(
                        prior.request.command,
                        Command::CancelExchange(request) if !request.steering.is_empty()
                    )
                {
                    input.push(services.input.suspend(true, Some(id.as_str()))?);
                    let (prior, paused) = broker.owner_cancel_local(None)?;
                    debug_assert!(prior.is_none());
                    observed.extend(paused);
                    return Ok((
                        CommandOutcome::Cancelled(CancellationOutcome::Stopped),
                        observed,
                        input,
                    ));
                }
            }
            let mut restored_input = None;
            if restore && self.execution_state == ExecutionState::Ready {
                if let Some((input_id, submission)) = state
                    .foreground
                    .as_ref()
                    .map(|runtime| runtime.transaction.stop_unsent_prompt())
                    .transpose()?
                    .flatten()
                {
                    if let Some(retracted) = services.input.retract_for_stop(
                        &input_id,
                        crate::session::input::InputDeliveryGuard::Receipt(&submission),
                        id.as_str(),
                    )? {
                        restored_input = Some(input_id);
                        input.push(retracted);
                    }
                } else if state.foreground.is_none()
                    && let Some(preparing) = self
                        .inputs
                        .prompt
                        .as_ref()
                        .and_then(InputSend::preparing_user_prompt)
                {
                    if let Some(retracted) = services.input.retract_for_stop(
                        preparing.id.as_str(),
                        crate::session::input::InputDeliveryGuard::Claimed(preparing.revision),
                        id.as_str(),
                    )? {
                        input.push(retracted);
                    }
                } else if state.foreground.is_none()
                    && self.inputs.prompt.is_none()
                    && let Some(retracted) =
                        services.input.retract_unclaimed_submission(id.as_str())?
                {
                    stops_work = true;
                    input.push(retracted);
                }
            }
            if restore
                && !active
                && !stops_work
                && self.execution_state == ExecutionState::Ready
                && let Some(update) = services.input.discard_idle_stop_inputs(id.as_str())?
            {
                return Ok((
                    CommandOutcome::Cancelled(CancellationOutcome::Stopped),
                    observed,
                    vec![update],
                ));
            }
            if stops_work {
                // An interrupted provider can still acknowledge the turn's own send, which
                // decides the copy this Stop queues for it. The turn's collection settles
                // that copy, and every Stop with a foreground turn starts one.
                let interrupted = state
                    .foreground
                    .as_ref()
                    .and_then(|runtime| runtime.transaction.interrupted_send());
                let update = if restore {
                    services.input.suspend_and_discard_stop_inputs(
                        id.as_str(),
                        None,
                        interrupted.as_ref(),
                    )?
                } else {
                    services
                        .input
                        .suspend_for_stop(id.as_str(), None, interrupted.as_ref())?
                };
                input.push(update);
            }
            let (outcome, mut events) = if stops_work {
                let unrecorded_provider_work = state
                    .foreground
                    .as_ref()
                    .is_some_and(|runtime| runtime.transaction.stop_unrecorded_provider_work());
                broker.owner_commit_stop(
                    state
                        .foreground
                        .as_ref()
                        .and_then(|runtime| runtime.transaction.resident_exchange()),
                    restored_input.as_deref(),
                    unrecorded_provider_work,
                    true,
                )?
            } else {
                (
                    crate::session::command::CancellationOutcome::NoWork,
                    Vec::new(),
                )
            };
            collect_stop |= broker.stopped_close_pending();
            let outcome = if let Some(pause) = pause {
                let task = task.as_ref().ok_or(TaskCommandFailure::MissingTask)?;
                CommandOutcome::Task(broker.owner_commit_task_pause(
                    &id,
                    pause,
                    task,
                    &mut events,
                )?)
            } else {
                if stops_work {
                    let (prior, paused) = broker.owner_cancel_local(None)?;
                    debug_assert!(prior.is_none());
                    events.extend(paused);
                }
                CommandOutcome::Cancelled(outcome)
            };
            observed.append(&mut events);
            Ok((outcome, observed, input))
        })();
        let engine = if collect_stop {
            broker.execution_registry().existing_owner(&owner)
        } else {
            Ok(None)
        };
        let settlement = broker.host_settlement();
        drop(broker);
        if stops_work {
            self.execution_retire(services);
        }
        if collect_stop {
            if let Some(runtime) = state.foreground.as_mut() {
                // The stop already returned each staged steer to the paused queue, so the
                // stopped turn answers their deliveries before the acknowledgment.
                runtime.release_steering();
            }
            state.tasks.failed_turns.spawn(collect_failed_foreground(
                state.foreground.take(),
                crate::session::state::TurnCancelled.into(),
                ForegroundRetirement::Stop {
                    background_interrupt,
                    engine,
                    provider,
                    settlement,
                    services: Box::new(services.clone()),
                },
                services.permissions.clone(),
                session_id.clone(),
            ));
        }
        let mut cleanup_events = Vec::new();
        if stops_work {
            if let Some(ActiveCommand::Task(run)) = state.command.as_mut() {
                run.stop();
            }
            if matches!(&state.command, Some(ActiveCommand::NativeCommand(run)) if run.can_stop())
                && let Some(ActiveCommand::NativeCommand(run)) = state.command.take()
            {
                let (interrupted, retained) = run.into_retained();
                let interrupted_id = interrupted.record.request.id.clone();
                stop_collect_spawn(&mut state.tasks.stops, interrupted_id, retained, services);
                self.inbox.commands.finish(
                    interrupted,
                    Err(CommandFailure::Interrupted),
                    session_id,
                    step,
                );
            }
            queued_turns_reject(
                &mut state.pending,
                "the conversation was stopped",
                env.context(step),
            );
            self.pending_approval_timeout = None;
            state.check_scope = None;
            for question in self.question_tools.drain(..) {
                question.reject();
            }
            for check in state.pending_check_tools.drain(..) {
                check.reject(crate::session::checks::owner::CheckOwnerFailure::StaleScope);
            }
            for check in state.pending_automatic_checks.drain(..) {
                check.reject();
            }
            let mut failures = Vec::new();
            if let Err(error) = state.check_runs.cancel_all() {
                failures.push(error.to_string());
            }
            state.check_runs.advance_queue(false);
            if let Err(error) = state.check_runs.publish_queue(&state.tool_check_sink) {
                failures.push(error.to_string());
            }
            if let Some(checks) = state.automatic_checks.as_mut()
                && let Err(error) = checks.cancel()
            {
                failures.push(format!("automatic checks: {error:#}"));
            }
            if !failures.is_empty() {
                cleanup_events.push(
                    forge_protocol::message::SessionEvent::new(
                        session_id.clone(),
                        forge_protocol::contract::SessionEventName::ProviderEvent,
                        crate::session::notification::ProviderDiagnostic {
                            code: Some("stop_check_cleanup_failed"),
                            text: &format!(
                                "Forge could not stop every check. {}",
                                failures.join(". ")
                            ),
                            data: None,
                        },
                    )
                    .expect("provider diagnostic is serializable"),
                );
            }
        }
        let (outcome, mut events, input) = match result {
            Ok(committed) => committed,
            Err(error) => {
                publish_control(cleanup_events, None, env.context(step), &id);
                if let crate::error::HarnessError::CommandFailure(failure) = error.kind() {
                    self.inbox.commands.finish(
                        queued,
                        Err(failure.as_ref().clone()),
                        session_id,
                        step,
                    );
                    return;
                }
                if let crate::error::HarnessError::TaskCommandFailure(failure) = error.kind() {
                    self.inbox.commands.finish(
                        queued,
                        Err(CommandFailure::Task(failure.as_ref().clone())),
                        session_id,
                        step,
                    );
                    return;
                }
                tracing::error!(session_id, step, error = %format_args!("{error:#}"), "failed to commit Stop");
                self.stopped_command_finish(
                    env,
                    step,
                    queued,
                    OperationFailure::Transition(TransitionFailure::Domain(error)),
                );
                return;
            }
        };
        if restore && stops_work {
            self.inbox.commands.discard_before_stop(
                &queued.record,
                &services.input,
                session_id,
                step,
            );
        }
        events.extend(cleanup_events);
        publish_control(events, &input, env.context(step), &id);
        if stops_work {
            services.publications.expedite_document();
        }
        if stops_work {
            publish_activity(
                crate::session::ActivityPhase::Idle,
                None,
                None,
                env.context(step),
            );
        }
        self.inbox
            .commands
            .finish(queued, Ok(outcome), session_id, step);
    }

    /// Advance a provider restart once the owner is idle.
    #[allow(clippy::too_many_arguments)]
    pub(super) async fn restart_advance(
        &mut self,
        env: &RunnerContext,
        state: &mut RunnerState,
        step: u64,
        closed: bool,
    ) {
        let RunnerContext {
            broker, services, ..
        } = env;
        // A closed observation stream ends its provider generation, and a failed one reports its
        // failure to every later reader. Restart now rather than on the next prompt, so queued
        // commands and later turns never read the failed stream.
        let admission = self.admission(services, state, closed);
        if admission.request_restart {
            if services.observer.session_events().binding_lost() {
                self.recover_after_binding_loss(env, state, step);
            } else {
                self.recover_after_failure(
                    env,
                    state,
                    step,
                    FailedWork::StreamClosed,
                    Recovery::ReplaceSession,
                );
            }
        }
        if self.restart.active() {
            let progress = if self.inbox.commands.storage_unavailable() {
                self.restart.block(
                    crate::session::provider_lifecycle::ProviderLifecycleFailure::StateUnavailable,
                );
                self.execution_fail(services);
                Ok(false)
            } else if admission.restart_idle || self.restart.started() {
                let mut state = broker.lock().await;
                self.restart
                    .advance(admission.restart_idle, &mut state, services)
            } else {
                Ok(false)
            };
            match progress {
                // The request finished without restarting. For a failed turn this means another
                // restart already replaced its generation, so execution may reopen.
                Ok(true)
                    if matches!(
                        self.execution_state,
                        ExecutionState::Restarting | ExecutionState::Retiring
                    ) =>
                {
                    self.restart_succeeded(env, state, step)
                }
                Ok(true) => {}
                Ok(false)
                    if self.restart.started() && !self.inbox.commands.storage_unavailable() =>
                {
                    self.execution_restart_begin(services)
                }
                Ok(false) => {}
                Err(error) => self.restart_failed(env, state, step, error),
            }
        } else if self.execution_state == ExecutionState::Retiring && admission.restart_idle {
            self.execution_reopen(services);
        }
    }

    /// Advance question input, publication delivery, reconnect, and the steering preview.
    pub(super) async fn deliveries_advance(
        &mut self,
        env: &RunnerContext,
        state: &mut RunnerState,
        step: u64,
        closed: bool,
    ) {
        let RunnerContext {
            broker,
            session_id,
            services,
            ..
        } = env;
        let steering_status = self.turn_status(state);
        let RunnerState {
            command_messages,
            publication_delivery,
            steering_ready,
            pending_wake,
            ..
        } = state;
        if !closed && !self.inbox.commands.storage_unavailable() {
            match self
                .question_inputs
                .update(services, command_messages.as_ref())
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
            .then_some(command_messages.as_ref())
            .flatten();
        use crate::session::publication::PublicationProgress;
        match publication_delivery.update(&services.publications, publication_transport) {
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
        self.advance_reconnect(broker, env.context(step)).await;
        if steering_ready.is_none()
            && !matches!(
                &pending_wake,
                Some(Wake::InputDelivery(InputDeliveryTarget::Steering(_), _))
            )
        {
            *steering_ready =
                next_steering(&mut self.inputs.steering, steering_status).now_or_never();
        }
        // A restart that shutdown cancels never reopens execution, so the owner leaves
        // `Restarting` for `Failed`; otherwise its turn status stays blocked and shutdown never
        // sees it idle.
        if closed
            && self.restart.close_pending()
            && matches!(
                self.execution_state,
                ExecutionState::Restarting | ExecutionState::Retiring
            )
        {
            self.execution_fail(services);
        }
    }

    /// Fence the session once a write-behind save for it failed.
    ///
    /// Content already shown was not saved, so no later command can certify its outcome.
    pub(super) fn history_failure_apply(&mut self, env: &RunnerContext, step: u64) {
        if self.inbox.commands.storage_unavailable() {
            return;
        }
        let scope = crate::history::writer::WriteScope::Session(env.session_id.clone());
        let Some(failure) = env.services.history.failure(&scope) else {
            return;
        };
        tracing::error!(session_id = %env.session_id, step, ?failure, "session history write failed");
        self.inbox.commands.retention_failed(&env.session_id, step);
        env.services.execution.close();
    }

    /// Stop admitting work after owner storage fails, and fail the work it can no longer commit.
    ///
    /// The active command loses its observation, the active turn is collected as failed, queued
    /// turns are rejected, and queued question tools close once the inbox or storage is gone.
    pub(super) async fn storage_failure_apply(
        &mut self,
        env: &RunnerContext,
        state: &mut RunnerState,
        step: u64,
        closed: bool,
    ) {
        let RunnerContext {
            broker,
            session_id,
            services,
            ..
        } = env;
        let RunnerState {
            pending,
            foreground,
            command,
            command_messages,
            deferred_publications,
            pending_wake,
            tasks:
                RunningTasks {
                    failed_turns: failed_foregrounds,
                    input_stops: input_cleanup,
                    ..
                },
            ..
        } = state;
        if self.inbox.commands.storage_unavailable()
            && let Some(command) = command.as_mut()
        {
            self.inbox
                .commands
                .lose_observation(command.queued_mut(), session_id, step);
        }
        if self.inbox.commands.storage_unavailable()
            && let Some(mut runtime) = foreground.take()
        {
            // A wake selected from this runtime on the previous pass belongs to it, not to
            // whichever foreground the driver holds next. Its committed output is still published,
            // and its signal stays with the runtime the failed collection now owns.
            if matches!(pending_wake, Some(Wake::Foreground(_))) {
                let Some(Wake::Foreground(input)) = pending_wake.take() else {
                    unreachable!("the pending wake was matched as foreground input")
                };
                match input {
                    ForegroundInput::Update(update) => {
                        publish_updates(
                            deferred_publications,
                            &mut self.inbox.commands,
                            vec![*update],
                            runtime.messages.as_ref().or(command_messages.as_ref()),
                            env.context(step),
                        )
                        .await;
                    }
                    ForegroundInput::Signal(signal, _) => match *signal {
                        ForegroundSignal::LiveHost(request) => {
                            request.reject(
                                crate::session::provider::ProviderError::MutationUnconfirmed,
                            );
                        }
                        signal => runtime.uncommitted_signals.push(signal),
                    },
                    ForegroundInput::PublicationClosed => {}
                }
            }
            self.execution_stop_begin(services);
            let permissions = broker.lock().await.permission_coordinator();
            failed_foregrounds.spawn(collect_failed_foreground(
                Some(runtime),
                crate::error::HarnessError::Rejected(
                    "foreground state cannot be committed after owner storage failure".to_owned(),
                ),
                ForegroundRetirement::Interrupt,
                permissions,
                session_id.clone(),
            ));
        }
        if self.inbox.commands.storage_unavailable() {
            services.execution.close();
            // The closed execution gate already prevents new foreground work. Collection is
            // lost only while delivery work that may own native execution is still retained;
            // an idle owner stays collectable so shutdown can confirm quiescence.
            if matches!(self.execution_state, ExecutionState::Ready)
                && (self.inputs.prompt.is_some()
                    || !self.inputs.steering.is_empty()
                    || !input_cleanup.is_empty())
            {
                self.execution_fail(services);
            }
            queued_turns_reject(
                pending,
                "foreground admission is unavailable after owner storage failure",
                env.context(step),
            );
        }
        if (closed || self.inbox.commands.storage_unavailable()) && !self.question_tools.is_empty()
        {
            for _ in 0..OWNER_INTAKE_BUDGET {
                let Some(request) = self.question_tools.pop_front() else {
                    break;
                };
                request.apply(
                    crate::session::question_tool::QuestionToolAdmission::Closed,
                    services,
                    &mut self.question_waits,
                    session_id,
                    step,
                );
            }
        }
    }

    /// Retry publication storage recovery when due, then flush deferred publications.
    pub(super) async fn publications_flush(
        &mut self,
        env: &RunnerContext,
        state: &mut RunnerState,
        step: u64,
    ) {
        let RunnerContext {
            session_id,
            services,
            ..
        } = env;
        let RunnerState {
            command_messages,
            publication_recovery_at,
            deferred_publications,
            ..
        } = state;
        if services.publications.storage_failed() {
            self.inbox.commands.retention_failed(session_id, step);
        }
        if services.publications.has_recovery()
            && publication_recovery_at
                .is_none_or(|deadline| tokio::time::Instant::now() >= deadline)
        {
            if let Err(error) = services.publications.retry_recovery() {
                tracing::warn!(session_id, step, %error, "required publication retention retry failed");
            }
            *publication_recovery_at = services
                .publications
                .has_recovery()
                .then(|| tokio::time::Instant::now() + std::time::Duration::from_millis(250));
        }
        if !deferred_publications.updates.is_empty() {
            publish_updates(
                deferred_publications,
                &mut self.inbox.commands,
                Vec::new(),
                command_messages.as_ref(),
                env.context(step),
            )
            .await;
        }
    }

    /// Receive a bounded batch of owner events, record when the owner inbox closes, and report
    /// whether anything was received.
    ///
    /// A step that continues its event phase, or holds a wake for the next pass, receives
    /// nothing, so the wake already selected applies before new commands queue behind it. The
    /// event phase itself ends once the inbox holds intent, so that wait is one event long.
    pub(super) async fn events_receive(
        &mut self,
        env: &RunnerContext,
        state: &mut RunnerState,
        step: u64,
        continuing_event_phase: bool,
        closed: &mut bool,
    ) -> bool {
        let RunnerContext { broker, .. } = env;
        let checks_pending = state.checks_pending();
        let RunnerState {
            pending,
            foreground,
            command,
            command_messages,
            pending_wake,
            ..
        } = state;
        let intake = if continuing_event_phase || pending_wake.is_some() {
            0
        } else {
            OWNER_INTAKE_BUDGET.min(OWNER_QUEUE_CAPACITY - pending.len())
        };
        let mut received = false;
        for _ in 0..intake {
            match self.inbox.receiver.try_recv() {
                Ok(event) => {
                    received = true;
                    self.receive(
                        event,
                        pending,
                        OwnerIntake {
                            checks_pending,
                            active: command.as_mut(),
                            foreground_target: foreground.as_ref().map(|turn| {
                                crate::session::queue::StopTarget {
                                    foreground: turn.id,
                                    invocation: turn.transaction.invocation_scope().ok().flatten(),
                                }
                            }),
                            steering: SteeringAdmission::from(foreground.as_ref()),
                        },
                        command_messages,
                        broker,
                        env.context(step),
                    )
                    .await
                }
                Err(mpsc::error::TryRecvError::Empty) => break,
                Err(mpsc::error::TryRecvError::Disconnected) => {
                    *closed = true;
                    break;
                }
            }
        }
        received
    }

    /// Publish the owner's activity, start shutdown once the inbox closes, and retire question waits.
    pub(super) fn step_begin(
        &mut self,
        env: &RunnerContext,
        state: &mut RunnerState,
        step: u64,
        closed: bool,
    ) {
        // A fenced command queue can never certify another outcome, so the owner fails for good
        // and reopening the session from `/sessions` replaces it, instead of the owner refusing
        // every later command while it still looks usable.
        if self.inbox.commands.storage_unavailable()
            && !matches!(self.execution_state, ExecutionState::Failed)
        {
            self.failure_reason.get_or_insert_with(|| {
                "Session state could not be committed. Select the session in /sessions and press Enter to reopen it.".into()
            });
            self.execution_fail(&env.services);
        }
        let RunnerContext {
            session_id,
            services,
            ..
        } = env;
        let RunnerState {
            pending,
            foreground,
            command,
            shutdown,
            check_runs,
            pending_automatic_checks,
            automatic_checks,
            automatic_action,
            automatic_repair,
            tasks:
                RunningTasks {
                    failed_turns: failed_foregrounds,
                    stops: running_stops,
                    rollbacks: rollback_cleanup,
                    input_stops: input_cleanup,
                    ..
                },
            ..
        } = state;
        let activity = match self.execution_state {
            ExecutionState::Failed => crate::session::ActivityPhase::Unavailable,
            ExecutionState::Retiring => crate::session::ActivityPhase::Idle,
            ExecutionState::Stopping | ExecutionState::Restarting => {
                crate::session::ActivityPhase::Working
            }
            ExecutionState::Ready
                if foreground.is_some()
                    || command.is_some()
                    || !pending.is_empty()
                    || self.inbox.commands.has_pending()
                    || self.inputs.prompt.is_some()
                    || !self.inputs.steering.is_empty()
                    || !input_cleanup.is_empty()
                    || !failed_foregrounds.is_empty()
                    || !running_stops.is_empty()
                    || !rollback_cleanup.is_empty()
                    || automatic_checks.is_some()
                    || automatic_repair.is_some()
                    || !check_runs.is_empty() =>
            {
                crate::session::ActivityPhase::Working
            }
            ExecutionState::Ready => crate::session::ActivityPhase::Idle,
        };
        publish_activity(
            activity,
            foreground.as_ref().map(|turn| turn.id),
            self.failure_reason.clone(),
            env.context(step),
        );
        if closed && command.is_none() && shutdown.is_none() && !self.restart.active() {
            *shutdown = Some(crate::session::shutdown::OwnerShutdown::start(services));
        }
        if closed {
            self.question_waits.close();
            let _ = check_runs.cancel_all();
            if let Some(checks) = automatic_checks.as_mut() {
                let _ = checks.cancel();
            }
            *automatic_action = None;
            for request in pending_automatic_checks.drain(..) {
                request.reject();
            }
        }
        if let Err(error) = self.question_waits.update(services, session_id, step)
            && error.error().requires_storage_fence()
        {
            self.inbox.commands.retention_failed(session_id, step);
            services.execution.close();
        }
    }
}
