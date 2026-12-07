//! Run the driver's per-step phases between intake and wake selection.

use super::*;
use crate::exchange::queue::QueuedCommand;

/// Report how the driver continues after a step phase.
pub(super) enum StepGate {
    /// Continue with the rest of this step.
    Proceed,
    /// Start the next step immediately.
    Restart,
    /// Shutdown is complete; the driver exits.
    Exit,
}

impl ExchangeDriver {
    /// Run collection effects, exit once shutdown is complete, or restart an idle step early.
    pub(super) fn step_finish_check(
        &mut self,
        env: &DriverEnv,
        state: &mut DriverState,
        step: u64,
        closed: bool,
        ready_wake: &Option<DriverWake>,
    ) -> StepGate {
        let DriverEnv {
            trace,
            session_id,
            services,
            ..
        } = env;
        let admission = self.admission(services, state, closed);
        let DriverState {
            foreground,
            deferred_publications,
            retained_cancellation,
            failed_work,
            steering_ready,
            automatic_action,
            ..
        } = state;
        // Collection and terminal evidence must progress even when an ordinary effect phase is deferred.
        if let Some(runtime) = foreground.as_mut() {
            runtime.run_effects(ForegroundEffectGate::CollectionOnly);
        }
        if ready_wake.is_none() && admission.finish_shutdown {
            if let Some(FailedWork::Turn(runtime)) = failed_work.as_ref() {
                trace.record(
                    session_id,
                    "exchange.failed_work.retained",
                    serde_json::json!({"work_id":runtime.id,"update_step":step}),
                );
            }
            self.commands.close(trace, session_id, step);
            if !deferred_publications.updates.is_empty() {
                trace.record(
                    session_id,
                    "exchange.publication.shutdown_uncommitted",
                    serde_json::json!({
                        "remaining_updates":deferred_publications.updates.len(),"update_step":step,
                    }),
                );
            }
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
            && (admission.start_command || self.pending_plan_acceptance.is_some())
        {
            return StepGate::Restart;
        }
        if ready_wake.is_none()
            && effect_phase_ran
            && matches!(
                automatic_action,
                Some(crate::broker::OwnedCheckProgress::Ready(_))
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
        env: &DriverEnv,
        state: &mut DriverState,
        step: u64,
    ) {
        let waiting = state
            .command
            .as_ref()
            .is_some_and(ActiveCommand::compaction_waiting)
            || self.commands.has_pending_compaction();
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
            &env.trace,
            &env.session_id,
            step,
            "compaction_wait",
        );
    }

    /// Start the next queued turn, then run the active turn's effects under the current gate.
    #[allow(clippy::too_many_arguments)]
    pub(super) async fn turns_advance(
        &mut self,
        env: &DriverEnv,
        state: &mut DriverState,
        step: u64,
        closed: bool,
        foreground_at_entry: bool,
    ) {
        let DriverEnv {
            broker,
            trace,
            session_id,
            services,
            ..
        } = env;
        if !foreground_at_entry
            && self.admission(services, state, closed).start_turn
            && let Some(prepared) = state.pending.pop_front()
        {
            trace.record(
                session_id,
                "exchange.turn.started",
                serde_json::json!({"work_id":prepared.id,"update_step":step}),
            );
            state.foreground = Some(if closed {
                ActiveTurn::stopping(prepared, services.publications.clone())
            } else {
                ActiveTurn::new(prepared, services.publications.clone())
            });
        }
        // Read admission again, because the turn started above changes its facts.
        let run_turn_effects = self.admission(services, state, closed).run_turn_effects;
        if let Some(runtime) = state.foreground.as_mut() {
            let gate = if run_turn_effects {
                ForegroundEffectGate::Open
            } else {
                ForegroundEffectGate::CollectionOnly
            };
            runtime.dispatch_live_effects(broker, gate).await;
            runtime.run_effects(gate);
        }
    }

    /// Readmit a deferred settings change once the availability it waited on has changed.
    #[allow(clippy::too_many_arguments)]
    pub(super) async fn deferred_configuration_retry(
        &mut self,
        env: &DriverEnv,
        state: &mut DriverState,
        step: u64,
        closed: bool,
        broker_deferred: &mut bool,
    ) {
        let DriverEnv {
            broker,
            trace,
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
                        Ok(crate::broker::PendingConfigurationRetry::Blocked) => {}
                        Ok(crate::broker::PendingConfigurationRetry::Obsolete) => {
                            self.deferred_configuration = None;
                        }
                        Ok(crate::broker::PendingConfigurationRetry::Ready(patch)) => {
                            let (reply, _response) = oneshot::channel();
                            let request = CommandRequest {
                                id: CommandId::new(uuid::Uuid::new_v4().to_string())
                                    .expect("generated retry command identity is nonempty"),
                                command: Command::ConfigureSession(
                                    crate::exchange::command::ConfigurationChange::Settings(patch),
                                ),
                                input_control: InputControl::AtExecution,
                            };
                            match self.intake.submit(request, None, None, reply) {
                                Ok(_) => self.deferred_configuration = None,
                                Err(ExecuteCommandError::QueueFull) => {}
                                Err(error) => {
                                    self.deferred_configuration = None;
                                    trace.record(session_id, "exchange.configuration.retry_failed",
                                        serde_json::json!({"update_step":step,"reason":error.to_string()}));
                                }
                            }
                        }
                        Err(error) => {
                            trace.record(
                                session_id,
                                "exchange.configuration.retry_failed",
                                serde_json::json!({"update_step":step,"reason":error.to_string()}),
                            );
                            self.commands.retention_failed(trace, session_id, step);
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
        env: &DriverEnv,
        state: &mut DriverState,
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
        let reason = self.failed_parking_reason.take().unwrap_or(
            "The turn was stopped to apply a change that then failed, so it did not run again.",
        );
        let released = env.broker.lock().await.owner_fail_parked_exchange(reason);
        match released {
            Ok(events) => publish_control(events, None, env.context(step), &command),
            Err(error) => env.trace.record(
                &env.session_id,
                "exchange.parked_release_failed",
                serde_json::json!({
                    "command_id":command.as_str(),"update_step":step,"reason":error.to_string(),
                }),
            ),
        }
    }

    /// Admit the next waiting question tool when its gate is open.
    #[allow(clippy::too_many_arguments)]
    pub(super) async fn question_tools_admit(
        &mut self,
        env: &DriverEnv,
        state: &mut DriverState,
        step: u64,
        closed: bool,
    ) {
        let DriverEnv {
            trace,
            session_id,
            services,
            ..
        } = env;
        let question_gate_open = self.admission(services, state, closed).open_question_tools;
        let DriverState { foreground, .. } = state;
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
                crate::exchange::question_tool::QuestionToolAdmission::Open {
                    scope: live_scope.as_ref(),
                }
            } else {
                crate::exchange::question_tool::QuestionToolAdmission::Closed
            };
            if request.apply(
                admission,
                services,
                &mut self.question_waits,
                trace,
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
        env: &DriverEnv,
        state: &mut DriverState,
        step: u64,
        closed: bool,
        command_at_entry: bool,
        event_status: &TurnStatus,
    ) {
        let DriverEnv {
            trace,
            session_id,
            services,
            ..
        } = env;
        let mut waiting = Vec::new();
        for (original, follower) in std::mem::take(&mut self.acceptance_followers) {
            match self.commands.committed(&original) {
                Ok(Some(record)) if record.completion().is_some() => {
                    let outcome = record
                        .completion()
                        .expect("completion checked")
                        .map(|result| result.outcome);
                    self.commands
                        .finish(follower, outcome, trace, session_id, step);
                }
                Err(error) => self
                    .commands
                    .uncommitted(follower, error, trace, session_id, step),
                _ if closed => self.commands.finish(
                    follower,
                    Err(CommandFailure::ProviderFailed),
                    trace,
                    session_id,
                    step,
                ),
                _ => waiting.push((original, follower)),
            }
        }
        self.acceptance_followers = waiting;
        // Approval occupies owner state, not the command lane. A later explicit control
        // supersedes it before that control can stop or replace the original invocation.
        if state.command.is_none() && self.pending_plan_acceptance.is_some() {
            let superseded = closed
                || self.commands.next_command().is_some_and(|command| {
                    !matches!(
                        command,
                        Command::Task(
                            crate::exchange::command::TaskCommand::SetAutoAccept(_)
                                | crate::exchange::command::TaskCommand::ExecutePlan(_)
                        )
                    )
                });
            if superseded {
                let pending = self
                    .pending_plan_acceptance
                    .take()
                    .expect("pending acceptance checked");
                if let Err(error) = pending.reject(services, "superseded by a later owner control")
                {
                    trace.record(
                        session_id,
                        "plan.acceptance_rejection_uncommitted",
                        serde_json::json!({"reason":error.to_string(),"update_step":step}),
                    );
                    self.commands.retention_failed(trace, session_id, step);
                }
                self.commands.finish(
                    pending.run.command,
                    Err(CommandFailure::Task(
                        crate::exchange::command::TaskCommandFailure::Changed,
                    )),
                    trace,
                    session_id,
                    step,
                );
            } else if matches!(event_status, TurnStatus::Idle) {
                let mut pending = self
                    .pending_plan_acceptance
                    .take()
                    .expect("pending acceptance checked");
                let ready = (|| -> Result<()> {
                    let super::PlanningSettlement::Sealed {
                        exchange: sealed_exchange,
                        turn: sealed_turn,
                    } = &pending.planning
                    else {
                        pending.run.retry_after_planning(services);
                        return Ok(());
                    };
                    let store = crate::storage::HistoryReader::current(&services.root)?;
                    let exchange = store
                        .load_exchange(sealed_exchange)?
                        .context("approved planning exchange disappeared")?;
                    anyhow::ensure!(
                        exchange.state() == crate::exchange::ExchangeState::Complete
                            && crate::task::latest_turn_completed_normally(&exchange)
                            && exchange.turn.last().map(|turn| turn.id().to_owned())
                                == *sealed_turn,
                        "approved planning turn did not complete normally"
                    );
                    pending
                        .run
                        .resume_planning(services)
                        .map_err(anyhow::Error::new)
                })();
                match ready {
                    Ok(()) => {
                        state.command = Some(ActiveCommand::Task(pending.run));
                        return;
                    }
                    Err(error) if crate::exchange::failure::storage_failure(&error) => {
                        trace.record(
                            session_id,
                            "plan.acceptance_settlement_uncommitted",
                            serde_json::json!({"reason":error.to_string(),"update_step":step}),
                        );
                        self.commands.uncommitted(
                            pending.run.command,
                            crate::exchange::journal::CommandJournalError::DomainCommit,
                            trace,
                            session_id,
                            step,
                        );
                    }
                    Err(error) => {
                        if let Err(error) = pending.reject(services, &error.to_string()) {
                            trace.record(
                                session_id,
                                "plan.acceptance_rejection_uncommitted",
                                serde_json::json!({"reason":error.to_string(),"update_step":step}),
                            );
                            self.commands.retention_failed(trace, session_id, step);
                        }
                        trace.record(session_id, "plan.acceptance_rejected", serde_json::json!({"command_id":pending.run.command.record.request.id.as_str(),"reason":error.to_string(),"update_step":step}));
                        self.commands.finish(
                            pending.run.command,
                            Err(CommandFailure::Task(
                                crate::exchange::command::TaskCommandFailure::Changed,
                            )),
                            trace,
                            session_id,
                            step,
                        );
                    }
                }
            }
        }
        let admission = self.admission(services, state, closed);
        let DriverState {
            foreground,
            command,
            ..
        } = state;
        // Start only one command per update step, including immediate rejection.
        if (!command_at_entry
            || admission.bypass_stop.is_some()
                && command.as_ref().is_some_and(ActiveCommand::can_stop))
            && admission.start_command
            && let Some(queued) =
                self.commands
                    .start(admission.bypass_stop.as_ref(), trace, session_id, step)
        {
            if let Some(pending) = &self.pending_plan_acceptance
                && pending
                    .run
                    .matches_pending_acceptance(&queued.record.request.command)
            {
                self.acceptance_followers
                    .push((pending.run.command.record.request.id.clone(), queued));
                return;
            }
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
                self.commands
                    .finish(queued, Err(failure), trace, session_id, step);
            } else {
                let record = crate::exchange::core_log::CoreRecord::OperationStarted {
                    operation: crate::exchange::core_log::CoreOperation::Command {
                        command: queued.record.request.id.clone(),
                        kind: (&queued.record.request.command).into(),
                    },
                };
                if record_owner_core(&mut self.commands, record, trace, session_id, step).is_ok() {
                    if matches!(
                        &queued.record.request.command,
                        Command::ConfigureSession(
                            crate::exchange::command::ConfigurationChange::Settings(_)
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
                                    crate::exchange::command::StopForeground::Exact(id) if run.steering_foreground() == Some(id)));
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
                                crate::exchange::command::StopForeground::Checks { .. }
                                | crate::exchange::command::StopForeground::ObservedIdle { .. }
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
                        self.commands.finish(
                            queued,
                            Ok(CommandOutcome::Cancelled(
                                crate::exchange::command::CancellationOutcome::NoWork,
                            )),
                            trace,
                            session_id,
                            step,
                        );
                        return;
                    }
                    if matches!(&queued.record.request.command, Command::CancelExchange(request) if request.steering.is_empty())
                        || matches!(
                            &queued.record.request.command,
                            Command::Task(crate::exchange::command::TaskCommand::Pause(_))
                        )
                    {
                        self.commit_explicit_stop(env, state, queued, step).await;
                        return;
                    }
                    *command = Some(ActiveCommand::start(queued, services));
                } else {
                    let mut queued = queued;
                    self.commands
                        .lose_observation(&mut queued, trace, session_id, step);
                }
            }
        }
    }

    /// Acknowledge explicit Stop once the exchange and input state are committed.
    async fn commit_explicit_stop(
        &mut self,
        env: &DriverEnv,
        state: &mut DriverState,
        queued: QueuedCommand,
        step: u64,
    ) {
        use crate::exchange::command::{
            CancellationOutcome, CancelledInputPolicy, TaskCommand, TaskCommandFailure,
        };

        let DriverEnv {
            broker,
            services,
            trace,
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
        let owner = crate::provider::ThreadOwner::root(session_id);
        let opening = provider.opening_pending(&owner).await;
        let mut provider_work = state.foreground.is_some()
            || self.input_delivery.is_some()
            || !self.steering.is_empty()
            || opening;
        let child_work = services.children.collection_count().has_work();
        let active = provider_work
            || child_work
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
        let mut quiescence = None;
        let mut stopped_steers = Vec::new();
        // A Stop sends the provider's own interrupt and keeps the provider, in every state of
        // the turn: a command running or finished, a background terminal, a send the provider
        // has not answered, an unanswered steer, and an opening provider. What the interrupt
        // leaves behind is the provider's to end. Forge does not terminate and restart a
        // provider to stop a turn. Child agents are the one exception, because a root
        // interrupt does not reach their sessions.
        let mut interrupt = !child_work;
        let result = (|| -> anyhow::Result<_> {
            let native_children = broker.live_native_child_parents();
            let native_child_work = native_children
                .as_ref()
                .is_ok_and(|children| !children.is_empty());
            provider_work |= native_child_work;
            interrupt &= !native_child_work;
            let mut observed = Vec::new();
            let task = services.tasks.current();
            if let Some(pause) = pause {
                let task = task
                    .as_ref()
                    .map_err(|error| anyhow::anyhow!("{error:#}"))?;
                pause.validate_target(task.as_ref())?;
            }
            let selected = task.as_ref().ok().and_then(Option::as_ref);
            let task_has_work = selected.is_some_and(|task| {
                matches!(
                    task.status(),
                    crate::task::TaskStatus::Ready | crate::task::TaskStatus::Running
                )
            });
            let can_stop =
                pause.is_none() || selected.is_some_and(|task| !task.status().terminal());
            stops_work = can_stop
                && self.execution_state == ExecutionState::Ready
                && (active
                    || provider_work
                    || task_has_work
                    || !services.check_inbox.snapshot()?.messages.is_empty()
                    || broker.exchange_waits_for_check_results()?);
            if stops_work {
                // The trace store keeps only allowlisted scalar fields, so the choice between
                // interrupt and termination goes into `route`, the send's progress into
                // `stage`, and every blocker of an interrupt into `kind`.
                let foreground = state.foreground.as_ref();
                let blockers = [
                    (child_work, "child_work"),
                    (native_child_work, "native_child_work"),
                ]
                .into_iter()
                .filter_map(|(blocks, name)| blocks.then_some(name))
                .collect::<Vec<_>>()
                .join(",");
                trace.record(
                    session_id,
                    "exchange.stop.path",
                    serde_json::json!({
                        "update_step": step,
                        "route": if interrupt { "interrupt" } else { "terminate" },
                        "kind": blockers,
                        "stage": foreground.map(|runtime| {
                            format!("{:?}", runtime.transaction.dispatch_stage())
                        }),
                    }),
                );
                let checks = services.checks.retire_active();
                if provider_work || child_work {
                    services.cancellation.request();
                    let hold = services.children.begin_quiescence();
                    quiescence = Some((hold, Vec::new()));
                    {
                        let (_, children) =
                            quiescence.as_mut().expect("termination owns quiescence");
                        *children = broker.owner_stop_child_targets()?;
                        broker.owner_stop_children()?;
                    }
                }
                if !crate::storage::database::EVENT_HISTORY_ACTIVE {
                    state.check_runs.retire_results()?;
                    services.check_inbox.retire_stopped_check_inputs(None)?;
                }
                checks?;
            }
            let task = task?;
            let native_children = native_children?;
            let mut input = Vec::new();
            if restore
                && !active
                && !stops_work
                && self.execution_state == ExecutionState::Ready
                && let Some(update) = services.input.drain_idle_stop_drafts(id.as_str())?
            {
                return Ok((
                    CommandOutcome::Cancelled(CancellationOutcome::Stopped),
                    observed,
                    vec![update],
                ));
            }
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
                    && let Some(prior) = self.commands.committed(&CommandId::new(operation)?)?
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
                        crate::input::InputDeliveryGuard::Receipt(&submission),
                        id.as_str(),
                    )? {
                        restored_input = Some(input_id);
                        input.push(retracted);
                    }
                } else if state.foreground.is_none()
                    && let Some(preparing) = self
                        .input_delivery
                        .as_ref()
                        .and_then(InputDeliveryRun::preparing_user_prompt)
                {
                    if let Some(retracted) = services.input.retract_for_stop(
                        preparing.id.as_str(),
                        crate::input::InputDeliveryGuard::Claimed(preparing.revision),
                        id.as_str(),
                    )? {
                        input.push(retracted);
                    }
                } else if state.foreground.is_none()
                    && self.input_delivery.is_none()
                    && let Some(retracted) =
                        services.input.retract_unclaimed_submission(id.as_str())?
                {
                    stops_work = true;
                    input.push(retracted);
                }
            }
            if stops_work {
                // Only a Stop that terminates the provider can lose an input the adapter
                // already handed over. An interrupted provider keeps the input it accepted.
                let unproven = if interrupt {
                    None
                } else {
                    state
                        .foreground
                        .as_ref()
                        .map(|runtime| runtime.transaction.stop_unproven_prompt())
                        .transpose()?
                        .flatten()
                };
                // An interrupted provider can still acknowledge the turn's own send, which
                // decides the copy this Stop queues for it. The turn's collection settles
                // that copy, and every Stop with a foreground turn starts one.
                let interrupted = if interrupt {
                    state
                        .foreground
                        .as_ref()
                        .and_then(|runtime| runtime.transaction.interrupted_send())
                } else {
                    None
                };
                let update = if restore {
                    let (update, steers) = services.input.suspend_and_return_stop_drafts(
                        id.as_str(),
                        unproven.as_deref(),
                        interrupted.as_ref(),
                    )?;
                    stopped_steers = steers;
                    update
                } else {
                    services.input.suspend_for_stop(
                        id.as_str(),
                        unproven.as_deref(),
                        interrupted.as_ref(),
                    )?
                };
                input.push(update);
            }
            let (outcome, mut events) = if stops_work {
                let unrecorded_provider_work = state
                    .foreground
                    .as_ref()
                    .is_some_and(|runtime| runtime.transaction.stop_unrecorded_provider_work());
                broker.owner_commit_stop(
                    restored_input.as_deref(),
                    unrecorded_provider_work,
                    native_children,
                    true,
                )?
            } else {
                (
                    crate::exchange::command::CancellationOutcome::NoWork,
                    Vec::new(),
                )
            };
            if crate::storage::database::EVENT_HISTORY_ACTIVE
                && let CancellationOutcome::Cancelled { exchange }
                | CancellationOutcome::Retracted { exchange } = &outcome
            {
                let cleanup = (|| -> anyhow::Result<()> {
                    let runs = services
                        .check_inbox
                        .snapshot()?
                        .messages
                        .into_iter()
                        .filter_map(|message| match message.purpose {
                            crate::input::InputPurpose::CheckResult {
                                exchange_id,
                                run_id,
                            } if exchange_id == exchange.as_str() => Some(run_id),
                            _ => None,
                        })
                        .collect();
                    services
                        .check_inbox
                        .retire_stopped_check_inputs(Some(&runs))
                })();
                if let Err(error) = cleanup {
                    tracing::error!(session_id, %exchange, %error, "could not clear committed check retirement from the live inbox");
                }
            }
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
        interrupt &= quiescence
            .as_ref()
            .is_some_and(|(_, children)| children.is_empty());
        let mut engine = None;
        if quiescence.is_some() {
            match broker
                .execution_registry()
                .existing_owner(&crate::provider::ThreadOwner::root(session_id))
            {
                // An interrupted actor keeps running. Only a Stop that also ends child agents
                // fences it, because that Stop terminates the provider.
                Ok(Some(actor)) if interrupt => engine = Some(actor),
                Ok(Some(actor)) => actor.begin_forced_stop(),
                // No actor means no turn reached the provider, so there is nothing to
                // interrupt and nothing to terminate.
                Ok(None) => {}
                Err(error) => {
                    tracing::error!(session_id, %error, "could not read the stopped execution actor")
                }
            }
        }
        let settlement = broker.host_settlement();
        drop(broker);
        if stops_work {
            self.execution_retire(services);
        }
        if let Some((quiescence, children)) = quiescence {
            if let Some(runtime) = state.foreground.as_mut() {
                // The stop already returned each staged steer to the paused queue, so the
                // stopped turn answers their deliveries before the acknowledgment.
                runtime.release_steering();
                if let TurnTransaction::Running { transaction, .. }
                | TurnTransaction::Finalizing { transaction, .. } = &mut runtime.transaction
                {
                    transaction.agent_foreground_claim.take();
                }
            }
            state.tasks.failed_turns.spawn(collect_failed_foreground(
                state.foreground.take(),
                crate::broker::TurnCancelled.into(),
                ForegroundRetirement::Stop {
                    interrupt,
                    engine,
                    provider,
                    settlement,
                    children,
                    quiescence,
                    publications: services.publications.clone(),
                    drafts: (restore && result.is_ok()).then(|| {
                        services
                            .input
                            .collect_stop_drafts(id.as_str(), stopped_steers)
                    }),
                },
                services.permissions.clone(),
                session_id.clone(),
                trace.clone(),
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
                self.commands.finish(
                    interrupted,
                    Err(CommandFailure::Interrupted),
                    trace,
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
                check.reject(crate::checks::owner::CheckOwnerFailure::StaleScope);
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
                cleanup_events.push(forge_protocol::message::SessionEvent {
                    session_id: session_id.clone(),
                    event: "provider_event".into(),
                    payload: serde_json::json!({
                        "kind":"error",
                        "code":"stop_check_cleanup_failed",
                        "text":format!("Forge could not stop every check. {}", failures.join(". ")),
                    }),
                });
            }
        }
        let (outcome, mut events, input) = match result {
            Ok(committed) => committed,
            Err(error) => {
                publish_control(cleanup_events, None, env.context(step), &id);
                if let Some(failure) = error.downcast_ref::<CommandFailure>() {
                    self.commands
                        .finish(queued, Err(failure.clone()), trace, session_id, step);
                    return;
                }
                if let Some(failure) = error.downcast_ref::<TaskCommandFailure>() {
                    self.commands.finish(
                        queued,
                        Err(CommandFailure::Task(failure.clone())),
                        trace,
                        session_id,
                        step,
                    );
                    return;
                }
                self.stopped_command_finish(
                    env,
                    step,
                    queued,
                    OperationFailure::Transition(TransitionFailure::Domain(error)),
                );
                return;
            }
        };
        events.extend(cleanup_events);
        publish_control(events, &input, env.context(step), &id);
        if stops_work
            && let Err(error) = publish_activity(
                crate::exchange::ActivityPhase::Idle,
                None,
                None,
                state.command_messages.as_ref(),
                env.context(step),
            )
        {
            tracing::error!(session_id, %error, "could not publish Stop activity");
        }
        self.commands
            .finish(queued, Ok(outcome), trace, session_id, step);
    }

    /// Advance a provider restart once the owner is idle.
    #[allow(clippy::too_many_arguments)]
    pub(super) async fn restart_advance(
        &mut self,
        env: &DriverEnv,
        state: &mut DriverState,
        step: u64,
        closed: bool,
    ) {
        let DriverEnv {
            broker,
            trace,
            session_id,
            services,
            ..
        } = env;
        // A closed observation stream ends its provider generation, and a failed one reports its
        // failure to every later reader. Restart now rather than on the next prompt, so queued
        // commands and later turns never read the failed stream.
        let admission = self.admission(services, state, closed);
        if admission.request_restart
            && self
                .observation_recovery
                .request_after_failure(services.observer.session_events())
        {
            trace.record(
                session_id,
                "exchange.restart.requested",
                serde_json::json!({"update_step":step,"kind":"observation_closed"}),
            );
        }
        if self.observation_recovery.active() {
            let progress = if self.commands.storage_unavailable() {
                self.observation_recovery.fail_storage();
                self.execution_fail(services);
                Ok(false)
            } else if admission.restart_idle || self.observation_recovery.started() {
                let mut state = broker.lock().await;
                self.observation_recovery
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
                    if self.observation_recovery.started()
                        && !self.commands.storage_unavailable() =>
                {
                    self.execution_restart_begin(services)
                }
                Ok(false) => {}
                Err(error) => self.restart_failed(env, step, error),
            }
        } else if self.execution_state == ExecutionState::Retiring && admission.restart_idle {
            self.execution_reopen(services);
        }
    }

    /// Advance question input, publication delivery, reconnect, and the steering preview.
    pub(super) async fn deliveries_advance(
        &mut self,
        env: &DriverEnv,
        state: &mut DriverState,
        step: u64,
        closed: bool,
    ) {
        let DriverEnv {
            broker,
            trace,
            session_id,
            services,
            ..
        } = env;
        let steering_status = self.turn_status(state);
        let DriverState {
            command_messages,
            publication_delivery,
            steering_ready,
            pending_wake,
            ..
        } = state;
        if !closed && !self.commands.storage_unavailable() {
            if let Err(error) = self.check_results.update(services, &state.check_runs) {
                trace.record(
                    session_id,
                    "exchange.check_result.failed",
                    serde_json::json!({"error":format!("{error:#}"),"update_step":step}),
                );
                tracing::error!(target: "forge::harness", event_name = "exchange.check_result.delivery_failed",
                    session_id, error = %format!("{error:#}"), "Check result delivery failed");
            }
            match self
                .question_inputs
                .update(services, command_messages.as_ref())
            {
                Ok(Some(progress)) => {
                    trace.record(session_id, "exchange.question_input.applied", serde_json::json!({
                    "question_revision":progress.revision,"acknowledged":progress.acknowledged,"update_step":step,
                }));
                }
                Ok(None) => {}
                Err(error) => {
                    trace.record(
                        session_id,
                        "exchange.question_input.failed",
                        serde_json::json!({
                            "error_code":error.code(),"reason":error.to_string(),"update_step":step,
                        }),
                    );
                }
            }
        }
        let publication_transport = self
            .reconnect_requests
            .is_empty()
            .then_some(command_messages.as_ref())
            .flatten();
        match publication_delivery.update(&services.publications, publication_transport) {
            Ok(Some(progress)) => {
                use crate::exchange::publication::PublicationProgress;
                let (sequence, delivery) = match progress {
                    PublicationProgress::Offering(sequence) => (sequence, "offering"),
                    PublicationProgress::Admitted(sequence) => (sequence, "admitted"),
                    PublicationProgress::Uncertain(sequence) => (sequence, "uncertain"),
                };
                trace.record(session_id, "exchange.publication.delivery", serde_json::json!({
                    "publication_sequence":sequence.get(),"delivery":delivery,"update_step":step,
                }));
            }
            Ok(None) => {}
            Err(error) => {
                trace.record(
                    session_id,
                    "exchange.publication.delivery_failed",
                    serde_json::json!({
                        "update_step":step,"reason":error.to_string(),
                    }),
                );
            }
        }
        self.advance_reconnect(broker, env.context(step)).await;
        if steering_ready.is_none()
            && !matches!(
                &pending_wake,
                Some(DriverWake::InputDelivery(
                    InputDeliveryTarget::Steering(_),
                    _
                ))
            )
        {
            *steering_ready = next_steering(&mut self.steering, steering_status).now_or_never();
        }
        // A restart that shutdown cancels never reopens execution, so the owner leaves
        // `Restarting` for `Failed`; otherwise its turn status stays blocked and shutdown never
        // sees it idle.
        if closed
            && self.observation_recovery.close_pending()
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
    pub(super) fn history_failure_apply(&mut self, env: &DriverEnv, step: u64) {
        if self.commands.storage_unavailable() {
            return;
        }
        let scope = crate::storage::writer::WriteScope::Session(env.session_id.clone());
        let Some(failure) = env.services.history.failure(&scope) else {
            return;
        };
        env.trace.record(
            &env.session_id,
            "exchange.storage.write_behind_failed",
            serde_json::json!({"update_step":step,"reason":failure.to_string()}),
        );
        self.commands
            .retention_failed(&env.trace, &env.session_id, step);
        env.services.execution.close();
    }

    /// Stop admitting work after owner storage fails, and fail the work it can no longer commit.
    ///
    /// The active command loses its observation, the active turn is collected as failed, queued
    /// turns are rejected, and queued question tools close once the inbox or storage is gone.
    pub(super) async fn storage_failure_apply(
        &mut self,
        env: &DriverEnv,
        state: &mut DriverState,
        step: u64,
        closed: bool,
    ) {
        let DriverEnv {
            broker,
            trace,
            session_id,
            services,
            ..
        } = env;
        let DriverState {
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
        if self.commands.storage_unavailable()
            && let Some(command) = command.as_mut()
        {
            self.commands
                .lose_observation(command.queued_mut(), trace, session_id, step);
        }
        if self.commands.storage_unavailable()
            && let Some(mut runtime) = foreground.take()
        {
            // A wake selected from this runtime on the previous pass belongs to it, not to
            // whichever foreground the driver holds next. Its committed output is still published,
            // and its signal stays with the runtime the failed collection now owns.
            if matches!(pending_wake, Some(DriverWake::Foreground(_))) {
                let Some(DriverWake::Foreground(input)) = pending_wake.take() else {
                    unreachable!("the pending wake was matched as foreground input")
                };
                match input {
                    ForegroundInput::Update(update) => {
                        publish_updates(
                            deferred_publications,
                            &mut self.commands,
                            vec![*update],
                            runtime.messages.as_ref().or(command_messages.as_ref()),
                            env.context(step),
                        )
                        .await;
                    }
                    ForegroundInput::Signal(signal, _) => match *signal {
                        ForegroundSignal::LiveHost(request) => {
                            request.reject(crate::provider::ProviderError::DeliveryUncertain);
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
                anyhow::anyhow!("foreground state cannot be committed after owner storage failure"),
                ForegroundRetirement::Interrupt,
                permissions,
                session_id.clone(),
                trace.clone(),
            ));
        }
        if self.commands.storage_unavailable() {
            services.execution.close();
            // The closed execution gate already prevents new foreground work. Collection is
            // lost only while delivery work that may own native execution is still retained;
            // an idle owner stays collectable so shutdown can confirm quiescence.
            if matches!(self.execution_state, ExecutionState::Ready)
                && (self.input_delivery.is_some()
                    || !self.steering.is_empty()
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
        if (closed || self.commands.storage_unavailable()) && !self.question_tools.is_empty() {
            for _ in 0..OWNER_INTAKE_BUDGET {
                let Some(request) = self.question_tools.pop_front() else {
                    break;
                };
                request.apply(
                    crate::exchange::question_tool::QuestionToolAdmission::Closed,
                    services,
                    &mut self.question_waits,
                    trace,
                    session_id,
                    step,
                );
            }
        }
    }

    /// Retry publication storage recovery when due, then flush deferred publications.
    pub(super) async fn publications_flush(
        &mut self,
        env: &DriverEnv,
        state: &mut DriverState,
        step: u64,
    ) {
        let DriverEnv {
            trace,
            session_id,
            services,
            ..
        } = env;
        let DriverState {
            command_messages,
            publication_recovery_at,
            deferred_publications,
            ..
        } = state;
        if services.publications.storage_failed() {
            self.commands.retention_failed(trace, session_id, step);
        }
        if services.publications.has_recovery()
            && publication_recovery_at
                .is_none_or(|deadline| tokio::time::Instant::now() >= deadline)
        {
            if let Err(error) = services.publications.retry_recovery() {
                trace.record(
                    session_id,
                    "exchange.publication.recovery_failed",
                    serde_json::json!({"reason":error.to_string(),"update_step":step}),
                );
            }
            *publication_recovery_at = services
                .publications
                .has_recovery()
                .then(|| tokio::time::Instant::now() + std::time::Duration::from_millis(250));
        }
        if !deferred_publications.updates.is_empty() {
            publish_updates(
                deferred_publications,
                &mut self.commands,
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
        env: &DriverEnv,
        state: &mut DriverState,
        step: u64,
        continuing_event_phase: bool,
        closed: &mut bool,
    ) -> bool {
        let DriverEnv { broker, .. } = env;
        let checks_pending = state.checks_pending();
        let DriverState {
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
            match self.receiver.try_recv() {
                Ok(event) => {
                    received = true;
                    self.receive(
                        event,
                        pending,
                        OwnerIntake {
                            checks_pending,
                            active: command.as_mut(),
                            foreground_target: foreground.as_ref().map(|turn| {
                                crate::exchange::queue::StopTarget {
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
        env: &DriverEnv,
        state: &mut DriverState,
        step: u64,
        closed: bool,
    ) {
        // A fenced command queue can never certify another outcome, so the owner fails for good
        // and reopening the session from `/sessions` replaces it, instead of the owner refusing
        // every later command while it still looks usable.
        if self.commands.storage_unavailable()
            && !matches!(self.execution_state, ExecutionState::Failed)
        {
            self.failure_reason.get_or_insert_with(|| {
                "Session state could not be committed. Select the session in /sessions and press Enter to reopen it.".into()
            });
            self.execution_fail(&env.services);
        }
        let DriverEnv {
            trace,
            session_id,
            services,
            ..
        } = env;
        let DriverState {
            pending,
            foreground,
            command,
            command_messages,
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
            ExecutionState::Failed => crate::exchange::ActivityPhase::Unavailable,
            ExecutionState::Retiring => crate::exchange::ActivityPhase::Idle,
            ExecutionState::Stopping | ExecutionState::Restarting => {
                crate::exchange::ActivityPhase::Working
            }
            ExecutionState::Ready
                if foreground.is_some()
                    || command.is_some()
                    || !pending.is_empty()
                    || self.commands.has_pending()
                    || self.input_delivery.is_some()
                    || !self.steering.is_empty()
                    || !input_cleanup.is_empty()
                    || !failed_foregrounds.is_empty()
                    || !running_stops.is_empty()
                    || !rollback_cleanup.is_empty()
                    || automatic_checks.is_some()
                    || automatic_repair.is_some()
                    || !check_runs.is_empty() =>
            {
                crate::exchange::ActivityPhase::Working
            }
            ExecutionState::Ready => crate::exchange::ActivityPhase::Idle,
        };
        if let Err(error) = publish_activity(
            activity,
            foreground.as_ref().map(|turn| turn.id),
            self.failure_reason.clone(),
            command_messages.as_ref(),
            env.context(step),
        ) {
            self.commands.retention_failed(trace, session_id, step);
            services.execution.close();
            trace.record(
                session_id,
                "exchange.activity.publication_failed",
                serde_json::json!({"reason":error.to_string(),"update_step":step}),
            );
        }
        if closed && command.is_none() && shutdown.is_none() && !self.observation_recovery.active()
        {
            *shutdown = Some(crate::exchange::shutdown::OwnerShutdown::start(services));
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
        if let Err(error) = self
            .question_waits
            .update(services, trace, session_id, step)
        {
            if error.error().requires_storage_fence() {
                self.commands.retention_failed(trace, session_id, step);
                services.execution.close();
            }
            trace.record(session_id, "exchange.question_wait.retirement_failed", serde_json::json!({
                "wait_id":error.wait_id().to_string(),"error_code":error.error().code(),"reason":error.to_string(),"update_step":step,
            }));
        }
    }
}
