//! Route each driver wake to the handler that owns its state changes.

use super::*;

/// Report whether the driver finishes this step or restarts it without the step tail.
pub(super) enum WakeEnd {
    /// Run the step tail: notify input admission and yield.
    Finished,
    /// Start the next step immediately.
    RestartStep,
}

impl Session {
    /// Apply one wake through the handler that owns its state changes.
    pub(super) async fn wake_apply(
        &mut self,
        env: &RunnerContext,
        state: &mut RunnerState,
        step: u64,
        foreground_status: &TurnStatus,
        closed: &mut bool,
        wake: Wake,
    ) -> WakeEnd {
        // A timer wake cannot invalidate handoff evidence already available when its command applies.
        if matches!(&wake, Wake::Command(_))
            && let Some(runtime) = state.foreground.as_mut()
        {
            runtime.read_handoff(&env.session_id, step);
            if let TurnDispatch::Dispatched(confirmation) = &runtime.handoff {
                if let Some(input) = self.inputs.prompt.as_mut() {
                    input.observe_dispatch(runtime.id);
                }
                if let Some(command) = state.command.as_mut() {
                    command.observe_dispatch(runtime.id, confirmation);
                }
            }
        }
        match wake {
            Wake::Command(wake) => {
                let turn_status;
                let status = if matches!(&wake, CommandEvent::NativeCommand(_)) {
                    turn_status = self.turn_status(state);
                    &turn_status
                } else {
                    foreground_status
                };
                self.command_wake(env, state, step, status, closed, wake)
                    .await
            }
            Wake::Dispatched(wake) => self.dispatched_wake(env, state, step, wake).await,
            Wake::Foreground(wake) => self.foreground_wake(env, state, step, wake).await,
            Wake::FailedForeground(wake) => {
                self.failed_foreground_wake(env, state, step, wake).await
            }
            Wake::InternalCompleted(completion) => {
                match completion {
                    Some(Ok((id, Err(error)))) => {
                        tracing::warn!(%id, step, %error, "internal publication failed")
                    }
                    Some(Err(error)) => {
                        tracing::error!(step, %error, "internal publication worker failed")
                    }
                    Some(Ok((_, Ok(())))) | None => {}
                }
                WakeEnd::Finished
            }
            Wake::Event(wake) => {
                let wake = *wake;
                self.event_wake(env, state, step, closed, wake).await
            }
            Wake::StopFinished(wake) => self.stop_finished_wake(env, state, step, wake).await,
            Wake::RollbackCollected(wake) => {
                self.rollback_collected_wake(env, state, step, wake).await
            }
            Wake::InputCollected(wake) => self.input_collected_wake(env, state, step, wake).await,
            Wake::InputDelivery(target, event) => {
                let turn = self.turn_status(state);
                self.input_delivery_wake(env, state, step, &turn, closed, (target, event))
                    .await
            }
            Wake::InputReceipt(wake) => self.input_receipt_wake(env, state, step, wake).await,
            Wake::ToolCheckUpdate(wake) => {
                self.tool_check_update_wake(env, state, step, wake).await
            }
            Wake::AutomaticCheck(wake) => self.automatic_check_wake(env, state, wake).await,
            Wake::AutomaticUpdate(wake) => self.automatic_update_wake(env, state, step, wake).await,
            Wake::AutomaticRepair(wake) => self.automatic_repair_wake(env, state, wake).await,
            Wake::CheckEvent(wake) => self.check_event_wake(state, wake).await,
            Wake::CheckCollected(wake) => self.check_collected_wake(env, state, step, wake).await,
            Wake::Restart(wake) => self.observation_recovery_wake(env, state, step, wake).await,
            Wake::Shutdown(wake) => {
                self.shutdown_wake(env, state, step, foreground_status, wake)
                    .await
            }
            Wake::ShutdownRetry => self.shutdown_retry_wake(env, state).await,
            Wake::Recheck => WakeEnd::Finished,
        }
    }

    /// Wait for one wake and retain it through the next intake pass.
    pub(super) async fn wait_for_wake(
        &mut self,
        env: &RunnerContext,
        state: &mut RunnerState,
        step: u64,
        closed: bool,
        broker_deferred: bool,
    ) {
        let RunnerContext {
            broker,
            session_id,
            services,
            ..
        } = env;
        let admission = self.admission(services, state, closed);
        let foreground_status = self.collection_status(state);
        let input_status = self.turn_status(state);
        let RunnerState {
            pending,
            foreground,
            command,
            publication_delivery,
            publication_recovery_at,
            history_failures,
            deferred_publications,
            steering_ready,
            shutdown,
            pending_wake,
            question_changes,
            check_events,
            check_runs,
            tool_check_updates,
            automatic_checks,
            automatic_publication,
            automatic_repair,
            tasks:
                RunningTasks {
                    failed_turns: failed_foregrounds,
                    stops: running_stops,
                    rollbacks: rollback_cleanup,
                    internal_completions,
                    input_stops: input_cleanup,
                    ..
                },
            ..
        } = state;
        let task_delivery = admission.task_delivery;
        let steering_active = !self.inputs.steering.is_empty();
        let handoff = foreground.as_mut().and_then(ActiveTurn::pending_handoff);
        let question_gate_open = admission.open_question_tools;
        let question_tool_ready = self.question_tools.iter().any(|request| {
            !question_gate_open || !request.waits_for_capacity(&self.question_waits)
        });
        let foreground_pending = foreground.is_some();
        {
            let group_ready = check_runs.group_ready.clone();
            let wake = tokio::select! {
                // A diagnostic must never complete the wait or restart the other branches.
                wake = async {
                    let threshold = std::time::Duration::from_secs(30);
                    tokio::time::sleep(threshold).await;
                    tracing::warn!(
                        event_name = "exchange.driver.wait.slow",
                        session_id = %session_id,
                        update_step = step,
                        duration_ms = threshold.as_millis() as u64,
                    );
                    std::future::pending::<Wake>().await
                }, if foreground_pending && tracing::enabled!(tracing::Level::WARN) => wake,
                _ = std::future::ready(()), if question_tool_ready => Wake::Recheck,
                _ = self.question_waits.next() => Wake::Recheck,
                _ = async {
                    match *publication_recovery_at {
                        Some(deadline) => tokio::time::sleep_until(deadline).await,
                        None => std::future::pending().await,
                    }
                } => Wake::Recheck,
                changed = history_failures.changed(), if !self.inbox.commands.storage_unavailable() => {
                    // A closed writer reports nothing further; stop polling its channel.
                    if changed.is_err() {
                        std::future::pending::<()>().await;
                    }
                    Wake::Recheck
                },
                _ = async {
                    match deferred_publications.retry_at {
                        Some(deadline) => tokio::time::sleep_until(deadline).await,
                        None => std::future::pending().await,
                    }
                } => Wake::Recheck,
                _ = async { drop(broker.lock().await); }, if broker_deferred => Wake::Recheck,
                _ = self.question_inputs.next(question_changes), if !closed && !self.inbox.commands.storage_unavailable() => Wake::Recheck,
                _ = async {
                    tokio::select! {
                        _ = publication_delivery.next() => {},
                        _ = services.publications.changed() => {},
                        _ = services.publications.reconciliation_expiry() => {},
                        _ = async {
                            match services.publications.document_deadline() {
                                Some(deadline) => tokio::time::sleep_until(deadline).await,
                                None => std::future::pending().await,
                            }
                        } => {},
                    }
                } => Wake::Recheck,
                observed = async { match steering_ready.take() { Some(observed) => observed, None => next_steering(&mut self.inputs.steering, input_status.clone()).await } } => {
                    Wake::InputDelivery(InputDeliveryTarget::Steering(observed.0), observed.1)
                },
                event = self.restart.next(), if self.restart.active() => Wake::Restart(event),
                event = async { match self.inputs.prompt.as_mut() {
                    Some(run) => run.next(input_status.clone()).await,
                    None => std::future::pending().await,
                }} => Wake::InputDelivery(InputDeliveryTarget::Foreground, event),
                collected = input_cleanup.join_next(), if !input_cleanup.is_empty() => Wake::InputCollected(collected),
                receipt = self.inputs.pending.next() => Wake::InputReceipt(receipt),
                event = check_events.recv(), if !closed => Wake::CheckEvent(event),
                _ = group_ready.notified() => Wake::Recheck,
                completed = check_runs.next(), if check_runs.has_workers() => Wake::CheckCollected(completed),
                update = tool_check_updates.recv() => Wake::ToolCheckUpdate(update),
                event = async {
                    match automatic_checks.as_mut() {
                        Some(checks) if checks.has_worker() => checks.next().await,
                        Some(_) | None => std::future::pending().await,
                    }
                } => Wake::AutomaticCheck(event),
                update = async {
                    match automatic_publication.as_mut().map(AutomaticPublication::stream) {
                        Some(updates) => updates.recv().await,
                        None => std::future::pending().await,
                    }
                } => Wake::AutomaticUpdate(update),
                repaired = async {
                    match automatic_repair.as_mut() {
                        Some(response) => response.await.unwrap_or_else(|_| Err(crate::error::HarnessError::Rejected("automatic repair observation was lost".to_owned()))),
                        None => std::future::pending().await,
                    }
                } => Wake::AutomaticRepair(repaired),
                event = self.inbox.receiver.recv(), if !closed && pending.len() < OWNER_QUEUE_CAPACITY => Wake::Event(Box::new(event)),
                signal = async {
                    match foreground.as_mut() {
                        Some(runtime) => runtime.next().await,
                        None => std::future::pending().await,
                    }
                } => Wake::Foreground(signal),
                observed = async {
                    match handoff {
                        Some(mut pending) => {
                            let outcome = pending.observer.wait().await;
                            (pending.work_id, outcome)
                        }
                        None => std::future::pending().await,
                    }
                } => Wake::Dispatched(observed),
                _ = self.inbox.shutdown_retry.notified(), if closed => Wake::ShutdownRetry,
                event = async {
                    match shutdown.as_mut() {
                        Some(shutdown) => shutdown.next(foreground_status.clone()).await,
                        None => std::future::pending().await,
                    }
                } => Wake::Shutdown(event),
                prepared = async {
                    match command.as_mut() {
                        Some(command) => command.next(&input_status, &foreground_status, task_delivery, steering_active).await,
                        None => std::future::pending().await,
                    }
                } => Wake::Command(prepared),
                collected = failed_foregrounds.join_next(), if !failed_foregrounds.is_empty() => Wake::FailedForeground(collected),
                collected = running_stops.join_next(), if !running_stops.is_empty() => Wake::StopFinished(collected),
                collected = rollback_cleanup.join_next(), if !rollback_cleanup.is_empty() => Wake::RollbackCollected(collected),
                completed = internal_completions.join_next(), if !internal_completions.is_empty() => Wake::InternalCompleted(completed),
            };
            *pending_wake = Some(wake);
        }
    }

    /// Take the next wake that is already ready, in the driver's fixed priority order.
    ///
    /// Collection signals and a wake held over from the previous pass come first; the event
    /// budget bounds how many further ready events one step applies before its effect phase.
    pub(super) fn ready_wake_poll(
        &mut self,
        env: &RunnerContext,
        state: &mut RunnerState,
        closed: bool,
        event_budget: usize,
    ) -> (Option<Wake>, TurnStatus) {
        let task_delivery = self.admission(&env.services, state, closed).task_delivery;
        let steering_active = !self.inputs.steering.is_empty();
        let event_status = self.collection_status(state);
        let input_status = self.turn_status(state);
        let RunnerState {
            foreground,
            command,
            steering_ready,
            shutdown,
            pending_wake,
            check_events,
            check_runs,
            automatic_checks,
            automatic_publication,
            tasks:
                RunningTasks {
                    failed_turns: failed_foregrounds,
                    stops: running_stops,
                    rollbacks: rollback_cleanup,
                    internal_completions,
                    input_stops: input_cleanup,
                    ..
                },
            ..
        } = state;
        // Apply a bounded ready-event prefix before admitting this update's command effects.
        if let Some(runtime) = foreground.as_mut() {
            if let Some(command) = command.as_mut() {
                collection_signals_move(Some(&mut *runtime), || command.take_collection_signal());
            }
            if let Some(shutdown) = shutdown.as_mut() {
                collection_signals_move(Some(&mut *runtime), || shutdown.take_collection_signal());
            }
        }
        // Apply the owner's collection barrier before a previously buffered job result.
        // Native cleanup can already have cancelled that job after the command committed.
        let steering_collection_ready = matches!(
            (pending_wake.as_ref(), command.as_ref()),
            (
                Some(Wake::Command(CommandEvent::NativeCommand(event))),
                Some(ActiveCommand::NativeCommand(run))
            ) if run.starts_steering_collection(event)
        );
        let mut ready_wake = foreground
            .as_mut()
            .and_then(|runtime| runtime.collection_signals.pop_front())
            .map(|signal| Wake::Foreground(ForegroundInput::Signal(Box::new(signal), false)))
            .or_else(|| {
                // Give a ready consumption echo the same priority as in the normal ready-event
                // path, even when the waiting poll had already selected Ctrl-I.
                if steering_collection_ready && event_budget > 0 {
                    foreground
                        .as_mut()
                        .and_then(|runtime| runtime.next().now_or_never())
                        .map(Wake::Foreground)
                } else {
                    None
                }
            })
            .or_else(|| pending_wake.take());
        if ready_wake.is_none() && event_budget > 0 {
            ready_wake = foreground
                .as_mut()
                .and_then(|runtime| runtime.next().now_or_never())
                .map(Wake::Foreground);
            if ready_wake.is_none() {
                ready_wake = command
                    .as_mut()
                    .and_then(|command| {
                        command
                            .next(&input_status, &event_status, task_delivery, steering_active)
                            .now_or_never()
                    })
                    .map(Wake::Command);
            }
            if ready_wake.is_none() {
                ready_wake = steering_ready.take().map(|(id, event)| {
                    Wake::InputDelivery(InputDeliveryTarget::Steering(id), event)
                });
            }
            if ready_wake.is_none() {
                ready_wake = self
                    .inputs
                    .prompt
                    .as_mut()
                    .and_then(|run| run.next(input_status.clone()).now_or_never())
                    .map(|event| Wake::InputDelivery(InputDeliveryTarget::Foreground, event));
            }
            if ready_wake.is_none() {
                ready_wake = self
                    .inputs
                    .pending
                    .next()
                    .now_or_never()
                    .map(Wake::InputReceipt);
            }
            if ready_wake.is_none() && check_runs.has_workers() {
                ready_wake = check_runs.next().now_or_never().map(Wake::CheckCollected);
            }
            if ready_wake.is_none() {
                ready_wake = automatic_checks
                    .as_mut()
                    .filter(|checks| checks.has_worker())
                    .and_then(|checks| checks.next().now_or_never())
                    .map(Wake::AutomaticCheck);
            }
            if ready_wake.is_none() {
                ready_wake = shutdown
                    .as_mut()
                    .and_then(|shutdown| shutdown.next(event_status.clone()).now_or_never())
                    .map(Wake::Shutdown);
            }
            if ready_wake.is_none()
                && let Some(updates) = automatic_publication
                    .as_mut()
                    .map(AutomaticPublication::stream)
            {
                ready_wake = match updates.try_recv() {
                    Ok(update) => Some(Wake::AutomaticUpdate(Ok(Some(update)))),
                    Err(error) if error.kind() == std::io::ErrorKind::WouldBlock => None,
                    Err(error) if error.kind() == std::io::ErrorKind::UnexpectedEof => {
                        Some(Wake::AutomaticUpdate(Ok(None)))
                    }
                    Err(error) => Some(Wake::AutomaticUpdate(Err(error))),
                };
            }
            if ready_wake.is_none() && !failed_foregrounds.is_empty() {
                ready_wake = failed_foregrounds
                    .join_next()
                    .now_or_never()
                    .map(Wake::FailedForeground);
            }
            if ready_wake.is_none() && !running_stops.is_empty() {
                ready_wake = running_stops
                    .join_next()
                    .now_or_never()
                    .map(Wake::StopFinished);
            }
            if ready_wake.is_none() && !rollback_cleanup.is_empty() {
                ready_wake = rollback_cleanup
                    .join_next()
                    .now_or_never()
                    .map(Wake::RollbackCollected);
            }
            if ready_wake.is_none() && !input_cleanup.is_empty() {
                ready_wake = input_cleanup
                    .join_next()
                    .now_or_never()
                    .map(Wake::InputCollected);
            }
            if ready_wake.is_none() && !internal_completions.is_empty() {
                ready_wake = internal_completions
                    .join_next()
                    .now_or_never()
                    .map(Wake::InternalCompleted);
            }
            if ready_wake.is_none() {
                ready_wake = check_events
                    .try_recv()
                    .ok()
                    .map(|event| Wake::CheckEvent(Some(event)));
            }
        }
        (ready_wake, event_status)
    }
}
