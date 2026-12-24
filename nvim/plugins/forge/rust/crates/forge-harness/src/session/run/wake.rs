//! Wait for session work and route each event to its handler.

use super::*;

/// Report whether the session finishes this step or restarts it without the step tail.
pub(super) enum WakeEnd {
    /// Run the step tail: notify input admission and yield.
    Finished,
    /// Start the next step immediately.
    RestartStep,
}

impl SessionLoop {
    /// Apply one wake through the handler that owns its state changes.
    pub(super) async fn handle_wake(
        &mut self,
        env: &SessionContext,
        step: u64,
        wake: Wake,
    ) -> WakeEnd {
        // A timer wake cannot invalidate handoff evidence already available when its command applies.
        if matches!(&wake, Wake::Command(_))
            && let Some(runtime) = self.foreground.as_mut()
        {
            runtime.read_handoff(&env.session_id, step);
            if let TurnSend::Sent(confirmation) = &runtime.handoff {
                if let Some(input) = self.inputs.prompt.as_mut() {
                    input.confirm_input_send(runtime.id);
                }
                if let Some(command) = self.command.as_mut() {
                    command.confirm_input_send(runtime.id, confirmation);
                }
            }
        }
        match wake {
            Wake::Command(wake) => {
                let status = if matches!(&wake, CommandEvent::NativeCommand(_)) {
                    self.turn_status()
                } else {
                    self.collection_status()
                };
                self.command_wake(env, step, &status, wake)
                    .await
            }
            Wake::TurnSendResult(wake) => self.record_send(env, step, wake).await,
            Wake::Foreground(wake) => self.foreground_wake(env, step, wake).await,
            Wake::FailedForeground(wake) => {
                self.failed_foreground_wake(env, step, wake).await
            }
            Wake::PublicationResult(result) => {
                match result {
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
                match *wake {
                    Some(event) => self.handle_event(event, env, step).await,
                    None => self.queue.drained = true,
                }
                WakeEnd::Finished
            }
            Wake::StopFinished(wake) => self.stop_finished_wake(env, step, wake).await,
            Wake::RollbackCollected(wake) => {
                self.rollback_collected_wake(env, step, wake).await
            }
            Wake::InputCollected(wake) => self.input_collected_wake(env, step, wake).await,
            Wake::InputSend(target, event) => {
                let turn = self.turn_status();
                self.handle_input_result(env, step, &turn, (target, event))
                    .await
            }
            Wake::Submission(wake) => self.submission_update(env, step, wake).await,
            Wake::SessionUpdate(update) => {
                match update {
                    Ok(Some(update)) => publish_updates(
                        &mut self.deferred_publications,
                        &mut self.queue.commands,
                        vec![update],
                        &env.services,
                        step,
                    ).await,
                    Ok(None) => {}
                    Err(error) => tracing::warn!(session = %env.session_id, step, %error, "session update lost"),
                }
                WakeEnd::Finished
            }
            Wake::CheckEvent(wake) => self.queue_check(wake),
            Wake::CheckCollected(wake) => self.finish_check(env, step, wake),
            Wake::Restart(wake) => self.observation_recovery_wake(env, step, wake).await,
            Wake::Shutdown(wake) => {
                let status = self.collection_status();
                self.shutdown_wake(env, step, &status, wake).await
            }
            Wake::ShutdownRetry => self.shutdown_retry_wake(env).await,
            Wake::Recheck => WakeEnd::Finished,
        }
    }

    /// Wait for one wake and retain it through the next intake pass.
    pub(super) async fn wait_for_wake(
        &mut self,
        env: &SessionContext,
        step: u64,
        waiting_for_state: bool,
    ) {
        let SessionContext {
            live,
            session_id,
            services,
            ..
        } = env;
        let allowed = self.allowed_work(services);
        let foreground_status = self.collection_status();
        let input_status = self.turn_status();
        let Self {
            foreground,
            command,
            publication_sender,
            publication_recovery_at,
            history_failures,
            deferred_publications,
            steering_ready,
            shutdown,
            pending_wake,
            question_changes,
            check_events,
            check_runs,
            session_updates,
            tasks:
                RunningTasks {
                    failed_turns: failed_foregrounds,
                    stops: running_stops,
                    rollbacks: rollback_cleanup,
                    reply_jobs,
                    input_stops: input_cleanup,
                    ..
                },
            ..
        } = self;
        let task_send = allowed.task_send;
        let steering_active = !self.inputs.steering.is_empty();
        let handoff = foreground.as_mut().and_then(ActiveTurn::pending_handoff);
        let can_start_work = deferred_publications.updates.is_empty();
        let tools_ready = can_start_work && (
            (!waiting_for_state && !self.pending_checks.is_empty())
                || self.question_tools.iter().any(|request| {
                    !allowed.open_question_tools || !request.waits_for_capacity(&self.question_waits)
                })
        );
        let timeout_waiting_for_slot = can_start_work
            && !waiting_for_state
            && self.pending_approval_timeout.is_some()
            && allowed.start_approval_timeout;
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
                _ = std::future::ready(()), if tools_ready => Wake::Recheck,
                // A fork can release the provider without sending any session event.
                Ok(_) = services.provider_slot.acquire(), if timeout_waiting_for_slot => Wake::Recheck,
                _ = self.question_waits.next() => Wake::Recheck,
                _ = async {
                    match *publication_recovery_at {
                        Some(deadline) => tokio::time::sleep_until(deadline).await,
                        None => std::future::pending().await,
                    }
                } => Wake::Recheck,
                changed = history_failures.changed(), if !self.queue.commands.storage_unavailable() => {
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
                _ = async { drop(live.lock().await); }, if waiting_for_state => Wake::Recheck,
                _ = self.question_inputs.next(question_changes), if !self.queue.drained && !self.queue.commands.storage_unavailable() => Wake::Recheck,
                _ = async {
                    tokio::select! {
                        _ = publication_sender.next() => {},
                        _ = services.publications.changed() => {},
                        _ = services.publications.reconnect_lease_expiry() => {},
                        _ = async {
                            match services.publications.document_deadline() {
                                Some(deadline) => tokio::time::sleep_until(deadline).await,
                                None => std::future::pending().await,
                            }
                        } => {},
                    }
                } => Wake::Recheck,
                update = async { match steering_ready.take() { Some(update) => update, None => next_steering(&mut self.inputs.steering, input_status.clone()).await } } => {
                    Wake::InputSend(InputSendTarget::Steering(update.0), update.1)
                },
                event = self.restart.next(), if self.restart.active() => Wake::Restart(event),
                event = async { match self.inputs.prompt.as_mut() {
                    Some(run) => run.next(input_status.clone()).await,
                    None => std::future::pending().await,
                }} => Wake::InputSend(InputSendTarget::Prompt, event),
                collected = input_cleanup.join_next(), if !input_cleanup.is_empty() => Wake::InputCollected(collected),
                update = self.inputs.submissions.next() => Wake::Submission(update),
                event = check_events.recv(), if !self.queue.drained => Wake::CheckEvent(event),
                _ = group_ready.notified() => Wake::Recheck,
                completed = check_runs.next(), if check_runs.has_workers() => Wake::CheckCollected(completed),
                update = session_updates.recv() => Wake::SessionUpdate(update),
                event = self.queue.receiver.recv(), if !self.queue.drained => Wake::Event(Box::new(event)),
                signal = async {
                    match foreground.as_mut() {
                        Some(runtime) => runtime.next().await,
                        None => std::future::pending().await,
                    }
                } => Wake::Foreground(signal),
                send_result = async {
                    match handoff {
                        Some(mut pending) => {
                            let outcome = pending.observer.wait().await;
                            (pending.work_id, outcome)
                        }
                        None => std::future::pending().await,
                    }
                } => Wake::TurnSendResult(send_result),
                _ = self.queue.shutdown_retry.notified(), if self.queue.drained => Wake::ShutdownRetry,
                event = async {
                    match shutdown.as_mut() {
                        Some(shutdown) => shutdown.next(foreground_status.clone()).await,
                        None => std::future::pending().await,
                    }
                } => Wake::Shutdown(event),
                prepared = async {
                    match command.as_mut() {
                        Some(command) => command.next(&input_status, &foreground_status, task_send, steering_active).await,
                        None => std::future::pending().await,
                    }
                } => Wake::Command(prepared),
                collected = failed_foregrounds.join_next(), if !failed_foregrounds.is_empty() => Wake::FailedForeground(collected),
                collected = running_stops.join_next(), if !running_stops.is_empty() => Wake::StopFinished(collected),
                collected = rollback_cleanup.join_next(), if !rollback_cleanup.is_empty() => Wake::RollbackCollected(collected),
                completed = reply_jobs.join_next(), if !reply_jobs.is_empty() => Wake::PublicationResult(completed),
            };
            *pending_wake = Some(wake);
        }
    }

    /// Take the next wake that is already ready, in the session's fixed priority order.
    ///
    /// Collection signals and a wake held over from the previous pass come first; the event
    /// budget bounds how many further ready events one step applies before its effect phase.
    pub(super) fn poll_ready_event(
        &mut self,
        env: &SessionContext,
        event_budget: usize,
    ) -> Option<Wake> {
        let task_send = self.allowed_work(&env.services).task_send;
        let steering_active = !self.inputs.steering.is_empty();
        let event_status = self.collection_status();
        let input_status = self.turn_status();
        self.collect_signals();
        let Self {
            foreground,
            command,
            steering_ready,
            shutdown,
            pending_wake,
            check_events,
            check_runs,
            tasks:
                RunningTasks {
                    failed_turns: failed_foregrounds,
                    stops: running_stops,
                    rollbacks: rollback_cleanup,
                    reply_jobs,
                    input_stops: input_cleanup,
                    ..
                },
            ..
        } = self;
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
                            .next(&input_status, &event_status, task_send, steering_active)
                            .now_or_never()
                    })
                    .map(Wake::Command);
            }
            if ready_wake.is_none() {
                ready_wake = steering_ready.take().map(|(id, event)| {
                    Wake::InputSend(InputSendTarget::Steering(id), event)
                });
            }
            if ready_wake.is_none() {
                ready_wake = self
                    .inputs
                    .prompt
                    .as_mut()
                    .and_then(|run| run.next(input_status.clone()).now_or_never())
                    .map(|event| Wake::InputSend(InputSendTarget::Prompt, event));
            }
            if ready_wake.is_none() {
                ready_wake = self
                    .inputs
                    .submissions
                    .next()
                    .now_or_never()
                    .map(Wake::Submission);
            }
            if ready_wake.is_none() && check_runs.has_workers() {
                ready_wake = check_runs.next().now_or_never().map(Wake::CheckCollected);
            }
            if ready_wake.is_none() {
                ready_wake = shutdown
                    .as_mut()
                    .and_then(|shutdown| shutdown.next(event_status.clone()).now_or_never())
                    .map(Wake::Shutdown);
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
            if ready_wake.is_none() && !reply_jobs.is_empty() {
                ready_wake = reply_jobs
                    .join_next()
                    .now_or_never()
                    .map(Wake::PublicationResult);
            }
            if ready_wake.is_none() {
                ready_wake = check_events
                    .try_recv()
                    .ok()
                    .map(|event| Wake::CheckEvent(Some(event)));
            }
        }
        ready_wake
    }
}
