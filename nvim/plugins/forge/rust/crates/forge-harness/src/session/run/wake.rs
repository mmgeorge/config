//! Wait for session work and route each event to its handler.

use super::*;
use super::{editor_updates::send_updates, messages::next_steering};

impl SessionLoop {
    /// Apply one wake through the handler that owns its state changes.
    pub(super) async fn handle_wake(
        &mut self,
        env: &SessionContext,
        step: u64,
        wake: Wake,
    ) -> WakeEnd {
        // The command must see a confirmation that arrived while it was waiting.
        if matches!(&wake, Wake::Command(_)) {
            self.report_confirmed_send();
        }
        match wake {
            Wake::Command(wake) => {
                let status = if matches!(&wake, CommandEvent::Turn(_)) {
                    self.turn_status()
                } else {
                    self.collection_status()
                };
                return self.command_wake(env, step, &status, wake).await;
            }
            Wake::PromptSendResult(wake) => self.record_send(wake),
            Wake::Exchange(wake) => self.handle_exchange_event(env, step, wake).await,
            Wake::Cleanup(finished) => match finished {
                FinishedCleanup::Turn(ended) => self.finish_ended_turn(env, step, ended).await,
                FinishedCleanup::Command(stopped) => {
                    self.finish_stopped_command(env, step, stopped).await
                }
                FinishedCleanup::Input(stopped) => {
                    self.finish_stopped_input(env, step, stopped).await
                }
            },
            Wake::Event(wake) => match *wake {
                Some(event) => self.handle_event(event, env, step).await,
                None => self.queue.drained = true,
            },
            Wake::InputSend(target, event) => {
                let turn = self.turn_status();
                self.handle_input_result(env, step, &turn, (target, event))
                    .await
            }
            Wake::ProviderEvents(ready) => self.apply_provider_events(env, ready).await,
            Wake::Submission(wake) => return self.submission_update(env, step, wake).await,
            Wake::SessionUpdate(update) => {
                send_updates(&mut self.queue.commands, [*update], &env.services, step).await;
            }
            Wake::CheckEvent(wake) => {
                if let Some(request) = wake {
                    self.checks.queue(request);
                }
            }
            Wake::CheckCollected(wake) => self.finish_check(env, step, wake),
            Wake::Restart(wake) => self.listener_recovered(env, step, wake).await,
            Wake::Shutdown(wake) => {
                let status = self.collection_status();
                self.shutdown_wake(env, &status, wake).await
            }
            Wake::ShutdownRetry => self.shutdown_retry_wake(env).await,
            Wake::Recheck => {}
            Wake::InputChanged => self.inputs.changed = true,
        }
        WakeEnd::Finished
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
        let event_status = self.collection_status();
        let input_status = self.turn_status();
        let provider_events = self.provider.unread_events(services);
        let ready_now = (!waiting_for_state && !self.checks.pending.is_empty())
            || self.input_ready(services)
            || self.questions.tool_ready(allowed.open_question_tools);
        let timeout_waiting_for_slot =
            !waiting_for_state && self.approval_timeout_ready(services).unwrap_or(false);
        let Self {
            running_input,
            command,
            history_failures,
            shutdown,
            pending_wake,
            session_updates,
            cleanup,
            checks:
                CheckWork {
                    requests: check_requests,
                    runs: check_runs,
                    ..
                },
            ..
        } = self;
        let task_send = allowed.task_send;
        let steering_active = !self.inputs.steering.is_empty();
        let input_id = running_input.as_ref().map(|input| input.id);
        let mut send = running_input
            .as_mut()
            .and_then(RunningInput::unreported_send)
            .map(|send| send.confirmation.clone());
        let call_pending = running_input.is_some();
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
                }, if call_pending && tracing::enabled!(tracing::Level::WARN) => wake,
                _ = std::future::ready(()), if ready_now => Wake::Recheck,
                () = services.view.input.changed.notified() => Wake::InputChanged,
                () = services.view.session_cache.changed.notified() => Wake::InputChanged,
                Ok(_) = services.provider_slot.acquire(), if self.inputs.waits_for_turn => Wake::InputChanged,
                // A fork can release the provider without sending any session event.
                Ok(_) = services.provider_slot.acquire(), if timeout_waiting_for_slot => Wake::Recheck,
                () = services.view.approvals.timeout_feedback_added.notified() => Wake::Recheck,
                result = async {
                    match &provider_events {
                        Some(events) => events.unclaimed_notified().await,
                        None => std::future::pending().await,
                    }
                }, if !self.queue.drained => Wake::ProviderEvents(result.map_err(Into::into)),
                _ = self.questions.waits.next() => Wake::Recheck,
                changed = history_failures.changed(), if !self.queue.commands.storage_unavailable() => {
                    // A closed writer reports nothing further; stop polling its channel.
                    if changed.is_err() {
                        std::future::pending::<()>().await;
                    }
                    Wake::Recheck
                },
                _ = async { drop(live.lock().await); }, if waiting_for_state => Wake::Recheck,
                _ = self.questions.inputs.next(&mut self.questions.changes), if !self.queue.drained && !self.queue.commands.storage_unavailable() => Wake::Recheck,
                _ = async {
                    tokio::select! {
                        _ = services.editor.next_send() => {},
                        _ = services.editor.changed() => {},
                        _ = services.editor.reconnect_lease_expiry() => {},
                        _ = async {
                            match services.editor.document_deadline() {
                                Some(deadline) => tokio::time::sleep_until(deadline).await,
                                None => std::future::pending().await,
                            }
                        } => {},
                    }
                } => Wake::Recheck,
                update = async { match self.inputs.steering_ready.take() { Some(update) => update, None => next_steering(&mut self.inputs.steering, input_status.clone()).await } } => {
                    Wake::InputSend(InputSendTarget::Steering(update.0), update.1)
                },
                event = self.provider.restart.next(), if self.provider.restart.active() => Wake::Restart(event),
                event = async { match self.inputs.prompt.as_mut() {
                    Some(run) => run.next(input_status.clone()).await,
                    None => std::future::pending().await,
                }} => Wake::InputSend(InputSendTarget::Prompt, event),
                update = self.inputs.submissions.next() => Wake::Submission(update),
                event = check_requests.recv(), if !self.queue.drained => Wake::CheckEvent(event),
                _ = group_ready.notified() => Wake::Recheck,
                completed = check_runs.next(), if check_runs.has_workers() => Wake::CheckCollected(completed),
                Some(update) = session_updates.recv() => Wake::SessionUpdate(update),
                event = self.queue.receiver.recv(), if !self.queue.drained => Wake::Event(Box::new(event)),
                signal = async {
                    match running_input.as_mut() {
                        Some(input) => input.next().await,
                        None => std::future::pending().await,
                    }
                } => Wake::Exchange(signal),
                id = async {
                    match (&mut send, input_id) {
                        (Some(confirmation), Some(id)) => {
                            let _ = confirmation.wait().await;
                            id
                        }
                        _ => std::future::pending().await,
                    }
                } => Wake::PromptSendResult(id),
                _ = self.queue.shutdown_retry.notified(), if self.queue.drained => Wake::ShutdownRetry,
                event = async {
                    match shutdown.as_mut() {
                        Some(shutdown) => shutdown.next(event_status.clone()).await,
                        None => std::future::pending().await,
                    }
                } => Wake::Shutdown(event),
                prepared = async {
                    match command.as_mut() {
                        Some(command) => command.next(&input_status, &event_status, task_send, steering_active).await,
                        None => std::future::pending().await,
                    }
                } => Wake::Command(prepared),
                finished = cleanup.next() => Wake::Cleanup(finished),
            };
            *pending_wake = Some(wake);
        }
    }

    /// Take the next wake that is already ready, in the session's fixed priority order.
    ///
    /// Collection signals and a wake held over from the previous pass come first; the event
    /// budget bounds how many further ready events one step applies before its effect phase.
    pub(super) async fn take_ready_wake(
        &mut self,
        env: &SessionContext,
        event_budget: usize,
    ) -> Option<Wake> {
        let task_send = self.allowed_work(&env.services).task_send;
        let steering_active = !self.inputs.steering.is_empty();
        let event_status = self.collection_status();
        let input_status = self.turn_status();
        let Self {
            running_input,
            command,
            shutdown,
            pending_wake,
            cleanup,
            checks:
                CheckWork {
                    requests: check_requests,
                    runs: check_runs,
                    ..
                },
            ..
        } = self;
        // Apply the owner's collection barrier before a previously buffered job result.
        // Native cleanup can already have cancelled that job after the command committed.
        let steering_collection_ready = matches!(
            (pending_wake.as_ref(), command.as_ref()),
            (
                Some(Wake::Command(CommandEvent::Turn(event))),
                Some(ActiveCommand::Turn(run))
            ) if run.starts_steering_collection(event)
        );
        let ready_wake = running_input
            .as_mut()
            .and_then(|input| input.stop_events.pop_front())
            .map(|event| Wake::Exchange(ExchangeWake::Event(Box::new(event))))
            .or_else(|| {
                // Give a ready consumption echo the same priority as in the normal ready-event
                // path, even when the waiting poll had already selected Ctrl-I.
                if steering_collection_ready && event_budget > 0 {
                    running_input
                        .as_mut()
                        .and_then(|input| input.next().now_or_never())
                        .map(Wake::Exchange)
                } else {
                    None
                }
            })
            .or_else(|| pending_wake.take());
        if ready_wake.is_some() || event_budget == 0 {
            return ready_wake;
        }
        tokio::select! {
            biased;
            Some(event) = async { Some(running_input.as_mut()?.next().await) } => {
                Some(Wake::Exchange(event))
            }
            Some(event) = async {
                let command = command.as_mut()?;
                Some(command.next(&input_status, &event_status, task_send, steering_active).await)
            } => Some(Wake::Command(event)),
            Some((id, event)) = async { self.inputs.steering_ready.take() } => {
                Some(Wake::InputSend(InputSendTarget::Steering(id), event))
            }
            Some(event) = async {
                Some(self.inputs.prompt.as_mut()?.next(input_status.clone()).await)
            } => Some(Wake::InputSend(InputSendTarget::Prompt, event)),
            update = self.inputs.submissions.next() => Some(Wake::Submission(update)),
            result = check_runs.next(), if check_runs.has_workers() => {
                Some(Wake::CheckCollected(result))
            }
            Some(event) = async {
                Some(shutdown.as_mut()?.next(event_status.clone()).await)
            } => Some(Wake::Shutdown(event)),
            finished = cleanup.next() => Some(Wake::Cleanup(finished)),
            Some(request) = check_requests.recv() => Some(Wake::CheckEvent(Some(request))),
            // Nothing else is ready. Return so the step can start new work instead of waiting here.
            () = std::future::ready(()) => None,
        }
    }
}
