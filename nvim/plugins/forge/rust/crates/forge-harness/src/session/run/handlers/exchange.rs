//! Apply turn wakes for the session loop.

use super::super::editor_updates::{send_input_result, send_updates};
use super::super::*;
use crate::session::checkpoint_settlement::FinalCheckpointJob;
use crate::session::turn_interrupt::TurnInterrupt;

impl SessionLoop {
    /// Report whether the provider received the prompt.
    pub(in crate::session::run) fn record_send(&mut self, id: uuid::Uuid) {
        let Some(input) = self.running_input.as_mut().filter(|input| input.id == id) else {
            return;
        };
        input.mark_send_reported();
        match input.send_result() {
            Some(Ok(_)) => self.report_confirmed_send(),
            Some(Err(_)) => {
                if let Some(command) = self.command.as_mut() {
                    command.input_send_unconfirmed(id);
                }
            }
            None => {}
        }
    }

    /// Tell the waiting input and command once the provider has the prompt.
    pub(in crate::session::run) fn report_confirmed_send(&mut self) {
        let Some(input) = &self.running_input else {
            return;
        };
        let Some(Ok(confirmation)) = input.send_result() else {
            return;
        };
        if let Some(prompt) = self.inputs.prompt.as_mut() {
            prompt.confirm_input_send(input.id);
        }
        if let Some(command) = self.command.as_mut() {
            command.confirm_input_send(input.id, &confirmation);
        }
    }

    /// Apply a provider event or send the next editor update.
    pub(in crate::session::run) async fn handle_exchange_event(
        &mut self,
        env: &SessionContext,
        step: u64,
        wake: ExchangeWake,
    ) {
        let SessionContext {
            live,
            session_id,
            services,
            ..
        } = env;
        match wake {
            ExchangeWake::Update(update) => {
                // Committed output stays publishable even when its input already left the
                // driver, for example to failure collection after storage failed.
                send_updates(&mut self.queue.commands, [*update], &env.services, step).await;
            }
            ExchangeWake::Event(event) => {
                self.report_confirmed_send();
                let Some(input) = self.running_input.as_mut() else {
                    // The input that yielded this event already left the driver, so no
                    // reducer can apply it. A live host request still needs its answer.
                    if let ExchangeEvent::ToolCallback(request) = *event {
                        request
                            .reject(crate::session::provider::ProviderError::MutationUnconfirmed);
                    }
                    return;
                };
                let progress = match self.inputs.submissions.record_acceptance(services) {
                    Ok(()) => {
                        input
                            .update(env, *event, self.queue.commands.storage_unavailable())
                            .await
                    }
                    Err(error) => {
                        services.provider_slot.close();
                        self.queue.commands.retention_failed(session_id, step);
                        match *event {
                            ExchangeEvent::ToolCallback(request) => {
                                request.reject(
                                    crate::session::provider::ProviderError::MutationUnconfirmed,
                                );
                            }
                            event => input.keep_unapplied(event),
                        }
                        Err(error.into())
                    }
                };
                let (error, end) = match progress {
                    Ok(ExchangeProgress::Waiting) => return,
                    Ok(ExchangeProgress::Finished(result)) => {
                        let input = self
                            .running_input
                            .take()
                            .expect("active input produced settlement");
                        // A turn that settles before its handoff began never reached the
                        // provider; its failure is the cause the waiting command reports.
                        let unsent = !input.prompt_started();
                        let RunningInput {
                            id,
                            reply,
                            provider_permit,
                            ..
                        } = input;
                        let catalog = live.lock().await.provider_session_settings();
                        let outcome = match catalog {
                            Ok(catalog) => {
                                services.provider.publish(catalog).await;
                                Ok(*result)
                            }
                            Err(error) => {
                                services.provider_slot.close();
                                Err(error)
                            }
                        };
                        drop(provider_permit);
                        if let Some(command) = self.command.as_mut() {
                            let refusal = match &outcome {
                                _ if !unsent => None,
                                Err(error) => Some(format!("{error:#}")),
                                Ok(result) => result
                                    .response
                                    .as_ref()
                                    .err()
                                    .map(|error| error.message.clone()),
                            };
                            match refusal {
                                Some(cause) => command.input_send_refused(id, cause),
                                None => command.input_send_unconfirmed(id),
                            }
                        }
                        send_input_result(reply, outcome, services, step);
                        // Readiness answers Waiting while provider work is active, so input
                        // requeued during this turn needs a wake once the turn releases execution.
                        services.view.input.changed.notify_one();
                        return;
                    }
                    Ok(ExchangeProgress::Failed(error, action)) => {
                        (error, InputEnd::Closed(action))
                    }
                    Err(error) => {
                        let live = live.lock().await;
                        let target = input
                            .request
                            .as_ref()
                            .and_then(|request| request.interrupt_target());
                        let interrupt = TurnInterrupt::select(target, None, &live, services);
                        (error, InputEnd::Unhandled(interrupt))
                    }
                };
                let input = self
                    .running_input
                    .take()
                    .expect("active input produced this failure");
                if let Some(command) = self.command.as_mut() {
                    if !input.prompt_started() {
                        command.input_send_refused(input.id, format!("{error:#}"));
                    } else {
                        command.input_send_unconfirmed(input.id);
                    }
                }
                // Keep reading inputs while the worker closes approvals and joins pending jobs.
                self.provider.begin_stop(services);
                let approvals = services.view.approvals.clone();
                self.cleanup.turns.spawn(finish_ended_input(
                    Some(input),
                    error,
                    end,
                    approvals,
                    session_id.clone(),
                ));
            }
        }
    }

    /// Apply the collected result of a failed turn.
    pub(in crate::session::run) async fn finish_ended_turn(
        &mut self,
        env: &SessionContext,
        step: u64,
        ended: Result<EndedInput, tokio::task::JoinError>,
    ) {
        let SessionContext {
            session_id,
            services,
            ..
        } = env;
        match ended {
            Ok(mut ended) => {
                send_updates(
                    &mut self.queue.commands,
                    std::mem::take(&mut ended.updates),
                    services,
                    step,
                )
                .await;
                if let Some(catalog) = ended.catalog.take() {
                    services.provider.publish(*catalog).await;
                }
                let mut finalization = Vec::new();
                if ended.stopped {
                    match advance_stopped_close(env, &mut ended).await {
                        Ok(Some(job)) => {
                            // The loop keeps answering commands while the workspace is captured.
                            self.cleanup.turns.spawn(async move {
                                ended.closing_capture = Some(job.run().await);
                                ended
                            });
                            return;
                        }
                        Ok(None) => {}
                        Err(error) => {
                            finalization.push(error.context("finish stopped exchange"));
                            ended.action = FailureAction::Block(BlockReason::Storage);
                        }
                    }
                }
                let EndedInput {
                    action,
                    input,
                    original,
                    cleanup,
                    catalog: _,
                    updates: _,
                    stopped,
                    closing_capture: _,
                    retired,
                    stop_failure,
                } = ended;
                if stopped && retired {
                    let event = match &cleanup {
                        Ok(()) => crate::session::updates::SessionUpdate::Terminals {
                            inventory: forge_provider_api::terminal::TerminalInventory::complete(
                                Vec::new(),
                            ),
                        }
                        .editor_update(&session_id)
                        .expect("terminal event is serializable"),
                        Err(error) => forge_protocol::message::SessionEvent::new(
                            session_id.clone(),
                            forge_protocol::contract::SessionEventName::ProviderEvent,
                            crate::session::event::ProviderDiagnostic {
                                code: Some("stop_cleanup_failed"),
                                text: &format!(
                                    "Forge could not confirm cleanup of stopped work. {error}"
                                ),
                                data: None,
                            },
                        )
                        .expect("provider diagnostic is serializable")
                        .into(),
                    };
                    if let Err(error) = services.editor.send(event) {
                        tracing::warn!(session_id, step, %error, "publish stopped cleanup result");
                    }
                }
                let action = action.settled(cleanup.as_ref().err(), &finalization);
                if stopped && matches!(action, FailureAction::Block(_)) {
                    let failures = cleanup
                        .as_ref()
                        .err()
                        .map(|error| format!("{error:#}"))
                        .into_iter()
                        .chain(finalization.iter().map(|error| format!("{error:#}")))
                        .collect::<Vec<_>>();
                    if !failures.is_empty() {
                        services.editor.stop_interrupt(
                            services.view.session_id(),
                            "stop_host_cleanup_failed",
                            &format!(
                                "Forge could not finish host cleanup after Stop. {}",
                                failures.join(". ")
                            ),
                            Some(crate::session::event::Severity::Error),
                        );
                    }
                }
                let mut error = match cleanup {
                    Ok(()) => original,
                    Err(error) => original.with_secondary(error),
                };
                for failure in finalization {
                    // Stop may have already acknowledged the caller before collection.
                    tracing::error!(session_id, step, error = %format_args!("{failure:#}"), "stopped work finalization failed");
                    error = error.with_secondary(failure);
                }
                if action == FailureAction::ReplaceSession {
                    tracing::warn!(session_id, step, error = %format_args!("{error:#}"), "request failure requires session replacement");
                }
                let failed = if let Some(mut input) = input {
                    send_input_result(input.reply.take(), Err(error), services, step);
                    FailedWork::Turn(Box::new(input))
                } else {
                    FailedWork::Unknown
                };
                if let Some((code, reason)) = stop_failure.filter(|_| stopped) {
                    tracing::warn!(
                        session_id,
                        step,
                        cause = code,
                        "reject prompts waiting on failed interruption"
                    );
                    if let Some(queued) = self.queued_input.take() {
                        send_input_result(
                            queued.reply,
                            Err(crate::error::HarnessError::Rejected(reason.to_string())),
                            services,
                            step,
                        );
                    }
                }
                if stopped && !retired && action == FailureAction::Keep {
                    services.cancellation.arm();
                }
                self.recover_after_failure(env, step, failed, action);
            }
            // Losing the cleanup result also loses proof that tool changes were saved.
            Err(error) => {
                tracing::error!(session_id, step, %error, "request collection worker failed");
                self.recover_after_failure(
                    env,
                    step,
                    FailedWork::Unknown,
                    FailureAction::Block(BlockReason::Host),
                );
            }
        }
    }
}

/// Apply a stopped exchange's late events and return its closing capture, or save that capture.
async fn advance_stopped_close(
    env: &SessionContext,
    ended: &mut EndedInput,
) -> Result<Option<FinalCheckpointJob>> {
    let mut live = env.live.lock().await;
    let (events, job) = match ended.closing_capture.take() {
        Some(capture) => (live.finish_stopped_close(capture)?, Ok(None)),
        None => {
            let request = ended
                .input
                .as_mut()
                .and_then(|input| input.request.as_mut());
            let events = live.drain_stopped_events(request)?;
            (events, live.prepare_stopped_checkpoint())
        }
    };
    drop(live);
    if let Err(error) = env.services.editor.send_batch(events) {
        tracing::warn!(session = %env.session_id, %error, "could not send stopped exchange updates");
    }
    job
}
