//! Apply turn wakes for the session loop.

use super::super::editor_updates::{send_input_result, send_updates};
use super::super::*;

impl SessionLoop {
    /// Apply the provider's confirmation or uncertainty about sending the turn.
    #[allow(clippy::too_many_arguments)]
    pub(in crate::session::run) async fn record_send(
        &mut self,
        env: &SessionContext,
        step: u64,
        wake: (
            uuid::Uuid,
            Result<
                Arc<forge_provider_api::submission::SendConfirmation>,
                forge_provider_api::submission::SendUnconfirmedError,
            >,
        ),
    ) {
        let SessionContext { session_id, .. } = env;
        let Self {
            scheduled_input,
            command,
            ..
        } = self;
        let (id, outcome) = wake;
        if let Some(runtime) = scheduled_input.as_mut()
            && runtime.id == id
        {
            runtime.record_handoff(outcome, session_id, step);
            if matches!(runtime.handoff, PromptSend::Sent(_))
                && let Some(input) = self.inputs.prompt.as_mut()
            {
                input.confirm_input_send(runtime.id);
            }
            if let Some(command) = command.as_mut() {
                match &runtime.handoff {
                    PromptSend::Sent(confirmation) => {
                        command.confirm_input_send(runtime.id, confirmation)
                    }
                    PromptSend::Lost => command.input_send_unconfirmed(runtime.id),
                    PromptSend::NotStarted | PromptSend::InFlight { .. } => {}
                }
            }
        }
    }

    /// Apply a provider event or send the next editor update.
    #[allow(clippy::too_many_arguments)]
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
                // Committed output stays publishable even when its runtime already left the
                // driver, for example to failure collection after storage failed.
                send_updates(
                    &mut self.queue.commands,
                    [*update],
                    &env.services,
                    step,
                )
                .await;
            }
            ExchangeWake::Event(event) => {
                let Some(runtime) = self.scheduled_input.as_mut() else {
                    // The runtime that yielded this event already left the driver, so no
                    // reducer can apply it. A live host request still needs its answer.
                    if let ExchangeEvent::ToolCallback(request) = *event {
                        request
                            .reject(crate::session::provider::ProviderError::MutationUnconfirmed);
                    }
                    return;
                };
                runtime.read_handoff(session_id, step);
                if matches!(runtime.handoff, PromptSend::Sent(_))
                    && let Some(input) = self.inputs.prompt.as_mut()
                {
                    input.confirm_input_send(runtime.id);
                }
                if let Some(command) = self.command.as_mut()
                    && let PromptSend::Sent(confirmation) = &runtime.handoff
                {
                    command.confirm_input_send(runtime.id, confirmation);
                }
                let progress = match self.inputs.submissions.record_acceptance(services) {
                    Ok(()) => runtime
                        .update(env, *event, self.queue.commands.storage_unavailable())
                        .await,
                    Err(error) => {
                        services.provider_slot.close();
                        self.queue.commands.retention_failed(session_id, step);
                        match *event {
                            ExchangeEvent::ToolCallback(request) => {
                                request.reject(
                                    crate::session::provider::ProviderError::MutationUnconfirmed,
                                );
                            }
                            event => runtime.unapplied.push(event),
                        }
                        Err(error.into())
                    }
                };
                let (error, retirement) = match progress {
                    Ok(ExchangeProgress::Waiting) => return,
                    Ok(ExchangeProgress::Finished(result)) => {
                        let runtime = self.scheduled_input
                            .take()
                            .expect("active runtime produced settlement");
                        // A turn that settles before its handoff began never reached the
                        // provider; its failure is the cause the waiting command reports.
                        let unsent = matches!(runtime.handoff, PromptSend::NotStarted);
                        let ScheduledInput { id, reply, provider_permit, .. } = runtime;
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
                                Err(error) => {
                                    Some(format!("{error:#}"))
                                }
                                Ok(result) => {
                                    result.response.as_ref().err().map(|error| error.message.clone())
                                }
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
                    Ok(ExchangeProgress::Failed(error, recovery)) => {
                        (error, StopCleanupMode::Settled(recovery))
                    }
                    Err(error) => (error, StopCleanupMode::Interrupt),
                };
                let runtime = self.scheduled_input
                    .take()
                    .expect("active runtime produced this failure");
                if let Some(command) = self.command.as_mut() {
                    if matches!(runtime.handoff, PromptSend::NotStarted) {
                        command.input_send_refused(
                            runtime.id,
                            format!("{error:#}"),
                        );
                    } else {
                        command.input_send_unconfirmed(runtime.id);
                    }
                }
                // Keep reading inputs while the worker closes approvals and joins pending jobs.
                self.begin_stop(services);
                let approvals = services.view.approvals.clone();
                self.tasks.failed_turns.spawn(stop_request(
                    Some(runtime),
                    error,
                    retirement,
                    approvals,
                    session_id.clone(),
                ));
            }
        }
    }

    /// Apply the collected result of a failed turn.
    #[allow(clippy::too_many_arguments)]
    pub(in crate::session::run) async fn cleanup_finished(
        &mut self,
        env: &SessionContext,
        step: u64,
        wake: Option<Result<CleanupResult, tokio::task::JoinError>>,
    ) {
        let SessionContext {
            session_id,
            services,
            ..
        } = env;
        match wake {
            Some(Ok(collected)) => {
                let CleanupResult {
                    mut recovery,
                    mut runtime,
                    original,
                    cleanup,
                    catalog,
                    updates,
                    stop,
                    stop_failure,
                } = collected;
                let mut finalization = Vec::new();
                send_updates(
                    &mut self.queue.commands,
                    updates,
                    &env.services,
                    step,
                )
                .await;
                if let Some(catalog) = catalog {
                    services.provider.publish(*catalog).await;
                }
                if stop.is_some() {
                    let request = runtime.as_mut().and_then(|input| input.request.as_mut());
                    if let Err(error) = finish_stop(env, request).await {
                        finalization.push(error.context("finish stopped exchange"));
                        recovery = Recovery::Block(BlockReason::Storage);
                    }
                }
                if stop == Some(StopResult::Retiring) {
                    let event = match &cleanup {
                        Ok(()) => forge_protocol::message::SessionEvent::new(
                            session_id.clone(),
                            forge_protocol::contract::SessionEventName::ProviderEvent,
                            &crate::session::updates::SessionUpdate::Terminals {
                                inventory:
                                    forge_provider_api::terminal::TerminalInventory::complete(
                                        Vec::new(),
                                    ),
                            },
                        )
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
                        .expect("provider diagnostic is serializable"),
                    };
                    if let Err(error) = services
                        .editor
                        .send(event)
                    {
                        tracing::warn!(session_id, step, %error, "publish stopped cleanup result");
                    }
                }
                let recovery = recovery.settled(cleanup.as_ref().err(), &finalization);
                if stop.is_some() && matches!(recovery, Recovery::Block(_)) {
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
                if recovery == Recovery::ReplaceSession {
                    tracing::warn!(session_id, step, error = %format_args!("{error:#}"), "request failure requires session replacement");
                }
                let failed = if let Some(mut runtime) = runtime {
                    send_input_result(runtime.reply.take(), Err(error), services, step);
                    FailedWork::Turn(Box::new(runtime))
                } else {
                    FailedWork::Unknown
                };
                if let Some((code, reason)) = stop_failure {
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
                if stop == Some(StopResult::Collected) && recovery == Recovery::Keep {
                    services.cancellation.arm();
                }
                self.recover_after_failure(env, step, failed, recovery);
            }
            // Losing the cleanup result also loses proof that tool changes were saved.
            Some(Err(error)) => {
                tracing::error!(session_id, step, %error, "request collection worker failed");
                self.recover_after_failure(
                    env,
                    step,
                    FailedWork::Unknown,
                    Recovery::Block(BlockReason::Host),
                );
            }
            None => {}
        }
    }
}

/// Send trailing provider events after earlier updates, then save the closing workspace checkpoint.
async fn finish_stop(env: &SessionContext, request: Option<&mut InputRequest>) -> Result<()> {
    let editor = &env.services.editor;
    let events = env.live.lock().await.drain_stopped_events(request)?;
    if let Err(error) = editor.send_batch(events) {
        tracing::warn!(session = %env.session_id, %error, "could not send final provider events");
    }
    let checkpoint = env.live.lock().await.prepare_stopped_checkpoint()?;
    if let Some(job) = checkpoint {
        let capture = job.run().await;
        let event = env.live.lock().await.finish_stopped_close(capture)?;
        if let Some(event) = event && let Err(error) = editor.send(event) {
            tracing::warn!(session = %env.session_id, %error, "could not send stopped exchange status");
        }
    }
    Ok(())
}
