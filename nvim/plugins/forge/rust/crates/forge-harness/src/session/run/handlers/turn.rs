//! Apply turn wakes for the session loop.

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
    ) -> WakeEnd {
        let SessionContext { session_id, .. } = env;
        let Self {
            foreground,
            command,
            ..
        } = self;
        let (id, outcome) = wake;
        if let Some(runtime) = foreground.as_mut()
            && runtime.id == id
        {
            runtime.observe_handoff(outcome, session_id, step);
            if matches!(runtime.handoff, TurnSend::Sent(_))
                && let Some(input) = self.inputs.prompt.as_mut()
            {
                input.confirm_input_send(runtime.id);
            }
            if let Some(command) = command.as_mut() {
                match &runtime.handoff {
                    TurnSend::Sent(confirmation) => {
                        command.confirm_input_send(runtime.id, confirmation)
                    }
                    TurnSend::Lost => command.input_send_unconfirmed(runtime.id),
                    TurnSend::NotStarted | TurnSend::InFlight { .. } => {}
                }
            }
        }
        WakeEnd::Finished
    }

    /// Apply one signal or committed update from the active turn.
    #[allow(clippy::too_many_arguments)]
    pub(in crate::session::run) async fn foreground_wake(
        &mut self,
        env: &SessionContext,
        step: u64,
        wake: ForegroundInput,
    ) -> WakeEnd {
        let SessionContext {
            live,
            session_id,
            services,
            ..
        } = env;
        match wake {
            ForegroundInput::Update(update) => {
                // Committed output stays publishable even when its runtime already left the
                // driver, for example to failure collection after owner storage failed.
                publish_updates(
                    &mut self.deferred_publications,
                    &mut self.queue.commands,
                    vec![*update],
                    &env.services,
                    step,
                )
                .await;
            }
            ForegroundInput::PublicationClosed => {}
            ForegroundInput::Signal(signal, publication) => {
                let Some(runtime) = self.foreground.as_mut() else {
                    // The runtime that yielded this signal already left the driver, so no
                    // reducer can apply it. A live host request still needs its answer.
                    if let ForegroundSignal::ToolCallback(request) = *signal {
                        request
                            .reject(crate::session::provider::ProviderError::MutationUnconfirmed);
                    }
                    return WakeEnd::Finished;
                };
                runtime.read_handoff(session_id, step);
                if matches!(runtime.handoff, TurnSend::Sent(_))
                    && let Some(input) = self.inputs.prompt.as_mut()
                {
                    input.confirm_input_send(runtime.id);
                }
                if let Some(command) = self.command.as_mut()
                    && let TurnSend::Sent(confirmation) = &runtime.handoff
                {
                    command.confirm_input_send(runtime.id, confirmation);
                }
                let progress = match self.inputs.submissions.record_acceptance(services) {
                    Ok(()) => runtime
                        .update(live, *signal, publication, self.queue.commands.storage_unavailable())
                        .await,
                    Err(error) => {
                        services.provider_slot.close();
                        self.queue.commands.retention_failed(session_id, step);
                        match *signal {
                            ForegroundSignal::ToolCallback(request) => {
                                request.reject(
                                    crate::session::provider::ProviderError::MutationUnconfirmed,
                                );
                            }
                            signal => runtime.uncommitted_signals.push(signal),
                        }
                        Err(error.into())
                    }
                };
                let (error, retirement) = match progress {
                    Ok(ForegroundProgress::Waiting) => return WakeEnd::Finished,
                    Ok(ForegroundProgress::Finished) => {
                        let runtime = self.foreground
                            .take()
                            .expect("active runtime produced settlement");
                        // A turn that settles before its handoff began never reached the
                        // provider; its failure is the cause the waiting command reports.
                        let unsent = matches!(runtime.handoff, TurnSend::NotStarted);
                        let ActiveTurn {
                            transaction,
                            reply,
                            id,
                            _provider_permit: provider_permit,
                            ..
                        } = runtime;
                        let outcome = transaction.into_result();
                        let catalog = live.lock().await.provider_session_settings();
                        let outcome = match catalog {
                            Ok(catalog) => {
                                services.provider.publish(catalog).await;
                                outcome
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
                        notify(reply, id, outcome, session_id, step);
                        // Readiness answers Waiting while foreground work is active, so input
                        // requeued during this turn needs a wake once the turn releases execution.
                        services.observer.input.changed.notify_one();
                        return WakeEnd::Finished;
                    }
                    Ok(ForegroundProgress::Failed(error, recovery)) => {
                        (error, ForegroundRetirement::Settled(recovery))
                    }
                    Err(error) => (error, ForegroundRetirement::Interrupt),
                };
                let runtime = self.foreground
                    .take()
                    .expect("active runtime produced this failure");
                if let Some(command) = self.command.as_mut() {
                    if matches!(runtime.handoff, TurnSend::NotStarted) {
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
                let approvals = services.observer.approvals.clone();
                self.tasks.failed_turns.spawn(collect_failed_foreground(
                    Some(runtime),
                    error,
                    retirement,
                    approvals,
                    session_id.clone(),
                ));
            }
        }
        WakeEnd::Finished
    }

    /// Apply the collected result of a failed turn.
    #[allow(clippy::too_many_arguments)]
    pub(in crate::session::run) async fn failed_foreground_wake(
        &mut self,
        env: &SessionContext,
        step: u64,
        wake: Option<Result<FailedForeground, tokio::task::JoinError>>,
    ) -> WakeEnd {
        let SessionContext {
            live,
            session_id,
            services,
            ..
        } = env;
        let Self {
            deferred_publications,
            ..
        } = self;
        match wake {
            Some(Ok(collected)) => {
                let FailedForeground {
                    mut recovery,
                    mut runtime,
                    original,
                    cleanup,
                    catalog,
                    unpublished,
                    stop,
                    stop_failure,
                    stopped_settlement,
                } = collected;
                let mut finalization = Vec::new();
                if let Some(settlement) = stopped_settlement
                    && let Err(error) = live
                        .lock()
                        .await
                        .turn_settlement.fail(&settlement)
                {
                    finalization.push(error.context("release stopped host settlement"));
                    if recovery != Recovery::Block(BlockReason::Storage) {
                        recovery = Recovery::Block(BlockReason::Host);
                    }
                }
                if stop.is_some() {
                    if live.lock().await.stopped_close_pending() {
                        let checkpoint = live.lock().await.prepare_stopped_checkpoint();
                        let result = match checkpoint {
                            Ok(checkpoint) => {
                                let captured = match checkpoint {
                                    Some(job) => Some(job.run().await),
                                    None => None,
                                };
                                live.lock().await.finish_stopped_close(
                                    captured,
                                    runtime.as_mut().map(|runtime| &mut runtime.transaction),
                                )
                            }
                            Err(error) => Err(error.context("prepare stopped checkpoint")),
                        };
                        match result {
                            Ok(events) => {
                                if let Err(error) = services.publications.publish_batch(events) {
                                    tracing::warn!(session_id, step, %error, "publish stopped exchange result");
                                }
                            }
                            Err(error) => {
                                finalization.push(error.context("finish stopped exchange"));
                                recovery = Recovery::Block(BlockReason::Storage);
                            }
                        }
                    } else if let Some(runtime) = runtime.as_mut()
                        && let Err(error) = live
                            .lock()
                            .await
                            .record_stopped_native_checkpoint(&mut runtime.transaction)
                    {
                        finalization.push(error.context("record stopped native checkpoint"));
                        recovery = Recovery::Block(BlockReason::Storage);
                    }
                }
                publish_updates(
                    deferred_publications,
                    &mut self.queue.commands,
                    unpublished,
                    &env.services,
                    step,
                )
                .await;
                if let Some(catalog) = catalog {
                    services.provider.publish(*catalog).await;
                }
                if stop == Some(StopCollection::Retiring) {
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
                        .expect("terminal notification is serializable"),
                        Err(error) => forge_protocol::message::SessionEvent::new(
                            session_id.clone(),
                            forge_protocol::contract::SessionEventName::ProviderEvent,
                            crate::session::notification::ProviderDiagnostic {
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
                        .publications
                        .publish(event)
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
                        services.publications.stop_interrupt(
                            services.observer.session_id(),
                            "stop_host_cleanup_failed",
                            &format!(
                                "Forge could not finish host cleanup after Stop. {}",
                                failures.join(". ")
                            ),
                            Some(crate::session::notification::Severity::Error),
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
                    tracing::warn!(session_id, step, error = %format_args!("{error:#}"), "foreground failure requires session replacement");
                }
                let failed = if let Some(mut runtime) = runtime {
                    let reply =
                        std::mem::replace(&mut runtime.reply, TurnReply::Notified);
                    notify(reply, runtime.id, Err(error), session_id, step);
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
                    if let Some(queued) = self.staged_turn.take() {
                        notify(
                            queued.reply,
                            queued.id,
                            Err(crate::error::HarnessError::Rejected(
                                (reason.clone()).to_string(),
                            )),
                            session_id,
                            step,
                        );
                    }
                }
                if stop == Some(StopCollection::Collected) && recovery == Recovery::Keep {
                    services.cancellation.arm();
                }
                self.recover_after_failure(env, step, failed, recovery);
            }
            // The collection task ended without its result, so the provider state is unknown.
            Some(Err(error)) => {
                tracing::error!(session_id, step, %error, "foreground collection worker failed");
                self.recover_after_failure(
                    env,
                    step,
                    FailedWork::Unknown,
                    Recovery::ReplaceSession,
                );
            }
            None => {}
        }
        WakeEnd::Finished
    }
}
