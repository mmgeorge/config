//! Apply turn wakes for the exchange driver loop.

use super::super::*;

impl ExchangeDriver {
    /// Apply the outcome of the active turn's dispatch observation.
    #[allow(clippy::too_many_arguments)]
    pub(in crate::exchange::driver) async fn dispatched_wake(
        &mut self,
        env: &DriverEnv,
        state: &mut DriverState,
        step: u64,
        _foreground_status: &TurnStatus,
        _closed: &mut bool,
        wake: (
            uuid::Uuid,
            Result<
                forge_provider_api::submission::DispatchConfirmation,
                forge_provider_api::submission::DispatchObservationLost,
            >,
        ),
    ) -> WakeEnd {
        let DriverEnv { session_id, .. } = env;
        let DriverState {
            foreground,
            command,
            ..
        } = state;
        let (id, outcome) = wake;
        if let Some(runtime) = foreground.as_mut()
            && runtime.id == id
        {
            runtime.observe_handoff(outcome, session_id, step);
            if matches!(runtime.handoff, TurnDispatch::Dispatched(_))
                && let Some(input) = self.input_delivery.as_mut()
            {
                input.observe_dispatch(runtime.id);
            }
            if let Some(command) = command.as_mut() {
                match &runtime.handoff {
                    TurnDispatch::Dispatched(confirmation) => {
                        command.observe_dispatch(runtime.id, confirmation)
                    }
                    TurnDispatch::Lost => command.dispatch_lost(runtime.id),
                    TurnDispatch::NotStarted | TurnDispatch::InFlight { .. } => {}
                }
            }
        }
        WakeEnd::Finished
    }

    /// Apply one signal or committed update from the active turn.
    #[allow(clippy::too_many_arguments)]
    pub(in crate::exchange::driver) async fn foreground_wake(
        &mut self,
        env: &DriverEnv,
        state: &mut DriverState,
        step: u64,
        _foreground_status: &TurnStatus,
        _closed: &mut bool,
        wake: ForegroundInput,
    ) -> WakeEnd {
        let DriverEnv {
            broker,
            session_id,
            services,
            ..
        } = env;
        let DriverState {
            foreground,
            command,
            command_messages,
            deferred_publications,
            tasks:
                RunningTasks {
                    failed_turns: failed_foregrounds,
                    ..
                },
            ..
        } = state;
        match wake {
            ForegroundInput::Update(update) => {
                // Committed output stays publishable even when its runtime already left the
                // driver, for example to failure collection after owner storage failed.
                let messages = match foreground.as_ref() {
                    Some(runtime) => runtime.messages.as_ref(),
                    None => command_messages.as_ref(),
                };
                publish_updates(
                    deferred_publications,
                    &mut self.commands,
                    vec![*update],
                    messages,
                    env.context(step),
                )
                .await;
            }
            ForegroundInput::PublicationClosed => {}
            ForegroundInput::Signal(signal, publication) => {
                let Some(runtime) = foreground.as_mut() else {
                    // The runtime that yielded this signal already left the driver, so no
                    // reducer can apply it. A live host request still needs its answer.
                    if let ForegroundSignal::LiveHost(request) = *signal {
                        request.reject(crate::provider::ProviderError::MutationUnconfirmed);
                    }
                    return WakeEnd::Finished;
                };
                runtime.read_handoff(session_id, step);
                if matches!(runtime.handoff, TurnDispatch::Dispatched(_))
                    && let Some(input) = self.input_delivery.as_mut()
                {
                    input.observe_dispatch(runtime.id);
                }
                if let Some(command) = command.as_mut()
                    && let TurnDispatch::Dispatched(confirmation) = &runtime.handoff
                {
                    command.observe_dispatch(runtime.id, confirmation);
                }
                let progress = match self.input_receipts.observe_acceptance(services) {
                    Ok(()) => {
                        runtime
                            .update(
                                broker,
                                *signal,
                                publication,
                                if self.commands.storage_unavailable() {
                                    ForegroundCommit::Unavailable
                                } else {
                                    ForegroundCommit::Certified
                                },
                            )
                            .await
                    }
                    Err(error) => {
                        services.execution.close();
                        self.commands.retention_failed(session_id, step);
                        match *signal {
                            ForegroundSignal::LiveHost(request) => {
                                request.reject(crate::provider::ProviderError::MutationUnconfirmed);
                            }
                            signal => runtime.uncommitted_signals.push(signal),
                        }
                        Err(error.into())
                    }
                };
                match progress {
                    Ok(ForegroundProgress::Waiting) => {}
                    Ok(ForegroundProgress::Finished) => {
                        let runtime = foreground
                            .take()
                            .expect("active runtime produced settlement");
                        // A turn that settles before its handoff began never reached the
                        // provider; its failure is the cause the waiting command reports.
                        let unsent = matches!(runtime.handoff, TurnDispatch::NotStarted);
                        let ActiveTurn {
                            transaction,
                            completion,
                            id,
                            _execution: execution,
                            ..
                        } = runtime;
                        // Settlement commits the turn's final state, so it runs on the blocking pool.
                        let (outcome, catalog) = {
                            let mut broker = broker.clone().lock_owned().await;
                            let settled = tokio::task::spawn_blocking(move || {
                                (
                                    broker.finish_foreground(transaction),
                                    broker.provider_catalog_request(),
                                )
                            })
                            .await;
                            match settled {
                                Ok(settled) => settled,
                                Err(error) => (
                                    Err(crate::error::HarnessError::Rejected(format!(
                                        "foreground settlement worker failed: {error}"
                                    ))),
                                    Err(crate::error::HarnessError::Rejected(format!(
                                        "foreground settlement worker failed: {error}"
                                    ))),
                                ),
                            }
                        };
                        let outcome = match catalog {
                            Ok(catalog) => {
                                *services.catalog.write().await = catalog;
                                outcome
                            }
                            Err(error) => {
                                services.execution.close();
                                Err(error)
                            }
                        };
                        drop(execution);
                        if let Some(command) = command.as_mut() {
                            let refusal = match &outcome {
                                _ if !unsent => None,
                                Err(error) => {
                                    Some(crate::provider::lifecycle_error::display(error))
                                }
                                Ok(result) => {
                                    result.response.error().map(|error| error.message.clone())
                                }
                            };
                            match refusal {
                                Some(cause) => command.dispatch_refused(id, cause),
                                None => command.dispatch_lost(id),
                            }
                        }
                        notify(completion, id, outcome, session_id, step);
                        // Readiness answers Waiting while foreground work is active, so input
                        // requeued during this turn needs a wake once the turn releases execution.
                        services.input.changed.notify_one();
                    }
                    Err(error) => {
                        let runtime = foreground
                            .take()
                            .expect("active runtime produced this failure");
                        if let Some(command) = command.as_mut() {
                            if matches!(runtime.handoff, TurnDispatch::NotStarted) {
                                command.dispatch_refused(
                                    runtime.id,
                                    crate::provider::lifecycle_error::display(&error),
                                );
                            } else {
                                command.dispatch_lost(runtime.id);
                            }
                        }
                        {
                            // Fence replacement immediately, but keep reading owner inputs while
                            // the retained worker collects native work and already-started effects.
                            self.execution_stop_begin(services);
                            let permissions = broker.lock().await.permission_coordinator();
                            let session = session_id.clone();
                            failed_foregrounds.spawn(collect_failed_foreground(
                                Some(runtime),
                                error,
                                ForegroundRetirement::Interrupt,
                                permissions,
                                session,
                            ));
                        }
                    }
                }
            }
        }
        WakeEnd::Finished
    }

    /// Apply the collected result of a failed turn.
    #[allow(clippy::too_many_arguments)]
    pub(in crate::exchange::driver) async fn failed_foreground_wake(
        &mut self,
        env: &DriverEnv,
        state: &mut DriverState,
        step: u64,
        _foreground_status: &TurnStatus,
        _closed: &mut bool,
        wake: Option<Result<FailedForeground, tokio::task::JoinError>>,
    ) -> WakeEnd {
        let DriverEnv {
            broker,
            session_id,
            services,
            ..
        } = env;
        let DriverState {
            command_messages,
            deferred_publications,
            ..
        } = state;
        match wake {
            Some(Ok(collected)) => {
                let FailedForeground {
                    mut runtime,
                    original,
                    cleanup,
                    catalog,
                    unpublished,
                    stop,
                    stop_failure,
                    stopped_settlement,
                    collected_children,
                } = collected;
                let mut finalization = Vec::new();
                if let Some(settlement) = stopped_settlement
                    && let Err(error) = broker
                        .lock()
                        .await
                        .release_failed_host_settlement(&settlement)
                {
                    finalization.push(error.context("release stopped host settlement"));
                }
                if !collected_children.is_empty() {
                    let mut broker = broker.lock().await;
                    for (owner, task) in collected_children {
                        if let Err(error) = broker.owner_release_stopped_child(&owner, &task) {
                            finalization
                                .push(error.context(format!("release stopped child task {task}")));
                        }
                    }
                }
                if stop.is_some() && broker.lock().await.stopped_close_pending() {
                    let checkpoint = broker.lock().await.prepare_stopped_checkpoint();
                    let captured = match checkpoint {
                        Ok(Some(job)) => Some(job.run().await),
                        Ok(None) => None,
                        Err(error) => Some(Err(error)),
                    };
                    let result = broker.lock().await.finish_stopped_close(captured);
                    if let Err(error) = result.and_then(|events| {
                        services
                            .publications
                            .publish_batch(events)
                            .map_err(Into::into)
                    }) {
                        finalization.push(error.context("finish stopped exchange"));
                    }
                }
                publish_updates(
                    deferred_publications,
                    &mut self.commands,
                    unpublished,
                    command_messages.as_ref(),
                    env.context(step),
                )
                .await;
                if let Some(catalog) = catalog {
                    *services.catalog.write().await = *catalog;
                }
                if stop == Some(StopCollection::Terminated) {
                    let event = match &cleanup {
                        Ok(()) => forge_protocol::message::SessionEvent::new(
                            session_id.clone(),
                            forge_protocol::contract::SessionEventName::ProviderEvent,
                            &crate::broker::publication::SessionUpdate::Terminals {
                                inventory:
                                    forge_provider_api::terminal::TerminalInventory::observed(
                                        Vec::new(),
                                    ),
                            },
                        )
                        .expect("terminal notification is serializable"),
                        Err(error) => forge_protocol::message::SessionEvent::new(
                            session_id.clone(),
                            forge_protocol::contract::SessionEventName::ProviderEvent,
                            crate::exchange::notification::ProviderDiagnostic {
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
                        .publish(event, command_messages.as_ref())
                    {
                        finalization.push(
                            crate::HarnessError::from(error)
                                .context("publish stopped cleanup result"),
                        );
                    }
                }
                if stop.is_some()
                    && let Some(runtime) = &mut runtime
                {
                    let recovered = broker
                        .lock()
                        .await
                        .observe_stopped_steers(&mut runtime.transaction);
                    if let Err(error) = recovered.and_then(|events| {
                        services
                            .publications
                            .publish_batch(events)
                            .map_err(Into::into)
                    }) {
                        finalization.push(error.context("recover stopped steering"));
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
                let failed = if let Some(mut runtime) = runtime {
                    let completion =
                        std::mem::replace(&mut runtime.completion, ForegroundCompletion::Notified);
                    notify(completion, runtime.id, Err(error), session_id, step);
                    FailedWork::Turn(Box::new(runtime))
                } else {
                    FailedWork::Unknown
                };
                if stop == Some(StopCollection::Interrupted) {
                    // The Stop sent the provider's own interrupt, and nothing is restarted
                    // whatever the provider answered. Releasing the stopped turn lets
                    // `restart_advance` reopen execution once the owner is idle.
                    drop(failed);
                    services.cancellation.arm();
                } else if let Some(reason) = stop_failure {
                    // The provider failed the Stop's interrupt or did not answer it in time.
                    // The user reads that cause, the prompts that waited behind the Stop fail
                    // with it, and the provider restarts as after any failure that leaves its
                    // state unknown.
                    let code = if reason.starts_with("Interrupt timeout") {
                        "stop_interrupt_timeout"
                    } else {
                        "stop_interrupt_failed"
                    };
                    tracing::error!(
                        target: "forge::record",
                        event_name = code,
                        session_id = %session_id,
                        error_code = code,
                    );
                    for queued in state.pending.drain(..) {
                        notify(
                            queued.completion,
                            queued.id,
                            Err(crate::error::HarnessError::Rejected(
                                (reason.clone()).to_string(),
                            )),
                            session_id,
                            step,
                        );
                    }
                    let event = forge_protocol::message::SessionEvent::new(
                        session_id.clone(),
                        forge_protocol::contract::SessionEventName::ProviderEvent,
                        crate::exchange::notification::ProviderDiagnostic {
                            code: Some(code),
                            text: &reason,
                            data: Some(crate::exchange::notification::Severity::Error),
                        },
                    )
                    .expect("provider diagnostic is serializable");
                    let _ = services
                        .publications
                        .publish(event, state.command_messages.as_ref());
                    self.restart_after_failure(env, state, step, failed, code);
                } else {
                    self.restart_after_failure(env, state, step, failed, "turn_failed");
                }
            }
            // The collection task ended without its result, so the provider state is unknown.
            Some(Err(error)) => {
                tracing::error!(session_id, step, %error, "foreground collection worker failed");
                self.restart_after_failure(env, state, step, FailedWork::Unknown, "turn_lost");
            }
            None => {}
        }
        WakeEnd::Finished
    }

    /// Receive one owner event, or record that the owner inbox closed.
    #[allow(clippy::too_many_arguments)]
    pub(in crate::exchange::driver) async fn event_wake(
        &mut self,
        env: &DriverEnv,
        state: &mut DriverState,
        step: u64,
        _foreground_status: &TurnStatus,
        closed: &mut bool,
        wake: Option<OwnerEvent>,
    ) -> WakeEnd {
        let DriverEnv { broker, .. } = env;
        let checks_pending = state.checks_pending();
        let DriverState {
            pending,
            foreground,
            command,
            command_messages,
            ..
        } = state;
        match wake {
            Some(event) => {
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
            None => *closed = true,
        }
        WakeEnd::Finished
    }
}
