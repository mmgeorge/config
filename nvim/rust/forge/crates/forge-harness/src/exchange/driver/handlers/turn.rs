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
        let DriverEnv {
            trace, session_id, ..
        } = env;
        let DriverState {
            foreground,
            command,
            ..
        } = state;
        let (id, outcome) = wake;
        if let Some(runtime) = foreground.as_mut()
            && runtime.id == id
        {
            runtime.observe_handoff(outcome, trace, session_id, step);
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
        } else {
            trace.record(
                session_id,
                "exchange.dispatch.ignored",
                serde_json::json!({
                    "work_id":id,"update_step":step,"reason":"foreground_owner_changed",
                }),
            );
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
            trace,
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
                let (work_id, messages) = match foreground.as_ref() {
                    Some(runtime) => (Some(runtime.id), runtime.messages.as_ref()),
                    None => (None, command_messages.as_ref()),
                };
                trace.record(
                    session_id,
                    "exchange.event.read",
                    serde_json::json!({
                        "work_id":work_id,"source":"committed_publication","update_step":step,
                    }),
                );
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
                    trace.record(
                        session_id,
                        "exchange.event.ignored",
                        serde_json::json!({
                            "source":"foreground_input","signal":signal.diagnostic_name(),
                            "update_step":step,"reason":"foreground_owner_changed",
                        }),
                    );
                    if let ForegroundSignal::LiveHost(request) = *signal {
                        request.reject(crate::provider::ProviderError::DeliveryUncertain);
                    }
                    return WakeEnd::Finished;
                };
                trace.record(session_id, "exchange.event.read", serde_json::json!({
                        "work_id":runtime.id,"update_step":step,
                        "source":if publication { "publication_result" } else { "foreground_input" },
                        "signal":signal.diagnostic_name(),
                        "running_jobs":(runtime.jobs.len() + runtime.publication_job.len()),"staged_effects":runtime.staged_effects.iter().map(|job| job.diagnostic_name()).collect::<Vec<_>>(),
                    }));
                runtime.read_handoff(trace, session_id, step);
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
                        self.commands.retention_failed(trace, session_id, step);
                        match *signal {
                            ForegroundSignal::LiveHost(request) => {
                                request.reject(crate::provider::ProviderError::DeliveryUncertain);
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
                        if let Some(command) = command.as_mut() {
                            command.dispatch_lost(runtime.id);
                        }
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
                            let span = tracing::Span::current();
                            let settled = tokio::task::spawn_blocking(move || {
                                let _entered = span.enter();
                                (
                                    broker.finish_foreground(transaction),
                                    broker.provider_catalog_request(),
                                )
                            })
                            .await;
                            match settled {
                                Ok(settled) => settled,
                                Err(error) => (
                                    Err(anyhow::anyhow!(
                                        "foreground settlement worker failed: {error}"
                                    )),
                                    Err(anyhow::anyhow!(
                                        "foreground settlement worker failed: {error}"
                                    )),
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
                        notify(completion, id, outcome, trace, session_id, step);
                        // Readiness answers Waiting while foreground work is active, so input
                        // requeued during this turn needs a wake once the turn releases execution.
                        services.input.changed.notify_one();
                    }
                    Err(error) => {
                        let runtime = foreground
                            .take()
                            .expect("active runtime produced this failure");
                        if let Some(command) = command.as_mut() {
                            command.dispatch_lost(runtime.id);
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
                                trace.clone(),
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
            trace,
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
                    stop_drafts,
                    collected_children,
                } = collected;
                if let Some(settlement) = stopped_settlement
                    && let Err(error) = broker
                        .lock()
                        .await
                        .release_failed_host_settlement(&settlement)
                {
                    tracing::error!(session_id, %error, "could not release stopped host settlement");
                }
                if !collected_children.is_empty() {
                    let mut broker = broker.lock().await;
                    for (owner, task) in collected_children {
                        if let Err(error) = broker.owner_release_stopped_child(&owner, &task) {
                            tracing::error!(session_id, %error, "could not release stopped child ownership");
                        }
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
                    let payload = match &cleanup {
                        Ok(()) => crate::broker::publication::encode_session_update(
                            &crate::broker::publication::SessionUpdate::Terminals {
                                inventory:
                                    forge_provider_api::terminal::TerminalInventory::observed(
                                        Vec::new(),
                                    ),
                            },
                        )
                        .expect("terminal notification is serializable"),
                        Err(error) => serde_json::json!({
                            "kind":"error",
                            "code":"stop_cleanup_failed",
                            "text":format!("Forge could not confirm cleanup of stopped work. {error}"),
                        }),
                    };
                    let event = forge_protocol::message::SessionEvent {
                        session_id: session_id.clone(),
                        event: "provider_event".into(),
                        payload,
                    };
                    if let Err(error) = services
                        .publications
                        .publish(event, command_messages.as_ref())
                    {
                        tracing::error!(session_id, %error, "could not publish stop cleanup result");
                    }
                }
                if let (Some(drafts), Some(runtime)) = (&stop_drafts, &mut runtime) {
                    let recovered = broker.lock().await.return_stopped_steers(
                        &mut runtime.transaction,
                        drafts,
                        stop == Some(StopCollection::Interrupted),
                    );
                    match recovered {
                        Ok((events, rewind)) => {
                            if let Err(error) = services.publications.publish_batch(events) {
                                tracing::error!(session_id, %error, "could not publish returned Stop drafts");
                            }
                            if let Some(mut rewind) = rewind {
                                match rewind.run().await {
                                    Ok(()) => {
                                        let updates =
                                            broker.lock().await.commit_stopped_opening_rewind(
                                                rewind,
                                                drafts.operation(),
                                            );
                                        match updates.and_then(|events| {
                                            Ok(services.publications.publish_batch(events)?)
                                        }) {
                                            Ok(()) => {}
                                            Err(error) => {
                                                tracing::error!(session_id, %error, "could not commit early Stop rewind")
                                            }
                                        }
                                    }
                                    Err(error) => {
                                        tracing::debug!(session_id, %error, "early Stop kept the cancelled exchange")
                                    }
                                }
                            }
                        }
                        Err(error) => {
                            tracing::error!(session_id, %error, "could not return stopped steers")
                        }
                    }
                }
                let error = match cleanup {
                    Ok(()) => original,
                    Err(error) => original.context(error),
                };
                let failed = if let Some(mut runtime) = runtime {
                    let completion =
                        std::mem::replace(&mut runtime.completion, ForegroundCompletion::Notified);
                    notify(completion, runtime.id, Err(error), trace, session_id, step);
                    FailedWork::Turn(Box::new(runtime))
                } else {
                    FailedWork::Unknown
                };
                // A send the Stop met in flight was queued for resend and marked unsettled,
                // because the Stop could not know whether the provider took it. The
                // collection is over, so the copy is decided here on every path: a send the
                // interrupted provider acknowledged withdraws its copy, and any other copy
                // stays as a prompt of unknown delivery.
                let acknowledged = match &failed {
                    FailedWork::Turn(runtime) if stop == Some(StopCollection::Interrupted) => {
                        runtime.transaction.acknowledged_send()
                    }
                    FailedWork::Turn(_) | FailedWork::Unknown => Ok(None),
                };
                if stop_drafts.is_some()
                    && let FailedWork::Turn(runtime) = &failed
                {
                    let held = (|| -> anyhow::Result<_> {
                        if let Some(receipt) = runtime.transaction.unconfirmed_opening_send()?
                            && let Some(update) = services.input.hold_stopped_opening(&receipt)?
                        {
                            services.publications.publish(
                                forge_protocol::message::SessionEvent {
                                    session_id: session_id.clone(),
                                    event: "input_changed".into(),
                                    payload: serde_json::to_value(update)?,
                                },
                                None,
                            )?;
                        }
                        Ok(())
                    })();
                    if let Err(error) = held {
                        tracing::error!(session_id, %error, "could not hold the stopped opening draft");
                    }
                }
                settle_stop_resend(env, step, acknowledged);
                if stop == Some(StopCollection::Interrupted) {
                    // The Stop sent the provider's own interrupt, and nothing is restarted
                    // whatever the provider answered. Releasing the stopped turn lets
                    // `restart_advance` reopen execution once the owner is idle.
                    drop(failed);
                    services.cancellation.arm();
                    trace.record(
                        session_id,
                        "exchange.stop.interrupted",
                        serde_json::json!({"update_step":step}),
                    );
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
                    for queued in state.pending.drain(..) {
                        notify(
                            queued.completion,
                            queued.id,
                            Err(anyhow::anyhow!(reason.clone())),
                            trace,
                            session_id,
                            step,
                        );
                    }
                    let event = forge_protocol::message::SessionEvent {
                        session_id: session_id.clone(),
                        event: "provider_event".into(),
                        payload: serde_json::json!({
                            "kind":"error",
                            "code":code,
                            "text":reason,
                            "data":{"severity":"error"},
                        }),
                    };
                    if let Err(error) = services
                        .publications
                        .publish(event, state.command_messages.as_ref())
                    {
                        tracing::error!(session_id, %error, "could not publish the Stop interrupt failure");
                    }
                    self.restart_after_failure(env, state, step, failed, code);
                } else {
                    self.restart_after_failure(env, state, step, failed, "turn_failed");
                }
            }
            // The collection task ended without its result, so the provider state is unknown.
            Some(Err(_)) => {
                settle_stop_resend(env, step, Ok(None));
                self.restart_after_failure(env, state, step, FailedWork::Unknown, "turn_lost");
            }
            None => {}
        }
        WakeEnd::Finished
    }

    /// Record the forwarded response of a turn the driver started internally.
    #[allow(clippy::too_many_arguments)]
    pub(in crate::exchange::driver) async fn internal_completed_wake(
        &mut self,
        env: &DriverEnv,
        _state: &mut DriverState,
        step: u64,
        _foreground_status: &TurnStatus,
        _closed: &mut bool,
        wake: InternalCompletion,
    ) -> WakeEnd {
        let DriverEnv {
            trace, session_id, ..
        } = env;
        match wake {
            Some(Ok((id, result))) => {
                trace.record(
                    session_id,
                    "exchange.turn.completion_forwarded",
                    serde_json::json!({
                        "work_id":id,"update_step":step,"publication_succeeded":result.is_ok(),
                    }),
                );
            }
            Some(Err(_)) => {
                trace.record(
                    session_id,
                    "exchange.turn.internal_observation_lost",
                    serde_json::json!({"update_step":step}),
                );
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

/// Decide the resend copy a Stop queued for its turn's send, and publish the decision.
///
/// `acknowledged` names the stopped send when the interrupted provider acknowledged it. Its
/// copy leaves the queue, recorded as `exchange.stop.resend_withdrawn`. A copy that stays
/// loses its unsettled mark, so the editor draws it from this publication on. A failure to
/// read the acknowledgment keeps the copy, because a prompt sent twice costs less than one
/// that never ran.
fn settle_stop_resend(
    env: &DriverEnv,
    step: u64,
    acknowledged: anyhow::Result<Option<forge_provider_api::SubmissionId>>,
) {
    let DriverEnv {
        trace,
        session_id,
        services,
        ..
    } = env;
    let acknowledged = acknowledged.unwrap_or_else(|error| {
        tracing::error!(session_id, %error, "could not read whether the stopped send was acknowledged");
        None
    });
    let update = match services.input.settle_stop_resend(acknowledged.as_ref()) {
        Ok(Some(update)) => update,
        Ok(None) => return,
        Err(error) => {
            tracing::error!(session_id, %error, "could not settle the resend of a stopped send");
            return;
        }
    };
    if !update.removed.is_empty() {
        trace.record(
            session_id,
            "exchange.stop.resend_withdrawn",
            serde_json::json!({"update_step":step}),
        );
    }
    let published = serde_json::to_value(&update)
        .map_err(anyhow::Error::from)
        .and_then(|payload| {
            services
                .publications
                .publish(
                    forge_protocol::message::SessionEvent {
                        session_id: session_id.clone(),
                        event: "input_changed".into(),
                        payload,
                    },
                    None,
                )
                .map_err(anyhow::Error::from)
        });
    if let Err(error) = published {
        tracing::error!(session_id, %error, "could not publish the settled resend");
    }
}
