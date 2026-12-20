//! Apply stop wakes for the exchange driver loop.

use super::super::*;
use crate::exchange::input_receipts::InputReceiptError;

impl ExchangeDriver {
    /// Apply one finished phase of a command stop.
    #[allow(clippy::too_many_arguments)]
    pub(in crate::exchange::driver) async fn stop_finished_wake(
        &mut self,
        env: &DriverEnv,
        state: &mut DriverState,
        step: u64,
        _foreground_status: &TurnStatus,
        _closed: &mut bool,
        wake: Option<Result<CollectedCancellation, tokio::task::JoinError>>,
    ) -> WakeEnd {
        let DriverEnv { broker, .. } = env;
        let DriverState {
            foreground,
            command_messages,
            deferred_publications,
            retained_cancellation,
            tasks:
                RunningTasks {
                    stops: running_stops,
                    ..
                },
            ..
        } = state;
        match wake {
            Some(Ok(collected)) => {
                let CollectedCancellation {
                    command_id,
                    mut retained,
                    phase,
                } = collected;
                let mut recovery = Recovery::Keep;
                match phase {
                    CancellationCleanupPhase::Native(outcome) => {
                        let facts = retained.apply_compaction_facts(&mut *broker.lock().await);
                        let facts_error = match facts {
                            Ok(updates) => {
                                publish_updates(
                                    deferred_publications,
                                    &mut self.commands,
                                    updates,
                                    command_messages.as_ref(),
                                    env.context(step),
                                )
                                .await;
                                None
                            }
                            Err(error) => Some(error),
                        };
                        // The turn hears both results: a turn that waits for this collection
                        // before it settles would otherwise wait forever on a failed one, and
                        // the provider restart below waits in turn for that turn to settle.
                        if let Some(runtime) = foreground.as_mut() {
                            runtime.collection_signals.push_back(if outcome.is_ok() && facts_error.is_none() {
                                retained.collection_completed_signal()
                            } else {
                                crate::broker::ForegroundSignal::CollectionFailed
                            });
                        }
                        let outcome = match collection_result(outcome, facts_error) {
                            Ok(()) => retained.apply_collected(&mut *broker.lock().await),
                            Err(error) => Err(error),
                        };
                        let collection = outcome.map(|events| {
                            publish_control(events, None, env.context(step), &command_id);
                        });
                        running_stops.spawn(async move {
                            let host = retained.drain_host().await;
                            CollectedCancellation {
                                command_id,
                                retained,
                                phase: CancellationCleanupPhase::HostDrained { collection, host },
                            }
                        });
                    }
                    CancellationCleanupPhase::HostDrained { collection, host } => {
                        let abandonment = retained.abandon_settlement(&mut *broker.lock().await);
                        recovery = cleanup_recovery(
                            collection,
                            host,
                            abandonment,
                            retained.host_collection_unconfirmed(),
                            RestartCause::StopFailed,
                        );
                        retained.release_legacy_control();
                        *retained_cancellation = Some(retained);
                    }
                }
                self.recover_after_failure(env, state, step, FailedWork::Unknown, recovery);
            }
            // The stop task ended without its result, so the provider state is unknown.
            Some(Err(error)) => {
                tracing::error!(error = %error, "stop collection worker failed");
                if let Some(runtime) = state.foreground.as_mut() {
                    runtime
                        .collection_signals
                        .push_back(crate::broker::ForegroundSignal::CollectionFailed);
                }
                self.recover_after_failure(
                    env, state, step, FailedWork::Unknown, Recovery::Replace(RestartCause::StopLost),
                );
            }
            None => {}
        }
        WakeEnd::Finished
    }

    /// Apply one finished rollback recovery job.
    #[allow(clippy::too_many_arguments)]
    pub(in crate::exchange::driver) async fn rollback_collected_wake(
        &mut self,
        env: &DriverEnv,
        state: &mut DriverState,
        step: u64,
        _foreground_status: &TurnStatus,
        _closed: &mut bool,
        wake: Option<Result<(CommandId, RollbackRecovery), tokio::task::JoinError>>,
    ) -> WakeEnd {
        let DriverEnv {
            broker,
            session_id,
            services,
            ..
        } = env;
        let DriverState {
            retained_rollbacks,
            tasks:
                RunningTasks {
                    stops: running_stops,
                    ..
                },
            ..
        } = state;
        match wake {
            Some(Ok((id, mut recovery))) => {
                let (result, catalog) = {
                    let mut broker = broker.lock().await;
                    let result = if self.commands.storage_unavailable() {
                        Err(crate::exchange::rollback::RollbackFailure::RecoveryRequired)
                    } else {
                        recovery.apply(&mut broker)
                    };
                    *services
                        .provider
                        .write()
                        .unwrap_or_else(std::sync::PoisonError::into_inner) =
                        broker.provider_handle();
                    (result, broker.provider_catalog_request())
                };
                if let Ok(catalog) = catalog {
                    services.catalog_publish(catalog).await;
                }
                match result {
                    Ok(events) => {
                        publish_control(events, None, env.context(step), &id);
                        services.publications.expedite_document();
                    }
                    Err(error) => {
                        tracing::error!(session_id, step, %error, "rollback recovery failed");
                        self.execution_fail(services);
                        retained_rollbacks.push(recovery);
                        return WakeEnd::RestartStep;
                    }
                }
                let retained = recovery.into_transition();
                stop_collect_spawn(running_stops, id, retained, services);
            }
            Some(Err(error)) => {
                tracing::error!(error = %error, "input stop collection worker failed");
                self.execution_fail(services);
            }
            None => {}
        }
        WakeEnd::Finished
    }

    /// Apply one finished phase of an input delivery stop.
    #[allow(clippy::too_many_arguments)]
    pub(in crate::exchange::driver) async fn input_collected_wake(
        &mut self,
        env: &DriverEnv,
        state: &mut DriverState,
        step: u64,
        _foreground_status: &TurnStatus,
        _closed: &mut bool,
        wake: Option<Result<CollectedInput, tokio::task::JoinError>>,
    ) -> WakeEnd {
        let DriverEnv {
            broker,
            session_id,
            services,
            ..
        } = env;
        let DriverState {
            foreground,
            deferred_publications,
            retained_inputs,
            tasks:
                RunningTasks {
                    input_stops: input_cleanup,
                    ..
                },
            ..
        } = state;
        match wake {
            Some(Ok(mut collected)) => {
                let input = &collected.work.input;
                match collected.phase {
                    InputCleanupPhase::Native(outcome) => {
                        let facts = collected
                            .work
                            .retained
                            .apply_compaction_facts(&mut *broker.lock().await);
                        let facts_error = match facts {
                            Ok(updates) => {
                                publish_updates(
                                    deferred_publications,
                                    &mut self.commands,
                                    updates,
                                    collected.work.messages.as_ref(),
                                    env.context(step),
                                )
                                .await;
                                None
                            }
                            Err(error) => Some(error),
                        };
                        if collected.work.collects_foreground && let Some(runtime) = foreground.as_mut() {
                            runtime.collection_signals.push_back(if outcome.is_ok() && facts_error.is_none() {
                                collected.work.retained.collection_completed_signal()
                            } else {
                                crate::broker::ForegroundSignal::CollectionFailed
                            });
                        }
                        let committed = match collection_result(outcome, facts_error) {
                            Ok(()) => collected
                                .work
                                .retained
                                .apply_collected(&mut *broker.lock().await),
                            Err(error) => Err(error),
                        };
                        let collection = committed.map(|events| {
                            publish_input_events(
                                events,
                                collected.work.messages.as_ref(),
                                services,
                                session_id,
                                input,
                                step,
                            );
                        });
                        input_cleanup.spawn(async move {
                            let host = collected.work.retained.drain_host().await;
                            CollectedInput {
                                work: collected.work,
                                phase: InputCleanupPhase::HostDrained { collection, host },
                            }
                        });
                    }
                    InputCleanupPhase::HostDrained { collection, host } => {
                        let abandonment = collected.work.retained.abandon_settlement(&mut *broker.lock().await);
                        let recovery = input_cleanup_recovery(&collected.work, collection, host, abandonment);
                        collected.work.retained.release_legacy_control();
                        collected.work.execution.take();
                        if recovery != Recovery::Keep {
                            retained_inputs.push(collected.work);
                        }
                        self.recover_after_failure(env, state, step, FailedWork::Unknown, recovery);
                    }
                }
            }
            // The input stop task ended without its result, so the provider state is unknown.
            Some(Err(error)) => {
                tracing::error!(%error, "input stop collection worker failed");
                if let Some(runtime) = state.foreground.as_mut() {
                    runtime
                        .collection_signals
                        .push_back(crate::broker::ForegroundSignal::CollectionFailed);
                }
                self.recover_after_failure(
                    env,
                    state,
                    step,
                    FailedWork::Unknown,
                    Recovery::Replace(RestartCause::InputStopLost),
                );
            }
            None => {}
        }
        WakeEnd::Finished
    }
}

fn collection_result(
    native: Result<(), crate::provider::ProviderError>,
    commit: Option<TransitionFailure>,
) -> Result<(), TransitionFailure> {
    match (native, commit) {
        (Err(native), Some(commit @ TransitionFailure::Domain(_))) => {
            tracing::error!(%native, "native collection also failed");
            Err(commit)
        }
        (Err(native), Some(commit)) => {
            Err(TransitionFailure::UncertainProvider(native.with_source(commit)))
        }
        (Err(native), None) => Err(TransitionFailure::UncertainProvider(native)),
        (Ok(()), Some(commit)) => Err(commit),
        (Ok(()), None) => Ok(()),
    }
}

fn input_cleanup_recovery(
    work: &RetainedInput,
    collection: Result<(), TransitionFailure>,
    host: Result<()>,
    abandonment: Result<()>,
) -> Recovery {
    let mut recovery = cleanup_recovery(
        collection,
        host,
        abandonment,
        work.retained.host_collection_unconfirmed(),
        RestartCause::InputStopFailed,
    );
    let original_receipt = match &work.failure {
        OperationFailure::Domain(error) => error
            .chain()
            .find_map(|cause| cause.downcast_ref::<InputReceiptError>()),
        _ => None,
    };
    if original_receipt.is_some_and(InputReceiptError::fences_execution)
        || work
            .receipt_failure
            .as_ref()
            .is_some_and(InputReceiptError::fences_execution)
        || matches!(
            &work.failure,
            OperationFailure::StorageUncommitted
                | OperationFailure::Transition(TransitionFailure::Domain(_))
        )
    {
        recovery = Recovery::Block;
    } else if recovery == Recovery::Keep {
        match &work.failure {
            OperationFailure::InputObservation(error)
                if error.primary_failure().is_some_and(|failure| {
                    failure.kind() == forge_provider_api::ProviderFailureKind::Persistence
                }) =>
            {
                recovery = Recovery::Block;
            }
            OperationFailure::Reconciliation(error) => {
                recovery = Recovery::native(error, None);
            }
            _ => {}
        }
    }
    tracing::warn!(error = %work.failure, ?recovery, "failed input cleanup completed");
    recovery
}

fn cleanup_recovery(
    collection: Result<(), TransitionFailure>,
    host: Result<()>,
    abandonment: Result<()>,
    host_collection_unconfirmed: bool,
    cause: RestartCause,
) -> Recovery {
    let mut recovery = Recovery::Keep;
    if let Err(error) = collection {
        tracing::error!(%error, "native collection or its commit failed");
        recovery = match error {
            TransitionFailure::Domain(_) => Recovery::Block,
            TransitionFailure::Rejected(_) => Recovery::Keep,
            TransitionFailure::Overdue
            | TransitionFailure::Uncertain
            | TransitionFailure::UncertainProvider(_) => {
                if host_collection_unconfirmed {
                    Recovery::BlockHost
                } else {
                    Recovery::Replace(cause)
                }
            }
        };
    }
    if let Err(error) = host {
        tracing::error!(%error, "failed to drain stopped host jobs");
        if recovery != Recovery::Block {
            recovery = Recovery::BlockHost;
        }
    }
    if let Err(error) = abandonment {
        tracing::error!(%error, "failed to abandon stopped settlement");
        recovery = Recovery::Block;
    }
    recovery
}
