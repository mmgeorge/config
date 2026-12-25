//! Apply stop wakes for the session loop.

use super::super::editor_updates::{send_command_events, send_updates};
use super::super::*;
use crate::session::input::submissions::InputSubmissionError;

impl SessionLoop {
    /// Apply the next cleanup result for a command that stopped its provider work.
    pub(in crate::session::run) async fn stop_finished_wake(
        &mut self,
        env: &SessionContext,
        step: u64,
        wake: Option<Result<CollectedCancellation, tokio::task::JoinError>>,
    ) {
        match wake {
            Some(Ok(CollectedCancellation { command_id, mut retained, update })) => {
                let recovery = match update {
                    StopUpdate::Native(outcome) => {
                        let collection = self.apply_provider_stop(env, step, &mut retained, outcome, true)
                            .await
                            .map(|events| send_command_events(events, None, &env.services, step, &command_id));
                        self.tasks.stops.spawn(async move {
                            let host = retained.drain_host().await;
                            CollectedCancellation {
                                command_id,
                                retained,
                                update: StopUpdate::HostDrained { collection, host },
                            }
                        });
                        Recovery::Keep
                    }
                    StopUpdate::HostDrained { collection, host } => {
                        let abandonment = retained.abandon_settlement(&mut *env.live.lock().await);
                        let recovery = cleanup_recovery(
                            collection, host, abandonment, retained.host_collection_unconfirmed(),
                        );
                        retained.release_guards();
                        self.retained_cancellation = Some(retained);
                        recovery
                    }
                };
                self.recover_after_failure(env, step, FailedWork::Unknown, recovery);
            }
            Some(Err(error)) => {
                tracing::error!(%error, "stop collection worker failed");
                self.stop_worker_failed(env, step);
            }
            None => {}
        }
    }

    /// Apply one finished rollback recovery job.
    #[allow(clippy::too_many_arguments)]
    pub(in crate::session::run) async fn rollback_collected_wake(
        &mut self,
        env: &SessionContext,
        step: u64,
        wake: Option<Result<(CommandId, RollbackRecovery), tokio::task::JoinError>>,
    ) -> WakeEnd {
        let SessionContext {
            live,
            session_id,
            services,
            ..
        } = env;
        match wake {
            Some(Ok((id, mut recovery))) => {
                let (result, catalog) = {
                    let mut live = live.lock().await;
                    let result = if self.queue.commands.storage_unavailable() {
                        Err(crate::session::rollback::RollbackError::RecoveryRequired)
                    } else {
                        recovery.apply(&mut live)
                    };
                    services.provider.replace(live.provider_handle());
                    (result, live.provider_session_settings())
                };
                if let Ok(catalog) = catalog {
                    services.provider.publish(catalog).await;
                }
                match result {
                    Ok(events) => {
                        send_command_events(events, None, &env.services, step, &id);
                        services.editor.expedite_document();
                    }
                    Err(error) => {
                        tracing::error!(session_id, step, %error, "rollback recovery failed");
                        self.fail_session(services, SESSION_FAILED);
                        self.retained_rollbacks.push(recovery);
                        return WakeEnd::RestartStep;
                    }
                }
                let retained = recovery.into_stopped_work();
                self.tasks.collect_stop(id, retained, services);
            }
            Some(Err(error)) => {
                tracing::error!(error = %error, "input stop collection worker failed");
                self.fail_session(services, SESSION_FAILED);
            }
            None => {}
        }
        WakeEnd::Finished
    }

    /// Apply the next cleanup result for a stopped input send.
    pub(in crate::session::run) async fn input_collected_wake(
        &mut self,
        env: &SessionContext,
        step: u64,
        wake: Option<Result<CollectedInput, tokio::task::JoinError>>,
    ) {
        let SessionContext { live, session_id, services } = env;
        match wake {
            Some(Ok(CollectedInput { mut work, update })) => match update {
                StopUpdate::Native(outcome) => {
                    let collection = self.apply_provider_stop(
                        env, step, &mut work.retained, outcome, work.stops_request,
                    ).await.map(|events| {
                        if let Err(error) = services.editor.send_batch(events) {
                            tracing::warn!(session_id, step, revision = work.input.revision, %error, "could not send input stop events");
                        }
                    });
                    self.tasks.input_stops.spawn(async move {
                        let host = work.retained.drain_host().await;
                        CollectedInput {
                            work,
                            update: StopUpdate::HostDrained { collection, host },
                        }
                    });
                }
                StopUpdate::HostDrained { collection, host } => {
                    let abandonment = work.retained.abandon_settlement(&mut *live.lock().await);
                    let recovery = input_cleanup_recovery(&work, collection, host, abandonment);
                    work.retained.release_guards();
                    work.provider_permit.take();
                    if recovery != Recovery::Keep {
                        self.retained_inputs.push(work);
                    }
                    self.recover_after_failure(env, step, FailedWork::Unknown, recovery);
                }
            },
            Some(Err(error)) => {
                tracing::error!(%error, "input stop collection worker failed");
                self.stop_worker_failed(env, step);
            }
            None => {}
        }
    }

    /// Publish late compaction writes and release a turn waiting for its provider stop.
    async fn apply_provider_stop(
        &mut self,
        env: &SessionContext,
        step: u64,
        retained: &mut StoppedWork,
        native: Result<(), crate::session::provider::ProviderError>,
        stops_request: bool,
    ) -> Result<Vec<forge_protocol::message::SessionEvent>, StopError> {
        let updates = retained.apply_compaction_facts(&mut *env.live.lock().await);
        let write_error = match updates {
            Ok(updates) => {
                send_updates(
                    &mut self.queue.commands,
                    updates,
                    &env.services,
                    step,
                )
                .await;
                None
            }
            Err(error) => Some(error),
        };
        // The turn must settle before provider recovery can start, including after a failed stop.
        if stops_request && let Some(turn) = self.scheduled_input.as_mut() {
            let signal = if native.is_ok() && write_error.is_none() {
                retained.collection_completed_signal()
            } else {
                ExchangeEvent::CollectionFailed
            };
            turn.stop_events.push_back(signal);
        }
        collection_result(native, write_error)?;
        retained.apply_collected(&mut *env.live.lock().await)
    }

    fn stop_worker_failed(&mut self, env: &SessionContext, step: u64) {
        if let Some(turn) = self.scheduled_input.as_mut() {
            turn.stop_events.push_back(ExchangeEvent::CollectionFailed);
        }
        self.recover_after_failure(env, step, FailedWork::Unknown, Recovery::ReplaceSession);
    }
}

fn collection_result(
    native: Result<(), crate::session::provider::ProviderError>,
    cleanup: Option<StopError>,
) -> Result<(), StopError> {
    match (native, cleanup) {
        (Err(native), Some(cleanup @ StopError::Domain(_))) => {
            tracing::error!(%native, "native collection also failed");
            Err(cleanup)
        }
        (Err(native), Some(cleanup)) => Err(StopError::UncertainProvider(
            native.with_source(cleanup),
        )),
        (Err(native), None) => Err(StopError::UncertainProvider(native)),
        (Ok(()), Some(cleanup)) => Err(cleanup),
        (Ok(()), None) => Ok(()),
    }
}

fn input_cleanup_recovery(
    work: &InputCleanup,
    collection: Result<(), StopError>,
    host: Result<()>,
    abandonment: Result<()>,
) -> Recovery {
    let mut recovery = cleanup_recovery(
        collection,
        host,
        abandonment,
        work.retained.host_collection_unconfirmed(),
    );
    let original_receipt = match &work.failure {
        OperationError::Domain(error) => error
            .chain()
            .find_map(|cause| cause.downcast_ref::<InputSubmissionError>()),
        _ => None,
    };
    if original_receipt.is_some_and(InputSubmissionError::blocks_provider_work)
        || work
            .submission_error
            .as_ref()
            .is_some_and(InputSubmissionError::blocks_provider_work)
        || matches!(
            &work.failure,
            OperationError::StorageUncommitted
                | OperationError::Stop(StopError::Domain(_))
        )
    {
        recovery = Recovery::Block(BlockReason::Storage);
    } else if recovery == Recovery::Keep {
        match &work.failure {
            OperationError::InputSend(error)
                if error.primary_failure().is_some_and(|failure| {
                    failure.kind() == forge_provider_api::ProviderErrorKind::Persistence
                }) =>
            {
                recovery = Recovery::Block(BlockReason::Storage);
            }
            OperationError::Reconciliation(error) => {
                recovery = Recovery::unconfirmed_native_failure(error);
            }
            _ => {}
        }
    }
    tracing::warn!(error = %work.failure, ?recovery, "failed input cleanup completed");
    recovery
}

fn cleanup_recovery(
    collection: Result<(), StopError>,
    host: Result<()>,
    abandonment: Result<()>,
    host_collection_unconfirmed: bool,
) -> Recovery {
    let mut recovery = Recovery::Keep;
    if let Err(error) = collection {
        tracing::error!(%error, "native interruption or cleanup failed");
        recovery = match error {
            StopError::Domain(_) => Recovery::Block(BlockReason::Storage),
            StopError::Rejected(_) => Recovery::Keep,
            StopError::Overdue
            | StopError::Uncertain
            | StopError::UncertainProvider(_) => {
                if host_collection_unconfirmed {
                    Recovery::Block(BlockReason::Host)
                } else {
                    Recovery::ReplaceSession
                }
            }
        };
    }
    if let Err(error) = host {
        tracing::error!(%error, "failed to drain stopped host jobs");
        if recovery != Recovery::Block(BlockReason::Storage) {
            recovery = Recovery::Block(BlockReason::Host);
        }
    }
    if let Err(error) = abandonment {
        tracing::error!(%error, "failed to abandon stopped settlement");
        recovery = Recovery::Block(BlockReason::Storage);
    }
    recovery
}
