//! Apply stop wakes for the session loop.

use super::super::editor_updates::{send_command_events, send_updates};
use super::super::*;
use crate::session::EditorUpdate;
use crate::session::exchange::StopUpdate;
use crate::session::input::submissions::InputSubmissionError;

impl SessionLoop {
    /// Apply the next cleanup result for a command that stopped its provider work.
    pub(in crate::session::run) async fn finish_stopped_command(
        &mut self,
        env: &SessionContext,
        step: u64,
        finished: Result<StoppedCommand, tokio::task::JoinError>,
    ) {
        match finished {
            Ok(StoppedCommand {
                command_id,
                mut work,
                result,
            }) => {
                let collection = self
                    .apply_provider_stop(env, step, &mut work, result, true)
                    .await
                    .map(|events| send_command_events(events, &env.services, step, &command_id));
                let action = self.finish_stopped_work(env, &mut work, collection).await;
                self.recover_after_failure(env, step, FailedWork::Unknown, action);
            }
            Err(error) => {
                tracing::error!(%error, "stop collection worker failed");
                self.stop_worker_failed(env, step);
            }
        }
    }

    /// Apply the next cleanup result for a stopped input send.
    pub(in crate::session::run) async fn finish_stopped_input(
        &mut self,
        env: &SessionContext,
        step: u64,
        finished: Result<StoppedInput, tokio::task::JoinError>,
    ) {
        let SessionContext {
            session_id,
            services,
            ..
        } = env;
        match finished {
            Ok(StoppedInput { mut input, result }) => {
                let collection = self
                    .apply_provider_stop(env, step, &mut input.work, result, input.stops_request)
                    .await
                    .map(|events| {
                        if let Err(error) = services.editor.send_batch(events) {
                            tracing::warn!(session_id, step, revision = input.input.revision, %error, "could not send input stop events");
                        }
                    });
                let action = self
                    .finish_stopped_work(env, &mut input.work, collection)
                    .await;
                input.provider_permit.take();
                let action = input_action(&input, action);
                self.recover_after_failure(env, step, FailedWork::Unknown, action);
            }
            Err(error) => {
                tracing::error!(%error, "input stop collection worker failed");
                self.stop_worker_failed(env, step);
            }
        }
    }

    /// Record an unfinished close, release the locks and choose how to recover.
    async fn finish_stopped_work(
        &mut self,
        env: &SessionContext,
        work: &mut StoppedWork,
        collection: Result<(), StopError>,
    ) -> FailureAction {
        let close = work.record_unfinished_close(&mut *env.live.lock().await);
        work.release_guards();
        cleanup_action(collection, close, work.host_cleanup_unconfirmed())
    }

    /// Save late results and release a turn waiting for its provider stop.
    async fn apply_provider_stop(
        &mut self,
        env: &SessionContext,
        step: u64,
        work: &mut StoppedWork,
        native: Result<(), crate::session::provider::ProviderError>,
        stops_request: bool,
    ) -> Result<Vec<EditorUpdate>, StopError> {
        let updates = work.save_results(&mut *env.live.lock().await, &env.services);
        let write_error = match updates {
            Ok(updates) => {
                send_updates(&mut self.queue.commands, updates, &env.services, step).await;
                None
            }
            Err(error) => Some(error),
        };
        // The turn must settle before provider recovery can start, including after a failed stop.
        if stops_request && let Some(turn) = self.running_input.as_mut() {
            let signal = if native.is_ok() && write_error.is_none() {
                work.confirmed_event()
            } else {
                ExchangeEvent::Stop(StopUpdate::Failed)
            };
            turn.stop_events.push_back(signal);
        }
        collection_result(native, write_error)?;
        let mut live = env.live.lock().await;
        work.finish_collection(&mut live)
    }

    fn stop_worker_failed(&mut self, env: &SessionContext, step: u64) {
        if let Some(turn) = self.running_input.as_mut() {
            turn.stop_events
                .push_back(ExchangeEvent::Stop(StopUpdate::Failed));
        }
        self.recover_after_failure(
            env,
            step,
            FailedWork::Unknown,
            FailureAction::ReplaceSession,
        );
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
        (Err(native), Some(cleanup)) => {
            Err(StopError::UncertainProvider(native.with_source(cleanup)))
        }
        (Err(native), None) => Err(StopError::UncertainProvider(native)),
        (Ok(()), Some(cleanup)) => Err(cleanup),
        (Ok(()), None) => Ok(()),
    }
}

fn input_action(input: &InputCleanup, mut action: FailureAction) -> FailureAction {
    let original_receipt = match &input.failure {
        OperationError::Domain(error) => error
            .chain()
            .find_map(|cause| cause.downcast_ref::<InputSubmissionError>()),
        _ => None,
    };
    if original_receipt.is_some_and(InputSubmissionError::blocks_provider_work)
        || input
            .submission_error
            .as_ref()
            .is_some_and(InputSubmissionError::blocks_provider_work)
        || matches!(
            &input.failure,
            OperationError::StorageUncommitted | OperationError::Stop(StopError::Domain(_))
        )
    {
        action = FailureAction::Block(BlockReason::Storage);
    } else if action == FailureAction::Keep {
        match &input.failure {
            OperationError::Reconciliation(error) => {
                action = FailureAction::unconfirmed_native_failure(error);
            }
            _ => {}
        }
    }
    tracing::warn!(error = %input.failure, recovery = ?action, "failed input cleanup completed");
    action
}

fn cleanup_action(
    collection: Result<(), StopError>,
    close: Result<()>,
    host_unconfirmed: bool,
) -> FailureAction {
    let mut action = FailureAction::Keep;
    if let Err(error) = collection {
        tracing::error!(%error, "native interruption or cleanup failed");
        action = match error {
            StopError::Domain(_) => FailureAction::Block(BlockReason::Storage),
            StopError::Rejected(_) => FailureAction::Keep,
            StopError::Overdue | StopError::Uncertain | StopError::UncertainProvider(_) => {
                if host_unconfirmed {
                    FailureAction::Block(BlockReason::Host)
                } else {
                    FailureAction::ReplaceSession
                }
            }
        };
    }
    if let Err(error) = close {
        tracing::error!(%error, "could not record the unfinished exchange close");
        action = FailureAction::Block(BlockReason::Storage);
    }
    action
}
