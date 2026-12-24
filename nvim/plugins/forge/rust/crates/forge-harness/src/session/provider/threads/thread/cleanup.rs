//! Keep thread close failures and release waiting turns after cleanup.

use std::sync::Arc;

use forge_provider_api::error::{
    ObservationCleanupError, ProviderCleanupError, ProviderOperation,
};
use forge_provider_api::{ExecutionError, ProviderError};
use tokio::sync::oneshot;
use tokio::task::JoinSet;

use super::NativeReady;
use crate::session::provider::threads::EventQueue;
use crate::session::provider::{EventScope, HarnessEvent, HostEvent, Provider, ThreadIdentity};

#[derive(Default)]
pub(super) struct ThreadCleanup {
    task: JoinSet<ObservationCleanupError>,
    failure: Option<ExecutionError>,
    cleanup_error: Option<Arc<ObservationCleanupError>>,
    pending_errors: Vec<ProviderError>,
    failed_reply: Option<oneshot::Sender<Result<NativeReady, ProviderError>>>,
    reply_cause: Option<ProviderError>,
}

impl ThreadCleanup {
    /// Check whether the thread has a retained failure.
    pub(super) fn failed(&self) -> bool {
        self.failure.is_some()
    }

    pub(super) fn pending(&self) -> bool {
        !self.task.is_empty()
    }

    /// Close the failed binding while the event loop keeps draining native output.
    pub(super) fn start(
        &mut self,
        provider: Arc<Provider>,
        thread: ThreadIdentity,
        events: &Arc<EventQueue>,
        failure: ExecutionError,
        cause: Option<ProviderError>,
        reply: Option<oneshot::Sender<Result<NativeReady, ProviderError>>>,
    ) {
        debug_assert!(!self.failed());
        self.failure = Some(failure.clone());
        self.task.spawn(close_failed_binding(
            provider,
            thread,
            events.clone(),
            failure.clone(),
            cause.clone(),
        ));
        events.fail(failure);
        self.failed_reply = reply;
        self.reply_cause = cause;
    }

    /// Keep later failures out of the primary observation.
    pub(super) fn append_error(&mut self, error: ProviderError) {
        if let Some(report) = &mut self.cleanup_error {
            Arc::make_mut(report).record_collection_failure(collection_error(error));
        } else {
            self.pending_errors.push(error);
        }
    }

    /// Report a failure from a task collected after the observation loop has stopped.
    pub(super) fn collection_failed(&mut self, error: ProviderError, events: &EventQueue) {
        let failure = self.failure.get_or_insert(ExecutionError::ResultUnconfirmed);
        let report = self.cleanup_error.get_or_insert_with(|| {
            Arc::new(ObservationCleanupError::new(failure.clone(), None, None, None))
        });
        let report = Arc::make_mut(report);
        report.record_collection_failure(collection_error(error));
        for error in self.pending_errors.drain(..) {
            report.record_collection_failure(collection_error(error));
        }
        events.fail(failure.clone());
    }

    /// Resolve waiting turns once the provider has finished closing.
    pub(super) async fn finish(&mut self, thread: &ThreadIdentity, events: &EventQueue) {
        let Some(result) = self.task.join_next().await else {
            return;
        };
        let mut report = match result {
            Ok(report) => report,
            Err(error) => self.failed_cleanup_task(&error),
        };
        let additional = std::mem::take(&mut self.pending_errors);
        if !report.collected() {
            for error in &additional {
                report.record_collection_failure(collection_error(error.clone()));
            }
            report_cleanup_failure(thread, events);
        }
        let report = Arc::new(report);
        if !report.collected() {
            self.cleanup_error = Some(report.clone());
        }
        if let Some(reply) = self.failed_reply.take() {
            let error = if report.collected() {
                let primary = self.reply_cause.take().unwrap_or_else(|| {
                    ProviderError::Execution(report.observation().clone())
                });
                if additional.is_empty() {
                    primary
                } else {
                    ProviderError::Combined {
                        primary: Box::new(primary),
                        secondary: additional,
                    }
                }
            } else {
                ProviderError::Cleanup(report)
            };
            let _ = reply.send(Err(error));
        }
    }

    /// Close the event queue and retain any cleanup failure for retry.
    pub(super) fn close_events(
        self,
        events: &EventQueue,
        binding_lost: bool,
    ) -> Result<(), Arc<ObservationCleanupError>> {
        if binding_lost || self.failed() {
            events.close();
        } else {
            events.close_collected();
        }
        if let Some(report) = self.cleanup_error {
            return Err(report);
        }
        Ok(())
    }

    fn failed_cleanup_task(&self, error: &tokio::task::JoinError) -> ObservationCleanupError {
        let error = crate::session::provider::lifecycle_error::classify_source(
            ProviderOperation::ThreadClose,
            error,
        );
        let report = ObservationCleanupError::new(
            self.failure.clone().unwrap_or(ExecutionError::EventStreamClosed),
            None,
            None,
            Some(collection_error(error)),
        );
        match &self.reply_cause {
            Some(cause) => report.with_origin(cause.clone()),
            None => report,
        }
    }
}

/// Collect a failed binding without replaying its invocation.
pub(super) async fn close_failed_binding(
    provider: Arc<Provider>,
    thread: ThreadIdentity,
    events: Arc<EventQueue>,
    failure: ExecutionError,
    cause: Option<ProviderError>,
) -> ObservationCleanupError {
    let result = if provider.session_lost() {
        provider.await_disposal().await
    } else {
        provider.close_binding_before_shutdown(&thread).await.and_then(|binding| {
            if let Some(binding) = binding {
                events.record_retired_binding(binding)?;
            }
            Ok(())
        })
    };
    let report = ObservationCleanupError::new(
        failure,
        None,
        None,
        result.err().map(collection_error),
    );
    match cause {
        Some(cause) => report.with_origin(cause),
        None => report,
    }
}

fn collection_error(error: ProviderError) -> ProviderCleanupError {
    ProviderCleanupError::Failed(Box::new(error))
}

fn report_cleanup_failure(thread: &ThreadIdentity, events: &EventQueue) {
    let _ = events.push(HarnessEvent::Host {
        scope: EventScope::Binding { thread_id: thread.clone().into() },
        event: HostEvent::Failure {
            failure: forge_provider_api::ProviderOperationError::new(
                ProviderOperation::ThreadClose,
                forge_provider_api::ProviderErrorKind::Runtime,
            )
            .at_phase(
                forge_provider_api::ProviderPhase::Collection,
                forge_provider_api::FailureDisposition::Uncertain,
            ),
            message: forge_provider_api::SanitizedMessage::new("Provider observation cleanup failed")
                .expect("static diagnostic is nonempty"),
        },
    });
}
