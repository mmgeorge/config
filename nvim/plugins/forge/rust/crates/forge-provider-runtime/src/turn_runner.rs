//! Retain native result, provider collection, and sole lifecycle publication together.

use crate::error::now_ms;
use async_trait::async_trait;
use forge_provider_api::{
    CompletedTurn, FailureDisposition, NativeTurnStart, ProviderError, ProviderEventSink,
    ProviderFailure, ProviderFailureKind, ProviderOperation, ProviderPhase, TurnAddress,
    TurnResult,
};
use futures_util::FutureExt;
use std::sync::Arc;
use tokio::sync::Mutex;
use tracing::Instrument;

use crate::retained_task::RetainedTask;

/// Keep protocol-specific work and collection behind one retained native owner.
#[async_trait]
pub trait NativeTurnDriver: Send + Sync + 'static {
    /// Drain admitted native activity and end foreground items before returning the authoritative result.
    async fn run(&self, start: NativeTurnStart) -> Result<TurnResult, ProviderError>;
    /// Request native interruption without assigning a replacement terminal outcome.
    async fn interrupt(&self) -> Result<(), ProviderError>;
    /// Join original foreground resources; preserve unfinished ownership when collection fails.
    async fn collect(&self) -> Result<(), ProviderError>;
}

/// Own the same native worker and collection across dropped or repeated result waits.
pub struct RetainedTurn {
    driver: Arc<dyn NativeTurnDriver>,
    worker: RetainedTask<CompletedTurn>,
    start: NativeTurnStart,
    native_result: Arc<Mutex<Option<Result<TurnResult, ProviderError>>>>,
}

impl RetainedTurn {
    /// Create the sole retained run, collection, and ordered publication worker.
    pub fn spawn(
        driver: Arc<dyn NativeTurnDriver>,
        sink: ProviderEventSink,
        address: TurnAddress,
    ) -> Result<Self, ProviderError> {
        let span = turn_span(&sink, &address);
        Ok(Self::spawn_owned(
            driver,
            sink.turn_publisher(address)?,
            span,
        ))
    }

    /// Retain an explicitly observed child's independent foreground work on its original binding.
    pub fn spawn_observed(
        driver: Arc<dyn NativeTurnDriver>,
        sink: ProviderEventSink,
        address: TurnAddress,
    ) -> Result<Self, ProviderError> {
        let span = turn_span(&sink, &address);
        Ok(Self::spawn_owned(
            driver,
            sink.observed_turn_publisher(address)?,
            span,
        ))
    }

    /// Spawn one lifecycle worker after its original publication authority has been validated.
    fn spawn_owned(
        driver: Arc<dyn NativeTurnDriver>,
        publisher: forge_provider_api::TurnPublisher,
        span: tracing::Span,
    ) -> Self {
        let start = publisher.start_handle();
        let owned_start = start.clone();
        let native_result = Arc::new(Mutex::new(None));
        let retained = native_result.clone();
        let owned_driver = driver.clone();
        let work = async move {
            // Retain native evidence before entering provider-owned collection.
            let result = std::panic::AssertUnwindSafe(owned_driver.run(owned_start))
                .catch_unwind()
                .await
                .unwrap_or_else(|_| Err(runtime_failure(ProviderPhase::Observation)));
            tracing::trace!(
                target: "forge::record",
                event_name = "adapter.turn.native_result",
                outcome = match result.as_ref().map(TurnResult::outcome) {
                    Ok(forge_provider_api::turn::TurnOutcome::Unknown) => "unknown",
                    Ok(forge_provider_api::turn::TurnOutcome::Interrupted) => "interrupted",
                    Ok(forge_provider_api::turn::TurnOutcome::Completed { .. }) => "completed",
                    Ok(forge_provider_api::turn::TurnOutcome::Failed { .. }) => "failed",
                    Err(_) => "unavailable",
                },
            );
            *retained.lock().await = Some(result.clone());
            publisher.native_ended().await;

            // Collect the same resources even when observation failed or panicked.
            let collected = std::panic::AssertUnwindSafe(owned_driver.collect())
                .catch_unwind()
                .await
                .unwrap_or_else(|_| Err(runtime_failure(ProviderPhase::Collection)));
            tracing::trace!(
                target: "forge::record",
                event_name = "adapter.turn.collection",
                succeeded = collected.is_ok(),
                kind = collected.as_ref().err().and_then(ProviderError::primary_failure)
                    .map(|failure| tracing::field::debug(failure.kind())),
            );
            if let Err(error) = collected {
                let original = match result {
                    Ok(_) => error,
                    Err(primary) => ProviderError::Combined {
                        primary: Box::new(primary),
                        secondary: vec![error],
                    },
                };
                publisher
                    .unavailable_with_cause(
                        normalized_failure(&original, ProviderPhase::Collection),
                        &original,
                    )
                    .await;
                return Err(original);
            }
            let result = match result {
                Ok(result) => result,
                Err(error) => {
                    let started = publisher.has_started().await;
                    if started || invalidates_binding(&error) {
                        publisher
                            .unavailable_with_cause(
                                normalized_failure(&error, ProviderPhase::Observation),
                                &error,
                            )
                            .await;
                    }
                    if !started {
                        publisher.not_started(error.clone());
                    }
                    return Err(error);
                }
            };

            // Publish only the retained native result after foreground ownership is collected.
            let collected_at_ms = now_ms();
            publisher.completed(result, collected_at_ms).await
        };
        let worker = RetainedTask::new(
            ProviderOperation::TurnStart,
            tokio::spawn(work.instrument(span)),
        );
        Self {
            driver,
            worker,
            start,
            native_result,
        }
    }

    /// Observe positive native start or preserve the original definitive pre-start operation error.
    pub async fn started(&self) -> Result<(), ProviderError> {
        tokio::select! {
            biased;
            () = self.start.wait_observed() => Ok(()),
            result = self.worker.join() => {
                if self.start.is_observed() { Ok(()) } else { result.map(|_| ()) }
            },
        }
    }

    /// Observe the same completed turn without cancelling its worker when the waiter drops.
    pub async fn join(&self) -> Result<CompletedTurn, ProviderError> {
        self.worker.join().await
    }

    /// Request interruption of only this retained native driver.
    pub async fn interrupt(&self) -> Result<(), ProviderError> {
        self.driver.interrupt().await
    }

    /// Check whether the retained publication worker has completed.
    pub fn is_finished(&self) -> bool {
        self.worker.is_finished()
    }

    /// Get native evidence retained before any subsequent cleanup or publication failure.
    pub async fn native_result(&self) -> Option<Result<TurnResult, ProviderError>> {
        self.native_result.lock().await.clone()
    }
}

/// Classify a turn's settlement for the interrupt that waited on it.
///
/// An interrupt succeeds when the turn left no native work running. A turn that completed, ended
/// as cancelled, or was cancelled before dispatch meets that: a pre-dispatch cancellation wrote
/// nothing to the provider, so no native turn exists to stop. The host retires a prepared
/// submission before it interrupts the turn, so the journal refuses the adapter's own rejection
/// record and the turn settles as `OperationAndCleanupFailed`; that refusal leaves the binding unchanged
/// and is not an interrupt failure. Every other settlement stays the interrupt's error.
pub fn interrupt_outcome<Settled>(
    settlement: Result<Settled, ProviderError>,
) -> Result<(), ProviderError> {
    match settlement {
        Ok(_) => Ok(()),
        Err(error) if left_no_native_work(&error) => Ok(()),
        Err(error) => Err(error),
    }
}

fn turn_span(sink: &ProviderEventSink, address: &TurnAddress) -> tracing::Span {
    tracing::trace_span!(
        target: "forge::record",
        "native_turn",
        session_id = address.scope.thread_id.host_parts().ok().map(|(session, _)| session).as_deref(),
        exchange_id = address.scope.exchange_id.as_str(),
        turn_id = address.turn_id.as_str(),
        binding_id = sink.binding_id().as_str(),
    )
}

/// Identify a settlement whose turn stopped cleanly or never reached the provider.
fn left_no_native_work(error: &ProviderError) -> bool {
    match error {
        ProviderError::OperationAndCleanupFailed { cause, cleanup } => {
            cause.is_clean_cancellation() && !invalidates_binding(cleanup)
        }
        error => error.is_clean_cancellation(),
    }
}

/// Preserve explicit invalidation while leaving ordinary pre-start operation errors local.
fn invalidates_binding(error: &ProviderError) -> bool {
    match error {
        ProviderError::Failure { failure, .. } => {
            failure.disposition() == FailureDisposition::Invalidated
        }
        ProviderError::Delivery(_)
        | ProviderError::Contract(_)
        | ProviderError::Execution(_)
        | ProviderError::Cleanup(_) => true,
        ProviderError::Combined { primary, secondary } => {
            invalidates_binding(primary) || secondary.iter().any(invalidates_binding)
        }
        ProviderError::InputNotConsumed(Some(cause))
        | ProviderError::WithSource { error: cause, .. } => invalidates_binding(cause),
        ProviderError::OperationAndCleanupFailed { cause, cleanup } => {
            invalidates_binding(cause) || invalidates_binding(cleanup)
        }
        ProviderError::RuntimeVersion(_)
        | ProviderError::RuntimeLaunch { .. }
        | ProviderError::Unsupported(_)
        | ProviderError::InputNotConsumed(None)
        | ProviderError::MutationUnconfirmed
        | ProviderError::Cancelled
        | ProviderError::Interrupted
        | ProviderError::Retryable(_) => false,
    }
}

/// Preserve an existing typed failure and normalize nonfailure operation errors at this boundary.
fn normalized_failure(error: &ProviderError, phase: ProviderPhase) -> ProviderFailure {
    match error.primary_cause() {
        ProviderError::Failure { failure, .. } => *failure,
        ProviderError::Combined { .. }
        | ProviderError::WithSource { .. }
        | ProviderError::InputNotConsumed(Some(_))
        | ProviderError::OperationAndCleanupFailed { .. } => {
            unreachable!("primary cause unwraps preparation and combined errors")
        }
        ProviderError::Execution(fault) => {
            ProviderFailure::new(ProviderOperation::TurnStart, fault.provider_kind())
                .at_phase(phase, FailureDisposition::Invalidated)
        }
        ProviderError::Delivery(_) | ProviderError::Contract(_) | ProviderError::Cleanup(_) => {
            ProviderFailure::new(ProviderOperation::TurnStart, ProviderFailureKind::Protocol)
                .at_phase(phase, FailureDisposition::Invalidated)
        }
        ProviderError::RuntimeVersion(_)
        | ProviderError::RuntimeLaunch { .. }
        | ProviderError::Unsupported(_)
        | ProviderError::InputNotConsumed(None)
        | ProviderError::MutationUnconfirmed
        | ProviderError::Cancelled
        | ProviderError::Interrupted
        | ProviderError::Retryable(_) => {
            ProviderFailure::new(ProviderOperation::TurnStart, ProviderFailureKind::Runtime)
                .at_phase(phase, FailureDisposition::Invalidated)
        }
    }
}

/// Normalize panics without exposing native panic text through the provider boundary.
fn runtime_failure(phase: ProviderPhase) -> ProviderError {
    ProviderFailure::new(ProviderOperation::TurnStart, ProviderFailureKind::Runtime)
        .at_phase(phase, FailureDisposition::Invalidated)
        .into()
}
