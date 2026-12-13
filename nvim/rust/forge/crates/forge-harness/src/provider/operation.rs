//! Retain host-issued provider operation identity and explicit interruption authority.
use crate::provider::ScopeOwner;

pub(crate) use forge_provider_bridge::operation::{OperationControl, OperationRegistry};
use std::{future::Future, sync::Arc};

use crate::exchange::core_log::{CoreEventLog, CoreOperation, CoreOutcome, CoreRecord};
use forge_provider_api::{
    OperationContext, OperationId, ProviderError, ProviderFailure, ProviderFailureKind,
    ProviderOperation,
};

/// Preserve the original host scope and native generation of one operation request.
pub(super) struct OperationTarget {
    pub(super) scope: forge_provider_api::EventScope,
    pub(super) binding: Option<forge_provider_api::BindingId>,
}

/// Preserve an owned successful result until its caller handles failed completion evidence.
pub(super) struct ObservedResult<T> {
    pub(super) result: Result<T, ProviderError>,
    pub(super) completion_failure: Option<ProviderError>,
}

/// Distinguish first effect admission from observation needed to finish already-owned cleanup.
pub(super) enum ObservationPurpose {
    /// Reject a new effect when required evidence cannot be retained.
    Admission,
    /// Reobserve the original native identity even when logging storage is unavailable.
    RetainedCleanup,
}

/// Record one host observation independently from the adapter's retained native worker.
struct OperationObservation {
    trace: Arc<forge_trace::TraceStore>,
    operation: ProviderOperation,
    id: OperationId,
    target: forge_provider_api::EventScope,
    binding: Option<forge_provider_api::BindingId>,
    responded: bool,
}

#[derive(serde::Serialize)]
struct OperationTrace<'a> {
    operation_id: &'a str,
    operation: ProviderOperation,
    scope: &'a forge_provider_api::EventScope,
    binding_id: Option<&'a forge_provider_api::BindingId>,
}

#[derive(serde::Serialize)]
struct CompletionTrace<'a> {
    #[serde(flatten)]
    identity: OperationTrace<'a>,
    success: bool,
    kind: Option<ProviderFailureKind>,
    terminal_inventory_error: Option<forge_provider_api::terminal::TerminalInventoryError>,
    phase: Option<forge_provider_api::ProviderPhase>,
    disposition: Option<forge_provider_api::FailureDisposition>,
}

impl Drop for OperationObservation {
    /// Record a detached waiter without interpreting disposal as native cancellation.
    fn drop(&mut self) {
        if !self.responded {
            self.trace.record(
                self.target.owner().session_id().as_str(),
                "provider.operation.observation_detached",
                OperationTrace {
                    operation_id: self.id.as_str(),
                    operation: self.operation,
                    scope: &self.target,
                    binding_id: self.binding.as_ref(),
                },
            );
        }
    }
}

/// Correlate a retained operation's host waiter without logging its input or native payloads.
/// A timeout response may leave native cleanup pending; its typed disposition remains visible.
pub(crate) async fn observe<T>(
    trace: Arc<forge_trace::TraceStore>,
    core: &CoreEventLog,
    operation: ProviderOperation,
    context: &OperationContext,
    target: forge_provider_api::EventScope,
    binding: Option<forge_provider_api::BindingId>,
    work: impl Future<Output = Result<T, ProviderError>>,
) -> Result<T, ProviderError> {
    let observed = observe_owned(
        trace,
        core,
        operation,
        context,
        OperationTarget {
            scope: target,
            binding,
        },
        ObservationPurpose::Admission,
        work,
    )
    .await;
    match (observed.result, observed.completion_failure) {
        (result, None) => result,
        (Ok(_), Some(error)) => Err(error),
        (Err(primary), Some(secondary)) => Err(ProviderError::Combined {
            primary: Box::new(primary),
            secondary: vec![secondary],
        }),
    }
}

/// Retain owned native output alongside metadata failure so open cannot lose its sole stream.
pub(super) async fn observe_owned<T>(
    trace: Arc<forge_trace::TraceStore>,
    core: &CoreEventLog,
    operation: ProviderOperation,
    context: &OperationContext,
    target: OperationTarget,
    purpose: ObservationPurpose,
    work: impl Future<Output = Result<T, ProviderError>>,
) -> ObservedResult<T> {
    let OperationTarget {
        scope: target,
        binding,
    } = target;
    if let Err(error) =
        core.operations()
            .register(context.id().clone(), target.clone(), binding.clone())
    {
        return ObservedResult {
            result: Err(error),
            completion_failure: None,
        };
    }
    let identity = CoreOperation::Provider {
        id: context.id().clone(),
        kind: operation,
        binding: binding.clone(),
        scope: target.clone(),
        invocation: target.invocation().cloned().map(Box::new),
    };
    let start_failure = core
        .append(
            target.owner().session_id().as_str(),
            CoreRecord::OperationStarted {
                operation: identity.clone(),
            },
        )
        .err();
    if start_failure.is_some()
        && matches!(purpose, ObservationPurpose::Admission)
        && !matches!(
            operation,
            ProviderOperation::TurnInterrupt
                | ProviderOperation::ThreadClose
                | ProviderOperation::Shutdown
                | ProviderOperation::TerminalTerminate
        )
    {
        return ObservedResult {
            result: Err(persistence_failure(
                operation,
                forge_provider_api::FailureDisposition::Unchanged,
            )),
            completion_failure: None,
        };
    }
    trace.record(
        target.owner().session_id().as_str(),
        "provider.operation.started",
        OperationTrace {
            operation_id: context.id().as_str(),
            operation,
            scope: &target,
            binding_id: binding.as_ref(),
        },
    );
    let mut observation = OperationObservation {
        trace,
        operation,
        id: context.id().clone(),
        target,
        binding,
        responded: false,
    };
    let dispatch = observation.trace.dispatch();
    let owner = observation.target.owner();
    let span = tracing::dispatcher::with_default(&dispatch, || {
        tracing::info_span!(
            "provider.operation", session_id = owner.session_id().as_str(),
            operation_id = observation.id.as_str(), operation = ?operation,
        )
    });
    let result = {
        use tracing::{Instrument, instrument::WithSubscriber};
        work.instrument(span).with_subscriber(dispatch).await
    };
    let failure = result
        .as_ref()
        .err()
        .and_then(ProviderError::primary_failure)
        .copied();
    let kind = result
        .as_ref()
        .err()
        .map(|error| super::lifecycle_error::diagnostic(operation, error).kind());
    tracing::dispatcher::with_default(&observation.trace.dispatch(), || {
        let owner = observation.target.owner();
        let session_id = owner.session_id().as_str();
        if let Some(kind) = kind {
            tracing::error!(target: "forge::provider", event_name = "provider.operation.failed",
                session_id, operation_id = observation.id.as_str(), operation = ?operation, kind = ?kind);
        } else if matches!(
            operation,
            ProviderOperation::ThreadOpen
                | ProviderOperation::ThreadConfigure
                | ProviderOperation::ThreadFork
                | ProviderOperation::ThreadCompact
                | ProviderOperation::ThreadClose
                | ProviderOperation::TurnStart
                | ProviderOperation::TurnInterrupt
                | ProviderOperation::Shutdown
        ) {
            tracing::info!(target: "forge::provider", event_name = "provider.operation.finished",
                session_id, operation_id = observation.id.as_str(), operation = ?operation);
        }
    });
    let outcome = match (failure, kind) {
        (Some(failure), _) => CoreOutcome::ProviderFailed { failure },
        (None, Some(kind)) => CoreOutcome::ProviderReason { kind },
        (None, None) => CoreOutcome::Succeeded,
    };
    let completion_log_failure = core
        .append(
            observation.target.owner().session_id().as_str(),
            CoreRecord::OperationCompleted {
                operation: identity,
                outcome,
            },
        )
        .err();
    let completion_failure = start_failure.or(completion_log_failure).map(|_| {
        persistence_failure(
            operation,
            match operation {
                ProviderOperation::TurnStart
                | ProviderOperation::TurnSteer
                | ProviderOperation::InputRetract
                | ProviderOperation::ThreadRewind
                | ProviderOperation::ThreadFork
                | ProviderOperation::ThreadCompact
                | ProviderOperation::TurnInterrupt
                | ProviderOperation::TerminalTerminate => {
                    forge_provider_api::FailureDisposition::Uncertain
                }
                ProviderOperation::ThreadOpen
                | ProviderOperation::ThreadConfigure
                | ProviderOperation::ThreadClose
                | ProviderOperation::Shutdown => {
                    forge_provider_api::FailureDisposition::Invalidated
                }
                ProviderOperation::Inspect
                | ProviderOperation::UsageRead
                | ProviderOperation::ModelList
                | ProviderOperation::SkillList
                | ProviderOperation::McpList
                | ProviderOperation::GetTodos
                | ProviderOperation::TerminalList => {
                    forge_provider_api::FailureDisposition::Unchanged
                }
            },
        )
    });
    observation.trace.record(
        observation.target.owner().session_id().as_str(),
        "provider.operation.completed",
        CompletionTrace {
            identity: OperationTrace {
                operation_id: observation.id.as_str(),
                operation,
                scope: &observation.target,
                binding_id: observation.binding.as_ref(),
            },
            success: result.is_ok(),
            kind,
            terminal_inventory_error: failure.and_then(ProviderFailure::terminal_inventory_error),
            phase: failure.map(ProviderFailure::phase),
            disposition: failure.map(ProviderFailure::disposition),
        },
    );
    observation.responded = true;
    ObservedResult {
        result,
        completion_failure,
    }
}

/// Classify metadata loss without copying SQLite text or claiming native non-consumption.
fn persistence_failure(
    operation: ProviderOperation,
    disposition: forge_provider_api::FailureDisposition,
) -> ProviderError {
    ProviderFailure::new(operation, ProviderFailureKind::Persistence)
        .at_phase(forge_provider_api::ProviderPhase::Persistence, disposition)
        .into()
}
