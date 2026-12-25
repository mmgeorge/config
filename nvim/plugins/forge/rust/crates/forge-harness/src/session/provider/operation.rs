//! Retain host-issued provider operation identity and explicit interruption authority.
use crate::session::provider::ThreadScope;

pub(crate) use forge_provider_bindings::operation::{OperationControl, OperationRegistry};
use std::future::Future;

use forge_provider_api::{OperationContext, ProviderError, ProviderOperation};

/// Register an operation before awaiting its native result.
#[tracing::instrument(
    level = "trace",
    skip_all,
    fields(
        operation_id = context.id().as_str(),
        session_id = scope.thread().session_id().as_str(),
        binding_id = binding.as_ref().map(|binding| binding.as_str()),
        thread_id = scope.thread_id().as_str(),
        turn_id = scope.invocation().map(|scope| scope.turn_id.as_str()),
        exchange_id = scope.invocation().map(|scope| scope.exchange_id.as_str()),
    )
)]
pub(crate) async fn run<T>(
    core: &OperationRegistry,
    operation: ProviderOperation,
    context: &OperationContext,
    scope: forge_provider_api::EventScope,
    binding: Option<forge_provider_api::BindingId>,
    work: impl Future<Output = Result<T, ProviderError>>,
) -> Result<T, ProviderError> {
    core.register(context.id().clone(), scope, binding)?;
    trace(operation, work).await
}

/// Shut down the instance with a fresh deadline or confirm that recovery has already retired it.
pub(super) async fn shutdown_instance(
    instance: &forge_provider_api::registry::ProviderLease,
) -> Result<(), ProviderError> {
    if instance.invalidated() {
        return instance.confirm_recovery().await;
    }
    let context = OperationControl::fresh(ProviderOperation::Shutdown)?.context();
    trace(
        ProviderOperation::Shutdown,
        instance.shutdown_instance(context),
    )
    .await
}

/// Record the operation outcome without requiring either protocol body to implement Debug.
pub(super) async fn trace<T>(
    operation: ProviderOperation,
    work: impl Future<Output = Result<T, ProviderError>>,
) -> Result<T, ProviderError> {
    tracing::trace!(
        event_name = "adapter.request",
        direction = "outgoing",
        ?operation
    );
    let started = std::time::Instant::now();
    let result = work.await;
    let duration_ms = started.elapsed().as_millis() as u64;
    let succeeded = result.is_ok();
    let error = result.as_ref().err().map(tracing::field::display);
    match operation {
        ProviderOperation::ThreadOpen
        | ProviderOperation::TurnStart
        | ProviderOperation::TurnInterrupt
        | ProviderOperation::Shutdown
        | ProviderOperation::ThreadClose => tracing::info!(
            event_name = "adapter.response",
            ?operation,
            direction = "incoming",
            succeeded,
            error,
            duration_ms,
        ),
        _ => tracing::trace!(
            event_name = "adapter.response",
            ?operation,
            direction = "incoming",
            succeeded,
            error,
            duration_ms,
        ),
    }
    result
}
