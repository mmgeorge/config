//! Retain host-issued provider operation identity and explicit interruption authority.
use crate::session::provider::ScopeOwner;

pub(crate) use forge_provider_bindings::operation::{OperationControl, OperationRegistry};
use std::future::Future;

use forge_provider_api::{OperationContext, ProviderError, ProviderOperation};
use std::sync::Arc;

/// Preserve the original host scope and native generation of one operation request.
pub(super) struct OperationTarget {
    pub(super) scope: forge_provider_api::EventScope,
    pub(super) binding: Option<forge_provider_api::BindingId>,
}

/// Register an operation and await its native result.
pub(crate) async fn observe<T>(
    core: &Arc<OperationRegistry>,
    operation: ProviderOperation,
    context: &OperationContext,
    target: forge_provider_api::EventScope,
    binding: Option<forge_provider_api::BindingId>,
    work: impl Future<Output = Result<T, ProviderError>>,
) -> Result<T, ProviderError> {
    observe_owned(
        core,
        operation,
        context,
        OperationTarget {
            scope: target,
            binding,
        },
        work,
    )
    .await
}

/// Register an operation before awaiting its native result.
#[tracing::instrument(
    level = "trace",
    skip_all,
    fields(
        operation_id = context.id().as_str(),
        session_id = target.scope.owner().session_id().as_str(),
        binding_id = target.binding.as_ref().map(|binding| binding.as_str()),
        thread_id = target.scope.thread_id().as_str(),
        turn_id = target.scope.invocation().map(|scope| scope.turn_id.as_str()),
        exchange_id = target.scope.invocation().map(|scope| scope.exchange_id.as_str()),
    )
)]
pub(super) async fn observe_owned<T>(
    core: &Arc<OperationRegistry>,
    operation: ProviderOperation,
    context: &OperationContext,
    target: OperationTarget,
    work: impl Future<Output = Result<T, ProviderError>>,
) -> Result<T, ProviderError> {
    core.register(context.id().clone(), target.scope, target.binding)?;
    trace(operation, work).await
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
