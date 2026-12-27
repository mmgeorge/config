//! Interrupt an invocation and account for its accepted input and pending callbacks.

use std::sync::Arc;

use forge_provider_api::{BindingId, EventSequence, InvocationScope, error::combine_errors};
use tokio::sync::watch;

use super::super::{
    NativeInterrupt, operation,
    turn_callbacks::TurnCallbacks,
};
use super::{
    OperationControl, Provider, ProviderError, ProviderOperation, ThreadScope,
    collect_turn_callbacks,
};

/// Interrupt natively and join local callbacks, then apply the events the turn published.
/// `read_reply` gives the last event to wait for, if the provider knew the invocation.
pub(super) async fn request(
    provider: &Provider,
    binding: &BindingId,
    scope: &InvocationScope,
    callbacks: Option<Arc<TurnCallbacks>>,
    progress: Option<watch::Sender<NativeInterrupt>>,
    read_reply: impl FnOnce(
        Result<EventSequence, ProviderError>,
    ) -> Result<Option<EventSequence>, ProviderError>,
) -> Result<(), ProviderError> {
    let control = OperationControl::cancellation_collection()?;
    if let Some(progress) = &progress {
        progress.send_replace(NativeInterrupt::Pending {
            scope: scope.clone(),
            started_at: tokio::time::Instant::now(),
        });
    }
    let native = operation::run(
        ProviderOperation::TurnInterrupt,
        &control.context(),
        scope.clone().into(),
        Some(binding.clone()),
        provider.binding_collection.session(binding).turn_interrupt(
            control.context(),
            forge_provider_api::CancelRequest {
                scope: scope.clone(),
            },
        ),
    )
    .await;
    let native = read_reply(native);
    if let Some(progress) = progress {
        progress.send_replace(NativeInterrupt::Answered {
            scope: scope.clone(),
            result: native.as_ref().map(|_| ()).map_err(Clone::clone),
        });
    }
    let collected = collect_turn_callbacks(callbacks).await;
    let native = match native {
        Ok(Some(watermark)) => provider.wait_watermark(&scope.thread(), watermark).await,
        native => native.map(drop),
    };
    combine_errors([native, collected].into_iter().filter_map(Result::err))
}

/// Resolve only the original invocation's immutable binding and native registration capability.
pub(super) async fn invocation_registration(
    provider: &Provider,
    scope: &forge_provider_api::InvocationScope,
) -> Result<
    (
        forge_provider_api::TurnRegistrationReader,
        forge_provider_api::TurnId,
    ),
    ProviderError,
> {
    let rejected =
        || ProviderError::Execution(forge_provider_api::ExecutionError::ownership_conflict());
    let thread = provider
        .threads
        .lock()
        .await
        .get(&scope.thread())
        .cloned()
        .ok_or_else(rejected)?;
    let callbacks = thread
        .turn_callbacks
        .lock()
        .await
        .get(&scope.turn_id)
        .cloned()
        .ok_or_else(rejected)?;
    let binding = callbacks.binding_for(scope)?;
    let bound = thread
        .open_binding
        .get()
        .filter(|bound| &bound.binding.id == binding)
        .ok_or_else(rejected)?;
    let address = bound
        .registrations
        .registered_turn(&scope.turn_id)
        .ok_or_else(rejected)?;
    if address.scope != *scope || !scope.matches_turn(&address.thread_id, &address.turn_id) {
        return Err(rejected());
    }
    Ok((bound.registrations.clone(), scope.turn_id.clone()))
}
