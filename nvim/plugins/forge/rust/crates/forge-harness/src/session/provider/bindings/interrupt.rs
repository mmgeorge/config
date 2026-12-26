//! Interrupt an invocation and account for its accepted input and pending callbacks.

use std::sync::Arc;

use forge_provider_api::{BindingId, EventSequence, InvocationScope, error::combine_errors};
use tokio::sync::watch;

use super::super::{
    NativeInterrupt, operation,
    turn_callbacks::{NativeInputAdmission, TurnCallbacks},
};
use super::{
    OperationControl, Provider, ProviderError, ProviderErrorKind, ProviderOperation, ThreadScope,
    collect_turn_callbacks, failure,
};

impl Provider {
    /// Interrupt an invocation that the provider may have received.
    /// The session waits for native settlement and local callback cleanup.
    pub(crate) async fn interrupt_invocation(
        &self,
        scope: InvocationScope,
        progress: Option<watch::Sender<NativeInterrupt>>,
    ) -> Result<(), ProviderError> {
        let missing = || {
            failure(
                ProviderOperation::TurnInterrupt,
                ProviderErrorKind::SessionMissing,
            )
        };
        let thread = self
            .threads
            .lock()
            .await
            .get(&scope.thread())
            .cloned()
            .ok_or_else(missing)?;
        let bound = thread.open_binding.get().ok_or_else(missing)?;
        let callbacks = thread
            .turn_callbacks
            .lock()
            .await
            .get(&scope.turn_id)
            .cloned();
        if let Some(callbacks) = &callbacks {
            callbacks.require_scope(&scope)?;
            if callbacks.call_pending() {
                callbacks.cancel();
            }
        }
        self.interrupt(&bound.binding.id, &scope, callbacks, progress, |reply| {
            reply.map(Some)
        })
        .await
    }

    /// Collect the preparation of an input that provably never reached the provider.
    /// An uncertain send needs `interrupt_invocation` instead.
    pub(crate) async fn cancel_unsent_invocation(
        &self,
        scope: &InvocationScope,
        progress: Option<watch::Sender<NativeInterrupt>>,
    ) -> Result<(), ProviderError> {
        let Some(thread) = self.threads.lock().await.get(&scope.thread()).cloned() else {
            return Ok(());
        };
        let callbacks = thread
            .turn_callbacks
            .lock()
            .await
            .get(&scope.turn_id)
            .cloned();
        let native_input = match &callbacks {
            Some(callbacks) => {
                callbacks.require_scope(scope)?;
                callbacks.cancel()
            }
            None => NativeInputAdmission::Preparing,
        };
        let (NativeInputAdmission::Requested, Some(bound)) =
            (native_input, thread.open_binding.get())
        else {
            // Cancellation excluded native admission, so only local prompt setup can remain.
            return collect_turn_callbacks(callbacks).await;
        };
        self.interrupt(&bound.binding.id, scope, callbacks, progress, |reply| {
            match reply {
                // The input was never sent, so an unknown invocation was never installed either.
                Err(ProviderError::Failure { failure, .. })
                    if failure.operation() == ProviderOperation::TurnInterrupt
                        && failure.kind() == ProviderErrorKind::WrongInvocation =>
                {
                    Ok(None)
                }
                reply => reply.map(Some),
            }
        })
        .await
    }

    /// Interrupt natively and join local callbacks, then apply the events the turn published.
    /// `read_reply` gives the last event to wait for, if the provider knew the invocation.
    async fn interrupt(
        &self,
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
            self.binding_collection.session(binding).turn_interrupt(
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
            Ok(Some(watermark)) => self.wait_watermark(&scope.thread(), watermark).await,
            native => native.map(drop),
        };
        combine_errors([native, collected].into_iter().filter_map(Result::err))
    }

    /// Join local callbacks after provider settlement.
    pub(crate) async fn collect_callbacks(
        &self,
        scope: &forge_provider_api::InvocationScope,
    ) -> Result<(), ProviderError> {
        let Some(thread) = self.threads.lock().await.get(&scope.thread()).cloned() else {
            return Ok(());
        };
        let callbacks = thread
            .turn_callbacks
            .lock()
            .await
            .get(&scope.turn_id)
            .cloned();
        if let Some(callbacks) = &callbacks {
            callbacks.require_scope(scope)?;
        }
        collect_turn_callbacks(callbacks).await
    }

    /// Prove successful native collection ended before the original invocation ever started.
    pub(crate) async fn not_started_error(
        &self,
        scope: &forge_provider_api::InvocationScope,
    ) -> Result<Option<ProviderError>, ProviderError> {
        let (registrations, turn) = self.invocation_registration(scope).await?;
        Ok(registrations.not_started_error(&turn))
    }

    /// Wait for the retained invocation to start or report why it could not start.
    pub(crate) async fn wait_start_result(
        &self,
        scope: &forge_provider_api::InvocationScope,
    ) -> Result<(), ProviderError> {
        let (registrations, turn) = self.invocation_registration(scope).await?;
        registrations.start_result(&turn).await
    }

    /// Resolve only the original invocation's immutable binding and native registration capability.
    async fn invocation_registration(
        &self,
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
        let thread = self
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
}
