//! Interrupt an invocation and account for its accepted input and pending callbacks.

use tokio::sync::watch;
use tracing::Instrument;

use super::super::{
    NativeInterrupt, host_invocation::NativeInputAdmission, operation,
    submission::SubmissionRetirement,
};
use super::{
    OperationControl, Provider, ProviderError, ProviderErrorKind, ProviderOperation, ThreadScope,
    collect_selected_invocations, failure, trace,
};

impl Provider {
    /// Cancel the native invocation and collect its admitted callbacks.
    pub async fn cancel_invocation(
        &self,
        scope: forge_provider_api::InvocationScope,
    ) -> Result<forge_provider_api::TurnInterruptResult, ProviderError> {
        self.cancel_in_context(
            scope,
            forge_provider_api::operations::InterruptInput::Retain,
            OperationControl::fresh(ProviderOperation::TurnInterrupt)?,
            None,
        )
        .await
    }

    /// Collect an invocation's retained cancellation without another response deadline.
    /// The session waits for native settlement and local callback cleanup.
    pub(crate) async fn collect_invocation(
        &self,
        scope: forge_provider_api::InvocationScope,
        progress: watch::Sender<NativeInterrupt>,
    ) -> Result<forge_provider_api::TurnInterruptResult, ProviderError> {
        self.collect_invocation_with_input(
            scope,
            forge_provider_api::operations::InterruptInput::Retain,
            Some(progress),
        )
        .await
    }

    /// Collect cancellation using the foreground turn's native input policy.
    pub(crate) async fn collect_invocation_with_input(
        &self,
        scope: forge_provider_api::InvocationScope,
        input: forge_provider_api::operations::InterruptInput,
        progress: Option<watch::Sender<NativeInterrupt>>,
    ) -> Result<forge_provider_api::TurnInterruptResult, ProviderError> {
        self.cancel_in_context(
            scope,
            input,
            OperationControl::cancellation_collection()?,
            progress,
        )
        .await
    }

    /// Collect adapter preparation after the journal positively prevented this exact input's send.
    /// Ignore only an exact WrongInvocation rejection: it proves no retained native invocation
    /// was installed. Other failures retain uncertainty and cannot authorize a replacement.
    pub(crate) async fn cancel_prepared_invocation(
        &self,
        scope: &forge_provider_api::InvocationScope,
        retirement: SubmissionRetirement,
        progress: Option<watch::Sender<NativeInterrupt>>,
    ) -> Result<(), ProviderError> {
        match retirement {
            SubmissionRetirement::Cancelled => {}
            SubmissionRetirement::Sending
            | SubmissionRetirement::Accepted => {
                return Err(ProviderError::MutationUnconfirmed);
            }
        }
        self.collect_unconsumed_invocation(
            scope,
            OperationControl::cancellation_collection()?,
            progress,
        )
        .await
    }

    /// Join local callbacks after provider settlement.
    pub async fn collect_callbacks(
        &self,
        scope: &forge_provider_api::InvocationScope,
    ) -> Result<(), ProviderError> {
        let Some(thread) = self.threads.lock().await.get(&scope.thread()).cloned() else {
            return Ok(());
        };
        let invocation = thread.invocations.lock().await.get(&scope.turn_id).cloned();
        if let Some(invocation) = &invocation {
            invocation.require_scope(scope)?;
        }
        collect_selected_invocations(invocation).await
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

    /// Preserve one cancellation identity and its caller-selected observation policy until collection.
    async fn cancel_in_context(
        &self,
        scope: forge_provider_api::InvocationScope,
        input: forge_provider_api::operations::InterruptInput,
        operation: OperationControl,
        progress: Option<watch::Sender<NativeInterrupt>>,
    ) -> Result<forge_provider_api::TurnInterruptResult, ProviderError> {
        let thread = self
            .threads
            .lock()
            .await
            .get(&scope.thread())
            .cloned()
            .ok_or_else(|| {
                failure(
                    ProviderOperation::TurnInterrupt,
                    ProviderErrorKind::SessionMissing,
                )
            })?;
        let bound = thread.open_binding.get().ok_or_else(|| {
            failure(
                ProviderOperation::TurnInterrupt,
                ProviderErrorKind::SessionMissing,
            )
        })?;
        let invocation = thread.invocations.lock().await.get(&scope.turn_id).cloned();
        if let Some(invocation) = &invocation {
            invocation.require_scope(&scope)?;
            if invocation.foreground_pending() {
                invocation.cancel();
            }
        }
        let context = operation.context();
        if let Some(progress) = &progress {
            progress.send_replace(NativeInterrupt::Pending {
                scope: scope.clone(),
                started_at: tokio::time::Instant::now(),
            });
        }
        let native = operation::observe(
            &self.operations,
            ProviderOperation::TurnInterrupt,
            &context,
            scope.clone().into(),
            Some(bound.binding.id.clone()),
            self.binding_collection
                .session(&bound.binding.id)
                .turn_interrupt(
                    context.clone(),
                    forge_provider_api::CancelRequest {
                        scope: scope.clone(),
                        input,
                    },
                ),
        )
        .await;
        let native = native.and_then(|settlement| {
            if settlement.operation_id != *context.id()
                || !scope.matches_turn(&settlement.thread_id, &settlement.turn_id)
            {
                return Err(ProviderError::Execution(
                    forge_provider_api::lifecycle::ExecutionError::ownership_conflict(),
                ));
            }
            Ok(settlement)
        });
        if let Some(progress) = progress {
            progress.send_replace(NativeInterrupt::Answered {
                scope: scope.clone(),
                result: native.as_ref().map(|_| ()).map_err(Clone::clone),
            });
        }
        let callback_result = collect_selected_invocations(invocation).await;
        match (native, callback_result) {
            (Ok(settlement), Ok(())) => {
                self.wait_watermark(&scope.thread(), settlement.watermark)
                    .await?;
                Ok(settlement)
            }
            (Err(primary), Err(secondary)) => Err(ProviderError::Combined {
                primary: Box::new(primary),
                secondary: vec![secondary],
            }),
            (Err(error), Ok(())) | (Ok(_), Err(error)) => Err(error),
        }
    }

    /// Collect an invocation after its input was rejected or prevented from starting.
    /// Call only after positive non-consumption proof; an uncertain send requires reconciliation.
    pub(super) async fn collect_unconsumed_invocation(
        &self,
        scope: &forge_provider_api::InvocationScope,
        collection: OperationControl,
        progress: Option<watch::Sender<NativeInterrupt>>,
    ) -> Result<(), ProviderError> {
        let thread = self.threads.lock().await.get(&scope.thread()).cloned();
        let Some(thread) = thread else {
            return Ok(());
        };
        let invocation = thread.invocations.lock().await.get(&scope.turn_id).cloned();
        let native_input = if let Some(invocation) = invocation {
            invocation.require_scope(scope)?;
            invocation.cancel()
        } else {
            NativeInputAdmission::Preparing
        };
        let result = if let (NativeInputAdmission::Requested, Some(bound)) =
            (native_input, thread.open_binding.get())
        {
            let span = self
                .register_binding_operation(
                    &collection.context(),
                    &bound.binding.id,
                    Some(&scope.thread()),
                )
                .await?;
            if let Some(progress) = &progress {
                progress.send_replace(NativeInterrupt::Pending {
                    scope: scope.clone(),
                    started_at: tokio::time::Instant::now(),
                });
            }
            let interrupt = self
                .binding_collection
                .session(&bound.binding.id)
                .turn_interrupt(
                    collection.context(),
                    forge_provider_api::CancelRequest {
                        scope: scope.clone(),
                        input: forge_provider_api::operations::InterruptInput::Retain,
                    },
                );
            let reply = match trace(ProviderOperation::TurnInterrupt, interrupt)
                .instrument(span)
                .await
            {
                Ok(settlement)
                    if settlement.operation_id == *collection.context().id()
                        && scope.matches_turn(&settlement.thread_id, &settlement.turn_id) =>
                {
                    Ok(Some(settlement.watermark))
                }
                Ok(_) => Err(ProviderError::Execution(
                    forge_provider_api::lifecycle::ExecutionError::ownership_conflict(),
                )),
                Err(ProviderError::Failure { failure, .. })
                    if failure.operation() == ProviderOperation::TurnInterrupt
                        && failure.kind() == ProviderErrorKind::WrongInvocation =>
                {
                    Ok(None)
                }
                Err(error) => Err(error),
            };
            if let Some(progress) = progress {
                progress.send_replace(NativeInterrupt::Answered {
                    scope: scope.clone(),
                    result: reply.as_ref().map(|_| ()).map_err(Clone::clone),
                });
            }
            match reply {
                Ok(Some(watermark)) => self.wait_watermark(&scope.thread(), watermark).await,
                Ok(None) => Ok(()),
                Err(error) => Err(error),
            }
        } else {
            // Cancellation excluded native admission, so only local prompt setup can remain.
            Ok(())
        };
        let collection = self.collect_callbacks(scope).await;
        match (result, collection) {
            (Ok(()), Ok(())) => Ok(()),
            (Err(primary), Err(secondary)) => Err(ProviderError::Combined {
                primary: Box::new(primary),
                secondary: vec![secondary],
            }),
            (Err(error), Ok(())) | (Ok(()), Err(error)) => Err(error),
        }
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
        let invocation = thread
            .invocations
            .lock()
            .await
            .get(&scope.turn_id)
            .cloned()
            .ok_or_else(rejected)?;
        let binding = invocation.binding_for(scope)?;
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
