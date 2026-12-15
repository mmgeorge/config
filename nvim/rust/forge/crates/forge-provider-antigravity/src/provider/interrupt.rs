use super::AcpProvider;
use forge_provider_api::retained_operation::Interruption;
use forge_provider_api::session::BindingId;
use forge_provider_api::{
    FailureDisposition, OperationContext, ProviderError, ProviderFailureKind, ProviderOperation,
    ProviderPhase,
};
use forge_provider_runtime::error::{LockUnpoisoned, failure};

impl AcpProvider {
    /// Revoke an exact binding before publishing interruption, then retain all close phases.
    pub(super) fn interrupt_binding(
        self,
        binding: BindingId,
        operation: ProviderOperation,
        interruption: forge_provider_api::OperationInterruption,
        phase: ProviderPhase,
    ) -> Interruption<impl std::future::Future<Output = Result<(), ProviderError>> + Send + 'static>
    {
        let provider = self.clone();
        let observation = interruption.failure(operation, phase, FailureDisposition::Invalidated);
        let cause = observation.clone();
        if let Ok(session) = self.binding(&binding, operation) {
            session.close_prompt_admission();
        }
        Interruption::new(observation, async move {
            let session = provider.binding(&binding, operation)?;
            session.invalidate(cause).await;
            provider.close_session(&binding).await
        })
    }

    /// Retain exact invocation collection after cancellation observation ends without closing its binding.
    fn interrupt_cancel(
        self,
        binding: BindingId,
        scope: forge_provider_api::InvocationScope,
        interruption: forge_provider_api::OperationInterruption,
    ) -> Interruption<impl std::future::Future<Output = Result<(), ProviderError>> + Send + 'static>
    {
        let observation = interruption.failure(
            ProviderOperation::TurnInterrupt,
            ProviderPhase::Collection,
            FailureDisposition::Uncertain,
        );
        Interruption::new(observation, async move {
            // The active invocation and its collection lock fence reuse until actual settlement.
            // An expired observer does not authorize collecting independently owned terminals.
            match self
                .cancel_invocation(
                    &binding,
                    forge_provider_api::CancelRequest {
                        scope,
                        input: forge_provider_api::operations::InterruptInput::Retain,
                    },
                )
                .await
            {
                Ok(_) => Ok(()),
                Err(ProviderError::Failure { failure, .. })
                    if failure.kind() == ProviderFailureKind::WrongInvocation =>
                {
                    Ok(())
                }
                Err(error) => Err(error),
            }
        })
    }

    /// Collect interrupted delivery without replacing its invocation or shortening its lifetime.
    pub(super) async fn collect_interrupted_input(
        &self,
        binding: &BindingId,
        scope: forge_provider_api::InvocationScope,
    ) -> Result<(), ProviderError> {
        // Collection remains attached to this exact invocation after its observer expires.
        // A shorter timer must not tear down independently owned terminal resources.
        match self
            .cancel_invocation(
                binding,
                forge_provider_api::CancelRequest {
                    scope,
                    input: forge_provider_api::operations::InterruptInput::Retain,
                },
            )
            .await
        {
            Ok(_) => Ok(()),
            Err(ProviderError::Failure { failure, .. })
                if failure.kind() == ProviderFailureKind::WrongInvocation =>
            {
                Ok(())
            }
            Err(error) => Err(error),
        }
    }

    async fn cancel_invocation(
        &self,
        binding: &BindingId,
        request: forge_provider_api::CancelRequest,
    ) -> Result<(), ProviderError> {
        self.pending_inputs.cancel(binding, &request.scope).await;
        let session = self.binding(binding, ProviderOperation::TurnInterrupt)?;
        let record = session
            .settlements
            .lock_unpoisoned()
            .get(&request.scope)
            .cloned()
            .ok_or_else(|| {
                failure(
                    ProviderOperation::TurnInterrupt,
                    ProviderFailureKind::WrongInvocation,
                )
            })?;
        if let Some(result) = record.result.lock().await.clone() {
            return forge_provider_runtime::turn_runner::interrupt_outcome(result);
        }
        let task = session
            .active
            .lock_unpoisoned()
            .as_ref()
            .filter(|active| active.scope == request.scope)
            .and_then(|active| active.task.clone());
        if let Some(task) = task {
            task.interrupt().await?;
        }
        session
            .state
            .revoke_invocation_callbacks(&request.scope)
            .await;
        forge_provider_runtime::turn_runner::interrupt_outcome(
            session.settlement(&request.scope).await,
        )
    }
}

pub(super) async fn turn_interrupt(
    adapter: &AcpProvider,
    context: OperationContext,
    binding: &BindingId,
    request: forge_provider_api::CancelRequest,
) -> Result<forge_provider_api::TurnInterruptResult, ProviderError> {
    let operation_id = context.id().clone();
    let provider = adapter.clone();
    let cleanup_provider = adapter.clone();
    let binding = binding.clone();
    let cleanup_binding = binding.clone();
    let payload = (binding.clone(), request.clone());
    let scope = request.scope.clone();
    adapter
        .operations
        .cancel
        .observe(
            context,
            ProviderOperation::TurnInterrupt,
            payload,
            async move {
                provider
                    .cancel_invocation(&binding, request.clone())
                    .await?;
                let session = provider.binding(&binding, ProviderOperation::TurnInterrupt)?;
                Ok(forge_provider_api::TurnInterruptResult {
                    withdrawn: None,
                    operation_id,
                    thread_id: request.scope.thread_id.clone(),
                    turn_id: request.scope.turn_id().map_err(|source| {
                        failure(
                            ProviderOperation::TurnInterrupt,
                            ProviderFailureKind::Protocol,
                        )
                        .with_source(source)
                    })?,
                    watermark: session
                        .collection_watermarks
                        .lock_unpoisoned()
                        .get(&request.scope)
                        .copied()
                        .ok_or_else(|| {
                            failure(
                                ProviderOperation::TurnInterrupt,
                                ProviderFailureKind::Protocol,
                            )
                        })?,
                })
            },
            move |interruption| {
                cleanup_provider.interrupt_cancel(cleanup_binding, scope, interruption)
            },
        )
        .await
}
