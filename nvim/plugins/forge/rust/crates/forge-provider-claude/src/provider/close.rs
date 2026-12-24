//! Close or terminate bindings and collect retained resources during shutdown.

use super::{ClaudeBinding, ClaudeProvider};
use forge_provider_api::retained_operation::Interruption;
use forge_provider_api::session::BindingId;
use forge_provider_api::{
    FailureDisposition, OperationContext, OperationId, ProviderError, ProviderErrorKind,
    ProviderOperation, ProviderPhase,
};
use forge_provider_runtime::error::{LockUnpoisoned, combine_errors, failure};
use forge_provider_runtime::retained_task::RetainedTask;
use std::sync::Arc;
use std::sync::atomic::Ordering;

impl ClaudeProvider {
    pub(super) async fn close_thread(
        &self,
        context: OperationContext,
        binding: &BindingId,
    ) -> Result<(), ProviderError> {
        let provider = self.clone();
        let cleanup_provider = self.clone();
        let binding = binding.clone();
        let cleanup_binding = binding.clone();
        self.operations
            .close
            .observe(
                context,
                ProviderOperation::ThreadClose,
                binding.clone(),
                async move { provider.close_binding(&binding).await },
                move |interruption| {
                    cleanup_provider.interrupt_binding(
                        cleanup_binding,
                        ProviderOperation::ThreadClose,
                        interruption,
                        ProviderPhase::Close,
                    )
                },
            )
            .await
    }

    /// Reap the live and provisional native processes owned by this adapter.
    pub(super) async fn terminate_runtime(
        &self,
        context: OperationContext,
    ) -> Result<(), ProviderError> {
        context.check_admission(ProviderOperation::Shutdown)?;
        self.admission.store(false, Ordering::Release);
        self.operations.close_admission();
        self.cleanup.close_admission();
        self.fence_bindings_for_termination();
        self.cleanup.terminate().await?;
        self.collect_terminated_bindings().await;
        let joined = self.operations.join_all_except(context.id()).await;
        self.cleanup.terminate().await?;
        self.collect_terminated_bindings().await;
        joined
    }

    fn fence_bindings_for_termination(&self) {
        for (binding, bound) in self.bindings.lock_unpoisoned().iter() {
            bound.events.close_admission();
            if let Some(active) = bound.active.lock_unpoisoned().as_ref() {
                active.cancellation.cancel();
            }
            drop(self.pending_inputs.fence_binding(binding));
        }
    }

    async fn collect_terminated_bindings(&self) {
        let bindings = self
            .bindings
            .lock_unpoisoned()
            .values()
            .cloned()
            .collect::<Vec<_>>();
        for bound in bindings {
            // A killed reader cannot deliver EOF to the prompt and compaction waiters.
            bound
                .events
                .invalidate_binding(ProviderError::Cancelled)
                .await;
            bound.events.mark_collected().await;
            bound.history_released.store(true, Ordering::Release);
        }
        self.owners.lock().await.clear();
    }

    pub(super) async fn shutdown_runtime(
        &self,
        context: OperationContext,
    ) -> Result<(), ProviderError> {
        let provider = self.clone();
        let cleanup_provider = self.clone();
        let operation = context.id().clone();
        let cleanup_operation = operation.clone();
        self.operations
            .shutdown
            .observe(
                context,
                ProviderOperation::Shutdown,
                (),
                async move { provider.shutdown_sessions(operation).await },
                move |interruption| {
                    cleanup_provider.admission.store(false, Ordering::Release);
                    cleanup_provider.operations.close_admission();
                    cleanup_provider.cleanup.close_admission();
                    Interruption::new(
                        interruption.failure(
                            ProviderOperation::Shutdown,
                            ProviderPhase::Close,
                            FailureDisposition::Invalidated,
                        ),
                        async move { cleanup_provider.shutdown_sessions(cleanup_operation).await },
                    )
                },
            )
            .await
    }

    /// Close every producer before joining retained native operations and pending opens.
    async fn shutdown_provider(&self, operation_id: OperationId) -> Result<(), ProviderError> {
        self.admission.store(false, Ordering::Release);
        self.operations.close_admission();
        let mut errors = Vec::new();
        for _ in 0..2 {
            let bindings = self
                .bindings
                .lock_unpoisoned()
                .keys()
                .cloned()
                .collect::<Vec<_>>();
            for binding in bindings {
                if let Err(error) = self.close_binding(&binding).await {
                    errors.push(error);
                }
            }
            if let Err(error) = self.cleanup.shutdown().await {
                errors.push(error);
            }
            if let Err(error) = self.operations.join_all_except(&operation_id).await {
                errors.push(error);
            }
        }
        if errors.is_empty() {
            Ok(())
        } else {
            Err(combine_errors(errors))
        }
    }

    pub(super) async fn close_binding(&self, binding: &BindingId) -> Result<(), ProviderError> {
        let bound = self.binding(binding, ProviderOperation::ThreadClose)?;
        bound.events.close_admission();
        let pending = self.pending_inputs.fence_binding(binding);
        bound.events.revoke_authority().await;
        pending.await;
        let owned = bound.clone();
        let (task, _) = RetainedTask::acquire(
            &bound.close_task,
            ProviderOperation::ThreadClose,
            async move { collect_binding(owned).await },
        )
        .await;
        let result = task.join().await;
        if result.is_ok() {
            let mut owners = self.owners.lock().await;
            if owners.get(&bound.binding.thread_id) == Some(binding) {
                owners.remove(&bound.binding.thread_id);
            }
        }
        result
    }

    async fn shutdown_sessions(&self, operation_id: OperationId) -> Result<(), ProviderError> {
        self.admission.store(false, Ordering::Release);
        let provider = self.clone();
        let (task, _) = RetainedTask::acquire(
            &self.shutdown_task,
            ProviderOperation::Shutdown,
            async move { provider.shutdown_provider(operation_id).await },
        )
        .await;
        task.join().await
    }
}

/// Attempt every binding cleanup phase while preserving the first failure for retry.
async fn collect_binding(bound: Arc<ClaudeBinding>) -> Result<(), ProviderError> {
    let mut errors = Vec::new();
    bound.events.revoke_callbacks().await;
    let scope = {
        let active = bound.active.lock_unpoisoned();
        active.as_ref().map(|active| {
            active.cancellation.cancel();
            active.scope.clone()
        })
    };
    // Request transport exit before joining the active prompt.
    let collected = match bound.cleanup.shutdown().await {
        Ok(()) => true,
        Err(error) => {
            errors.push(error.for_operation(ProviderOperation::ThreadClose));
            false
        }
    };
    if let Some(scope) = scope {
        let result = match bound
            .settlements
            .record(&scope, ProviderOperation::TurnInterrupt)
        {
            Ok(record) => record.wait().await.map(drop),
            Err(error) => Err(error),
        };
        if let Err(error) = result
            && !matches!(error, ProviderError::Cancelled)
        {
            errors.push(error);
        }
    }
    let _operation = bound.operation.lock().await;
    if collected && let Err(error) = bound.cleanup.shutdown().await {
        errors.push(error.for_operation(ProviderOperation::ThreadClose));
    }
    if errors.is_empty() && bound.cleanup.is_collected() {
        bound.events.mark_collected().await;
        bound.history_released.store(true, Ordering::Release);
        return Ok(());
    }
    if errors.is_empty() {
        errors.push(failure(
            ProviderOperation::ThreadClose,
            ProviderErrorKind::ResourceConflict,
        ));
    }
    let error = combine_errors(errors);
    bound.events.retain_failure(error.clone()).await;
    Err(error)
}
