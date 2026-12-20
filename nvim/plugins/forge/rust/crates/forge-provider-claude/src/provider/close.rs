//! Close or terminate bindings and collect retained resources during shutdown.

use super::{ClaudeBinding, ClaudeProvider};
use forge_provider_api::retained_operation::Interruption;
use forge_provider_api::session::BindingId;
use forge_provider_api::{
    FailureDisposition, OperationContext, OperationId, ProviderError, ProviderFailureKind,
    ProviderOperation, ProviderPhase,
};
use forge_provider_runtime::error::{LockUnpoisoned, combine_errors, failure};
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
                async move { provider.close_session(&binding).await },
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

    /// Kill the binding's CLI process tree, which serves this binding alone.
    ///
    /// Ending the process ends its output and every tool it could run, so the guarantee is a
    /// process-level one. The transcript keeps what the CLI had flushed before the kill.
    pub(super) async fn terminate_thread(
        &self,
        context: OperationContext,
        binding: &BindingId,
    ) -> Result<(), ProviderError> {
        context.check_admission(ProviderOperation::ThreadClose)?;
        let Ok(session) = self.binding(binding, ProviderOperation::ThreadClose) else {
            return Ok(());
        };
        session.state.close_admission();
        drop(self.pending_inputs.fence_binding(binding));
        if let Some(active) = session.active.lock_unpoisoned().as_mut() {
            active.cancelled = true;
            active.cancellation.cancel();
        }
        // Success proves the process and its readers are gone, which is what releases native
        // history. A profile that could not be removed yet stays retained for the next open's
        // history reservation check or provider shutdown to retry.
        session.cleanup.terminate().await?;
        session.state.mark_collected().await;
        session.history_released.store(true, Ordering::Release);
        let mut owners = self.owners.lock().await;
        if owners.get(&session.owner) == Some(binding) {
            owners.remove(&session.owner);
        }
        Ok(())
    }

    pub(super) async fn terminate_opening(
        &self,
        context: OperationContext,
        thread: &forge_provider_api::ThreadId,
        opening: &forge_provider_api::OperationId,
    ) -> Result<bool, ProviderError> {
        context.check_admission(ProviderOperation::ThreadClose)?;
        let cleanup = self.opening_cleanup.lock().await.get(opening).cloned();
        if let Some(cleanup) = &cleanup {
            cleanup.terminate().await?;
        }
        self.operations.open.join_operation(opening).await?;
        if let Some(cleanup) = cleanup {
            let binding = self.owners.lock().await.get(thread).cloned();
            if let Some(binding) = binding
                && self
                    .binding(&binding, ProviderOperation::ThreadClose)
                    .is_ok_and(|session| session.cleanup.same_scope(&cleanup))
            {
                self.terminate_thread(context, &binding).await?;
            } else {
                cleanup.terminate().await?;
            }
            self.opening_cleanup.lock().await.remove(opening);
        }
        Ok(true)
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
                if let Err(error) = self.close_session(&binding).await {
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

    pub(super) async fn close_session(&self, binding: &BindingId) -> Result<(), ProviderError> {
        let session = self.binding(binding, ProviderOperation::ThreadClose)?;
        session.state.close_admission();
        let pending = self.pending_inputs.fence_binding(binding);
        session.state.revoke_authority().await;
        pending.await;
        let mut retained = session.close_task.lock().await;
        if retained.as_ref().is_some_and(|task| task.is_finished()) {
            if let Some(task) = retained.as_ref()
                && task.join().await.is_ok()
            {
                return Ok(());
            }
            retained.take();
        }
        let task = retained
            .get_or_insert_with(|| {
                let session = session.clone();
                Arc::new(forge_provider_runtime::retained_task::RetainedTask::new(
                    ProviderOperation::ThreadClose,
                    tokio::spawn(async move { close_binding(session).await }),
                ))
            })
            .clone();
        drop(retained);
        let result = task.join().await;
        if result.is_ok() {
            let mut owners = self.owners.lock().await;
            if owners.get(&session.owner) == Some(binding) {
                owners.remove(&session.owner);
            }
        }
        result
    }

    async fn shutdown_sessions(&self, operation_id: OperationId) -> Result<(), ProviderError> {
        self.admission.store(false, Ordering::Release);
        let mut retained = self.shutdown_task.lock().await;
        if retained.as_ref().is_some_and(|task| task.is_finished()) {
            if let Some(task) = retained.as_ref()
                && task.join().await.is_ok()
            {
                return Ok(());
            }
            retained.take();
        }
        let task = retained
            .get_or_insert_with(|| {
                let provider = self.clone();
                Arc::new(forge_provider_runtime::retained_task::RetainedTask::new(
                    ProviderOperation::Shutdown,
                    tokio::spawn(async move { provider.shutdown_provider(operation_id).await }),
                ))
            })
            .clone();
        drop(retained);
        task.join().await
    }
}

/// Attempt every binding cleanup phase while preserving the first failure for retry.
async fn close_binding(session: Arc<ClaudeBinding>) -> Result<(), ProviderError> {
    let mut errors = Vec::new();
    session.state.revoke_callbacks().await;
    let scope = {
        let mut active = session.active.lock_unpoisoned();
        active.as_mut().map(|active| {
            active.cancelled = true;
            active.cancellation.cancel();
            active.scope.clone()
        })
    };
    // Explicit binding close owns the entire transport, including unresponsive prompts.
    let collected = match session.cleanup.shutdown().await {
        Ok(()) => true,
        Err(error) => {
            errors.push(error.for_operation(ProviderOperation::ThreadClose));
            false
        }
    };
    if let Some(scope) = scope
        && let Err(error) = session.settlement(&scope).await
        && !matches!(error, ProviderError::Cancelled)
    {
        errors.push(error);
    }
    let _operation = session.operation.lock().await;
    if collected && let Err(error) = session.cleanup.shutdown().await {
        errors.push(error.for_operation(ProviderOperation::ThreadClose));
    }
    if errors.is_empty() && session.cleanup.is_collected() {
        session.state.mark_collected().await;
        session.history_released.store(true, Ordering::Release);
        return Ok(());
    }
    if errors.is_empty() {
        errors.push(failure(
            ProviderOperation::ThreadClose,
            ProviderFailureKind::ResourceConflict,
        ));
    }
    let error = combine_errors(errors);
    session.state.retain_failure(error.clone()).await;
    Err(error)
}
