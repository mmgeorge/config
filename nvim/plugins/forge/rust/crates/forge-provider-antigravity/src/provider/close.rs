//! Close admission before collecting outstanding ACP work and owned resources.

use super::{AcpBinding, AcpProvider};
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

/// Leave time within the host drain for process, reader, and profile collection.
const NATIVE_CLOSE_GRACE: std::time::Duration = std::time::Duration::from_millis(500);

impl AcpProvider {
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
        for (binding, thread) in self.bindings.lock_unpoisoned().iter() {
            thread.close_prompt_admission();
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
        for thread in bindings {
            thread.native.callbacks().revoke_authority().await;
            thread.native.callbacks().mark_collected();
            thread.history_released.store(true, Ordering::Release);
        }
        self.owners.lock().await.clear();
    }

    /// Close every producer before joining retained native operations and pending opens.
    async fn shutdown_provider(&self, operation_id: OperationId) -> Result<(), ProviderError> {
        self.admission.store(false, Ordering::Release);
        self.operations.close_admission();
        let mut errors = Vec::new();
        let bindings = self
            .bindings
            .lock_unpoisoned()
            .keys()
            .cloned()
            .collect::<Vec<_>>();
        for binding in bindings {
            if let Err(error) = self.close_thread(&binding).await {
                errors.push(error);
            }
        }
        if let Err(error) = self.cleanup.shutdown().await {
            errors.push(error);
        }
        if let Err(error) = self.operations.join_all_except(&operation_id).await {
            errors.push(error);
        }
        let bindings = self
            .bindings
            .lock_unpoisoned()
            .keys()
            .cloned()
            .collect::<Vec<_>>();
        for binding in bindings {
            if let Err(error) = self.close_thread(&binding).await {
                errors.push(error);
            }
        }
        if let Err(error) = self.cleanup.shutdown().await {
            errors.push(error);
        }
        if errors.is_empty() {
            Ok(())
        } else {
            Err(ProviderError::Combined {
                primary: Box::new(errors.remove(0)),
                secondary: errors,
            })
        }
    }

    pub(super) async fn close_thread(&self, binding: &BindingId) -> Result<(), ProviderError> {
        let thread = self.binding(binding, ProviderOperation::ThreadClose)?;
        thread.close_prompt_admission();
        let pending = self.pending_inputs.fence_binding(binding);
        thread.native.callbacks().revoke_authority().await;
        pending.await;
        let owned = thread.clone();
        let (task, previous) = RetainedTask::acquire(
            &thread.close_task,
            ProviderOperation::ThreadClose,
            async move { close_binding(owned).await },
        )
        .await;
        let result = task.join().await;
        if thread.history_released.load(Ordering::Acquire) {
            let mut owners = self.owners.lock().await;
            if owners.get(&thread.binding.thread_id) == Some(binding) {
                owners.remove(&thread.binding.thread_id);
            }
        }
        match (previous, result) {
            (Some(first), Err(retry)) => Err(combine_errors(vec![first, retry])),
            (_, result) => result,
        }
    }

    async fn shutdown_bindings(&self, operation_id: OperationId) -> Result<(), ProviderError> {
        self.admission.store(false, Ordering::Release);
        let provider = self.clone();
        let (task, previous) = RetainedTask::acquire(
            &self.shutdown_task,
            ProviderOperation::Shutdown,
            async move { provider.shutdown_provider(operation_id).await },
        )
        .await;
        match (previous, task.join().await) {
            (Some(first), Err(retry)) => Err(combine_errors(vec![first, retry])),
            (_, result) => result,
        }
    }
}

/// Attempt every binding cleanup phase while preserving the first failure for retry.
async fn close_binding(thread: Arc<AcpBinding>) -> Result<(), ProviderError> {
    let mut errors = Vec::new();
    thread.native.callbacks().revoke_callbacks().await;
    let scope = {
        let active = thread.active.lock_unpoisoned();
        active
            .as_ref()
            .map(|active| (active.scope.clone(), active.cancellation.clone()))
    };
    if let Some((_, cancellation)) = &scope
        && let Err(error) = thread.native.cancel(cancellation)
    {
        errors.push(error);
    }
    // Only an uncollected transport has an agent to ask. A forced termination collects the
    // transport while a profile it could not remove stays retained, so the whole graph reads
    // uncollected for a binding whose process is gone, and `session/close` sent there would
    // report the dead transport as this close's failure.
    if scope.is_none()
        && !thread.cleanup.natives_collected()
        && thread.native.callbacks().binding_failure().await.is_none()
    {
        // Configuration can hold the operation lock until transport cleanup unblocks its RPC.
        // Bound the entire graceful attempt so this close always reaches that cleanup.
        let graceful = tokio::time::timeout(NATIVE_CLOSE_GRACE, async {
            let _operation = thread.operation.lock().await;
            if thread.native.callbacks().binding_failure().await.is_none()
                && !thread.cleanup.natives_collected()
            {
                thread.native.close_native().await?;
            }
            Ok(())
        });
        match graceful.await {
            Ok(Ok(())) => {}
            Ok(Err(error)) => errors.push(error),
            Err(source) => errors.push(
                failure(ProviderOperation::ThreadClose, ProviderErrorKind::Timeout)
                    .with_source(source),
            ),
        }
    }
    // Close the dedicated transport before joining the prompt settlement.
    let collected = match thread.cleanup.shutdown().await {
        Ok(()) => true,
        Err(error) => {
            errors.push(error.for_operation(ProviderOperation::ThreadClose));
            false
        }
    };
    let mut settled = true;
    if let Some((scope, _)) = scope {
        match thread
            .settlements
            .record(&scope, ProviderOperation::TurnInterrupt)
        {
            Ok(record) => {
                // The retained outcome still reports delivery uncertainty to invocation callers.
                // Force collection can cause that outcome while proving the writer was reaped.
                let _ = record.wait().await;
            }
            Err(error) => {
                settled = false;
                errors.push(error.for_operation(ProviderOperation::ThreadClose));
            }
        }
    }
    let _operation = thread.operation.lock().await;
    // A pending configuration may have registered more resources while native interruption ran.
    if collected && let Err(error) = thread.cleanup.shutdown().await {
        errors.push(error.for_operation(ProviderOperation::ThreadClose));
    }
    if settled && thread.cleanup.is_collected() {
        // Collection proves the previous writer stopped even when native close reported a failure.
        thread.native.callbacks().mark_collected();
        thread.history_released.store(true, Ordering::Release);
        if errors.is_empty() {
            return Ok(());
        }
    }
    if errors.is_empty() {
        errors.push(failure(
            ProviderOperation::ThreadClose,
            ProviderErrorKind::ResourceConflict,
        ));
    }
    let error = combine_errors(errors);
    thread.native.callbacks().retain_failure(error.clone()).await;
    Err(error)
}

pub(super) async fn thread_close(
    adapter: &AcpProvider,
    context: OperationContext,
    binding: &BindingId,
) -> Result<(), ProviderError> {
    let provider = adapter.clone();
    let cleanup_provider = adapter.clone();
    let binding = binding.clone();
    let cleanup_binding = binding.clone();
    adapter
        .operations
        .close
        .observe(
            context,
            ProviderOperation::ThreadClose,
            binding.clone(),
            async move { provider.close_thread(&binding).await },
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

pub(super) async fn shutdown(
    adapter: &AcpProvider,
    context: OperationContext,
) -> Result<(), ProviderError> {
    let provider = adapter.clone();
    let cleanup_provider = adapter.clone();
    let operation = context.id().clone();
    let cleanup_operation = operation.clone();
    adapter
        .operations
        .shutdown
        .observe(
            context,
            ProviderOperation::Shutdown,
            (),
            async move { provider.shutdown_bindings(operation).await },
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
                    async move { cleanup_provider.shutdown_bindings(cleanup_operation).await },
                )
            },
        )
        .await
}
