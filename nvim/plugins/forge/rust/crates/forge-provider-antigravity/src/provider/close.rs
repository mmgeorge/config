//! Close admission before collecting outstanding ACP work and owned resources.

use super::{AcpBinding, AcpProvider};
use forge_provider_api::provider::Provider;
use forge_provider_api::retained_operation::{Interruption, without_cleanup};
use forge_provider_api::session::BindingId;
use forge_provider_api::{
    FailureDisposition, OperationContext, OperationId, ProviderError, ProviderFailureKind,
    ProviderOperation, ProviderPhase,
};
use forge_provider_runtime::error::{LockUnpoisoned, combine_errors, failure};
use std::sync::Arc;
use std::sync::atomic::Ordering;

/// Leave time within the host drain for process, reader, and profile collection.
const NATIVE_CLOSE_GRACE: std::time::Duration = std::time::Duration::from_millis(500);

impl AcpProvider {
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
        if errors.is_empty() {
            Ok(())
        } else {
            Err(ProviderError::Combined {
                primary: Box::new(errors.remove(0)),
                secondary: errors,
            })
        }
    }

    pub(super) async fn close_session(&self, binding: &BindingId) -> Result<(), ProviderError> {
        let session = self.binding(binding, ProviderOperation::ThreadClose)?;
        session.close_prompt_admission();
        let pending = self.pending_inputs.fence_binding(binding);
        session.state.revoke_authority().await;
        pending.await;
        let mut retained = session.close_task.lock().await;
        let previous = if let Some(task) = retained.as_ref()
            && task.is_finished()
        {
            let failure = task.join().await.err();
            if failure.is_some() {
                retained.take();
            }
            failure
        } else {
            None
        };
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
        if session.history_released.load(Ordering::Acquire) {
            let mut owners = self.owners.lock().await;
            if owners.get(&session.owner) == Some(binding) {
                owners.remove(&session.owner);
            }
        }
        match (previous, result) {
            (Some(first), Err(retry)) => Err(combine_errors(vec![first, retry])),
            (_, result) => result,
        }
    }

    async fn shutdown_sessions(&self, operation_id: OperationId) -> Result<(), ProviderError> {
        self.admission.store(false, Ordering::Release);
        let mut retained = self.shutdown_task.lock().await;
        let previous = if let Some(task) = retained.as_ref()
            && task.is_finished()
        {
            let Err(error) = task.join().await else {
                return Ok(());
            };
            retained.take();
            Some(error)
        } else {
            None
        };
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
        match (previous, task.join().await) {
            (Some(first), Err(retry)) => Err(combine_errors(vec![first, retry])),
            (_, result) => result,
        }
    }
}

/// Attempt every binding cleanup phase while preserving the first failure for retry.
async fn close_binding(session: Arc<AcpBinding>) -> Result<(), ProviderError> {
    let mut errors = Vec::new();
    session.state.revoke_callbacks().await;
    let scope = {
        let active = session.active.lock_unpoisoned();
        active
            .as_ref()
            .map(|active| (active.scope.clone(), active.cancellation.clone()))
    };
    if let Some((_, cancellation)) = &scope
        && let Err(error) = session.conversation.cancel(cancellation)
    {
        errors.push(error);
    }
    // Only an uncollected transport has an agent to ask. A forced termination collects the
    // transport while a profile it could not remove stays retained, so the whole graph reads
    // uncollected for a binding whose process is gone, and `session/close` sent there would
    // report the dead transport as this close's failure.
    if scope.is_none()
        && !session.cleanup.natives_collected()
        && session.state.binding_failure().await.is_none()
    {
        // Configuration can hold the operation lock until transport cleanup unblocks its RPC.
        // Bound the entire graceful attempt so this close always reaches that cleanup.
        let graceful = tokio::time::timeout(NATIVE_CLOSE_GRACE, async {
            let _operation = session.operation.lock().await;
            if session.state.binding_failure().await.is_none()
                && !session.cleanup.natives_collected()
            {
                session.conversation.close_native().await?;
            }
            Ok(())
        });
        match graceful.await {
            Ok(Ok(())) => {}
            Ok(Err(error)) => errors.push(error),
            Err(source) => errors.push(
                failure(ProviderOperation::ThreadClose, ProviderFailureKind::Timeout)
                    .with_source(source),
            ),
        }
    }
    // Explicit binding close owns the entire transport, including unresponsive prompts.
    // Collect it before joining settlement instead of adding a second cancellation timer.
    let collected = match session.cleanup.shutdown().await {
        Ok(()) => true,
        Err(error) => {
            errors.push(error.for_operation(ProviderOperation::ThreadClose));
            false
        }
    };
    let mut settled = true;
    if let Some((scope, _)) = scope {
        match session.settlement_record(&scope) {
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
    let _operation = session.operation.lock().await;
    // A pending configuration may have registered more resources while native interruption ran.
    if collected && let Err(error) = session.cleanup.shutdown().await {
        errors.push(error.for_operation(ProviderOperation::ThreadClose));
    }
    if settled && session.cleanup.is_collected() {
        // Collection proves the previous writer stopped even when native close reported a failure.
        session.state.mark_collected();
        session.history_released.store(true, Ordering::Release);
        if errors.is_empty() {
            return Ok(());
        }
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

pub(super) async fn thread_terminate(
    adapter: &AcpProvider,
    context: OperationContext,
    binding: &BindingId,
) -> Result<(), ProviderError> {
    let provider = adapter.clone();
    let binding = binding.clone();
    let worker_context = context.clone();
    adapter
        .operations
        .terminate_binding
        .observe(
            context,
            ProviderOperation::ThreadClose,
            binding.clone(),
            async move {
                worker_context.check_admission(ProviderOperation::ThreadClose)?;
                let Ok(session) = provider.binding(&binding, ProviderOperation::ThreadClose) else {
                    return Ok(());
                };
                session.close_prompt_admission();
                drop(provider.pending_inputs.fence_binding(&binding));
                // Success proves the process and its readers are gone, which is what releases
                // native history. A profile that could not be removed yet stays retained for
                // the next open's history reservation check or provider shutdown to retry.
                session.cleanup.terminate().await?;
                session.state.mark_collected();
                session.history_released.store(true, Ordering::Release);
                let mut owners = provider.owners.lock().await;
                if owners.get(&session.owner) == Some(&binding) {
                    owners.remove(&session.owner);
                }
                Ok(())
            },
            without_cleanup(
                ProviderOperation::ThreadClose,
                ProviderPhase::Close,
                FailureDisposition::Uncertain,
            ),
        )
        .await
}

pub(super) async fn thread_terminate_opening(
    adapter: &AcpProvider,
    context: OperationContext,
    thread: &forge_provider_api::ThreadId,
    opening: &forge_provider_api::OperationId,
) -> Result<bool, ProviderError> {
    context.check_admission(ProviderOperation::ThreadClose)?;
    let cleanup = adapter.opening_cleanup.lock().await.get(opening).cloned();
    if let Some(cleanup) = &cleanup {
        cleanup.terminate().await?;
    }
    adapter.operations.open.join_operation(opening).await?;
    if let Some(cleanup) = cleanup {
        let binding = adapter.owners.lock().await.get(thread).cloned();
        if let Some(binding) = binding
            && adapter
                .binding(&binding, ProviderOperation::ThreadClose)
                .is_ok_and(|session| session.cleanup.same_scope(&cleanup))
        {
            adapter.thread_terminate(context, &binding).await?;
        } else {
            cleanup.terminate().await?;
        }
        adapter.opening_cleanup.lock().await.remove(opening);
    }
    Ok(true)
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

pub(super) async fn release_temporary_generation(
    adapter: &AcpProvider,
    operations: forge_provider_api::provider::TemporaryGenerationOperations,
) -> Result<(), ProviderError> {
    let records = &adapter.operations;
    operations
        .release(
            &records.open,
            &records.models,
            &records.submit,
            &records.close,
        )
        .await?;
    Ok(())
}
