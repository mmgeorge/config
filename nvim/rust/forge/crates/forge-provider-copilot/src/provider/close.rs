//! Retire bindings and collect their processes and resources.

use forge_provider_api::{
    SessionHistory, ProviderError, ProviderFailure, ProviderFailureKind, ProviderOperation,
};
use forge_provider_api::session::BindingId;
use forge_provider_runtime::error::failure;
use std::sync::Arc;
use std::sync::atomic::Ordering;
use super::callbacks::NativeCallbackRouter;
use super::CopilotProvider;
use super::profile::collect_profiles;

impl CopilotProvider {
    pub(super) async fn close_binding(&self, binding: &BindingId) -> Result<(), ProviderError> {
        // A force-stopped client cannot answer terminal or session teardown, and every native
        // RPC on it reports the generation's sticky observation failure. Its bindings are
        // collected with the failed generation instead, which also removes this one.
        let bound = self.bindings.lock().await.get(binding).cloned();
        if let Some(state) = bound {
            self.collect_failed_runtime(&state.runtime).await?;
        }
        let pending_preparation = self.pending_inputs.fence_binding(binding);
        let Some(state) = self.bindings.lock().await.get(binding).cloned() else {
            return crate::operation::wait(pending_preparation)
                .await
                .map_err(|_| {
                    ProviderError::from(
                        ProviderFailure::new(
                            ProviderOperation::ThreadClose,
                            ProviderFailureKind::Timeout,
                        )
                        .at_phase(
                            forge_provider_api::ProviderPhase::Collection,
                            forge_provider_api::FailureDisposition::Invalidated,
                        ),
                    )
                });
        };
        // Revoke authority before waiting for any admitted mutation or native I/O.
        state.closing.store(true, Ordering::Release);
        state.callbacks.close_admission();
        let mut failures = Vec::new();
        let shell_cleanup = match state.callbacks.shell() {
            Some(shell) => Some(shell.start_close().await),
            None => None,
        };
        let should_stop = match crate::operation::wait(state.admission.lock()).await {
            Ok(_admission) => state
                .active
                .lock()
                .await
                .as_ref()
                .is_some_and(|active| !active.task.is_finished()),
            Err(_) => {
                failures.push(ProviderError::from(
                    ProviderFailure::new(
                        ProviderOperation::ThreadClose,
                        ProviderFailureKind::Timeout,
                    )
                    .at_phase(
                        forge_provider_api::ProviderPhase::Collection,
                        forge_provider_api::FailureDisposition::Invalidated,
                    ),
                ));
                state
                    .active
                    .lock()
                    .await
                    .as_ref()
                    .is_some_and(|active| !active.task.is_finished())
            }
        };
        if should_stop && let Err(error) = state.interrupt().await {
            failures.push(error);
        }

        // Attempt independent cleanup even when foreground collection failed. The binding
        // retains its profile, callbacks, native handle, and each unfinished phase for retry.
        let session = state.session.read().await.clone();
        if !state.terminals_collected.load(Ordering::Acquire) {
            let terminals = if session.client_collected() {
                Ok(())
            } else {
                crate::operation::wait(session.terminate_all())
                    .await
                    .unwrap_or_else(|_| {
                        Err(failure(
                            ProviderOperation::ThreadClose,
                            ProviderFailureKind::Timeout,
                        ))
                    })
            };
            match terminals {
                Ok(()) => state.terminals_collected.store(true, Ordering::Release),
                Err(error) => failures.push(error),
            }
        }
        if !state.native_retired.load(Ordering::Acquire) {
            match crate::operation::wait(self.sessions.retire(&state.owner)).await {
                Ok(Ok(())) => {
                    if self.generation_only {
                        self.sessions
                            .clear_retired_temporary_slot(&state.owner)
                            .await;
                    }
                    state.native_retired.store(true, Ordering::Release);
                }
                Ok(Err(error)) => {
                    failures.push(error.downcast::<ProviderError>().unwrap_or_else(|error| {
                        crate::error::contextual_failure(
                            ProviderOperation::ThreadClose,
                            ProviderFailureKind::Transport,
                            &error,
                        )
                    }))
                }
                Err(_) => failures.push(failure(
                    ProviderOperation::ThreadClose,
                    ProviderFailureKind::Timeout,
                )),
            }
        }
        if state.native_retired.load(Ordering::Acquire) {
            match state.collect_execution().await {
                Ok(None | Some(Ok(()))) => {}
                Ok(Some(Err(error))) | Err(error) => failures.push(error),
            }
            let temporary = matches!(
                state.request.lock().await.history,
                SessionHistory::Temporary
            );
            if temporary && !state.history_deleted.load(Ordering::Acquire) {
                match crate::operation::wait(
                    session
                        .inner
                        .client()
                        .delete_session(session.inner.id())
                )
                .await
                {
                    Ok(Ok(())) => state.history_deleted.store(true, Ordering::Release),
                    Ok(Err(error)) => failures.push(crate::error::sdk_failure(
                        ProviderOperation::ThreadClose,
                        ProviderFailureKind::Transport,
                        &error,
                    )),
                    Err(_) => failures.push(ProviderError::from(
                        ProviderFailure::new(
                            ProviderOperation::ThreadClose,
                            ProviderFailureKind::Timeout,
                        )
                        .at_phase(
                            forge_provider_api::ProviderPhase::Close,
                            forge_provider_api::FailureDisposition::Uncertain,
                        ),
                    )),
                }
            }
        }
        // Native retirement precedes this wait so an in-flight preparation RPC cannot form a close cycle.
        let preparations_collected = match crate::operation::wait(pending_preparation).await {
            Ok(()) => true,
            Err(_) => {
                failures.push(ProviderError::from(
                    ProviderFailure::new(
                        ProviderOperation::ThreadClose,
                        ProviderFailureKind::Timeout,
                    )
                    .at_phase(
                        forge_provider_api::ProviderPhase::Collection,
                        forge_provider_api::FailureDisposition::Invalidated,
                    ),
                ));
                false
            }
        };
        if let Some(cleanup) = shell_cleanup
            && let Err(error) = cleanup.await
        {
            failures.push(error);
        }
        let foreground_collected = preparations_collected
            && state.active.lock().await.is_none()
            && !state.turn.is_active()
            && state.callbacks.running_callbacks.load(Ordering::Acquire) == 0;
        if state.native_retired.load(Ordering::Acquire)
            && state.terminals_collected.load(Ordering::Acquire)
            && foreground_collected
        {
            if let Some(resources) = state.retained_resources.lock().await.as_ref()
                && let Err(error) = resources.close(ProviderOperation::ThreadClose)
            {
                failures.push(error);
            }
            if let Err(error) = state
                .collect_retired_profiles(ProviderOperation::ThreadClose)
                .await
            {
                failures.push(error);
            }
        } else if failures.is_empty() {
            failures.push(failure(
                ProviderOperation::ThreadClose,
                ProviderFailureKind::ResourceConflict,
            ));
        }
        if !failures.is_empty() {
            let first = failures.remove(0);
            let primary = state
                .close_failure
                .lock()
                .await
                .get_or_insert(first)
                .clone();
            return Err(if failures.is_empty() {
                primary
            } else {
                ProviderError::Combined {
                    primary: Box::new(primary),
                    secondary: failures,
                }
            });
        }
        if !self.generation_only {
            state.runtime.shutdown().await?;
        }
        state.retained_resources.lock().await.take();
        self.closed_bindings
            .lock()
            .expect("closed binding registry is not poisoned")
            .insert(binding.clone());
        self.binding_runtimes.lock().await.remove(&state.owner);
        self.bindings.lock().await.remove(binding);
        self.owners.lock().await.remove(&state.owner);
        Ok(())
    }

    /// Terminate the binding's own CLI and collect its retained resources.
    pub(super) async fn terminate_binding(&self, binding: &BindingId) -> Result<(), ProviderError> {
        let Some(state) = self.bindings.lock().await.get(binding).cloned() else {
            return Ok(());
        };
        state.closing.store(true, Ordering::Release);
        state.callbacks.close_admission();
        drop(self.pending_inputs.fence_binding(binding));
        state
            .session
            .read()
            .await
            .generation
            .fail(forge_provider_api::ObservationFailure::LifecycleUnavailable);
        self.collect_failed_runtime(&state.runtime).await
    }

    /// Collect a failed initialization whose runtime never installed a binding.
    pub(super) async fn retire_unbound_runtime(
        &self,
        thread: &forge_provider_api::ThreadId,
    ) -> Result<(), ProviderError> {
        let _initialization = if self.generation_only {
            None
        } else {
            Some(self.initialization_lock.lock().await)
        };
        if self.owners.lock().await.contains_key(thread) {
            return Ok(());
        }
        let runtime = self.binding_runtimes.lock().await.get(thread).cloned();
        if let Some(runtime) = runtime {
            if self.generation_only {
                self.collect_failed_runtime(&runtime).await?;
                self.sessions.retire(thread).await.map_err(|error| {
                    crate::error::contextual_failure(
                        ProviderOperation::ThreadClose,
                        ProviderFailureKind::Transport,
                        &error,
                    )
                })?;
                self.sessions.clear_retired_temporary_slot(thread).await;
            } else {
                runtime.terminate_opening().await?;
                self.collect_failed_runtime(&runtime).await?;
                runtime.shutdown().await?;
            }
            self.binding_runtimes.lock().await.remove(thread);
        }
        Ok(())
    }

    pub(super) async fn shutdown_native(&self) -> Result<(), ProviderError> {
        let _shutdown = self.shutdown_lock.lock().await;
        let operation_id = crate::operation::id()?;
        self.operations.identities.close_admission();
        self.closed.store(true, Ordering::Release);
        self.runtime.close_admission();
        let runtimes: Vec<_> = self
            .binding_runtimes
            .lock()
            .await
            .values()
            .filter(|runtime| !Arc::ptr_eq(runtime, &self.runtime))
            .cloned()
            .collect();
        for runtime in &runtimes {
            runtime.close_admission();
        }
        let bindings = self
            .bindings
            .lock()
            .await
            .values()
            .cloned()
            .collect::<Vec<_>>();
        for state in &bindings {
            state.closing.store(true, Ordering::Release);
            state.callbacks.close_admission();
            // Fence all siblings synchronously; their phase waits belong to retained close below.
            drop(self.pending_inputs.fence_binding(&state.binding.id));
        }
        let mut failures = Vec::new();
        for state in bindings {
            if let Err(error) = self.close_binding(&state.binding.id).await {
                failures.push(error);
            }
        }
        let runtime_result = self.runtime.shutdown().await;
        let mut binding_collection_failed = false;
        for runtime in runtimes {
            if let Err(error) = runtime.shutdown().await {
                binding_collection_failed = true;
                failures.push(error);
            }
        }
        if let Err(error) = self.operations.collect(&operation_id).await {
            failures.push(error);
        }
        let collection = if runtime_result.is_ok() && !binding_collection_failed {
            crate::sessions::ClientShutdown::Collected
        } else {
            crate::sessions::ClientShutdown::Uncertain
        };
        if let Err(error) = runtime_result {
            failures.push(error);
        }
        if let Err(error) = self.sessions.clear(collection).await {
            failures.push(error);
        }
        if let Err(error) = collect_profiles(&self.profiles, ProviderOperation::Shutdown) {
            failures.push(error);
        }
        match failures.len() {
            0 => Ok(()),
            1 => Err(failures.remove(0)),
            _ => {
                let primary = failures.remove(0);
                Err(ProviderError::Combined {
                    primary: Box::new(primary),
                    secondary: failures,
                })
            }
        }
    }
}
