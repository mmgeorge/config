//! Retire bindings and collect their processes and resources.

use super::CopilotProvider;
use super::callbacks::NativeCallbackRouter;
use forge_provider_api::session::BindingId;
use forge_provider_api::{ProviderError, ProviderErrorKind, ProviderOperation, SessionHistory};
use forge_provider_runtime::error::failure;
use std::sync::atomic::Ordering;

impl CopilotProvider {
    pub(super) async fn close_binding(&self, binding: &BindingId) -> Result<(), ProviderError> {
        let pending_prompts = self.pending_inputs.fence_binding(binding);
        let Some(state) = self.bindings.lock().await.get(binding).cloned() else {
            return crate::operation::wait(pending_prompts).await;
        };
        let _retirement = state.retirement.lock().await;
        if self
            .closed_bindings
            .lock()
            .expect("closed binding registry is not poisoned")
            .contains(binding)
        {
            return Ok(());
        }
        // Revoke authority before waiting for any admitted mutation or native I/O.
        state.closing.store(true, Ordering::Release);
        state.callbacks.close_admission();
        let mut failures = Vec::new();
        let shell_cleanup = match state.callbacks.shell() {
            Some(shell) => Some(shell.start_close().await),
            None => None,
        };
        let should_stop = {
            let _admission = match crate::operation::wait(state.admission.lock()).await {
                Ok(admission) => Some(admission),
                Err(error) => {
                    failures.push(error);
                    None
                }
            };
            state.active.lock().await.as_ref().is_some_and(|active| !active.task.is_finished())
        };
        let session = state.thread.read().await.clone();
        if should_stop
            && !session.client_collected()
            && let Err(error) = state.interrupt().await
        {
            failures.push(error);
        }

        // Attempt independent cleanup even when foreground collection failed. The binding
        // retains its resource lease, callbacks, native handle, and each unfinished phase for retry.
        if !state.terminals_collected.load(Ordering::Acquire) {
            let terminals = if session.client_collected() {
                Ok(())
            } else {
                match crate::operation::wait(session.terminate_all()).await {
                    Ok(result) => result,
                    Err(error) => Err(error),
                }
            };
            match terminals {
                Ok(()) => state.terminals_collected.store(true, Ordering::Release),
                Err(error) => failures.push(error),
            }
        }
        if !state.native_retired.load(Ordering::Acquire) {
            match crate::operation::wait(self.threads.retire(&state.owner)).await {
                Ok(Ok(())) => {
                    state.native_retired.store(true, Ordering::Release);
                }
                Ok(Err(error)) => failures.push(error.into_provider().unwrap_or_else(|error| {
                    crate::error::contextual_failure(
                        ProviderOperation::ThreadClose,
                        ProviderErrorKind::Transport,
                        error,
                    )
                })),
                Err(error) => failures.push(error),
            }
        }
        if state.native_retired.load(Ordering::Acquire) {
            match state.collect_execution().await {
                Ok(None | Some(Ok(()))) => {}
                Ok(Some(Err(_))) if session.client_collected() => {}
                Ok(Some(Err(error))) | Err(error) => failures.push(error),
            }
            let temporary_workspace = {
                let request = state.request.lock().await;
                matches!(request.history, SessionHistory::Temporary)
                    .then(|| request.workspace.clone())
            };
            if let Some(workspace) = temporary_workspace {
                let client = session.client();
                let deletion = state.history_cleanup.delete(
                    &client,
                    session.sdk_session.id(),
                    &workspace,
                    Some(&self.runtime),
                );
                match crate::operation::wait(deletion).await {
                    Ok(Ok(())) => {
                        self.threads
                            .clear_retired_temporary_slot(&state.owner)
                            .await
                    }
                    Ok(Err(error)) | Err(error) => failures.push(error),
                }
            }
        }
        // Native retirement precedes this wait so prompt setup can finish even if a native request is blocked.
        let prompts_collected = match crate::operation::wait(pending_prompts).await {
            Ok(()) => true,
            Err(error) => {
                failures.push(error);
                false
            }
        };
        if let Some(cleanup) = shell_cleanup
            && let Err(error) = cleanup.await
        {
            failures.push(error);
        }
        let foreground_collected = prompts_collected
            && state.active.lock().await.is_none()
            && !state.turn.is_active()
            && state.callbacks.running_callbacks.load(Ordering::Acquire) == 0;
        if failures.is_empty()
            && (!state.native_retired.load(Ordering::Acquire)
                || !state.terminals_collected.load(Ordering::Acquire)
                || !foreground_collected)
        {
            failures.push(failure(
                ProviderOperation::ThreadClose,
                ProviderErrorKind::ResourceConflict,
            ));
        }
        if !failures.is_empty() {
            let mut failures = failures.into_iter();
            let mut primary = failures.next().expect("nonempty close failures");
            let mut close_failure = state.close_failure.lock().await;
            if let Some(previous) = close_failure.take() {
                primary = crate::error::combine(previous, primary);
            }
            for failure in failures {
                primary = crate::error::combine(primary, failure);
            }
            *close_failure = Some(primary.clone());
            return Err(primary);
        }
        self.closed_bindings
            .lock()
            .expect("closed binding registry is not poisoned")
            .insert(binding.clone());
        self.bindings.lock().await.remove(binding);
        self.owners.lock().await.remove(&state.owner);
        Ok(())
    }

    /// Force every retained client to stop before awaiting any instance cleanup.
    pub(super) async fn terminate_native(&self) -> Result<(), ProviderError> {
        self.fence_instance().await;
        let mut runtimes = vec![self.runtime.clone()];
        runtimes.extend(self.bindings.lock().await.values().flat_map(|binding| {
            let temporary = binding.history_cleanup.active_runtime();
            let shell = binding
                .callbacks
                .shell()
                .and_then(|shell| shell.history_runtime());
            temporary.into_iter().chain(shell)
        }));
        let results =
            futures_util::future::join_all(runtimes.iter().map(|runtime| runtime.terminate()))
                .await;
        collect_failures(results.into_iter().filter_map(Result::err).collect())
    }

    /// Retire a failed open's provisional session and any binding it already published.
    pub(super) async fn retire_failed_open(
        &self,
        thread: &forge_provider_api::ThreadId,
    ) -> Result<(), ProviderError> {
        let binding = self.owners.lock().await.get(thread).cloned();
        if let Some(binding) = binding {
            return self.close_binding(&binding).await;
        }
        self.threads.retire(thread).await.map_err(|error| {
            error.into_provider().unwrap_or_else(|error| {
                crate::error::contextual_failure(
                    ProviderOperation::ThreadClose,
                    ProviderErrorKind::Transport,
                    error,
                )
            })
        })
    }

    pub(super) async fn shutdown_native(
        &self,
        operation_id: &forge_provider_api::OperationId,
    ) -> Result<(), ProviderError> {
        let _shutdown = self.shutdown_lock.lock().await;
        self.fence_instance().await;
        let transport_lost = self.runtime.transport_lost().await;
        let bindings = self
            .bindings
            .lock()
            .await
            .keys()
            .cloned()
            .collect::<Vec<_>>();
        let mut failures = Vec::new();
        if !transport_lost {
            self.collect_bindings(&bindings, &mut failures).await;
        }
        let collected = match self.runtime.shutdown().await {
            Ok(()) => true,
            Err(error) => {
                failures.push(error);
                false
            }
        };
        if transport_lost && collected {
            self.collect_bindings(&bindings, &mut failures).await;
        }
        failures.extend(
            [
                self.operations.join_all_except(operation_id).await,
                self.copilot_operations
                    .usage_breakdown
                    .join_all_except(operation_id)
                    .await,
                self.copilot_operations
                    .todos
                    .join_all_except(operation_id)
                    .await,
            ]
            .into_iter()
            .filter_map(Result::err),
        );
        let collection = if collected {
            crate::thread_registry::ClientShutdown::Collected
        } else {
            crate::thread_registry::ClientShutdown::Uncertain
        };
        if let Err(error) = self.threads.clear(collection).await {
            failures.push(error);
        }
        collect_failures(failures)
    }

    /// Collect independent siblings together before stopping their shared client.
    async fn collect_bindings(&self, bindings: &[BindingId], failures: &mut Vec<ProviderError>) {
        let closures = bindings.iter().map(|binding| self.close_binding(binding));
        failures.extend(
            futures_util::future::join_all(closures)
                .await
                .into_iter()
                .filter_map(Result::err),
        );
    }

    /// Revoke every binding and provisional runtime before collecting their work.
    async fn fence_instance(&self) {
        self.operations.close_admission();
        self.closed.store(true, Ordering::Release);
        self.runtime.close_admission();
        for state in self.bindings.lock().await.values() {
            state.closing.store(true, Ordering::Release);
            state.callbacks.close_admission();
            drop(self.pending_inputs.fence_binding(&state.binding.id));
        }
    }
}

fn collect_failures(mut failures: Vec<ProviderError>) -> Result<(), ProviderError> {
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
