//! Retire bindings and collect their processes and resources.

use super::CopilotProvider;
use super::binding::{CopilotBinding, Retirement};
use forge_provider_api::error::combine_errors;
use forge_provider_api::session::BindingId;
use forge_provider_api::{ProviderError, ProviderErrorKind, ProviderOperation, SessionHistory};
use forge_provider_runtime::error::{LockUnpoisoned, failure};
use forge_provider_runtime::running_operation;
use std::sync::Arc;
use std::sync::atomic::Ordering;

impl CopilotProvider {
    /// Close a binding in any state, keeping it registered for a retry if a phase fails.
    pub(super) async fn close_binding(&self, id: &BindingId) -> Result<(), ProviderError> {
        let pending_prompts = self.pending_inputs.fence_binding(id);
        let binding = self.bindings.lock_unpoisoned().get(id).cloned();
        let Some(binding) = binding else {
            return running_operation::wait(pending_prompts).await;
        };
        let mut retirement = binding.retirement.lock().await;
        if retirement.complete {
            return Ok(());
        }
        self.retire_binding(&binding, &mut retirement, pending_prompts)
            .await?;
        retirement.complete = true;
        self.bindings.lock_unpoisoned().remove(id);
        Ok(())
    }

    /// Stop the binding's turn, terminals, native session, and shell helper.
    ///
    /// Each phase runs even if an earlier one failed, and the binding records finished phases.
    async fn retire_binding(
        &self,
        binding: &CopilotBinding,
        retirement: &mut Retirement,
        pending_prompts: impl Future<Output = ()>,
    ) -> Result<(), ProviderError> {
        // Revoke authority before waiting for any admitted mutation or native I/O.
        binding.fence();
        let mut failures = Vec::new();
        let shell_cleanup = match binding.callbacks.shell() {
            Some(shell) => Some(shell.start_close().await),
            None => None,
        };
        // Wait for an admitted prompt to register its turn or for a change to finish.
        if let Err(error) = running_operation::wait(binding.admission.lock()).await {
            failures.push(error);
        }
        self.retire_native(binding, retirement, &mut failures).await;
        // Detaching precedes this wait so prompt setup can finish even if a native request is blocked.
        if let Err(error) = running_operation::wait(pending_prompts).await {
            failures.push(error);
        }
        if let Some(cleanup) = shell_cleanup
            && let Err(error) = cleanup.await
        {
            failures.push(error);
        }
        if failures.is_empty()
            && (binding.active.lock_unpoisoned().is_some()
                || binding.turn.is_active()
                || binding.callbacks.running_callbacks.load(Ordering::Acquire) != 0)
        {
            failures.push(failure(
                ProviderOperation::ThreadClose,
                ProviderErrorKind::ResourceConflict,
            ));
        }
        combine_errors(failures)
    }

    /// Stop the active turn and the terminals, then detach the session and delete private history.
    ///
    /// Stops can fail once the client is lost. Its collection then proves that they ended.
    async fn retire_native(
        &self,
        binding: &CopilotBinding,
        retirement: &mut Retirement,
        failures: &mut Vec<ProviderError>,
    ) {
        let active = binding.active.lock_unpoisoned().clone();
        let thread = binding.current_thread();
        let collected = || {
            thread
                .as_ref()
                .is_some_and(|thread| thread.client_collected())
        };
        if active.is_some() && !collected() {
            failures.extend(binding.interrupt().await.err());
        }
        if let Some(thread) = &thread
            && !retirement.terminals_stopped
            && !collected()
        {
            let stopped = running_operation::wait(thread.terminate_all())
                .await
                .unwrap_or_else(Err);
            retirement.terminals_stopped = stopped.is_ok();
            failures.extend(stopped.err());
        }
        if !retirement.detached {
            let detached = running_operation::wait(binding.detach())
                .await
                .unwrap_or_else(Err);
            retirement.detached = detached.is_ok();
            failures.extend(detached.err());
        }
        if !retirement.detached {
            return;
        }
        if let Some(active) = &active {
            let settled = active.settled().await;
            failures.extend(settled.err().filter(|_| !collected()));
        }
        let deleted = running_operation::wait(self.delete_temporary_history(binding))
            .await
            .unwrap_or_else(Err);
        failures.extend(deleted.err());
    }

    /// Delete the native history of a private generation after its session detached.
    async fn delete_temporary_history(
        &self,
        binding: &CopilotBinding,
    ) -> Result<(), ProviderError> {
        let workspace = {
            let request = binding.request.lock_unpoisoned();
            matches!(request.history, SessionHistory::Temporary).then(|| request.workspace.clone())
        };
        let (Some(workspace), Some(thread)) = (workspace, binding.current_thread()) else {
            return Ok(());
        };
        binding
            .history_cleanup
            .delete(
                &thread.client(),
                thread.sdk_session.id(),
                &workspace,
                Some(&self.runtime),
            )
            .await
    }

    /// Force every retained client to stop before awaiting any instance cleanup.
    pub(super) async fn terminate_native(&self) -> Result<(), ProviderError> {
        self.fence_instance();
        let mut runtimes = vec![self.runtime.clone()];
        runtimes.extend(self.registered_bindings().iter().flat_map(|binding| {
            let shell = binding
                .callbacks
                .shell()
                .and_then(|shell| shell.history_runtime());
            binding
                .history_cleanup
                .active_runtime()
                .into_iter()
                .chain(shell)
        }));
        let results =
            futures_util::future::join_all(runtimes.iter().map(|runtime| runtime.terminate()))
                .await;
        combine_errors(results.into_iter().filter_map(Result::err))
    }

    /// Close every binding and collect the shared client.
    ///
    /// An open that is still running closes its own binding once the client stops serving it. The
    /// last pass retries bindings whose close could not succeed before the client was collected.
    pub(super) async fn shutdown_native(&self) -> Result<(), ProviderError> {
        let _shutdown = self.shutdown_lock.lock().await;
        self.fence_instance();
        let mut failures = Vec::new();
        let opened = self
            .registered_bindings()
            .into_iter()
            .filter(|binding| binding.opened.load(Ordering::Acquire))
            .collect::<Vec<_>>();
        // A lost transport cannot serve a close, so its bindings wait for the client's collection.
        let transport_lost = self.runtime.transport_lost().await;
        if !transport_lost {
            self.close_bindings(&opened, &mut failures).await;
        }
        let client = self.runtime.shutdown().await;
        let collected = client.is_ok();
        failures.extend(client.err());
        if transport_lost && collected {
            self.close_bindings(&opened, &mut failures).await;
        }
        failures.extend(self.operations.join_all().await.err());
        if collected {
            self.close_bindings(&self.registered_bindings(), &mut failures)
                .await;
        }
        combine_errors(failures)
    }

    /// Close independent siblings together.
    async fn close_bindings(
        &self,
        bindings: &[Arc<CopilotBinding>],
        failures: &mut Vec<ProviderError>,
    ) {
        let closures = bindings
            .iter()
            .map(|binding| self.close_binding(&binding.id));
        failures.extend(
            futures_util::future::join_all(closures)
                .await
                .into_iter()
                .filter_map(Result::err),
        );
    }

    /// Revoke every binding before collecting any of their work.
    fn fence_instance(&self) {
        self.operations.close_admission();
        self.closed.store(true, Ordering::Release);
        self.runtime.close_admission();
        for binding in self.registered_bindings() {
            binding.fence();
            drop(self.pending_inputs.fence_binding(&binding.id));
        }
    }

    fn registered_bindings(&self) -> Vec<Arc<CopilotBinding>> {
        self.bindings.lock_unpoisoned().values().cloned().collect()
    }
}
