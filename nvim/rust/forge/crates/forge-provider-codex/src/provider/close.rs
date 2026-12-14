//! Revoke admission and release native writers before collecting bindings.

use super::CodexProvider;
use super::background::stop_background_reader;
use super::catalog::CatalogConnection;
use super::turn::collect_retired;
use crate::error::{combine_errors, failure};
use crate::runtime::CodexRuntime;
use crate::transport::requests;
use crate::transport::rpc::NativeRpc;
use forge_provider_api::{ProviderError, ProviderFailure};
use forge_provider_api::error::{ProviderFailureKind, ProviderOperation};
use forge_provider_api::events;
use forge_provider_api::session::BindingId;
use forge_provider_runtime::error::LockUnpoisoned;
use serde::Deserialize;
use std::sync::atomic::Ordering;

impl CodexProvider {
    /// Revoke all binding callback admission before collecting jobs, exclusive runtimes, and shared discovery.
    pub(super) async fn shutdown_native(&self) -> Result<(), ProviderError> {
        self.closed.store(true, Ordering::Release);
        self.records.registry.close_admission();
        crate::operation::mark_changed();
        let _shutdown = self.shutdown_lock.lock().await;
        let mut errors = Vec::new();
        if self.generation_only
            && let Err(error) = self.runtime.shutdown().await
        {
            errors.push(crate::error::shutdown_runtime_failure(
                error,
                ProviderOperation::Shutdown,
                ProviderFailureKind::Transport,
            ));
        }
        if let Err(error) = self.collect_fork_targets().await {
            errors.push(error);
        }
        let mut catalog = self.catalog.lock().await;
        let catalog_result = match catalog.as_mut() {
            Some(CatalogConnection::Starting(task)) => Some(task.await.unwrap_or_else(|error| {
                let reason = if error.is_panic() {
                    "the Codex catalog worker panicked during collection"
                } else {
                    "the Codex catalog worker was cancelled before collection"
                };
                Err(ProviderError::from_failure(
                    ProviderFailure::new(ProviderOperation::Shutdown, ProviderFailureKind::Runtime)
                        .at_phase(
                            forge_provider_api::ProviderPhase::Close,
                            forge_provider_api::FailureDisposition::Invalidated,
                        ),
                    Some(reason.into()),
                ))
            })),
            Some(CatalogConnection::Ready(rpc)) => Some(Ok(rpc.clone())),
            None => None,
        };
        if let Some(Ok(rpc)) = &catalog_result {
            *catalog = Some(CatalogConnection::Ready(rpc.clone()));
        }
        drop(catalog);
        let bindings = self
            .bindings
            .lock_unpoisoned()
            .keys()
            .cloned()
            .collect::<Vec<_>>();
        if let Some(Err(error)) = catalog_result {
            errors.push(error);
        }
        for binding in bindings {
            if let Err(error) = self.close_binding(&binding).await {
                errors.push(error);
            }
        }
        let operations = self.operations.lock().await.clone();
        for (_, operation) in operations {
            if let Err(error) = operation.join().await {
                errors.push(error);
            }
        }
        // A pending open can complete after the first binding inventory.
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
        if let Err(error) = self.collect_pending(None).await {
            errors.push(error);
        }
        let operation = crate::operation::current()
            .expect("shutdown retains its context")
            .context
            .id()
            .clone();
        if let Err(error) = self.records.collect_except(&operation).await {
            errors.push(error);
        }
        if let Err(error) = self.collect_fork_targets().await {
            errors.push(error);
        }
        // Admitted opens may finish while the first inventories are being collected.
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
        if let Err(error) = self.collect_pending(None).await {
            errors.push(error);
        }
        let mut discovery = self.discovery.lock().await;
        let mut retained = Vec::new();
        for rpc in discovery.drain(..) {
            if let Err(error) = rpc.close().await {
                errors.push(error);
                retained.push(rpc);
            }
        }
        *discovery = retained;
        if discovery.is_empty() {
            self.catalog.lock().await.take();
        }
        drop(discovery);
        if let Err(error) = self.runtime.shutdown().await {
            errors.push(crate::error::shutdown_runtime_failure(
                error,
                ProviderOperation::Shutdown,
                ProviderFailureKind::Transport,
            ));
        } else {
            self.fork_targets
                .lock()
                .await
                .retain(|_, target| target.source_binding.is_some());
        }
        if errors.is_empty() {
            return Ok(());
        }
        let error = combine_errors(errors).expect_err("nonempty shutdown failures were retained");
        let mut cause = self.shutdown_failure.lock().await;
        match cause.as_ref() {
            Some(first) => Err(crate::error::combine_primary(first.clone(), error)),
            None => {
                *cause = Some(error.clone());
                Err(error)
            }
        }
    }

    /// Revoke authority before collecting every retained native binding resource.
    pub(super) async fn close_binding(&self, binding: &BindingId) -> Result<(), ProviderError> {
        if self.closed_bindings.lock().await.contains(binding) {
            return Ok(());
        }
        let session = self.binding(binding).await?;
        session.closing.store(true, Ordering::Release);
        session.fenced.store(true, Ordering::Release);
        self.pending_inputs.cancel_binding(binding).await;
        let _close = session.close_lock.lock().await;
        let mut errors = Vec::new();
        if let Some(observer) = session.terminal_observer.lock().await.take() {
            observer.abort();
            if let Err(error) = observer.await
                && !error.is_cancelled()
            {
                errors.push(failure(
                    ProviderOperation::ThreadClose,
                    ProviderFailureKind::Runtime,
                ));
            }
        }

        let pending_scope = session
            .admitting
            .lock()
            .await
            .as_ref()
            .map(|admitting| admitting.scope.clone());
        let scope = match pending_scope {
            Some(scope) => Some(scope),
            None => session
                .active
                .lock()
                .await
                .as_ref()
                .map(|execution| execution.scope.clone()),
        };
        if let Some(scope) = scope
            && let Err(error) = self.cancel_invocation(binding, &scope).await
            && !matches!(&error, ProviderError::Failure { failure, .. } if failure.kind() == ProviderFailureKind::WrongInvocation && failure.disposition() == forge_provider_api::FailureDisposition::Unchanged)
        {
            errors.push(error);
        }
        let _admission = session.admission.lock().await;
        if let Err(error) = stop_background_reader(&session).await {
            errors.push(error);
        }
        if let Err(error) = collect_retired(&session).await {
            errors.push(error);
        }
        if self.generation_only {
            let rpc = session.rpc.lock().await;
            if let Err(error) =
                release_temporary_thread(&self.runtime, &rpc, &session.history_id()).await
            {
                errors.push(error);
                return combine_errors(errors);
            }
        }
        if let Err(error) = session.rpc.lock().await.close().await {
            errors.push(error);
        }
        *session.observations.write().await = true;
        if !self.generation_only
            && let Err(error) = session.runtime.lock().await.shutdown().await
        {
            errors.push(crate::error::shutdown_runtime_failure(
                error,
                ProviderOperation::Shutdown,
                ProviderFailureKind::Transport,
            ));
        }
        let worker = session
            .active
            .lock()
            .await
            .as_ref()
            .and_then(|execution| execution.task.clone());
        if let Some(worker) = worker
            && let Err(error) = worker.join().await
        {
            errors.push(error);
        }
        {
            let mut profile = session.profile.lock().await;
            if let Some(profile) = profile.as_mut()
                && let Err(error) = profile.close()
            {
                errors.push(error.into_provider_error(ProviderOperation::ThreadClose));
            }
        }
        if let Err(error) = combine_errors(errors) {
            let mut cause = session.close_failure.lock().await;
            return match cause.as_ref() {
                Some(first) => Err(crate::error::combine_primary(first.clone(), error)),
                None => {
                    *cause = Some(error.clone());
                    Err(error)
                }
            };
        }
        session.sink.fail(events::EventDeliveryError::Closed);
        self.closed_bindings.lock().await.insert(binding.clone());
        self.bindings.lock_unpoisoned().remove(binding);
        self.fork_targets
            .lock()
            .await
            .retain(|_, target| target.source_binding.as_ref() != Some(binding));
        let mut owners = self.owners.lock().await;
        if owners.get(&session.owner) == Some(binding) {
            owners.remove(&session.owner);
        }
        Ok(())
    }

    /// Kill the binding's own app-server and forget the binding without native settlement.
    ///
    /// `thread_open` starts one app-server per binding, and that binding's subagent threads run
    /// inside it, so ending the process ends every native thread and tool the binding owns.
    pub(super) async fn terminate_binding(&self, binding: &BindingId) -> Result<(), ProviderError> {
        if self.generation_only {
            return self.close_binding(binding).await;
        }
        let session = match self.bindings.lock_unpoisoned().get(binding).cloned() {
            Some(session) => session,
            None => return Ok(()),
        };
        session.closing.store(true, Ordering::Release);
        session.fenced.store(true, Ordering::Release);
        session.forced.store(true, Ordering::Release);
        let runtime = session.runtime.lock().await.clone();
        runtime
            .shutdown()
            .await
            .map_err(|error| {
                crate::error::shutdown_runtime_failure(
                    error,
                    ProviderOperation::ThreadClose,
                    ProviderFailureKind::Runtime,
                )
            })?;
        if let Some(profile) = session.profile.lock().await.as_mut() {
            // Keep the binding's cleanup owner available while its profile still needs collection.
            profile
                .close()
                .map_err(|error| error.into_provider_error(ProviderOperation::ThreadClose))?;
        }
        session.sink.fail(events::EventDeliveryError::Closed);
        self.closed_bindings.lock().await.insert(binding.clone());
        self.bindings.lock_unpoisoned().remove(binding);
        self.fork_targets
            .lock()
            .await
            .retain(|_, target| target.source_binding.as_ref() != Some(binding));
        let mut owners = self.owners.lock().await;
        if owners.get(&session.owner) == Some(binding) {
            owners.remove(&session.owner);
        }
        Ok(())
    }
}

/// Unsubscribe the exact native writer and prove it finished before another runtime resumes its history.
/// The source's ordered notification reader remains untouched throughout this read-only verification.
pub(super) async fn release_temporary_thread(
    runtime: &CodexRuntime,
    rpc: &NativeRpc,
    thread: &forge_provider_api::ProviderSessionId,
) -> Result<(), ProviderError> {
    if runtime.owns_connection(rpc).await.map_err(|source| {
        failure(
            ProviderOperation::ThreadClose,
            ProviderFailureKind::Transport,
        )
        .with_source(source)
    })? {
        release_native_thread_writer(rpc, thread, ProviderOperation::ThreadClose).await?;
    }
    Ok(())
}

pub(super) async fn release_native_thread_writer(
    rpc: &NativeRpc,
    target: &forge_provider_api::ProviderSessionId,
    operation: ProviderOperation,
) -> Result<(), ProviderError> {
    let uncertain = |kind| {
        ProviderError::from(ProviderFailure::new(operation, kind).at_phase(
            forge_provider_api::ProviderPhase::Collection,
            forge_provider_api::FailureDisposition::Uncertain,
        ))
    };
    let release = async {
        let mut closed = rpc.closed_threads();
        let prior_close = closed.borrow_and_update().get(target).copied();
        let response = rpc
            .request::<UnsubscribeReply>(
                "thread/unsubscribe",
                requests::Thread {
                    thread_id: target.as_str(),
                },
                operation,
            )
            .await?;
        #[derive(Deserialize)]
        struct UnsubscribeReply {
            status: String,
        }
        let response = response.map_err(|source| {
            uncertain(ProviderFailureKind::Protocol).with_source(source)
        })?;
        if !matches!(response.status.as_str(), "unsubscribed" | "notSubscribed" | "notLoaded") {
            return Err(uncertain(ProviderFailureKind::Protocol).with_source(
                crate::error::CodexError::ProtocolInvariant(
                    "thread unsubscribe returned an unrecognized status",
                ),
            ));
        }
        let mut cursor = None::<String>;
        let mut seen = std::collections::HashSet::new();
        let loaded = loop {
            let page = rpc
                .request::<LoadedThreads>(
                    "thread/loaded/list",
                    requests::Page {
                        limit: 100,
                        cursor: cursor.as_deref(),
                    },
                    operation,
                )
                .await?;
            #[derive(Deserialize)]
            #[serde(rename_all = "camelCase")]
            struct LoadedThreads {
                data: Vec<String>,
                next_cursor: Option<String>,
            }
            let page = page.map_err(|source| {
                uncertain(ProviderFailureKind::Protocol).with_source(source)
            })?;
            if page.data.iter().any(|id| id == target.as_str()) {
                break true;
            }
            let Some(next) = page.next_cursor else {
                break false;
            };
            if next.is_empty() || !seen.insert(next.to_owned()) {
                return Err(uncertain(ProviderFailureKind::Protocol).with_source(
                    crate::error::CodexError::ProtocolInvariant(
                        "loaded-thread pagination cursor was empty or repeated",
                    ),
                ));
            }
            cursor = Some(next.to_owned());
        };
        if !loaded {
            return Ok(());
        }
        loop {
            if closed.borrow_and_update().get(target).copied() != prior_close {
                return Ok(());
            }
            closed.changed().await.map_err(|source| {
                uncertain(ProviderFailureKind::Transport).with_source(source)
            })?;
        }
    };
    match crate::operation::current() {
        Some(context) => tokio::select! {
            result = release => result,
            reason = context.context.interrupted() => Err(reason.failure(
                operation,
                forge_provider_api::ProviderPhase::Collection,
                forge_provider_api::FailureDisposition::Uncertain,
            )),
        },
        None => release.await,
    }
}
