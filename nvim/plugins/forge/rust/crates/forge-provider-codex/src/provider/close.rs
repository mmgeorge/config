//! Revoke admission and release native writers before collecting bindings.

use super::CodexProvider;
use super::background::stop_background_reader;
use super::catalog::CatalogConnection;
use super::session::CodexBinding;
use super::terminal::stop_background_commands_using;
use super::turn::collect_retired;
use crate::error::{combine_errors, failure};
use crate::transport::requests;
use crate::transport::rpc::NativeRpc;
use forge_provider_api::error::{ProviderFailureKind, ProviderOperation};
use forge_provider_api::events;
use forge_provider_api::session::BindingId;
use forge_provider_api::{ProviderError, ProviderFailure};
use forge_provider_runtime::error::LockUnpoisoned;
use serde::Deserialize;
use std::sync::atomic::Ordering;

impl CodexProvider {
    /// Revoke all binding callback admission before collecting jobs, binding sockets and shared discovery.
    pub(super) async fn shutdown_native(&self) -> Result<(), ProviderError> {
        self.closed.store(true, Ordering::Release);
        self.records.registry.close_admission();
        crate::operation::mark_changed();
        let _shutdown = self.shutdown_lock.lock().await;
        let mut errors = Vec::new();
        if let Err(error) = self.collect_fork_targets(None).await {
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
        if let Err(error) = self.collect_fork_targets(None).await {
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
        if self.closed_bindings.lock().await.contains(binding) {
            return Ok(());
        }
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
        let rpc = session.rpc.lock().await.shared();
        if !rpc.transport_lost()
            && let Some(scope) = scope
            && let Err(error) = self.cancel_invocation(binding, &scope).await
            && !matches!(&error, ProviderError::Failure { failure, .. } if failure.kind() == ProviderFailureKind::WrongInvocation && failure.disposition() == forge_provider_api::FailureDisposition::Unchanged)
            && !(matches!(error.outcome(), ProviderError::Interrupted)
                && (rpc.transport_lost() || self.runtime.report_exit().await))
        {
            errors.push(error);
        }
        let _admission = session.admission.lock().await;
        let rpc = session.rpc.lock().await.shared();
        if let Err(error) = self.collect_fork_targets(Some(binding)).await {
            errors.push(error);
        }
        if let Err(error) = stop_background_reader(&session).await {
            errors.push(error);
        }
        if let Err(error) = collect_retired(&session).await {
            errors.push(error);
        }
        if let Err(error) = self.collect_binding_native(&session, &rpc).await {
            errors.push(error);
        }
        if let Err(error) = rpc.close().await {
            errors.push(error);
        }
        *session.observations.write().await = true;
        collect_turn_workers(
            &session,
            rpc.transport_lost() || self.runtime.report_exit().await,
            &mut errors,
        )
        .await;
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
        let mut owners = self.owners.lock().await;
        if owners.get(&session.owner) == Some(binding) {
            owners.remove(&session.owner);
        }
        Ok(())
    }

    /// Collect only work owned by this binding, using an independent socket after EOF.
    async fn collect_binding_native(
        &self,
        session: &CodexBinding,
        rpc: &NativeRpc,
    ) -> Result<(), ProviderError> {
        if self.runtime.report_exit().await {
            return Ok(());
        }
        let history = session.history_id();
        if rpc.transport_lost() {
            rpc.disconnect().await?;
            let control = self.catalog_connection().await?;
            let turn = session
                .active
                .lock()
                .await
                .as_ref()
                .map(|active| active.native_turn_id.clone());
            if let Some(turn) = turn
                && !turn.is_empty()
                && let Err(error) = control
                    .acknowledge(
                        "turn/interrupt",
                        requests::Interrupt {
                            thread_id: history.as_str(),
                            turn_id: &turn,
                        },
                        ProviderOperation::TurnInterrupt,
                    )
                    .await
                && !super::interrupt::interrupt_found_no_active_turn(&error)
            {
                return Err(error);
            }
            stop_background_commands_using(session, &control).await?;
            return release_native_thread_writer(
                &control,
                &history,
                ProviderOperation::ThreadClose,
            )
            .await;
        }
        if self.runtime.manages_process() {
            stop_background_commands_using(session, rpc).await?;
            release_native_thread_writer(rpc, &history, ProviderOperation::ThreadClose).await?;
        }
        Ok(())
    }

    /// Fence and end this adapter's conversation, provisional and discovery transports.
    pub(super) async fn terminate_native(&self) -> Result<(), ProviderError> {
        self.closed.store(true, Ordering::Release);
        self.records.registry.close_admission();
        let openings = self
            .pending
            .lock()
            .await
            .values()
            .cloned()
            .collect::<Vec<_>>();
        let bindings = self
            .bindings
            .lock_unpoisoned()
            .values()
            .cloned()
            .collect::<Vec<_>>();
        for session in &bindings {
            session.closing.store(true, Ordering::Release);
            session.fenced.store(true, Ordering::Release);
            session.forced.store(true, Ordering::Release);
            session.sink.fail(events::EventDeliveryError::Closed);
        }

        let mut errors = Vec::new();
        if let Err(error) = self.runtime.shutdown().await {
            errors.push(crate::error::shutdown_runtime_failure(
                error,
                ProviderOperation::Shutdown,
                ProviderFailureKind::Runtime,
            ));
        }
        let process_collected = errors.is_empty();
        for opening in openings {
            let rpc = opening.rpc.lock().await.clone();
            if let Some(rpc) = rpc
                && let Err(error) = rpc.disconnect().await
            {
                errors.push(error);
            }
        }
        for session in bindings {
            let binding = &session.binding.id;
            drop(self.pending_inputs.fence_binding(binding));
            let rpc = session.rpc.lock().await.shared();
            let previous = errors.len();
            if let Err(error) = rpc.disconnect().await {
                errors.push(error);
            }
            let retired = session.retired_rpcs.lock().await.clone();
            for retired in retired {
                if let Err(error) = retired.disconnect().await {
                    errors.push(error);
                }
            }
            collect_turn_workers(&session, process_collected, &mut errors).await;
            if process_collected && errors.len() == previous {
                self.closed_bindings.lock().await.insert(binding.clone());
                self.bindings.lock_unpoisoned().remove(binding);
                let mut owners = self.owners.lock().await;
                if owners.get(&session.owner) == Some(binding) {
                    owners.remove(&session.owner);
                }
            }
        }
        let discovery = self.discovery.lock().await.clone();
        for rpc in discovery {
            if let Err(error) = rpc.disconnect().await {
                errors.push(error);
            }
        }
        combine_errors(errors)?;
        self.pending.lock().await.clear();
        self.fork_targets.lock().await.clear();
        Ok(())
    }

    /// Prove the thread no longer holds a writer after its connection retires.
    pub(super) async fn release_binding_writer(
        &self,
        rpc: &NativeRpc,
        history: &forge_provider_api::ProviderSessionId,
        operation: ProviderOperation,
    ) -> Result<(), ProviderError> {
        if self.runtime.report_exit().await {
            return Ok(());
        }
        if rpc.is_connected().await {
            return release_native_thread_writer(rpc, history, operation).await;
        }
        rpc.disconnect().await?;
        let control = self.catalog_connection().await?;
        release_native_thread_writer(&control, history, operation).await
    }
}

/// Join retained turn workers with their own binding. An interrupted stream has
/// already reported its outcome to the owner and does not imply failed cleanup.
async fn collect_turn_workers(
    session: &CodexBinding,
    disconnected: bool,
    errors: &mut Vec<ProviderError>,
) {
    let collectors = session.collectors.lock().await;
    for task in collectors.iter() {
        if let Err(error) = task.join().await
            && !(disconnected && matches!(error.outcome(), ProviderError::Interrupted))
        {
            errors.push(error);
        }
    }
}

/// Unsubscribe the exact native writer and verify it no longer owns the target history.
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
        let signal = rpc.watch_thread_close(target);
        let mut closed = signal.subscribe();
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
        let response = response
            .map_err(|source| uncertain(ProviderFailureKind::Protocol).with_source(source))?;
        if !matches!(
            response.status.as_str(),
            "unsubscribed" | "notSubscribed" | "notLoaded"
        ) {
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
            let page = page
                .map_err(|source| uncertain(ProviderFailureKind::Protocol).with_source(source))?;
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
        closed
            .wait_for(|closed| *closed)
            .await
            .map_err(|source| uncertain(ProviderFailureKind::Transport).with_source(source))?;
        Ok(())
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
