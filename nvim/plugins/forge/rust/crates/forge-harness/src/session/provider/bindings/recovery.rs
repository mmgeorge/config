//! Close provider threads, escalating to instance shutdown when native collection fails.

use super::event_reader::wait_for_consumption;
use super::*;
use crate::session::provider::threads::ThreadHandle;
use std::time::Duration;

/// Bound session closure independently of instance shutdown.
pub(super) const SESSION_CLOSE_DEADLINE: Duration = Duration::from_secs(10);

impl Provider {
    /// Close the requested thread and collect its outstanding native work.
    pub async fn close_thread(
        &self,
        identity: &ThreadIdentity,
    ) -> Result<Option<BindingId>, ProviderError> {
        self.fork_routes.cancel(Some(identity));
        if let Some(thread) = self.threads.lock().await.get(identity).cloned() {
            thread.observation
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .clear_configuration();
            thread.closing
                .store(true, std::sync::atomic::Ordering::Release);
            if let Some(registry) = thread
                .observation
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .ownership()
            {
                registry
                    .lock()
                    .unwrap_or_else(std::sync::PoisonError::into_inner)
                    .retire();
            }
            thread.changed.notify_waiters();
            thread.open_operation.cancel();
            if let Some(bound) = thread.open_binding.get() {
                bound.mark_retiring();
            }
            for invocation in thread.invocations.lock().await.values() {
                invocation.cancel();
            }
        }
        // Close locks only this thread. Other threads keep running.
        let _admission = self.provider_shared().await;
        let _thread_lock = self
            .lock_thread_exclusive(ProviderOperation::ThreadClose, identity, None)
            .await?;
        self.retire_thread(identity).await
    }

    /// Collect all bindings and preserve every distinct cleanup failure.
    pub async fn shutdown(&self) -> Result<(), ProviderError> {
        self.closed
            .store(true, std::sync::atomic::Ordering::Release);
        self.history_operations.close();
        self.fork_routes.cancel(None);
        let mut errors = Vec::new();
        // Revoke pending opens before waiting for their shared admission guards.
        let pending = self
            .threads
            .lock()
            .await
            .values()
            .cloned()
            .collect::<Vec<_>>();
        for thread in pending {
            thread
                .observation
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .clear_configuration();
            thread
                .closing
                .store(true, std::sync::atomic::Ordering::Release);
            thread.open_operation.cancel();
            thread.changed.notify_waiters();
            for invocation in thread.invocations.lock().await.values() {
                invocation.cancel();
            }
            if let Some(bound) = thread.open_binding.get() {
                bound.mark_retiring();
            }
        }
        let _admission = self.admission.write().await;
        let thread_ids = self
            .threads
            .lock()
            .await
            .keys()
            .cloned()
            .collect::<Vec<_>>();
        // A retirement that fails before native shutdown may only have observed work that native
        // shutdown has yet to join, such as an interrupted open whose retained operation still
        // reports its interruption. Report that failure if the thread still cannot close
        // after shutdown, or if native shutdown itself fails. After native
        // shutdown, an open that stays uncertain settles too: no native process remains that
        // could hold what it may have created.
        let mut provisional = Vec::new();
        for identity in thread_ids {
            match tokio::time::timeout(SESSION_CLOSE_DEADLINE, self.retire_thread(&identity))
                .await
            {
                Ok(Ok(_)) => {}
                Ok(Err(error)) => provisional.push((identity, error)),
                Err(_) => provisional.push((
                    identity,
                    failure(ProviderOperation::ThreadClose, ProviderErrorKind::Timeout),
                )),
            }
        }
        if let Err(error) = self.utility.shutdown().await {
            errors.push(error);
        }
        let context = OperationControl::fresh(ProviderOperation::Shutdown)?.context();
        let shutdown = trace(
            ProviderOperation::Shutdown,
            self.binding_collection.lease().release(context),
        )
        .await;
        if matches!(shutdown, Ok(false)) {
            // A shared adapter stays live. Escalate only failed thread closes.
            for (identity, primary) in provisional {
                match self.recover_retained_binding(&identity, &primary).await {
                    Ok(true) => {
                        if let Err(error) = self.retire_thread(&identity).await {
                            errors.extend([primary, error]);
                        }
                    }
                    Ok(false) => errors.push(primary),
                    Err(error) => errors.extend([primary, error]),
                }
            }
            return combine_cleanup_errors(errors);
        }
        match shutdown.map(|_| ()) {
            Ok(()) => {
                self.binding_collection.confirm_collection();
                let remaining = self
                    .threads
                    .lock()
                    .await
                    .keys()
                    .cloned()
                    .collect::<Vec<_>>();
                let mut retired = std::collections::HashSet::new();
                for identity in remaining {
                    match self.retire_thread(&identity).await {
                        Ok(_) => {
                            retired.insert(identity);
                        }
                        Err(error) => errors.push(error),
                    }
                }
                errors.extend(
                    provisional
                        .into_iter()
                        .filter(|(identity, _)| !retired.contains(identity))
                        .map(|(_, error)| error),
                );
            }
            Err(error) => {
                errors.extend(provisional.into_iter().map(|(_, error)| error));
                errors.push(error);
            }
        }
        combine_cleanup_errors(errors)
    }

    /// Drain the retained event reader before reopening the thread.
    async fn retire_thread(&self, identity: &ThreadIdentity) -> Result<Option<BindingId>, ProviderError> {
        self.clear_startup_resources(identity);
        let thread = self.threads.lock().await.get(identity).cloned();
        let Some(thread) = thread else {
            return Ok(self.binding_collection.retired_binding(identity));
        };
        thread
            .closing
            .store(true, std::sync::atomic::Ordering::Release);
        thread
            .observation
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .clear_configuration();
        thread.changed.notify_waiters();
        let mut errors = Vec::new();
        for invocation in thread.invocations.lock().await.values() {
            invocation.cancel();
        }
        if self.session_lost() {
            self.await_disposal().await?;
            if let Some(opening) = thread.open_operation.pending_id() {
                thread.open_operation.release_stopped(&opening);
            }
        }
        if thread.open_binding.get().is_none()
            && let Some(opened) = thread
                .open_operation
                .collect(&self.operations, self.binding_collection.clone())
                .await?
        {
            let bound = NativeBinding::install(self, identity, &thread, opened, None);
            thread.open_binding.set(bound).map_err(|_bound| {
                failure(
                    ProviderOperation::ThreadClose,
                    ProviderErrorKind::OperationConflict,
                )
            })?;
        }
        let retired_binding = thread
            .open_binding
            .get()
            .map(|bound| bound.binding.id.clone());
        if let Some(native) = thread.open_binding.get() {
            native
                .collect(&thread, identity, &self.operations, &mut errors)
                .await?;
        }
        // Failed native collection still owns its producer and reader for the next close attempt.
        combine_cleanup_errors(errors)?;
        if let Some(endpoint) = thread.endpoint.get() {
            endpoint.server.close().await.map_err(|error| {
                failure_with_source(
                    ProviderOperation::ThreadClose,
                    ProviderErrorKind::Runtime,
                    error,
                )
            })?;
        }
        // The session takes the event receiver while holding the thread lock shared.
        // With the exclusive lock held here, an untaken receiver cannot gain a reader.
        // Drop it to release the watermark wait when a binding opened only as a fork source.
        thread.receiver.lock().await.take();
        // The closed native reader may leave events queued for the session.
        // Keep the binding routable until the session consumes that prefix, refuses an event,
        // or releases the receiver.
        let watermark = thread
            .observation
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .published();
        wait_for_consumption(&thread, watermark).await?;
        thread.invocations.lock().await.clear();
        if let Some(scope) = &thread.process_scope {
            scope.finish().map_err(process_scope_failure)?;
        }
        let mut threads = self.threads.lock().await;
        threads.remove(identity);
        if let Some(binding) = &retired_binding {
            self.binding_collection.retire(binding);
            self.binding_collection
                .record_retired(identity, binding.clone());
        }
        Ok(retired_binding)
    }

    /// Close the thread first. Escalate failed collection to its provider instance.
    pub(crate) async fn retire_interrupted_binding(
        &self,
        identity: &ThreadIdentity,
        engine: &ThreadHandle,
    ) -> Result<(), ProviderError> {
        // The unanswered interrupt can still hold the execution driver. Revoke its
        // dispatch before closing the binding, independently of native escalation.
        engine.begin_forced_stop();
        let primary = match self.close_binding_before_shutdown(identity).await {
            Ok(_) => return Ok(()),
            Err(error) => error,
        };
        match self.recover_retained_binding(identity, &primary).await {
            Ok(true) => Ok(()),
            Ok(false) => Err(primary),
            Err(secondary) => Err(ProviderError::Combined {
                primary: Box::new(primary),
                secondary: vec![secondary],
            }),
        }
    }

    /// Give the affected session a bounded opportunity to close before shutting down its instance.
    pub(in crate::session::provider) async fn close_binding_before_shutdown(
        &self,
        identity: &ThreadIdentity,
    ) -> Result<Option<BindingId>, ProviderError> {
        if self.session_lost() {
            self.await_disposal().await?;
        }
        tokio::time::timeout(SESSION_CLOSE_DEADLINE, self.close_thread(identity))
            .await
            .map_err(|_| {
                ProviderError::failure(ProviderOperation::ThreadClose, ProviderErrorKind::Timeout)
            })?
    }

    /// Escalate only if graceful retirement left native work uncollected.
    pub(crate) async fn recover_retained_binding(
        &self,
        identity: &ThreadIdentity,
        primary: &ProviderError,
    ) -> Result<bool, ProviderError> {
        let Some(thread) = self.threads.lock().await.get(identity).cloned() else {
            return Ok(false);
        };
        if !thread.closing.load(std::sync::atomic::Ordering::Acquire) {
            return Ok(false);
        }
        let native_retained = match thread.open_binding.get() {
            Some(bound) => !bound.has_retired(),
            None => thread.open_operation.pending_id().is_some(),
        };
        if !native_retained
            && thread
                .process_scope
                .as_ref()
                .is_none_or(|scope| scope.finish().is_ok())
        {
            return Ok(false);
        }
        self.shutdown_retained_instance(identity, primary).await?;
        Ok(true)
    }

    /// Close admission to this thread before escalating to instance shutdown.
    /// Other threads of the instance learn of invalidation through their event streams.
    async fn shutdown_retained_instance(
        &self,
        identity: &ThreadIdentity,
        primary: &ProviderError,
    ) -> Result<(), ProviderError> {
        let Some(thread) = self.threads.lock().await.get(identity).cloned() else {
            return Ok(());
        };
        thread.closing
            .store(true, std::sync::atomic::Ordering::Release);
        thread.open_operation.cancel();
        if let Ok(invocations) = thread.invocations.try_lock() {
            for invocation in invocations.values() {
                invocation.cancel();
            }
        }
        if let Some(bound) = thread.open_binding.get() {
            bound.mark_retiring();
            let forwarded = thread
                .observation
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .forwarded();
            bound.relay_stop.send_replace(Some(forwarded));
        }
        thread.changed.notify_waiters();
        let session_id = identity.session_id();
        tracing::warn!(target: "forge::record", event_name = "provider.shutdown.requested",
            %session_id, error = %primary);
        let result = shutdown_instance(self.binding_collection.lease()).await;
        tracing::info!(target: "forge::record", event_name = "provider.shutdown.finished",
            %session_id, succeeded = result.is_ok());
        result?;
        self.binding_collection.confirm_collection();
        Ok(())
    }

    /// Remove the thread after failed collection and confirmed instance shutdown.
    pub(crate) async fn recover_uncollected_binding(
        &self,
        identity: &ThreadIdentity,
        engine: Option<&ThreadHandle>,
        primary: &ProviderError,
    ) -> Result<(), ProviderError> {
        if let Some(engine) = engine {
            engine.begin_forced_stop();
        }
        if !self.recover_retained_binding(identity, primary).await? {
            self.close_binding_before_shutdown(identity).await?;
            return Ok(());
        }
        let Some(thread) = self.threads.lock().await.get(identity).cloned() else {
            return Ok(());
        };
        let Some(bound) = thread.open_binding.get() else {
            self.close_binding_before_shutdown(identity).await?;
            return Ok(());
        };
        if let Some(scope) = &thread.process_scope {
            scope.finish().map_err(process_scope_failure)?;
        }
        self.threads.lock().await.remove(identity);
        bound
            .relay_stop
            .send_replace(Some(bound.registrations.watermark()));
        if let Ok(mut relay) = bound.relay.try_lock()
            && let Some(task) = relay.take()
        {
            task.abort();
        }
        self.binding_collection
            .record_retired(identity, bound.binding.id.clone());
        Ok(())
    }
}

/// Use a fresh shutdown context because the operation that failed may have expired.
pub(in crate::session::provider) async fn shutdown_instance(
    instance: &forge_provider_api::registry::ProviderLease,
) -> Result<(), ProviderError> {
    if instance.invalidated() {
        return instance.confirm_recovery().await;
    }
    let context = OperationControl::fresh(ProviderOperation::Shutdown)?.context();
    trace(
        ProviderOperation::Shutdown,
        instance.shutdown_instance(context),
    )
    .await
}
