//! Close provider threads, escalating to instance shutdown when native collection fails.

use super::*;
use std::time::Duration;

/// Bound session closure independently of instance shutdown.
pub(super) const SESSION_CLOSE_DEADLINE: Duration = Duration::from_secs(10);

/// Drain the retained event reader before reopening the thread.
pub(super) async fn retire_thread(
    provider: &Provider,
    identity: &ThreadIdentity,
) -> Result<Option<BindingId>, ProviderError> {
    provider.clear_startup_resources(identity);
    let thread = provider.threads.lock().await.get(identity).cloned();
    let Some(thread) = thread else {
        return Ok(provider.binding_collection.retired_binding(identity));
    };
    thread
        .closing
        .store(true, std::sync::atomic::Ordering::Release);
    thread
        .event_progress
        .state
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner)
        .clear_configuration();
    thread.event_progress.changed.notify_waiters();
    let mut errors = Vec::new();
    for callbacks in thread.turn_callbacks.lock().await.values() {
        callbacks.cancel();
    }
    if provider.session_lost() {
        provider.await_disposal().await?;
        if let Some(opening) = thread.open_operation.pending_id() {
            thread.open_operation.release_stopped(&opening);
        }
    }
    if thread.open_binding.get().is_none()
        && let Some(opened) = thread
            .open_operation
            .collect(provider.binding_collection.clone())
            .await?
    {
        let bound = NativeBinding::install(provider, identity, &thread, opened, None);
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
        native.collect(&thread, identity, &mut errors).await?;
    }
    // Failed native collection still owns its producer and reader for the next close attempt.
    combine_errors(errors)?;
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
        .event_progress
        .state
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner)
        .published();
    thread
        .event_progress
        .wait_for_consumption(watermark)
        .await?;
    thread.turn_callbacks.lock().await.clear();
    if let Some(processes) = &thread.processes {
        processes.finish().map_err(process_cleanup_failure)?;
    }
    let mut threads = provider.threads.lock().await;
    threads.remove(identity);
    if let Some(binding) = &retired_binding {
        provider.binding_collection.retire(binding);
        provider.binding_collection
            .record_retired(identity, binding.clone());
    }
    Ok(retired_binding)
}

/// Close admission to this thread before escalating to instance shutdown.
/// Other threads of the instance learn of invalidation through their event streams.
pub(super) async fn shutdown_retained_instance(
    provider: &Provider,
    identity: &ThreadIdentity,
    primary: &ProviderError,
) -> Result<(), ProviderError> {
    let Some(thread) = provider.threads.lock().await.get(identity).cloned() else {
        return Ok(());
    };
    thread
        .closing
        .store(true, std::sync::atomic::Ordering::Release);
    thread.open_operation.cancel();
    if let Ok(turns) = thread.turn_callbacks.try_lock() {
        for callbacks in turns.values() {
            callbacks.cancel();
        }
    }
    if let Some(bound) = thread.open_binding.get() {
        bound.mark_retiring();
        let forwarded = thread
            .event_progress
            .state
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .forwarded();
        bound.relay_stop.send_replace(Some(forwarded));
    }
    thread.event_progress.changed.notify_waiters();
    let session_id = identity.session_id();
    tracing::warn!(target: "forge::record", event_name = "provider.shutdown.requested",
        %session_id, error = %primary);
    let result =
        super::super::operation::shutdown_instance(provider.binding_collection.lease()).await;
    tracing::info!(target: "forge::record", event_name = "provider.shutdown.finished",
        %session_id, succeeded = result.is_ok());
    result?;
    provider.binding_collection.confirm_collection();
    Ok(())
}

/// Retire threads and retry incomplete closes after native shutdown.
pub(super) async fn collect_bindings(provider: &Provider) -> Result<(), ProviderError> {
    let mut errors = Vec::new();
    // Revoke pending opens before waiting for their shared admission guards.
    let pending = provider
        .threads
        .lock()
        .await
        .values()
        .cloned()
        .collect::<Vec<_>>();
    for thread in pending {
        thread
            .event_progress
            .state
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .clear_configuration();
        thread
            .closing
            .store(true, std::sync::atomic::Ordering::Release);
        thread.open_operation.cancel();
        thread.event_progress.changed.notify_waiters();
        for callbacks in thread.turn_callbacks.lock().await.values() {
            callbacks.cancel();
        }
        if let Some(bound) = thread.open_binding.get() {
            bound.mark_retiring();
        }
    }
    let _admission = provider.admission.write().await;
    let thread_ids = provider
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
        match tokio::time::timeout(SESSION_CLOSE_DEADLINE, retire_thread(provider, &identity)).await
        {
            Ok(Ok(_)) => {}
            Ok(Err(error)) => provisional.push((identity, error)),
            Err(_) => provisional.push((
                identity,
                failure(ProviderOperation::ThreadClose, ProviderErrorKind::Timeout),
            )),
        }
    }
    if let Err(error) = provider.utility.shutdown().await {
        errors.push(error);
    }
    let context = OperationControl::fresh(ProviderOperation::Shutdown)?.context();
    let shutdown = trace(
        ProviderOperation::Shutdown,
        provider.binding_collection.lease().release(context),
    )
    .await;
    if matches!(shutdown, Ok(false)) {
        // A shared adapter stays live. Escalate only failed thread closes.
        for (identity, primary) in provisional {
            match provider.recover_retained_binding(&identity, &primary).await {
                Ok(true) => {
                    if let Err(error) = retire_thread(provider, &identity).await {
                        errors.extend([primary, error]);
                    }
                }
                Ok(false) => errors.push(primary),
                Err(error) => errors.extend([primary, error]),
            }
        }
        return combine_errors(errors);
    }
    match shutdown.map(|_| ()) {
        Ok(()) => {
            provider.binding_collection.confirm_collection();
            let remaining = provider
                .threads
                .lock()
                .await
                .keys()
                .cloned()
                .collect::<Vec<_>>();
            let mut retired = std::collections::HashSet::new();
            for identity in remaining {
                match retire_thread(provider, &identity).await {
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
    combine_errors(errors)
}
