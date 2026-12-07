//! Collect and unload a single saved session at the editor's request.

use super::*;

/// Stop the current owner without resolving an inactive session from disk.
pub(super) async fn respond(
    registry: &SessionControllerRegistry,
    session_id: &str,
    request_id: u64,
    sink: &MessageSender,
) -> Result<()> {
    let runtime_epoch = stop(registry, session_id).await?;
    sink.send_control_response(Response::success(
        request_id,
        json!({"stopped":session_id,"runtime_epoch":runtime_epoch}),
    )?)
    .await?;
    Ok(())
}

/// Fence new work, retain the controller through collection, then release its lease and slot.
async fn stop(registry: &SessionControllerRegistry, session_id: &str) -> Result<String> {
    // Coordinate with explicit resume only while claiming the owner. Other sessions can
    // continue to open while this one collects its native work.
    let reopen = registry.reopen.lock().await;
    let controllers = registry.controller_by_id.write().await;
    let Some(controller) = controllers.get(session_id).cloned() else {
        return registry
            .stopped_epoch(session_id)
            .context("Harness session is not active");
    };
    let _stop = controller
        .stop_request
        .try_lock()
        .context("Harness session is already closing")?;
    let runtime_epoch = controller.observer.runtime_epoch().to_owned();
    registry
        .stopped_epoch_by_id
        .lock()
        .expect("stopped session map poisoned")
        .insert(session_id.to_owned(), runtime_epoch.clone());
    controller.input_stopping.store(true, Ordering::Release);
    controller.coordinator.submissions.changed.notify_one();
    drop(controllers);
    drop(reopen);

    // A timeout drops the waiter. The registry retains the same controller and its joins for a retry.
    tokio::time::timeout(
        Duration::from_secs(60),
        collect(registry, &controller, session_id),
    )
    .await
    .context("Harness session stop did not settle before its deadline")??;

    controller.broker.lock().await.release_lease()?;
    controller.coordinator.execution.close();
    controller.coordinator.control.close();
    registry.controller_by_id.write().await.remove(session_id);
    Ok(runtime_epoch)
}

/// Settle all controller work and retire the provider and document state.
async fn collect(
    registry: &SessionControllerRegistry,
    controller: &SessionController,
    session_id: &str,
) -> Result<()> {
    controller.stop_inherited_model_resolution();
    controller.plan_review.close_all()?;
    registry
        .review_standby
        .lock()
        .await
        .close_session(session_id);
    let fork = {
        let _tasks = registry.fork_task.lock().await;
        registry
            .provider_fork_by_id
            .read()
            .await
            .get(session_id)
            .cloned()
    };
    if let Some(fork) = fork {
        fork.cancellation.cancel();
        // The outcome can be cancelled or failed. Both mean the fork has settled.
        let _ = fork.wait().await;
    }

    controller.finish_exchange_owner().await?;
    if let Some(control) = controller.provider_handle().mock_response_control() {
        control.cancel_session(session_id).await?;
    }
    controller.finish_prompt_workers().await?;
    {
        let mut startup = controller.provider_startup.lock().await;
        if let Some(task) = startup.as_mut() {
            let outcome = task.await;
            startup.take();
            outcome.context("provider startup failed during session stop")?;
        }
    }
    controller.finish_session_events().await?;
    controller.stop_session_tasks("during session stop").await?;

    let execution = controller.broker.lock().await.execution_registry();
    execution
        .forget(&crate::provider::ThreadOwner::root(session_id))
        .await
        .context("forget the stopped provider session")?;
    controller
        .presentation
        .lock()
        .map_err(|_| anyhow::anyhow!("session presentation lock poisoned"))?
        .close_all()?;
    Ok(())
}
