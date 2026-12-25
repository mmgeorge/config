//! Collect and unload a single saved session at the editor's request.

use super::*;
use super::session_handle::retain_shutdown_failure;

/// Stop a live session without loading an inactive session from disk.
pub(super) async fn respond(
    registry: &SessionRegistry,
    session_id: &str,
    request_id: u64,
    sink: &MessageSender,
) -> Result<()> {
    let runtime_epoch = stop(registry, session_id).await?;
    sink.send_control_response(Response::success(
        request_id,
        crate::protocol::session::StoppedSession {
            stopped: session_id.into(),
            runtime_epoch,
        },
    )?)
    .await?;
    Ok(())
}

/// Fence new work, retain the handle through collection, then release its lease and slot.
async fn stop(registry: &SessionRegistry, session_id: &str) -> Result<String> {
    // Mark the session as closing before allowing other sessions to open during shutdown.
    let reopen = registry.reopen.lock().await;
    let mut sessions = registry.sessions.write().await;
    let Some(handle) = sessions.handles.get(session_id).cloned() else {
        return sessions
            .stopped_epochs
            .get(session_id)
            .cloned()
            .context("Harness session is not active");
    };
    let Ok(_stop) = handle.stop_request.try_lock() else {
        crate::error::bail!("Harness session is already closing");
    };
    let runtime_epoch = handle.services.view.runtime_epoch().to_owned();
    sessions
        .stopped_epochs
        .insert(session_id.to_owned(), runtime_epoch.clone());
    handle.begin_shutdown();
    drop(sessions);
    drop(reopen);

    // A timeout drops the waiter. The registry retains the same handle and its joins for a retry.
    tokio::time::timeout(Duration::from_secs(60), collect(&handle, session_id))
        .await
        .context("Harness session stop did not settle before its deadline")??;

    handle.session.lock().await.release_lease()?;
    handle.services.provider_slot.close();
    handle.services.command_lock.close();
    registry.sessions.write().await.handles.remove(session_id);
    Ok(runtime_epoch)
}

/// Settle all handle work and retire the provider and document state.
async fn collect(handle: &SessionHandle, session_id: &str) -> Result<()> {
    let mut failure = None;
    if let Err(error) = handle.plan_review.close_all() {
        retain_shutdown_failure(&mut failure, error);
    }
    // Keep the workers and provider slot available for a retry if the session task fails to stop.
    if let Err(error) = handle.finish_session_task().await {
        return Err(match failure {
            Some(primary) => primary.with_secondary(error),
            None => error,
        });
    }
    if let Some(control) = handle.provider_handle().mock_response_control() {
        control.cancel_session(session_id);
    }
    if let Err(error) = handle.finish_prompt_workers().await {
        retain_shutdown_failure(&mut failure, error);
    }
    {
        let mut startup = handle.provider_startup.lock().await;
        if let Some(task) = startup.as_mut() {
            let outcome = (&mut task.task).await;
            let startup_failure = task.failure();
            startup.take();
            if let Err(error) = outcome {
                retain_shutdown_failure(&mut failure, error);
            }
            // Stop can close the handle before startup commits its provider identity.
            if let Some(error) = startup_failure
                && !matches!(
                    error,
                    crate::session::provider_lifecycle::ProviderLifecycleError::SessionClosed
                )
            {
                retain_shutdown_failure(
                    &mut failure,
                    crate::error::HarnessError::from(error)
                        .context("provider startup failed during session stop"),
                );
            }
        }
    }
    if let Err(error) = handle.finish_session_events().await {
        retain_shutdown_failure(&mut failure, error);
    }
    if let Err(error) = handle.stop_session_tasks("during session stop").await {
        retain_shutdown_failure(&mut failure, error);
    }

    let execution = handle.session.lock().await.provider_threads();
    if let Err(error) = execution
        .forget(&crate::session::provider::SessionId::from(session_id))
        .await
        .context("forget the stopped provider session")
    {
        retain_shutdown_failure(&mut failure, error);
    }
    if let Err(error) = handle.drain_provider().await {
        retain_shutdown_failure(&mut failure, error);
    }
    if let Err(error) = handle.close_transcript() {
        retain_shutdown_failure(&mut failure, error);
    }
    match failure {
        Some(error) => Err(error),
        None => Ok(()),
    }
}
