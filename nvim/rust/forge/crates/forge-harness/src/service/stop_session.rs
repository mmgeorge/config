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
        crate::protocol::session::StoppedSession {
            stopped: session_id.into(),
            runtime_epoch,
        },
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
            .stopped_epoch(session_id)?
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
        .map_err(|_| crate::error::HarnessError::Poisoned("stopped session map poisoned"))?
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
    let mut failure = None;
    controller.stop_inherited_model_resolution();
    if let Err(error) = controller.plan_review.close_all() {
        retain_failure(&mut failure, error);
    }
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
        if let Err(error) = fork.wait().await
            && !provider_fork_cancelled(&error)
        {
            retain_failure(
                &mut failure,
                error.context("provider fork failed while stopping the session"),
            );
        }
    }

    if let Err(error) = controller.finish_exchange_owner().await {
        retain_failure(&mut failure, error);
    }
    if let Some(control) = controller.provider_handle().mock_response_control()
        && let Err(error) = control.cancel_session(session_id).await {
            retain_failure(&mut failure, error);
        }
    if let Err(error) = controller.finish_prompt_workers().await {
        retain_failure(&mut failure, error);
    }
    {
        let mut startup = controller.provider_startup.lock().await;
        if let Some(task) = startup.as_mut() {
            let outcome = (&mut *task).await;
            let startup_failure = task.failure();
            startup.take();
            if let Err(error) = outcome {
                retain_failure(
                    &mut failure,
                    crate::error::HarnessError::from(error),
                );
            }
            if let Some(error) = startup_failure {
                retain_failure(
                    &mut failure,
                    crate::error::HarnessError::from(error)
                        .context("provider startup failed during session stop"),
                );
            }
        }
    }
    if let Err(error) = controller.finish_session_events().await {
        retain_failure(&mut failure, error);
    }
    if let Err(error) = controller.stop_session_tasks("during session stop").await {
        retain_failure(&mut failure, error);
    }

    let execution = controller.broker.lock().await.execution_registry();
    if let Err(error) = execution
        .forget(&crate::provider::ThreadOwner::root(session_id))
        .await
        .context("forget the stopped provider session")
    {
        retain_failure(&mut failure, error);
    }
    match controller.presentation.lock() {
        Ok(mut presentation) => {
            if let Err(error) = presentation.close_all() {
                retain_failure(
                    &mut failure,
                    error,
                );
            }
        }
        Err(_) => retain_failure(
            &mut failure,
            crate::error::HarnessError::Poisoned("session presentation lock poisoned"),
        ),
    }
    match failure {
        Some(error) => Err(error),
        None => Ok(()),
    }
}

fn provider_fork_cancelled(error: &crate::error::HarnessError) -> bool {
    match error.kind() {
        crate::error::HarnessError::TurnCancelled(_) => true,
        crate::error::HarnessError::ProviderError(error) => match error.as_ref() {
            crate::provider::ProviderError::Cancelled => true,
            crate::provider::ProviderError::Failure { failure, .. } => {
                failure.kind() == forge_provider_api::ProviderFailureKind::Cancelled
            }
            _ => false,
        },
        _ => false,
    }
}

fn retain_failure(failure: &mut Option<crate::error::HarnessError>, secondary: impl Into<crate::error::HarnessError>) {
    let secondary = secondary.into();
    *failure = Some(match failure.take() {
        Some(primary) => primary.with_secondary(secondary),
        None => secondary,
    });
}
