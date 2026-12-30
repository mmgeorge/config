//! Collect and unload a single saved session at the editor's request.

use {
  super::{session::retain_shutdown_failure, *},
  crate::protocol::session::StoppedSession,
  forge_protocol::CommandOutput,
};

/// Stop a live session without loading an inactive session from disk.
pub(super) async fn stop_session(
  host: &HarnessService,
  stopped: String,
) -> Result<CommandOutput> {
  let runtime_epoch = stop(host, &stopped).await?;
  Ok(CommandOutput::encode(StoppedSession { stopped, runtime_epoch })?)
}

/// Fence new work, retain the handle through collection, then release its lease
/// and slot.
async fn stop(host: &HarnessService, session_id: &str) -> Result<String> {
  let opening = host.openings.for_session(session_id).lock_owned().await;
  let mut sessions = host.sessions.write().await;
  let Some(handle) = sessions.handles.get(session_id).cloned()
  else {
    return sessions
      .stopped_epochs
      .get(session_id)
      .cloned()
      .context("Harness session is not active");
  };
  let Ok(_stop) = handle.stop_request.try_lock()
  else {
    crate::error::bail!("Harness session is already closing");
  };
  let runtime_epoch = handle.state.runtime_epoch().to_owned();
  sessions
    .stopped_epochs
    .insert(session_id.to_owned(), runtime_epoch.clone());
  handle.begin_shutdown();
  drop(sessions);
  drop(opening);

  // A timeout drops the waiter. Harness retains the same session and its
  // joins for a retry.
  let startup_failure = tokio::time::timeout(Duration::from_secs(60), collect(host, &handle, session_id))
    .await
    .context("Harness session stop did not settle before its deadline")??;
  if let Some(error) = startup_failure {
    return Err(
      crate::error::HarnessError::from(error)
        .context("provider startup failed during session stop"),
    );
  }

  handle.release_lease();
  handle.state.provider_slot.close();
  handle.state.command_lock.close();
  host.remove_if_current(session_id, &handle).await;
  Ok(runtime_epoch)
}

/// Finish the session's work and close its provider thread and documents.
///
/// Get the error if the provider never started. Nothing is left running then,
/// so the caller decides whether it matters.
pub(super) async fn collect(
  host: &HarnessService,
  handle: &Arc<Session>,
  session_id: &str,
) -> Result<Option<crate::session::provider_lifecycle::ProviderLifecycleError>> {
  let mut failure = None;
  if let Err(error) = handle.state.reviews.close_all() {
    retain_shutdown_failure(&mut failure, error);
  }
  if let Err(error) = handle.finish_session_task().await {
    let error = match failure {
      Some(primary) => primary.with_secondary(error),
      None => error,
    };
    // A retained worker can retry shutdown. A joined, panicked worker can
    // never answer again. Collect its provider before releasing the opening.
    if handle.session_task.lock().await.is_none() {
      if let Err(cleanup) = handle.stop_failed_session(true).await {
        return Err(error.with_secondary(cleanup));
      }
      host.remove_if_current(session_id, handle).await;
    }
    return Err(error);
  }
  let startup_failure = match handle.finish_provider_startup().await {
    Ok(outcome) => outcome,
    Err(error) => {
      retain_shutdown_failure(&mut failure, error);
      None
    },
  };
  handle.state.inputs.retire();

  let execution = handle.provider_threads();
  if let Err(error) = execution
    .forget(&crate::session::provider::SessionId::from(session_id))
    .await
    .context("forget the stopped provider session")
  {
    retain_shutdown_failure(&mut failure, error);
  }
  if let Err(error) = handle.drain_provider(execution).await {
    retain_shutdown_failure(&mut failure, error);
  }
  if let Err(error) = handle.close_transcript() {
    retain_shutdown_failure(&mut failure, error);
  }
  match failure {
    Some(error) => Err(error),
    None => Ok(startup_failure),
  }
}
