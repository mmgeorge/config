use {
  super::*,
  crate::protocol::session::{DeleteSession, DeletedSession},
  forge_protocol::CommandOutput,
};

/// Close the idle session before deleting its saved records.
pub(super) async fn delete_session(
  host: &HarnessService,
  source_session_id: &str,
  DeleteSession { session_id: target }: DeleteSession,
) -> Result<CommandOutput> {
  ensure!(target != source_session_id, "cannot delete the active session");
  let workspace = host.workspace().await?;
  let _opening = host.openings.for_session(&target).lock_owned().await;
  let (selected, stopping) = {
    let sessions = host.sessions.read().await;
    (
      sessions.handles.get(&target).cloned(),
      sessions.stopped_epochs.contains_key(&target),
    )
  };
  let _stop = selected
    .as_ref()
    .map(|handle| handle.stop_request.try_lock())
    .transpose()
    .context("cannot delete a session while its stop is in progress")?;
  ensure!(
    selected.is_none() || !stopping,
    "cannot delete a session while its stop is incomplete"
  );
  if let Some(handle) = &selected
    && !handle.input_stopping.load(Ordering::Acquire)
  {
    require_idle_deletion(handle)?;
    handle.begin_shutdown();
  }
  delete_stopping_session(
    host,
    Path::new(&workspace.initialize.data_root),
    &target,
    selected.as_ref(),
  )
  .await?;
  Ok(CommandOutput::encode(DeletedSession { deleted: target })?)
}

/// Quiesce a handle already marked stopping, then delete the session's durable
/// records.
async fn delete_stopping_session(
  host: &HarnessService,
  data_root: &Path,
  target: &str,
  selected: Option<&Arc<Session>>,
) -> Result<()> {
  if let Some(handle) = selected {
    // The session continues settling accepted commands if the deletion wait
    // ends early.
    tokio::time::timeout(Duration::from_secs(60), super::stop_session::collect(host, handle, target))
      .await
      .context("session did not stop before deletion")??;
    require_idle_deletion(handle)?;
    handle.release_lease();
    handle.state.provider_slot.close();
    handle.state.command_lock.close();
    host.remove_if_current(target, handle).await;
  }
  crate::history::writer::HistoryWriter::lease_for(data_root)?.delete_session(target)?;
  host.sessions.write().await.stopped_epochs.remove(target);
  Ok(())
}

/// Reject deletion while any local execution, input, or check still owns
/// session work.
fn require_idle_deletion(handle: &Session) -> Result<()> {
  // A closed semaphore means a failed collection fenced the session, not that
  // work is running.
  let blocked = |error: tokio::sync::TryAcquireError, work: &str| {
    match error {
        tokio::sync::TryAcquireError::NoPermits => {
            crate::error::HarnessError::Rejected(format!("cannot delete a session with active {work}"))
        }
        tokio::sync::TryAcquireError::Closed => crate::error::HarnessError::Rejected("cannot delete this session because its last execution could not be confirmed stopped; restart Harness and delete it again".to_string()),
    }
  };
  let _control = handle
    .state
    .command_lock
    .clone()
    .try_acquire_owned()
    .map_err(|error| blocked(error, "control work"))?;
  let _execution = handle
    .state
    .provider_slot
    .try_acquire()
    .map_err(|error| blocked(error, "execution"))?;
  ensure!(
    handle.state.inputs.snapshot()?.messages.is_empty(),
    "cannot delete a session with queued input"
  );
  ensure!(
    handle.state.checks.active()?.is_none(),
    "cannot delete a session with active checks"
  );
  Ok(())
}
