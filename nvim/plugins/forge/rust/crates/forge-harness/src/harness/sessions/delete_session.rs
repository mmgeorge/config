use super::*;

/// Close the idle session before deleting its saved records.
pub(super) async fn delete_session(
    registry: Arc<SessionRegistry>,
    source_session_id: &str,
    request: Request,
    message_sink: &MessageSender,
) -> Result<()> {
    let target = request
        .decode_params::<crate::protocol::session::DeleteSession>()
        .context("session.delete requires session_id")?
        .session_id;
    ensure!(
        target != source_session_id,
        "cannot delete the active session"
    );
    let selected = registry.get(&target).await;
    let _stop = selected
        .as_ref()
        .map(|handle| handle.stop_request.try_lock())
        .transpose()
        .context("cannot delete a session while its stop is in progress")?;
    if let Some(handle) = &selected {
        ensure!(
            !handle.input_stopping.load(Ordering::Acquire),
            "cannot delete a session while its stop is incomplete"
        );
        require_idle_deletion(handle)?;
        {
            let mut startup = handle.provider_startup.lock().await;
            if let Some(task) = startup.as_mut() {
                tokio::time::timeout(Duration::from_secs(60), &mut task.task)
                    .await
                    .context("session startup did not settle before deletion")?
                    .context("session startup failed before deletion")?;
                startup.take();
            }
        }
        handle.begin_shutdown();
    }
    let deleted = delete_stopping_session(&registry, &target, selected.as_ref()).await;
    if let Err(error) = deleted {
        // Evict the closed handle so a later deletion or explicit resume can take its lease.
        if let Some(handle) = &selected {
            registry.remove_if_current(&target, handle).await;
        }
        return Err(error);
    }
    message_sink
        .send_response(Response::success(
            request.id,
            crate::protocol::session::DeletedSession {
                deleted: target,
                provider_session_preserved: true,
            },
        )?)
        .await?;
    Ok(())
}

/// Quiesce a handle already marked stopping, then delete the session's durable records.
async fn delete_stopping_session(
    registry: &SessionRegistry,
    target: &str,
    selected: Option<&Arc<SessionHandle>>,
) -> Result<()> {
    if let Some(handle) = selected {
        // The session continues settling accepted commands if the deletion wait ends early.
        tokio::time::timeout(Duration::from_secs(60), handle.finish_session_task())
            .await
            .context("session did not stop before deletion")??;
        handle.finish_prompt_workers().await?;
        require_idle_deletion(handle)?;
        handle.stop_session_tasks("before deletion").await?;
        let execution = handle.session.lock().await.provider_threads();
        execution
            .forget(&crate::session::provider::SessionId::from(target))
            .await?;
        handle.drain_provider().await?;
    }
    let mut sessions = registry.sessions.write().await;
    ensure!(
        match (selected, sessions.handles.get(target)) {
            (Some(selected), Some(current)) => Arc::ptr_eq(selected, current),
            (None, None) => true,
            _ => false,
        },
        "session handle changed during deletion"
    );
    if let Some(handle) = selected {
        require_idle_deletion(handle)?;
        handle.session.lock().await.release_lease()?;
    }
    crate::history::writer::HistoryWriter::lease_for(Path::new(&registry.initialize.data_root))?
        .delete_session(target)?;
    if let Some(handle) = selected {
        handle.services.provider_slot.close();
        handle.services.command_lock.close();
        sessions.handles.remove(target);
    }
    sessions.stopped_epochs.remove(target);
    Ok(())
}

/// Reject deletion while any local execution, input, or check still owns session work.
fn require_idle_deletion(handle: &SessionHandle) -> Result<()> {
    // A closed semaphore means a failed collection fenced the session, not that work is running.
    let blocked = |error: tokio::sync::TryAcquireError, work: &str| {
        match error {
        tokio::sync::TryAcquireError::NoPermits => {
            crate::error::HarnessError::Rejected(format!("cannot delete a session with active {work}"))
        }
        tokio::sync::TryAcquireError::Closed => crate::error::HarnessError::Rejected("cannot delete this session because its last execution could not be confirmed stopped; restart Harness and delete it again".to_string()),
    }
    };
    let _control = handle
        .services.command_lock
        .clone()
        .try_acquire_owned()
        .map_err(|error| blocked(error, "control work"))?;
    let _execution = handle
        .services.provider_slot.try_acquire()
        .map_err(|error| blocked(error, "execution"))?;
    ensure!(
        handle.services.view.input.snapshot()?.messages.is_empty(),
        "cannot delete a session with queued input"
    );
    ensure!(
        handle.services.view.check_runner.active()?.is_none(),
        "cannot delete a session with active checks"
    );
    Ok(())
}
