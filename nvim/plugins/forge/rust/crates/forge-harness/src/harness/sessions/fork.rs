use {
  super::*,
  crate::{
    history::session::repository as session_history,
    session::{ProvisionalFork, SessionOpening},
  },
};

/// Reserve the selected fork, letting attached callers see its pinned history
/// during the copy.
pub(super) async fn start_session_fork(
  host: &HarnessService,
  session_id: String,
  params: crate::protocol::session::ForkSession,
  response_id: Option<u64>,
  attachment: Option<crate::protocol::session::Attachment>,
  target: crate::session::ForkTarget,
  message_sink: &outbound::Sender,
) -> Result<()> {
  let source_session_id = params.session_id.as_deref().unwrap_or(&session_id);
  let attached = attachment.is_some();
  let workspace = host.workspace().await?;
  let source = host.find_session(source_session_id).await;
  let provider = source.as_ref().map(|handle| handle.provider_handle());
  let mut descriptor = match &provider {
    Some(provider) => provider.descriptor().clone(),
    None => {
      let saved = host.saved_root(&workspace, source_session_id)?;
      let kind = workspace.runtime.providers.select(&saved.provider)?;
      workspace.runtime.providers.resolve(&kind)?.descriptor()
    },
  };
  descriptor.capability.live_fork = match &provider {
    Some(provider) => {
      provider
        .supports_live_fork(&crate::session::provider::ThreadIdentity::root(source_session_id))
        .await
    },
    None => false,
  };
  let data_root = Path::new(&workspace.initialize.data_root);
  let live_source = match &source {
    Some(source) => source.inspect(|live| Ok(crate::session::fork::live_fork_source(live))).await?,
    None => None,
  };
  let pending = {
    let store = crate::history::writer::HistoryWriter::lease_for(data_root)?;
    crate::session::fork::select_fork(
      &store,
      &workspace.runtime.settings_cache,
      &descriptor,
      &session_id,
      &params,
      target,
      live_source,
    )?
  };
  if provider.is_none()
    && let Some(request) = &pending.provider_request
  {
    ensure!(
      request.checkpoint_id.is_some(),
      "a saved conversation needs a native checkpoint to fork"
    );
  }
  let native_fork = pending.provider_request.is_some();
  let handle = if native_fork {
    // Editor attachments and fork callers share the same session handle.
    let _opening = host.openings.for_session(&pending.child.id).lock_owned().await;
    let initialize = workspace.initialize.clone();
    let runtime = workspace.runtime.clone();
    let live = tokio::task::spawn_blocking(move || {
      let fork = ProvisionalFork {
        pending,
        source_provider: provider,
      };
      Execution::open(initialize, runtime, SessionOpening::NativeFork(Box::new(fork)))
    })
    .await
    .context("fork reservation worker failed")??;
    host.publish_session(live).await?
  }
  else {
    // A discussion with no native source can commit its standalone reservation
    // immediately.
    let child_id = {
      let mut store = crate::history::writer::HistoryWriter::lease_for(data_root)?;
      session_history::commit_session_fork(&mut store, pending.record, pending.creation, None)?
    };
    host
      .resolve(&child_id)
      .await
      .context("open forked session")?
  };
  let child_id = handle.state.session_id().to_owned();
  if native_fork
    && !attached
    && let Err(error) = handle.wait_for_provider(message_sink).await
  {
    let error = error.context("copy the selected native checkpoint");
    let cleanup = handle.stop_failed_session(true).await;
    host.remove_if_current(&child_id, &handle).await;
    return Err(match cleanup {
      Ok(()) => error,
      Err(cleanup) => error.with_secondary(cleanup),
    });
  }
  if let Some(response_id) = response_id {
    let event_cursor = handle.state.output.event_cursor();
    let snapshot = handle.attachment_snapshot()?;
    attachment::send_attached(
      &handle,
      response_id,
      message_sink,
      event_cursor,
      snapshot,
      attachment,
    )
    .await?;
  }
  if !native_fork && !attached {
    handle.start_provider(message_sink).await;
  }
  Ok(())
}
