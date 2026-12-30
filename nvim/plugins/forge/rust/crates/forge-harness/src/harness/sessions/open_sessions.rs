use {super::*, crate::session::SessionOpening, forge_buffer::identity::DocumentId};

/// Track handles and stop epochs together. A timed-out stop can leave both
/// entries.
#[derive(Default)]
pub(super) struct SessionEntries {
  pub(super) handles: HashMap<String, Arc<Session>>,
  pub(super) stopped_epochs: HashMap<String, String>,
  /// Read-only transcripts, one per document that the editor shows.
  pub(super) saved_timelines: Vec<Arc<SharedTimeline>>,
}

#[async_trait::async_trait]
impl crate::session::tools::origin::OriginInput for HarnessService {
  async fn send_to_origin(
    &self,
    target_session_id: &str,
    input_id: &str,
    content: forge_provider_api::forge::SessionMessage,
    mode: crate::session::tools::origin::OriginMessageMode,
  ) -> Result<()> {
    use crate::session::{
      command::{Command, CommandId, CommandRequest, ExpectedPauseRevision, InputId},
      input::{InputAction, InputDraft, InputKind, InputMessage},
      tools::origin::OriginMessageMode,
    };
    let client_sink = self
      .client_sink
      .lock()
      .unwrap_or_else(std::sync::PoisonError::into_inner)
      .clone()
      .context("no editor connection can show the message")?;
    let handle = self
      .find_session(target_session_id)
      .await
      .with_context(|| format!("target session {target_session_id} is offline"))?;
    ensure!(
      !handle.input_stopping.load(Ordering::Acquire),
      "target session {target_session_id} is closing"
    );
    handle.recover_session_events().await?;
    handle.attach_input(&client_sink)?;
    // Steering carries the queue's current pause revision, as the editor's own
    // input does, so it resumes a suspended queue. Explicitly queued messages
    // leave it suspended.
    let (can_steer, pause_revision) = match mode {
      OriginMessageMode::Queue => (false, 0),
      OriginMessageMode::Steer => (true, handle.state.inputs.pause_revision()?),
    };
    // The queue shows the turn's label, which names the sender; the model
    // receives the typed `<session_message>` turn.
    let turn = forge_provider_api::forge::TurnInput::new(
      forge_provider_api::forge::TurnKind::SessionMessage { message: content },
    );
    let message = InputMessage::queued(InputDraft {
      id: InputId::new(input_id)?,
      text: turn.label(),
      kind: InputKind::User,
      attachments: Vec::new(),
      config: None,
      can_steer,
    })
    .with_turn(turn);
    let command = CommandRequest {
      id: CommandId::new(input_id)?,
      command: Command::Input {
        action: InputAction::Submit {
          message: Box::new(message),
        },
        expected_revision: ExpectedPauseRevision {
          revision: pause_revision,
          after: None,
        },
      },
    };
    let operation_id = command.id.clone();
    let admitted = handle.execute_command(command, &client_sink, None).await;
    let receipt = handle.state.inputs
      .operation(operation_id.as_str())?;
    match (admitted, receipt) {
      (_, Some(receipt)) => match receipt.error {
        Some(rejection) => {
          crate::error::bail!(
            "target session {target_session_id} rejected the message: {rejection}"
          )
        },
        None => Ok(()),
      },
      (Err(error), None) => Err(
        crate::error::HarnessError::from(error)
          .context(format!("target session {target_session_id} did not accept the message")),
      ),
      (Ok(_), None) => {
        crate::error::bail!(
          "target session {target_session_id} recorded no receipt for the message"
        )
      },
    }
  }
}

impl HarnessService {
  /// Keep an open editor connection for work that no request carries a sink
  /// for.
  pub(super) fn retain_client_sink(&self, message_sink: &outbound::Sender) {
    let mut client_sink = self
      .client_sink
      .lock()
      .unwrap_or_else(std::sync::PoisonError::into_inner);
    if client_sink.as_ref().is_none_or(outbound::Sender::is_closed) {
      *client_sink = Some(message_sink.clone());
    }
  }

  /// Release the retained editor connection at shutdown, so its channel closes
  /// once the editor drops its own senders.
  pub(super) fn release_client_sink(&self) {
    self
      .client_sink
      .lock()
      .unwrap_or_else(std::sync::PoisonError::into_inner)
      .take();
  }

  #[cfg(test)]
  pub(super) fn initial_session_id(&self) -> &str {
    self
      .initial_session_id
      .get()
      .expect("test requires an opened session")
  }

  /// Look up a registered handle, including a handle that is still closing.
  pub(super) async fn find_session(&self, session_id: &str) -> Option<Arc<Session>> {
    self.sessions.read().await.handles.get(session_id).cloned()
  }

  /// Evict a collected handle if it still owns the session ID.
  pub(super) async fn remove_if_current(&self, session_id: &str, handle: &Arc<Session>) {
    let mut sessions = self.sessions.write().await;
    if sessions
      .handles
      .get(session_id)
      .is_some_and(|current| Arc::ptr_eq(current, handle))
    {
      sessions.handles.remove(session_id);
    }
  }

  /// Select an already-open handle without running recovery or acquiring its
  /// lease.
  pub(super) async fn open_session(&self, session_id: &str) -> Result<Arc<Session>> {
    let handle = self
      .find_session(session_id)
      .await
      .ok_or(SessionUnavailableError::Absent)?;
    ensure!(!handle.input_stopping.load(Ordering::Acquire), SessionUnavailableError::Closing);
    Ok(handle)
  }

  /// Select the read-only transcript that owns a document, or the open
  /// session's live one.
  pub(super) async fn transcript(
    &self,
    session_id: &str,
    document: Option<&DocumentId>,
  ) -> Result<(Option<Arc<Session>>, Arc<SharedTimeline>)> {
    if let Some(document) = document
      && let Some(saved) = self.saved_timeline(document).await
    {
      return Ok((None, saved));
    }
    let session = self.open_session(session_id).await?;
    let timeline = session.state.timeline.clone();
    Ok((Some(session), timeline))
  }

  /// Find the read-only transcript that owns a document.
  pub(super) async fn saved_timeline(&self, document: &DocumentId) -> Option<Arc<SharedTimeline>> {
    self.sessions.read().await.saved_timelines.iter()
      .find(|timeline| timeline.read(|timeline| timeline.holds(document)).is_ok_and(|holds| holds))
      .cloned()
  }

  /// Drop the read-only transcripts whose documents the editor closed.
  pub(super) async fn release_closed_timelines(&self) {
    self
      .sessions
      .write()
      .await
      .saved_timelines
      .retain(|timeline| timeline.read(SessionTimeline::is_open).is_ok_and(|open| open));
  }

  pub(super) async fn resolve(&self, session_id: &str) -> Result<Arc<Session>> {
    if let Some(handle) = self.running_session(session_id).await? {
      return Ok(handle);
    }
    let workspace = self.workspace().await?;
    let _opening = self.openings.for_session(session_id).lock_owned().await;
    if let Some(handle) = self.running_session(session_id).await? {
      return Ok(handle);
    }
    self.load_session(&workspace, session_id, SessionOpening::Local).await
  }

  async fn running_session(&self, session_id: &str) -> Result<Option<Arc<Session>>> {
    let sessions = self.sessions.read().await;
    ensure!(
      !sessions.stopped_epochs.contains_key(session_id),
      "Harness session is stopped. Resume it before using it."
    );
    let handle = sessions.handles.get(session_id).cloned();
    if let Some(handle) = &handle {
      ensure!(!handle.input_stopping.load(Ordering::Acquire), SessionUnavailableError::Closing);
    }
    Ok(handle)
  }

  /// Acquire the lease while the per-session opening lock excludes other owners.
  async fn load_session(
    &self,
    workspace: &InitializedWorkspace,
    session_id: &str,
    opening: SessionOpening<'static>,
  ) -> Result<Arc<Session>> {
    self.ensure_open()?;
    let mut initialize = workspace.initialize.clone();
    initialize.session_id = Some(session_id.to_owned());
    initialize.new_session_name = None;
    let runtime = workspace.runtime.clone();
    let live = tokio::task::spawn_blocking(move || Execution::open(initialize, runtime, opening))
      .await
      .context("Harness session resume worker failed")??;
    crate::error::ensure!(
      live.state.session_id() == session_id,
      "resolved Harness session has a different ID than {session_id}"
    );
    self.publish_session(live).await
  }

  /// Install a leased session after its startup state is ready.
  pub(super) async fn publish_session(&self, live: Execution) -> Result<Arc<Session>> {
    let session_id = live.state.session_id().to_owned();
    let mut sessions = self.sessions.write().await;
    self.ensure_open()?;
    ensure!(!sessions.handles.contains_key(&session_id), "Harness session is already open");
    let handle = Session::start(live)?;
    sessions.stopped_epochs.remove(&session_id);
    sessions.handles.insert(session_id, handle.clone());
    Ok(handle)
  }

  /// Read saved session metadata without waiting for live work.
  pub(super) fn saved_root(
    &self,
    workspace: &InitializedWorkspace,
    session_id: &str,
  ) -> Result<crate::session::SessionDetails> {
    let data_root = Path::new(&workspace.initialize.data_root);
    let session = crate::history::ReadStore::current(data_root)?
      .load_session(session_id)?
      .context("source session not found")?
      .details;
    let workspace = workspace.runtime.workspace_kind().path();
    crate::error::ensure!(
      crate::workspace::same(&session.workspace, &workspace.to_string_lossy()),
      "session uses a different workspace"
    );
    Ok(session)
  }

  /// Reuse a healthy session handle or reopen a failed session from saved
  /// history.
  ///
  /// Reopening stops the failed session and closes its provider thread. The new
  /// handle starts with the saved transcript and an empty queue. If the shared
  /// provider runtime cannot recover, it stays failed until the host restarts.
  pub(super) async fn resolve_reopening(
    &self,
    session_id: &str,
    attached: bool,
  ) -> Result<Arc<Session>> {
    let opening = if attached {
      SessionOpening::Interactive
    }
    else {
      SessionOpening::Resume
    };
    let workspace = self.workspace().await?;
    let _opening = self.openings.for_session(session_id).lock_owned().await;
    let handle = {
      let sessions = self.sessions.read().await;
      let handle = sessions.handles.get(session_id).cloned();
      ensure!(
        handle.is_none() || !sessions.stopped_epochs.contains_key(session_id),
        "Harness session stop has not completed"
      );
      handle
    };
    let Some(handle) = handle
    else {
      return self.load_session(&workspace, session_id, opening).await;
    };
    if !handle.has_failed() {
      ensure!(!handle.input_stopping.load(Ordering::Acquire), SessionUnavailableError::Closing);
      return Ok(handle);
    }
    let _stop = handle.stop_request.try_lock().map_err(|_| {
      crate::error::HarnessError::Rejected("Harness session is already closing".into())
    })?;
    Box::pin(handle.stop_failed_session(false))
      .await
      .context("reopen the failed session")?;
    self.remove_if_current(session_id, &handle).await;
    self.load_session(&workspace, session_id, SessionOpening::Local).await
  }
}
