use super::*;
use crate::session::SessionOpening;
use forge_buffer::identity::DocumentId;

/// Keep session handles and explicit stop markers for one editor connection.
pub(super) struct SessionRegistry {
    pub(super) sessions: RwLock<SessionEntries>,
    /// Serialize concurrent reopen requests so a failed handle stops once.
    pub(super) reopen: Mutex<()>,
    /// Serialize lookup and creation of a discussion reservation.
    pub(super) thread_open: Mutex<()>,
    /// Release source-turn waits before shutdown waits for request activity.
    pub(super) fork_wait_shutdown: tokio::sync::watch::Sender<bool>,
    /// The editor connection, retained from requests so work no request started, such as a
    /// message one session sends another, can publish the events it causes.
    client_sink: std::sync::Mutex<Option<MessageSender>>,
    pub(super) runtime: Arc<WorkspaceRuntime>,
    pub(super) initialize: InitializeRequest,
    /// Set once by the first full initialization, which may follow services-only initialization.
    pub(super) initial_session_id: std::sync::OnceLock<String>,
}

/// Track handles and stop epochs together. A timed-out stop can leave both entries.
pub(super) struct SessionEntries {
    pub(super) handles: HashMap<String, Arc<SessionHandle>>,
    pub(super) stopped_epochs: HashMap<String, String>,
    /// Read-only transcripts, one per document that the editor shows.
    pub(super) saved_timelines: Vec<SharedTimeline>,
}

/// Share a transcript with the blocking reads that load its history.
pub(super) type SharedTimeline = Arc<std::sync::Mutex<crate::session::timeline::SessionTimeline>>;

impl SessionEntries {
    /// Find the read-only transcript that a document belongs to.
    pub(super) fn saved_timeline(&self, document: &DocumentId) -> Option<SharedTimeline> {
        self.saved_timelines
            .iter()
            .find(|timeline| {
                timeline
                    .lock()
                    .is_ok_and(|timeline| timeline.holds(document))
            })
            .cloned()
    }
}

#[async_trait::async_trait]
impl crate::session::tools::origin::OriginInput for SessionRegistry {
    async fn send_to_origin(
        &self,
        target_session_id: &str,
        input_id: &str,
        content: forge_provider_api::forge::SessionMessage,
        mode: crate::session::tools::origin::OriginMessageMode,
    ) -> Result<()> {
        use crate::session::command::{
            Command, CommandId, CommandRequest, ExpectedPauseRevision, InputId,
        };
        use crate::session::input::{InputAction, InputDraft, InputKind, InputMessage};
        use crate::session::tools::origin::OriginMessageMode;
        let client_sink = self
            .client_sink
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .clone()
            .context("no editor connection can show the message")?;
        let handle = self
            .get(target_session_id)
            .await
            .with_context(|| format!("target session {target_session_id} is offline"))?;
        ensure!(
            !handle.input_stopping.load(Ordering::Acquire),
            "target session {target_session_id} is closing"
        );
        handle.recover_session_events().await?;
        handle.attach_input(&client_sink)?;
        // Steering carries the queue's current pause revision, as the editor's own input does,
        // so it resumes a suspended queue. Explicitly queued messages leave it suspended.
        let (can_steer, pause_revision) = match mode {
            OriginMessageMode::Queue => (false, 0),
            OriginMessageMode::Steer => (true, handle.services.view.input.pause_revision()?),
        };
        // The queue shows the turn's label, which names the sender; the model receives the
        // typed `<session_message>` turn.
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
        let admitted = handle.execute_command(command, &client_sink).await;
        let receipt = handle
            .services
            .view
            .input
            .operation(operation_id.as_str())?;
        match (admitted, receipt) {
            (_, Some(receipt)) => match receipt.error {
                Some(rejection) => {
                    crate::error::bail!(
                        "target session {target_session_id} rejected the message: {rejection}"
                    )
                }
                None => Ok(()),
            },
            (Err(error), None) => Err(crate::error::HarnessError::from(error).context(format!(
                "target session {target_session_id} did not accept the message"
            ))),
            (Ok(_), None) => {
                crate::error::bail!(
                    "target session {target_session_id} recorded no receipt for the message"
                )
            }
        }
    }
}

impl SessionRegistry {
    /// Build the registry with the session selected by session state initialization.
    pub(super) fn new(
        initial: Option<(String, Arc<SessionHandle>)>,
        runtime: Arc<WorkspaceRuntime>,
        initialize: InitializeRequest,
    ) -> Arc<Self> {
        let initial_session_id = std::sync::OnceLock::new();
        if let Some((session_id, _)) = &initial {
            initial_session_id.get_or_init(|| session_id.clone());
        }
        let registry = Arc::new(Self {
            sessions: RwLock::new(SessionEntries {
                handles: initial.into_iter().collect(),
                stopped_epochs: HashMap::new(),
                saved_timelines: Vec::new(),
            }),
            reopen: Mutex::new(()),
            thread_open: Mutex::new(()),
            fork_wait_shutdown: tokio::sync::watch::channel(false).0,
            client_sink: std::sync::Mutex::new(None),
            runtime,
            initialize,
            initial_session_id,
        });
        let origin = Arc::downgrade(&registry);
        registry.runtime.origin_sessions.get_or_init(|| origin);
        registry
    }

    /// Keep an open editor connection for work that no request carries a sink for.
    pub(super) fn retain_client_sink(&self, message_sink: &MessageSender) {
        let mut client_sink = self
            .client_sink
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        if client_sink.as_ref().is_none_or(MessageSender::is_closed) {
            *client_sink = Some(message_sink.for_events());
        }
    }

    /// Release the retained editor connection at shutdown, so its channel closes once the
    /// editor's own senders drop instead of staying open for as long as the registry lives.
    pub(super) fn release_client_sink(&self) {
        self.client_sink
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .take();
    }

    #[cfg(test)]
    pub(super) fn initial_session_id(&self) -> &str {
        self.initial_session_id
            .get()
            .expect("test requires an opened session")
    }

    /// Look up a registered handle, including a handle that is still closing.
    pub(super) async fn get(&self, session_id: &str) -> Option<Arc<SessionHandle>> {
        self.sessions.read().await.handles.get(session_id).cloned()
    }

    /// Evict a collected handle if the registry still holds that exact instance.
    pub(super) async fn remove_if_current(&self, session_id: &str, handle: &Arc<SessionHandle>) {
        let mut sessions = self.sessions.write().await;
        if sessions
            .handles
            .get(session_id)
            .is_some_and(|current| Arc::ptr_eq(current, handle))
        {
            sessions.handles.remove(session_id);
        }
    }

    /// Select an already-open handle without running recovery or acquiring its lease.
    pub(super) async fn open_session(&self, session_id: &str) -> Result<Arc<SessionHandle>> {
        let handle = self
            .get(session_id)
            .await
            .ok_or(SessionUnavailableError::Absent)?;
        ensure!(
            !handle.input_stopping.load(Ordering::Acquire),
            SessionUnavailableError::Closing
        );
        Ok(handle)
    }

    /// Select the read-only transcript that owns a document, or the open session's live one.
    pub(super) async fn transcript(
        &self,
        session_id: &str,
        document: Option<&DocumentId>,
    ) -> Result<(Option<Arc<SessionHandle>>, SharedTimeline)> {
        if let Some(document) = document
            && let Some(saved) = self.sessions.read().await.saved_timeline(document)
        {
            return Ok((None, saved));
        }
        let session = self.open_session(session_id).await?;
        let timeline = session.services.view.timeline.clone();
        Ok((Some(session), timeline))
    }

    /// Drop the read-only transcripts whose documents the editor closed.
    pub(super) async fn release_closed_timelines(&self) {
        self.sessions
            .write()
            .await
            .saved_timelines
            .retain(|timeline| timeline.lock().is_ok_and(|timeline| timeline.is_open()));
    }

    pub(super) async fn resolve(&self, session_id: &str) -> Result<Arc<SessionHandle>> {
        self.resolve_with(session_id, SessionOpening::Local).await
    }

    /// Resolve the session in the current workspace. Explicit resume can change workspaces.
    async fn resolve_with(
        &self,
        session_id: &str,
        opening: SessionOpening<'static>,
    ) -> Result<Arc<SessionHandle>> {
        {
            let sessions = self.sessions.read().await;
            ensure!(
                !sessions.stopped_epochs.contains_key(session_id),
                "Harness session is stopped. Resume it before using it."
            );
            if let Some(handle) = sessions.handles.get(session_id) {
                return Ok(handle.clone());
            }
        }
        let mut sessions = self.sessions.write().await;
        ensure!(
            !sessions.stopped_epochs.contains_key(session_id),
            "Harness session is stopped. Resume it before using it."
        );
        if let Some(handle) = sessions.handles.get(session_id) {
            return Ok(handle.clone());
        }
        let handle = self.load_session(session_id, opening).await?;
        sessions
            .handles
            .insert(session_id.to_owned(), handle.clone());
        drop(sessions);
        Ok(handle)
    }

    /// Load the session while the registry write lock prevents duplicate opens.
    async fn load_session(
        &self,
        session_id: &str,
        opening: SessionOpening<'static>,
    ) -> Result<Arc<SessionHandle>> {
        let mut initialize = self.initialize.clone();
        initialize.session_id = Some(session_id.to_owned());
        initialize.new_session_name = None;
        let runtime = self.runtime.clone();
        let live = tokio::task::spawn_blocking(move || Session::open(initialize, runtime, opening))
            .await
            .context("Harness session resume worker failed")??;
        crate::error::ensure!(
            live.view().session_id() == session_id,
            "resolved Harness session has a different ID than {session_id}"
        );
        SessionHandle::start(live)
    }

    /// Read saved session metadata without waiting for live work.
    pub(super) fn saved_root(&self, session_id: &str) -> Result<crate::session::SessionInfo> {
        let data_root = Path::new(&self.initialize.data_root);
        let session = crate::history::ReadStore::current(data_root)?
            .load_session(session_id)?
            .context("source session not found")?;
        let workspace = self.runtime.workspace_kind().path();
        crate::error::ensure!(
            crate::workspace::same(&session.workspace, &workspace.to_string_lossy()),
            "session uses a different workspace"
        );
        Ok(session)
    }

    /// Reuse a healthy session handle or reopen a failed session from saved history.
    ///
    /// Reopening stops the failed session and closes its provider thread. The new handle starts
    /// with the saved transcript and an empty queue. If the shared provider runtime cannot
    /// recover, it stays failed until the host restarts.
    pub(super) async fn resolve_reopening(
        &self,
        session_id: &str,
        attached: bool,
    ) -> Result<Arc<SessionHandle>> {
        let opening = if attached {
            SessionOpening::Interactive
        } else {
            SessionOpening::Resume
        };
        let _reopen = self.reopen.lock().await;
        let stopped = self
            .sessions
            .read()
            .await
            .stopped_epochs
            .contains_key(session_id);
        if stopped {
            let mut sessions = self.sessions.write().await;
            ensure!(
                !sessions.handles.contains_key(session_id),
                "Harness session stop has not completed"
            );
            let handle = self.load_session(session_id, opening).await?;
            sessions
                .handles
                .insert(session_id.to_owned(), handle.clone());
            sessions.stopped_epochs.remove(session_id);
            return Ok(handle);
        }
        let handle = self.resolve_with(session_id, opening).await?;
        if !handle.has_failed() {
            return Ok(handle);
        }
        let stop = handle.stop_request.try_lock().map_err(|_| {
            crate::error::HarnessError::Rejected("Harness session is already closing".into())
        })?;
        drop(_reopen);
        Box::pin(handle.stop_failed_session(false))
            .await
            .context("reopen the failed session")?;
        self.remove_if_current(session_id, &handle).await;
        drop(stop);
        drop(handle);
        self.resolve(session_id).await
    }
}
