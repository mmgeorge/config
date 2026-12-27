//! Connect host requests to one running session.
use super::*;
use crate::session::command::{CommandRequest, CommandResult, ExecuteCommandError};
use crate::session::input::{InputRoute, InputUpdate};

/// Bound the time spent stopping workers after a session fails.
const FAILED_SESSION_STOP_BOUND: Duration = Duration::from_secs(10);

/// The host side of one running session.
pub(super) struct SessionHandle {
    pub(super) services: Arc<crate::session::SessionServices>,
    pub(super) provider_startup: Mutex<Option<provider_lifecycle::ProviderStartup>>,
    pub(super) provider_startup_error:
        std::sync::Mutex<Option<crate::session::provider_lifecycle::ProviderLifecycleError>>,
    /// Retain the one background check of the inherited model settings against the catalog.
    pub(super) inherited_model_resolution: std::sync::Mutex<Option<tokio::task::JoinHandle<()>>>,
    pub(super) input_stopping: AtomicBool,
    /// Serialize shutdown of this handle with deletion and other stop requests.
    pub(super) stop_request: Mutex<()>,
    pub(super) parent_input: crate::session::provider::SteeringLane,
    pub(super) plan_review: Arc<crate::plan::review_document::PlanReviewStore>,
    pub(super) session: Arc<Mutex<Session>>,
    pub(super) sender: crate::session::SessionSender,
    pub(super) session_task: Mutex<Option<tokio::task::JoinHandle<()>>>,
}

impl SessionHandle {
    pub(super) async fn drain_provider(&self) -> Result<()> {
        let release = self.session.lock().await.drain_provider();
        release.await
    }

    /// Snapshot the current provider without retaining the generation lock across I/O.
    pub(super) fn provider_handle(&self) -> Arc<crate::session::provider::Provider> {
        self.services.provider.snapshot()
    }

    /// Gate dependent provider requests on completed, successful initialization.
    pub(super) async fn provider_ready(&self) -> bool {
        self.provider_startup
            .lock()
            .await
            .as_ref()
            .is_some_and(|startup| startup.task.is_finished())
            && self
                .provider_startup_error
                .lock()
                .expect("provider startup state poisoned")
                .is_none()
    }

    pub(super) async fn background_terminals(
        &self,
    ) -> Result<crate::session::provider::terminal_status::BackgroundTerminalStatus> {
        let pending = || {
            crate::session::provider::terminal_status::BackgroundTerminalStatus::pending_startup(
                self.provider_startup_error
                    .lock()
                    .expect("provider startup state poisoned")
                    .is_none(),
            )
        };
        if !self.provider_ready().await {
            return Ok(pending());
        }
        // Select the advertised generation only after retirement exclusion is acquired.
        let Ok(generation) = self.services.provider.lane.clone().try_read_owned() else {
            return Ok(pending());
        };
        if !self.provider_ready().await {
            return Ok(pending());
        }
        let request = self.services.provider.catalog.read().await.clone();
        let revision = self.services.provider.revision.load(Ordering::Acquire);
        let provider = self.provider_handle();
        let terminals = provider.clone();
        let mut query = tokio::spawn(async move {
            // A caller timeout detaches the query. The provider lease stays live until it exits.
            let _generation = generation;
            terminals.terminal_list(request).await
        });
        let result = tokio::time::timeout(Duration::from_secs(8), &mut query)
            .await
            .context("background terminal query timed out")
            .and_then(|result| result.context("background terminal query task failed"));
        if revision != self.services.provider.revision.load(Ordering::Acquire)
            || !Arc::ptr_eq(&provider, &self.provider_handle())
            || !self.provider_ready().await
        {
            return Ok(pending());
        }
        Ok(
            crate::session::provider::terminal_status::BackgroundTerminalStatus::from_inventory(
                result??,
            ),
        )
    }

    /// Get the transcript attachment snapshot without waiting for the active turn.
    pub(super) fn attachment_snapshot(&self) -> Result<crate::session::LiveSessionSnapshot> {
        match self.session.try_lock() {
            Ok(live) => live.live_snapshot(),
            Err(_) => self.services.view.snapshot(),
        }
    }

    /// Connect session output before a direct operation can send editor events.
    pub(super) fn attach_editor(&self, messages: &MessageSender) -> Result<()> {
        self.services.editor.attach(messages.clone())?;
        Ok(())
    }

    /// Start the session loop and retain its join handle.
    pub(super) fn start(mut live: Session) -> Result<Arc<Self>> {
        let session_view = live.view();
        // The inherited model settings are checked against the catalog after the open, in
        // `resolve_inherited_model_settings`, because a slow model list must not hold the open.
        let catalog_request = live.provider_session_settings()?;

        if live.is_provisional() {
            session_view.input.begin_provisional();
        }
        let history = crate::history::writer::HistoryWriter::for_root(&session_view.data_root)?;
        let editor = Arc::new(crate::session::SessionEditor::new(
            session_view.session_id(),
        )?);
        let (sender, queue) = SessionQueue::open(live.tasks.commands.clone(), editor.clone());
        live.question_events = Some(sender.question_events());
        let handle = Arc::new_cyclic(|weak| Self {
            services: Arc::new(crate::session::SessionServices {
                shutdown_failure: tokio::sync::watch::Sender::new(None),
                reopen_thread: provider_lifecycle::reopen_thread(weak.clone()),
                editor,
                submissions: live.submission_store.clone(),
                provider: Arc::new(SessionProvider {
                    current: std::sync::RwLock::new(live.provider_handle()),
                    lane: Arc::new(tokio::sync::RwLock::new(())),
                    catalog: RwLock::new(catalog_request),
                    revision: AtomicU64::new(0),
                }),
                history,
                tasks: live.tasks.clone(),
                view: session_view,
                name: live.name.clone(),
                provider_events: live.provider_events.clone(),
                provider_slot: Arc::new(crate::session::provider_slot::ProviderSlot::new()),
                command_lock: Arc::new(tokio::sync::Semaphore::new(1)),
                cancellation: live.turn_cancellation(),
                goal_max_turns: live.goal_max_turns,
            }),
            provider_startup: Mutex::new(None),
            provider_startup_error: std::sync::Mutex::new(None),
            inherited_model_resolution: std::sync::Mutex::new(None),
            input_stopping: AtomicBool::new(false),
            stop_request: Mutex::new(()),
            parent_input: live.parent_input.clone(),
            plan_review: Arc::clone(&live.plan_review),
            session: Arc::new(Mutex::new(live)),
            sender,
            session_task: Mutex::new(None),
        });
        let task = crate::session::run::start(handle.session.clone(), queue, handle.services.clone());
        *handle
            .session_task
            .try_lock()
            .expect("new handle has no session task waiter") = Some(task);
        Ok(handle)
    }

    /// Check whether the failed session loop refuses new work.
    pub(super) fn has_failed(&self) -> bool {
        self.services
            .view
            .activity
            .read()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .phase
            == crate::session::ActivityPhase::Unavailable
    }

    /// Close input admission and cancel model discovery before collecting retained work.
    pub(super) fn begin_shutdown(&self) {
        self.input_stopping.store(true, Ordering::Release);
        self.services.view.input.close_admission();
        let discovery = self
            .inherited_model_resolution
            .lock()
            .expect("inherited model resolution slot poisoned")
            .take();
        if let Some(task) = discovery {
            task.abort();
        }
    }

    /// Stop the failed session loop and release its lease for reopening.
    ///
    /// Abort the failed session task to release its state lock without committing pending work.
    /// Collect the provider before its replacement can acquire the same conversation.
    ///
    /// Only a binding that could not be collected fails retirement. A lease that
    /// cannot be released is reported and left to the replacement, which takes over a lease this
    /// client holds once the old session state drops its runtime lock.
    pub(super) async fn stop_failed_session(&self, reported_startup_failure: bool) -> Result<()> {
        let session_id = self.services.view.session_id().to_owned();
        let mut failure = None;
        if let Some(mut startup) = self.provider_startup.lock().await.take() {
            match tokio::time::timeout(FAILED_SESSION_STOP_BOUND, &mut startup.task).await {
                Ok(Ok(())) => {
                    if !reported_startup_failure && let Some(error) = startup.failure() {
                        retain_shutdown_failure(
                            &mut failure,
                            crate::error::HarnessError::from(error),
                        );
                    }
                }
                Ok(Err(error)) => retain_shutdown_failure(
                    &mut failure,
                    crate::error::HarnessError::from(error)
                        .context("provider startup worker failed before reopening"),
                ),
                Err(error) => {
                    startup.task.abort();
                    let _ = startup.task.await;
                    retain_shutdown_failure(
                        &mut failure,
                        crate::error::HarnessError::from(error)
                            .context("provider startup did not stop before reopening"),
                    );
                }
            }
        }
        self.begin_shutdown();
        self.services.view.input.pending.retire();
        if let Err(error) = self.plan_review.close_all() {
            retain_shutdown_failure(&mut failure, error);
        }
        if let Some(task) = self.session_task.lock().await.take() {
            task.abort();
            if let Err(error) = task.await
                && !error.is_cancelled()
            {
                retain_shutdown_failure(
                    &mut failure,
                    crate::error::HarnessError::from(error)
                        .context("failed session did not stop before reopening"),
                );
            }
        }
        self.services.view.input.retire();
        let session_id = crate::session::provider::SessionId::from(session_id.as_str());
        let registry = self.session.lock().await.provider_threads();
        if let Err(primary) = registry.forget(&session_id).await {
            match registry.recover_failed_close(&session_id, &primary).await {
                Ok(()) => {
                    tracing::warn!(%session_id, error = %primary, "collected failed provider binding");
                }
                Err(error) => retain_shutdown_failure(
                    &mut failure,
                    crate::error::HarnessError::from(error).context(primary),
                ),
            }
        }
        if let Err(error) = self.close_transcript() {
            retain_shutdown_failure(&mut failure, error);
        }
        self.drain_provider().await?;
        if let Err(error) = self.session.lock().await.release_lease() {
            retain_shutdown_failure(&mut failure, error);
        }
        self.services.provider_slot.close();
        self.services.command_lock.close();
        match failure {
            Some(error) => Err(error),
            None => Ok(()),
        }
    }

    /// Close the transcript still attached to the session.
    pub(super) fn close_transcript(&self) -> Result<()> {
        self.services
            .view
            .timeline
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("session timeline lock poisoned"))?
            .close_all()
    }

    /// Close the session queue and wait for the session loop to finish retained work.
    pub(super) async fn finish_session_task(&self) -> Result<()> {
        let mut task = self.session_task.lock().await;
        if let Some(pending) = task.as_mut() {
            let mut failures = self.services.shutdown_failure.subscribe();
            self.sender.close().await;
            tokio::select! {
                result = &mut *pending => {
                    task.take();
                    result.context("session loop failed during shutdown")?;
                }
                _ = failures.changed() => {
                    let failure = failures.borrow_and_update().clone();
                    return Err(crate::HarnessError::Rejected(failure.context("session shutdown lost its result")?));
                }
            }
        }
        Ok(())
    }

    /// Wait for the session to recover its provider event stream before attaching.
    pub(super) async fn recover_session_events(self: &Arc<Self>) -> Result<()> {
        let session_view = &self.services.view;
        let selected = self.services.provider_events.current();
        if !selected.is_closed() && !session_view.session_cache.configuration_is_uncertain() {
            return Ok(());
        }
        self.sender.recover_listener(selected).await?;
        Ok(())
    }

    /// Request provider event recovery while the session continues accepting queued input.
    ///
    /// The session waits for recovery before sending the queued input. If recovery fails,
    /// the session retains the input and reports the cause.
    pub(super) async fn recover_session_events_for_queued_input(
        self: &Arc<Self>,
        message_sink: &MessageSender,
    ) -> Result<()> {
        let session_view = &self.services.view;
        let selected = self.services.provider_events.current();
        if !selected.is_closed() && !session_view.session_cache.configuration_is_uncertain() {
            return Ok(());
        }
        let recovery = self.sender.recover_provider_events(selected).await?;
        let handle = self.clone();
        let message_sink = message_sink.clone();
        tokio::spawn(async move {
            if recovery.await.is_ok() {
                let _ = handle.attach_editor(&message_sink);
            }
        });
        Ok(())
    }

    /// Admit one immutable intent and await its finite committed outcome.
    /// Stop admission when session shutdown begins; dropping the waiter never cancels owned work.
    pub(super) async fn execute_command(
        &self,
        request: CommandRequest,
        sink: &MessageSender,
    ) -> std::result::Result<CommandResult, ExecuteCommandError> {
        if self.input_stopping.load(Ordering::Acquire) {
            return Err(ExecuteCommandError::SessionClosed);
        }
        if let Err(error) = self.attach_editor(sink) {
            tracing::warn!(session_id = self.services.view.session_id(), %error, "could not attach editor output");
        }
        self.sender.execute_identified(request, sink.clone()).await
    }

    /// Release admitted drafts only after the complete native session row commits.
    pub(super) fn commit_provisional_input(
        &self,
        provider: &crate::session::provider::Provider,
    ) -> Result<()> {
        let thread =
            crate::session::provider::ThreadIdentity::root(self.services.view.session_id());
        self.services
            .view
            .input
            .commit_provisional(|| provider.check_startup_resources(&thread))
    }

    /// Choose a route from published session activity when no input route was recorded.
    pub(super) fn automatic_prompt_status_route(&self) -> Result<Option<InputRoute>> {
        let activity = self
            .services
            .view
            .activity
            .read()
            .map_err(|_| crate::error::HarnessError::Poisoned("session activity lock poisoned"))?
            .clone();
        if activity.operation_id.is_some() && self.services.view.native_steer_supported()? {
            Ok(Some(InputRoute::Steering))
        } else if activity.phase != crate::session::ActivityPhase::Idle
            || self
                .services
                .view
                .session_cache
                .awaiting_answer()
                .is_ok_and(|waiting| waiting)
        {
            Ok(Some(InputRoute::Turn))
        } else {
            Ok(None)
        }
    }

    /// Read an input operation once for recovery, provisional admission and normal dispatch.
    pub(super) async fn input_request(
        self: &Arc<Self>,
        request_id: u64,
        input: crate::protocol::input::ApplyInput,
        sink: &MessageSender,
    ) -> Result<()> {
        use crate::session::input::InputAction;

        ensure!(
            !self.input_stopping.load(Ordering::Acquire),
            "Harness session is closing"
        );
        let view = &self.services.view;
        let operation = input.operation;
        // Retry and resume can send a draft immediately, even without a new submission.
        if !view.input.is_provisional()
            && (self.services.provider_events.current().is_closed()
                || view.session_cache.configuration_is_uncertain())
            && matches!(&operation.action, InputAction::Submit { .. } | InputAction::Compact { .. }
                | InputAction::Retry { .. } | InputAction::Resume)
            && view.input.operation(&operation.id)?.is_none()
        {
            self.recover_session_events_for_queued_input(sink).await?;
        }
        self.attach_input(sink)?;
        let command = crate::session::command::CommandRequest::from_input(operation, input.target)?;
        let response = self.execute_input(request_id, command, sink).await?;
        sink.send_response(response).await?;
        Ok(())
    }

    async fn execute_input(
        &self,
        request_id: u64,
        command: crate::session::command::CommandRequest,
        sink: &MessageSender,
    ) -> Result<Response> {
        use crate::session::command::{CommandError, ExecuteCommandError};

        match self.provisional_input(&command).await {
            Ok(Some(update)) => return Ok(Response::success(request_id, update)?),
            Ok(None) => {}
            Err(error) if matches!(error.kind(), crate::error::HarnessError::CommandRecordError(record)
                if matches!(record.as_ref(), crate::session::command_records::CommandRecordError::IdentityConflict)) => {
                let conflict = ExecuteCommandError::IdentityConflict;
                return Ok(Response::failure(request_id, conflict.code(), conflict.to_string()));
            }
            Err(error) => return Err(error),
        }
        let id = command.id.clone();
        match self.execute_command(command, sink).await {
            Ok(_) => {}
            Err(ExecuteCommandError::Failed(CommandError::Input(_)))
                if self.services.view.input.operation(id.as_str())?.is_some() => {}
            Err(error) => return Ok(Response::failure(request_id, error.code(), error.to_string())),
        }
        let update = self.input_operation_receipt(id.as_str())?
            .context("committed input command has no domain receipt")?;
        Ok(Response::success(request_id, update)?)
    }

    async fn provisional_input(
        &self,
        command: &crate::session::command::CommandRequest,
    ) -> Result<Option<InputUpdate>> {
        use crate::session::input::{
            InputKind, InputRejectedError, ProvisionalInput, ProvisionalInputUpdate,
        };

        let queue = &self.services.view.input;
        let mut operation = match queue.provisional_input(command)? {
            ProvisionalInput::Live => return Ok(None),
            ProvisionalInput::Replay(update) => return Ok(Some(update)),
            ProvisionalInput::Draft(operation) => operation,
        };
        ensure!(
            command.command.submission().is_none_or(|message| {
                matches!(message.kind, InputKind::User) && message.turn().is_none()
            }),
            "targeted input requires an established session"
        );
        let session = self.services.view.session_id();
        let warnings =
            crate::session::prepare_provisional_input(&mut operation, queue.workspace(), session)
                .await?;
        let update = match queue.apply_provisional(command, operation)? {
            None => return Ok(None),
            Some(ProvisionalInputUpdate::Replay(update)) => return Ok(Some(update)),
            Some(ProvisionalInputUpdate::Applied(update)) => update,
        };
        if update.error.is_none() || update.error_code == Some(InputRejectedError::MissingContent) {
            for event in warnings {
                self.services.editor.send(event)?;
            }
        }
        self.services.editor.send(SessionEvent::new(
            session.into(),
            forge_protocol::contract::SessionEventName::InputChanged,
            &update,
        )?)?;
        Ok(Some(update))
    }

    fn input_operation_receipt(&self, id: &str) -> Result<Option<InputUpdate>> {
        let queue = &self.services.view.input;
        if let Some(update) = queue.operation(id)? {
            return Ok(Some(update));
        }
        if self
            .services
            .view
            .questions
            .has_clarification_operation(id)?
        {
            return Ok(Some(InputUpdate::question_committed(
                id.into(),
                queue.snapshot()?,
            )));
        }
        Ok(None)
    }

    /// Send session output to this editor and let the session deliver its queued input.
    pub(super) fn attach_input(&self, sink: &MessageSender) -> Result<()> {
        self.attach_editor(sink)?;
        self.services.view.input.start_delivery();
        Ok(())
    }

    /// Check the session's inherited model, thinking, context, and speed against the provider's
    /// catalog in the background, once per handle, and publish any correction.
    ///
    /// A provider's model list can take tens of seconds on a loaded machine, and opening a
    /// session, which every provider switch waits on, must not depend on it. The catalog query
    /// therefore runs after the open without holding the session state, and a configuration committed
    /// meanwhile wins over the late catalog. Until the catalog answers, the provider binding
    /// validates the inherited values when it opens. A catalog that cannot be read leaves the
    /// values as saved. Admission retries discovery before sending the first prompt.
    pub(super) fn resolve_inherited_model_settings(
        self: &Arc<Self>,
        catalog: Result<crate::session::InheritedModelCatalog>,
    ) {
        let mut slot = self
            .inherited_model_resolution
            .lock()
            .expect("inherited model resolution slot poisoned");
        // Read shutdown under the slot lock so a new task cannot escape cancellation.
        if self.input_stopping.load(Ordering::Acquire) || slot.is_some() {
            return;
        }
        let handle = Arc::downgrade(self);
        *slot = Some(tokio::spawn(async move {
            let Some(started_handle) = handle.upgrade() else {
                return;
            };
            let session_id = started_handle.services.view.session_id().to_owned();
            // Discovery must not keep a closed session's handle alive.
            drop(started_handle);
            let result = match catalog {
                Ok(catalog) => catalog.run().await,
                Err(error) => Err(error),
            };
            let Some(handle) = handle.upgrade() else {
                return;
            };
            let catalog = match result {
                Ok(catalog) => catalog,
                Err(_) => return,
            };
            let applied =
                crate::session::provider_settings::apply_startup_catalog(&handle.session, catalog)
                    .await;
            let event = match applied {
                Ok(Some(event)) => event,
                Ok(None) => return,
                Err(error) => provider_error(
                    &session_id,
                    &format!(
                        "The saved model settings do not match the provider's model list: \
                             {error:#}. Choose a model with /model."
                    ),
                    None,
                )
                .into(),
            };
            let _ = handle.services.editor.send(event);
        }));
    }

    /// Start the provider and let the session record its native thread ID.
    pub(super) async fn start_provider(self: &Arc<Self>, sink: &MessageSender) {
        if let Err(error) = self.attach_editor(sink) {
            tracing::warn!(%error, session_id = self.services.view.session_id(), "could not attach editor output");
            return;
        }
        let _ = provider_lifecycle::startup(self).await;
    }

    /// A caller without an editor attachment needs the committed fork in its reply.
    pub(super) async fn wait_for_provider(self: &Arc<Self>, sink: &MessageSender) -> Result<()> {
        self.attach_editor(sink)?;
        let mut outcome = provider_lifecycle::startup(self)
            .await
            .context("provider startup requires a ready conversation")?;
        outcome
            .wait_for(Option::is_some)
            .await
            .context("provider startup worker ended before reporting an outcome")?
            .clone()
            .expect("startup outcome was published")
            .map_err(crate::error::HarnessError::from)
    }
}

impl Drop for SessionHandle {
    fn drop(&mut self) {
        if let Some(task) = self.provider_startup.get_mut().take() {
            task.task.abort();
        }
        self.input_stopping.store(true, Ordering::Release);
        self.services.view.input.retire();
        if let Some(task) = self
            .inherited_model_resolution
            .get_mut()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .take()
        {
            task.abort();
        }
        self.services.view.input.pending.retire();
    }
}

pub(super) fn retain_shutdown_failure(
    failure: &mut Option<crate::error::HarnessError>,
    secondary: impl Into<crate::error::HarnessError>,
) {
    let secondary = secondary.into();
    *failure = Some(match failure.take() {
        Some(primary) => primary.with_secondary(secondary),
        None => secondary,
    });
}
