//! Connect host requests to one running session.
use {
  super::*,
  crate::{
    history::session_lease::SessionLease,
    session::{
      SessionState,
      command::{CommandRequest, CommandResult, ExecuteCommandError},
      input::{InputRoute, InputUpdate},
      session_queue::SessionEvent as InboxEvent,
    },
  },
  forge_protocol::CommandOutput,
  tokio::sync::{Notify, mpsc, oneshot},
};

mod admission;

/// Bound the time spent stopping workers after a session fails.
const FAILED_SESSION_STOP_BOUND: Duration = Duration::from_secs(10);

/// The host side of one running session.
pub(crate) struct Session {
  /// Session state shared with the loop.
  pub(super) state: Arc<SessionState>,
  pub(super) provider_startup: Mutex<Option<provider_lifecycle::ProviderStartup>>,
  pub(super) provider_startup_error:
    std::sync::Mutex<Option<crate::session::provider_lifecycle::ProviderLifecycleError>>,
  /// Retain the one background check of the inherited model settings against
  /// the catalog.
  pub(super) inherited_model_resolution: std::sync::Mutex<Option<tokio::task::JoinHandle<()>>>,
  pub(super) input_stopping: AtomicBool,
  /// Serialize shutdown of this handle with deletion and other stop requests.
  pub(super) stop_request: Mutex<()>,
  pub(super) parent_input: crate::session::provider::SteeringLane,
  pub(super) inbox: mpsc::Sender<InboxEvent>,
  question_events: crate::session::QuestionEvents,
  shutdown_retry: Arc<Notify>,
  pub(super) session_task: Mutex<Option<tokio::task::JoinHandle<()>>>,
  workspace_runtime: Arc<WorkspaceRuntime>,
  /// Keep the lease through provider collection after the worker exits.
  lease: std::sync::Mutex<Option<Arc<SessionLease>>>,
}

impl Session {
  /// Run a session-loop command after any required configuration recovery.
  pub(super) async fn execute_runtime_command(
    self: &Arc<Self>,
    message: command::CommandMessage,
    review: Option<task_state::CapturedReview>,
    recover_configuration: bool,
    syntax: &Arc<SourceAnalysis>,
    sink: &outbound::Sender,
    turn: crate::session::RequestTurn,
  ) -> Result<CommandOutput> {
    if self.state.inputs.is_provisional() && message.is_cancel() {
      return message.apply(self, review, syntax, sink, turn).await;
    }
    if recover_configuration && self.state.provider.configuration_is_uncertain() {
      self.recover_session_events().await?;
      ensure!(!self.input_stopping.load(Ordering::Acquire), SessionUnavailableError::Closing);
    }
    self.attach_input(sink)?;
    message.apply(self, review, syntax, sink, turn).await
  }

  /// Read usage for the current provider generation.
  pub(super) async fn provider_usage(&self) -> Result<CommandOutput> {
    let provider = self.provider_handle();
    let catalog = self.state.provider.catalog.read().await.clone();
    let result = provider.usage_read(&catalog).await;
    ensure!(
      Arc::ptr_eq(&provider, &self.provider_handle()),
      "Provider changed while reading usage"
    );
    Ok(CommandOutput::encode(result?)?)
  }

  /// Collect a dedicated provider generation after this session's thread closes.
  pub(super) async fn drain_provider(
    &self,
    runtime: Arc<crate::session::provider::ProviderRuntime>,
  ) -> Result<()> {
    self.workspace_runtime.release_session_provider(runtime).await
  }

  /// Snapshot the runtime paired with the current session thread.
  pub(super) fn provider_threads(&self) -> Arc<crate::session::provider::ProviderRuntime> {
    self.state.provider.threads()
  }

  /// Snapshot the current provider without retaining the generation lock across
  /// I/O.
  pub(super) fn provider_handle(&self) -> Arc<crate::session::provider::Provider> {
    self.state.provider.snapshot()
  }

  /// Gate dependent provider requests on completed, successful initialization.
  pub(super) async fn provider_ready(&self) -> bool {
    self
      .provider_startup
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
        self
          .provider_startup_error
          .lock()
          .expect("provider startup state poisoned")
          .is_none(),
      )
    };
    if !self.provider_ready().await {
      return Ok(pending());
    }
    // Select the advertised generation only after retirement exclusion is
    // acquired.
    let binding = &self.state.provider;
    let Ok(generation) = binding.lane.clone().try_read_owned()
    else {
      return Ok(pending());
    };
    if !self.provider_ready().await {
      return Ok(pending());
    }
    let request = binding.catalog.read().await.clone();
    let revision = binding.revision.load(Ordering::Acquire);
    let provider = binding.snapshot();
    let terminals = provider.clone();
    let mut query = tokio::spawn(async move {
      // A caller timeout detaches the query. The provider lease stays live
      // until it exits.
      let _generation = generation;
      terminals.terminal_list(request).await
    });
    let result = tokio::time::timeout(Duration::from_secs(8), &mut query)
      .await
      .context("background terminal query timed out")
      .and_then(|result| result.context("background terminal query task failed"));
    if revision != binding.revision.load(Ordering::Acquire)
      || !Arc::ptr_eq(&provider, &binding.snapshot())
      || !self.provider_ready().await
    {
      return Ok(pending());
    }
    Ok(
      crate::session::provider::terminal_status::BackgroundTerminalStatus::from_inventory(result??),
    )
  }

  /// Get the transcript attachment snapshot without waiting for the active
  /// turn.
  pub(super) fn attachment_snapshot(&self) -> Result<crate::session::LiveSessionSnapshot> {
    self.state.snapshot()
  }

  /// Connect session output before a direct operation can send editor events.
  pub(super) fn attach_editor(&self, messages: &outbound::Sender) -> Result<()> {
    self.state.output.attach(messages.clone())?;
    Ok(())
  }

  /// Start the session loop and retain its join handle.
  pub(super) fn start(mut live: Execution) -> Result<Arc<Self>> {
    let state = live.state.clone();
    let (inbox, receiver) = mpsc::channel(crate::session::session_queue::SESSION_QUEUE_CAPACITY);
    let question_events = crate::session::session_queue::question_events(&inbox);
    live.question_events = Some(question_events.clone());
    let (update_sink, updates) = crate::session::updates::channel();
    live.session_updates = Some(update_sink);
    let parent_input = live.parent_input.clone();
    if live.is_provisional() {
      state.inputs.begin_provisional();
    }
    let handle = Arc::new(Self {
      state,
      provider_startup: Mutex::new(None),
      provider_startup_error: std::sync::Mutex::new(None),
      inherited_model_resolution: std::sync::Mutex::new(None),
      input_stopping: AtomicBool::new(false),
      stop_request: Mutex::new(()),
      parent_input,
      inbox,
      question_events,
      shutdown_retry: Arc::new(Notify::new()),
      session_task: Mutex::new(None),
      workspace_runtime: live.runtime.clone(),
      lease: std::sync::Mutex::new(Some(live.lease())),
    });
    let reopen = provider_lifecycle::reopen_thread(Arc::downgrade(&handle));
    let task = crate::session::run::start(
      receiver,
      handle.inbox.downgrade(),
      handle.shutdown_retry.clone(),
      live,
      updates,
      reopen,
    )?;
    *handle
      .session_task
      .try_lock()
      .expect("new handle has no session task waiter") = Some(task);
    Ok(handle)
  }

  /// Run a short operation in the loop before it schedules more work.
  pub(super) async fn inspect<R: Send + 'static>(
    &self,
    operation: impl FnOnce(&mut Execution) -> Result<R> + Send + 'static,
  ) -> Result<R> {
    let (reply, response) = oneshot::channel();
    let operation = crate::session::Control::new(Box::new(move |live| {
      if !reply.is_closed() {
        let _ = reply.send(operation(live));
      }
    }));
    self
      .inbox
      .send(InboxEvent::Control(operation))
      .await
      .map_err(|_| HarnessError::ChannelClosed)?;
    response.await.map_err(|_| HarnessError::ChannelClosed)?
  }

  /// Check whether the failed session loop refuses new work.
  pub(super) fn has_failed(&self) -> bool {
    self
      .state
      .activity
      .read()
      .unwrap_or_else(std::sync::PoisonError::into_inner)
      .phase
      == crate::session::ActivityPhase::Unavailable
  }

  /// Close input admission and cancel model discovery before collecting
  /// retained work.
  pub(super) fn begin_shutdown(&self) {
    self.input_stopping.store(true, Ordering::Release);
    self.state.inputs.close_admission();
    let discovery = self
      .inherited_model_resolution
      .lock()
      .expect("inherited model resolution slot poisoned")
      .take();
    if let Some(task) = discovery {
      task.abort();
    }
  }

  /// Close plan documents and signal the loop to settle admitted work.
  pub(super) async fn close_for_shutdown(&self) -> Result<()> {
    let closed = self.state.reviews.close_all();
    self.close_intake().await;
    Ok(closed?)
  }

  /// Collect the session loop and provider startup before retiring its drafts.
  pub(super) async fn finish_shutdown(&self) -> Result<()> {
    self.finish_session_task().await?;
    self.finish_provider_startup()
      .await
      .context("provider startup failed during shutdown")?;
    self.state.inputs.retire();
    Ok(())
  }

  /// Join a retained provider startup and report any failure it published.
  pub(super) async fn finish_provider_startup(
    &self,
  ) -> std::result::Result<
    Option<crate::session::provider_lifecycle::ProviderLifecycleError>,
    tokio::task::JoinError,
  > {
    // A fixture cancelled before Stop is recorded would report an interruption
    // without a matching provider invocation.
    if let Some(control) = self.provider_handle().mock_response_control() {
      control.cancel_session(self.state.session_id());
    }
    let mut startup = self.provider_startup.lock().await;
    let Some(pending) = startup.as_mut()
    else {
      return Ok(None);
    };
    let joined = (&mut pending.task).await;
    let error = pending.failure();
    startup.take();
    joined?;
    // Collection can end while startup still intends to publish its identity.
    Ok(error.filter(|error| {
      !matches!(error, crate::session::provider_lifecycle::ProviderLifecycleError::SessionClosed)
    }))
  }

  /// Close transcript documents and release the stopped session's lease.
  pub(super) fn release_session(&self) -> Result<()> {
    self.close_transcript()?;
    self.release_lease();
    Ok(())
  }

  /// Release the opening after its worker and provider stop.
  pub(super) fn release_lease(&self) {
    let lease = self
      .lease
      .lock()
      .unwrap_or_else(std::sync::PoisonError::into_inner)
      .take();
    drop(lease);
  }

  /// Stop the failed session loop and release its lease for reopening.
  ///
  /// Abort the failed session task without committing pending work. Collect
  /// the provider before its replacement can acquire the same conversation.
  pub(super) async fn stop_failed_session(&self, reported_startup_failure: bool) -> Result<()> {
    let session_id = self.state.session_id().to_owned();
    let mut failure = None;
    self.begin_shutdown();
    if let Err(error) = self.abort_session_task().await {
      retain_shutdown_failure(
        &mut failure,
        crate::error::HarnessError::from(error)
          .context("failed session did not stop before reopening"),
      );
    }
    if let Err(error) = self.collect_failed_startup(reported_startup_failure).await {
      retain_shutdown_failure(&mut failure, error);
    }
    self.state.inputs.retire();
    if let Err(error) = self.state.reviews.close_all() {
      retain_shutdown_failure(&mut failure, error);
    }
    let session_id = crate::session::provider::SessionId::from(session_id.as_str());
    let registry = self.provider_threads();
    if let Err(primary) = registry.forget(&session_id).await {
      match registry.recover_failed_close(&session_id, &primary).await {
        Ok(()) => {
          tracing::warn!(%session_id, error = %primary, "collected failed provider binding");
        },
        Err(error) => retain_shutdown_failure(
          &mut failure,
          crate::error::HarnessError::from(error).context(primary),
        ),
      }
    }
    if let Err(error) = self.close_transcript() {
      retain_shutdown_failure(&mut failure, error);
    }
    if let Err(error) = self.drain_provider(registry).await {
      retain_shutdown_failure(&mut failure, error);
    }
    self.state.provider_slot.close();
    self.state.command_lock.close();
    match failure {
      Some(error) => Err(error),
      None => {
        self.release_lease();
        Ok(())
      },
    }
  }

  /// Close the transcript still attached to the session.
  pub(super) fn close_transcript(&self) -> Result<()> {
    self.state.timeline
      .update(|timeline| timeline.close_all())
  }

  /// Close the session queue and wait for the session loop to finish retained
  /// work.
  pub(super) async fn finish_session_task(&self) -> Result<()> {
    let mut task = self.session_task.lock().await;
    if let Some(pending) = task.as_mut() {
      let mut failures = self.state.shutdown_failure.subscribe();
      self.close_intake().await;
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

  /// Retain the aborted worker's join if the waiter leaves before it exits.
  async fn abort_session_task(&self) -> std::result::Result<(), tokio::task::JoinError> {
    let mut slot = self.session_task.lock().await;
    let Some(task) = slot.as_mut()
    else {
      return Ok(());
    };
    task.abort();
    let stopped = task.await;
    slot.take();
    match stopped {
      Err(error) if error.is_cancelled() => Ok(()),
      result => result,
    }
  }

  /// Give startup a bounded opportunity to leave after its owning loop exits.
  async fn collect_failed_startup(&self, reported_failure: bool) -> Result<()> {
    let result = tokio::time::timeout(FAILED_SESSION_STOP_BOUND, self.finish_provider_startup()).await;
    let failure = match result {
      Ok(joined) => joined.context("provider startup worker failed before reopening")?,
      Err(error) => {
        let mut slot = self.provider_startup.lock().await;
        if let Some(startup) = slot.as_mut() {
          startup.task.abort();
          let _ = (&mut startup.task).await;
          slot.take();
        }
        return Err(crate::error::HarnessError::from(error)
          .context("provider startup did not stop before reopening"));
      },
    };
    if !reported_failure && let Some(error) = failure {
      return Err(error.into());
    }
    Ok(())
  }

  /// Wait for the session to recover its provider event stream before
  /// attaching.
  pub(super) async fn recover_session_events(self: &Arc<Self>) -> Result<()> {
    let provider = &self.state.provider;
    let selected = provider.events.current();
    if !selected.is_closed() && !provider.configuration_is_uncertain() {
      return Ok(());
    }
    self.recover_provider_events(selected).await?.await?;
    Ok(())
  }

  /// Request provider event recovery while the session continues accepting
  /// queued input.
  ///
  /// The session waits for recovery before sending the queued input. If
  /// recovery fails, the session retains the input and reports the cause.
  pub(super) async fn recover_session_events_for_queued_input(
    self: &Arc<Self>,
    message_sink: &outbound::Sender,
  ) -> Result<()> {
    let provider = &self.state.provider;
    let selected = provider.events.current();
    if !selected.is_closed() && !provider.configuration_is_uncertain() {
      return Ok(());
    }
    let recovery = self.recover_provider_events(selected).await?;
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
  /// Stop admission when session shutdown begins; dropping the waiter never
  /// cancels owned work.
  pub(super) async fn execute_command(
    &self,
    request: CommandRequest,
    sink: &outbound::Sender,
    turn: crate::session::RequestTurn,
  ) -> std::result::Result<CommandResult, ExecuteCommandError> {
    if self.input_stopping.load(Ordering::Acquire) {
      return Err(ExecuteCommandError::SessionClosed);
    }
    if let Err(error) = self.attach_editor(sink) {
      tracing::warn!(session_id = self.state.session_id(), %error, "could not attach editor output");
    }
    self.submit_command(Arc::new(request), Some(sink.clone()), turn).await
  }

  /// Release admitted drafts only after the complete native session row
  /// commits.
  pub(super) fn commit_provisional_input(
    &self,
    provider: &crate::session::provider::Provider,
  ) -> Result<()> {
    let thread = crate::session::provider::ThreadIdentity::root(self.state.session_id());
    self.state.inputs
      .commit_provisional(|| provider.check_startup_resources(&thread))
  }

  /// Choose a route from published session activity when no input route was
  /// recorded.
  pub(super) fn automatic_prompt_status_route(&self) -> Result<Option<InputRoute>> {
    let activity = self
      .state
      .activity
      .read()
      .map_err(|_| crate::error::HarnessError::Poisoned("session activity lock poisoned"))?
      .clone();
    if activity.operation_id.is_some() && self.state.native_steer_supported()? {
      Ok(Some(InputRoute::Steering))
    }
    else if activity.phase != crate::session::ActivityPhase::Idle
      || self.state.committed
        .awaiting_answer()
        .is_ok_and(|waiting| waiting)
    {
      Ok(Some(InputRoute::Turn))
    }
    else {
      Ok(None)
    }
  }

  /// Read an input operation once for recovery, provisional admission and
  /// normal dispatch.
  pub(super) async fn input_request(
    self: &Arc<Self>,
    input: crate::protocol::input::ApplyInput,
    sink: &outbound::Sender,
    turn: crate::session::RequestTurn,
  ) -> Result<CommandOutput> {
    use crate::session::input::InputAction;

    ensure!(!self.input_stopping.load(Ordering::Acquire), "Harness session is closing");
    let queue = &self.state.inputs;
    let operation = input.operation;
    // Retry and resume can send a draft immediately, even without a new
    // submission.
    if !queue.is_provisional()
      && (self.state.provider.events.current().is_closed()
        || self.state.provider.configuration_is_uncertain())
      && matches!(
        &operation.action,
        InputAction::Submit { .. }
          | InputAction::Compact { .. }
          | InputAction::Retry { .. }
          | InputAction::Resume
      )
      && queue.operation(&operation.id)?.is_none()
    {
      self.recover_session_events_for_queued_input(sink).await?;
    }
    self.attach_input(sink)?;
    let command = CommandRequest::from_input(operation, input.target)?;
    self.execute_input(command, sink, turn).await
  }

  async fn execute_input(
    &self,
    command: CommandRequest,
    sink: &outbound::Sender,
    turn: crate::session::RequestTurn,
  ) -> Result<CommandOutput> {
    use crate::session::command::CommandError;

    match self.provisional_input(&command).await {
      Ok(Some(update)) => return Ok(CommandOutput::encode(update)?),
      Ok(None) => {},
      Err(error)
        if matches!(error.kind(), crate::error::HarnessError::CommandRecordError(record)
                if matches!(record.as_ref(), crate::session::command_records::CommandRecordError::IdentityConflict)) =>
      {
        let conflict = ExecuteCommandError::IdentityConflict;
        return Ok(CommandOutput::failure(conflict.code(), conflict.to_string()));
      },
      Err(error) => return Err(error),
    }
    let id = command.id.clone();
    match self.execute_command(command, sink, turn).await {
      Ok(_) => {},
      Err(ExecuteCommandError::Failed(CommandError::Input(_)))
        if self.state.inputs.operation(id.as_str())?.is_some() => {},
      Err(error) => return Ok(CommandOutput::failure(error.code(), error.to_string())),
    }
    let update = self
      .input_operation_receipt(id.as_str())?
      .context("committed input command has no domain receipt")?;
    Ok(CommandOutput::encode(update)?)
  }

  async fn provisional_input(
    &self,
    command: &crate::session::command::CommandRequest,
  ) -> Result<Option<InputUpdate>> {
    use crate::session::input::{
      InputKind, InputRejectedError, ProvisionalInput, ProvisionalInputUpdate,
    };

    let queue = &self.state.inputs;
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
    let session = self.state.session_id();
    let warnings =
      crate::session::prepare_provisional_input(&mut operation, queue.workspace(), session).await?;
    let update = match queue.apply_provisional(command, operation)? {
      None => return Ok(None),
      Some(ProvisionalInputUpdate::Replay(update)) => return Ok(Some(update)),
      Some(ProvisionalInputUpdate::Applied(update)) => update,
    };
    if update.error.is_none() || update.error_code == Some(InputRejectedError::MissingContent) {
      for event in warnings {
        self.state.output.send(event)?;
      }
    }
    self.state.output.input_changed(&update)?;
    Ok(Some(update))
  }

  fn input_operation_receipt(&self, id: &str) -> Result<Option<InputUpdate>> {
    let queue = &self.state.inputs;
    if let Some(update) = queue.operation(id)? {
      return Ok(Some(update));
    }
    if self.state.questions
      .has_clarification_operation(id)?
    {
      return Ok(Some(InputUpdate::question_committed(id.into(), queue.snapshot()?)));
    }
    Ok(None)
  }

  /// Send session output to this editor and let the session deliver its queued
  /// input.
  pub(super) fn attach_input(&self, sink: &outbound::Sender) -> Result<()> {
    self.attach_editor(sink)?;
    self.state.inputs.start_delivery();
    Ok(())
  }

  /// Check the session's inherited model, thinking, context, and speed against
  /// the provider's catalog in the background, once per handle, and publish any
  /// correction.
  ///
  /// A provider's model list can take tens of seconds on a loaded machine, and
  /// opening a session, which every provider switch waits on, must not depend
  /// on it. The catalog query therefore runs after the open without holding the
  /// session state, and a configuration committed meanwhile wins over the late
  /// catalog. Until the catalog answers, the provider binding validates the
  /// inherited values when it opens. A catalog that cannot be read leaves the
  /// values as saved. Admission retries discovery before sending the first
  /// prompt.
  pub(super) fn resolve_inherited_model_settings(
    self: &Arc<Self>,
    catalog: Result<crate::session::InheritedModelCatalog>,
  ) {
    let mut slot = self
      .inherited_model_resolution
      .lock()
      .expect("inherited model resolution slot poisoned");
    // Read shutdown under the slot lock so a new task cannot escape
    // cancellation.
    if self.input_stopping.load(Ordering::Acquire) || slot.is_some() {
      return;
    }
    let handle = Arc::downgrade(self);
    *slot = Some(tokio::spawn(async move {
      let Some(started_handle) = handle.upgrade()
      else {
        return;
      };
      let session_id = started_handle.state.session_id().to_owned();
      // Discovery must not keep a closed session's handle alive.
      drop(started_handle);
      let result = match catalog {
        Ok(catalog) => catalog.run().await,
        Err(error) => Err(error),
      };
      let Some(handle) = handle.upgrade()
      else {
        return;
      };
      let mut catalog = match result {
        Ok(catalog) => catalog,
        Err(_) => return,
      };
      use crate::session::provider_settings::{StartupCatalog, apply_startup_catalog};
      let applied = loop {
        match handle.inspect(move |live| apply_startup_catalog(live, catalog)).await {
          Ok(StartupCatalog::Deferred { catalog: deferred, readers }) => {
            readers.closed().await;
            catalog = deferred;
          },
          Ok(StartupCatalog::Applied(event)) => break Ok(event),
          Err(error) => break Err(error),
        }
      };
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
      let _ = handle.state.output.send(event);
    }));
  }

  /// Start the provider and let the session record its native thread ID.
  pub(super) async fn start_provider(self: &Arc<Self>, sink: &outbound::Sender) {
    if let Err(error) = self.attach_editor(sink) {
      tracing::warn!(%error, session_id = self.state.session_id(), "could not attach editor output");
      return;
    }
    let _ = provider_lifecycle::startup(self).await;
  }

  /// A caller without an editor attachment needs the committed fork in its
  /// reply.
  pub(super) async fn wait_for_provider(self: &Arc<Self>, sink: &outbound::Sender) -> Result<()> {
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

impl Drop for Session {
  fn drop(&mut self) {
    if let Some(task) = self.provider_startup.get_mut().take() {
      task.task.abort();
    }
    self.input_stopping.store(true, Ordering::Release);
    self.state.inputs.retire();
    if let Some(task) = self
      .inherited_model_resolution
      .get_mut()
      .unwrap_or_else(std::sync::PoisonError::into_inner)
      .take()
    {
      task.abort();
    }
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
