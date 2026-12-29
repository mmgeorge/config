//! Connect host requests to one running session.
use {
  super::*,
  crate::{
    history::session_cache::SessionCache,
    plan::review_document::PlanReviewStore,
    session::{
      SessionContext,
      command::{CommandRequest, CommandResult, ExecuteCommandError},
      command_records::CommandRecords,
      input::{InputRoute, InputUpdate, SessionInputQueue},
      provider::SessionProvider,
      questions::SessionQuestions,
      timeline::SharedTimeline,
    },
  },
  forge_protocol::CommandOutput,
};

/// Bound the time spent stopping workers after a session fails.
const FAILED_SESSION_STOP_BOUND: Duration = Duration::from_secs(10);

/// The host side of one running session.
pub(super) struct SessionHandle {
  /// Session state shared with the loop.
  pub(super) context: Arc<SessionContext>,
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
  pub(super) sender: crate::session::SessionSender,
  pub(super) session_task: Mutex<Option<tokio::task::JoinHandle<()>>>,
}

impl SessionHandle {
  /// Execute an admitted operation and collect its reply for the host to send.
  pub(super) async fn execute(
    self: &Arc<Self>,
    operation: command::ActiveOperation,
    syntax: &Arc<SourceAnalysis>,
    lsp: &crate::session::tools::lsp::LspService,
    sink: &outbound::Sender,
    mut turn: crate::session::RequestTurn,
  ) -> Result<CommandOutput> {
    use command::ActiveOperation::*;
    use crate::protocol::lsp::{Accepted, Analyze, Authorize, Respond};
    if !matches!(&operation, Command { .. } | Question(_) | PlanAnswer(_) | UnsupportedAnswer) {
      drop(turn.take());
    }
    ensure!(!self.input_stopping.load(Ordering::Acquire), SessionUnavailableError::Closing);
    let session = self.context.view.session_id();
    match operation {
      Command { message, review, recover_configuration } => {
        self.execute_runtime_command(message, review, recover_configuration, syntax, sink, turn).await
      },
      Question(question) => {
        self.attach_input(sink)?;
        respond_question(self, question, turn).await
      },
      PlanAnswer(request) => {
        self.attach_input(sink)?;
        respond_plan_answer(self, request, turn).await
      },
      UnsupportedAnswer => {
        self.attach_input(sink)?;
        crate::error::bail!("unsupported session operation session.active.question.answer")
      },
      Live(read) => {
        self.attach_input(sink)?;
        read.execute(self).await
      },
      Usage => self.provider_usage().await,
      Billing(request) => usage_breakdown::respond_billing(self, session.to_owned(), request).await,
      ProviderContext(request) => context::respond(self, request).await,
      PlanFreshness(request) => task_state::respond_plan_freshness(self, request.decode_params()?).await,
      LspAuthorize(mut request) => {
        let Authorize { id, paths } = request.take_params()?;
        Ok(CommandOutput::encode(lsp.authorize(session, &id, paths).await?)?)
      },
      LspAnalyze(mut request) => {
        let Analyze { id, path, source } = request.take_params()?;
        Ok(CommandOutput::encode(lsp.analyze(session, &id, &path, source, syntax).await?)?)
      },
      LspRespond(mut request) => {
        lsp.respond(session, request.take_params::<Respond<Value>>()?)?;
        Ok(CommandOutput::encode(Accepted { accepted: true })?)
      },
    }
  }

  async fn execute_runtime_command(
    self: &Arc<Self>,
    message: command::CommandMessage,
    review: Option<task_state::CapturedReview>,
    recover_configuration: bool,
    syntax: &Arc<SourceAnalysis>,
    sink: &outbound::Sender,
    turn: crate::session::RequestTurn,
  ) -> Result<CommandOutput> {
    if self.get::<SessionInputQueue>().is_provisional() && message.is_cancel() {
      return message.apply(self, review, syntax, sink, turn).await;
    }
    if recover_configuration && self.get::<SessionCache>().configuration_is_uncertain() {
      self.recover_session_events().await?;
      ensure!(!self.input_stopping.load(Ordering::Acquire), SessionUnavailableError::Closing);
    }
    self.attach_input(sink)?;
    message.apply(self, review, syntax, sink, turn).await
  }

  async fn provider_usage(&self) -> Result<CommandOutput> {
    let provider = self.provider_handle();
    let catalog = self.get::<SessionProvider>().catalog.read().await.clone();
    let result = provider.usage_read(&catalog).await;
    ensure!(
      Arc::ptr_eq(&provider, &self.provider_handle()),
      "Provider changed while reading usage"
    );
    Ok(CommandOutput::encode(result?)?)
  }

  /// Borrow an installed service shared with the session loop.
  pub(super) fn get<T: Send + Sync + 'static>(&self) -> &Arc<T> {
    self.context.get::<T>()
  }

  pub(super) async fn drain_provider(&self) -> Result<()> {
    let release = self.context.live.lock().await.drain_provider();
    release.await
  }

  /// Snapshot the current provider without retaining the generation lock across
  /// I/O.
  pub(super) fn provider_handle(&self) -> Arc<crate::session::provider::Provider> {
    self.get::<SessionProvider>().snapshot()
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
    let binding = self.get::<SessionProvider>();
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
    match self.context.live.try_lock() {
      Ok(live) => live.live_snapshot(),
      Err(_) => self.context.view.snapshot(),
    }
  }

  /// Connect session output before a direct operation can send editor events.
  pub(super) fn attach_editor(&self, messages: &outbound::Sender) -> Result<()> {
    self.context.output.attach(messages.clone())?;
    Ok(())
  }

  /// Start the session loop and retain its join handle.
  pub(super) fn start(mut live: Session) -> Arc<Self> {
    let view = live.view();
    let records = view.get::<CommandRecords>().clone();
    let (sender, queue) = SessionQueue::open(records, live.output.clone());
    live.question_events = Some(sender.question_events());
    let (update_sink, updates) = crate::session::updates::channel();
    live.session_updates = Some(update_sink);
    let parent_input = live.parent_input.clone();
    if live.is_provisional() {
      view.get::<SessionInputQueue>().begin_provisional();
    }
    let context = Arc::new(SessionContext::new(live));
    let handle = Arc::new(Self {
      context: context.clone(),
      provider_startup: Mutex::new(None),
      provider_startup_error: std::sync::Mutex::new(None),
      inherited_model_resolution: std::sync::Mutex::new(None),
      input_stopping: AtomicBool::new(false),
      stop_request: Mutex::new(()),
      parent_input,
      sender,
      session_task: Mutex::new(None),
    });
    let reopen = provider_lifecycle::reopen_thread(Arc::downgrade(&handle));
    let task = crate::session::run::start(queue, context, updates, reopen);
    *handle
      .session_task
      .try_lock()
      .expect("new handle has no session task waiter") = Some(task);
    handle
  }

  /// Check whether the failed session loop refuses new work.
  pub(super) fn has_failed(&self) -> bool {
    self
      .context
      .view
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
    self.get::<SessionInputQueue>().close_admission();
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
  /// Abort the failed session task to release its state lock without committing
  /// pending work. Collect the provider before its replacement can acquire the
  /// same conversation.
  ///
  /// Only a binding that could not be collected fails retirement. A lease that
  /// cannot be released is reported and left to the replacement, which takes
  /// over a lease this client holds once the old session state drops its
  /// runtime lock.
  pub(super) async fn stop_failed_session(&self, reported_startup_failure: bool) -> Result<()> {
    let session_id = self.context.view.session_id().to_owned();
    let mut failure = None;
    if let Some(mut startup) = self.provider_startup.lock().await.take() {
      match tokio::time::timeout(FAILED_SESSION_STOP_BOUND, &mut startup.task).await {
        Ok(Ok(())) => {
          if !reported_startup_failure && let Some(error) = startup.failure() {
            retain_shutdown_failure(&mut failure, crate::error::HarnessError::from(error));
          }
        },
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
        },
      }
    }
    self.begin_shutdown();
    self.get::<SessionInputQueue>().retire();
    if let Err(error) = self.get::<PlanReviewStore>().close_all() {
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
    let session_id = crate::session::provider::SessionId::from(session_id.as_str());
    let registry = self.context.live.lock().await.provider_threads();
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
    self.drain_provider().await?;
    if let Err(error) = self.context.live.lock().await.release_lease() {
      retain_shutdown_failure(&mut failure, error);
    }
    self.context.provider_slot.close();
    self.context.command_lock.close();
    match failure {
      Some(error) => Err(error),
      None => Ok(()),
    }
  }

  /// Close the transcript still attached to the session.
  pub(super) fn close_transcript(&self) -> Result<()> {
    self
      .get::<SharedTimeline>()
      .update(|timeline| timeline.close_all())
  }

  /// Close the session queue and wait for the session loop to finish retained
  /// work.
  pub(super) async fn finish_session_task(&self) -> Result<()> {
    let mut task = self.session_task.lock().await;
    if let Some(pending) = task.as_mut() {
      let mut failures = self.context.shutdown_failure.subscribe();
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

  /// Wait for the session to recover its provider event stream before
  /// attaching.
  pub(super) async fn recover_session_events(self: &Arc<Self>) -> Result<()> {
    let session_view = &self.context.view;
    let selected = self.get::<SessionProvider>().events.current();
    if !selected.is_closed() && !session_view.get::<SessionCache>().configuration_is_uncertain() {
      return Ok(());
    }
    self.sender.recover_listener(selected).await?;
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
    let session_view = &self.context.view;
    let selected = self.get::<SessionProvider>().events.current();
    if !selected.is_closed() && !session_view.get::<SessionCache>().configuration_is_uncertain() {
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
      tracing::warn!(session_id = self.context.view.session_id(), %error, "could not attach editor output");
    }
    self.sender.execute_ordered(request, sink.clone(), turn).await
  }

  /// Release admitted drafts only after the complete native session row
  /// commits.
  pub(super) fn commit_provisional_input(
    &self,
    provider: &crate::session::provider::Provider,
  ) -> Result<()> {
    let thread = crate::session::provider::ThreadIdentity::root(self.context.view.session_id());
    self
      .get::<SessionInputQueue>()
      .commit_provisional(|| provider.check_startup_resources(&thread))
  }

  /// Choose a route from published session activity when no input route was
  /// recorded.
  pub(super) fn automatic_prompt_status_route(&self) -> Result<Option<InputRoute>> {
    let activity = self
      .context
      .view
      .activity
      .read()
      .map_err(|_| crate::error::HarnessError::Poisoned("session activity lock poisoned"))?
      .clone();
    if activity.operation_id.is_some() && self.context.view.native_steer_supported()? {
      Ok(Some(InputRoute::Steering))
    }
    else if activity.phase != crate::session::ActivityPhase::Idle
      || self
        .get::<SessionCache>()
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
    let queue = self.get::<SessionInputQueue>();
    let operation = input.operation;
    // Retry and resume can send a draft immediately, even without a new
    // submission.
    if !queue.is_provisional()
      && (self.get::<SessionProvider>().events.current().is_closed()
        || self.get::<SessionCache>().configuration_is_uncertain())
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
        if self.get::<SessionInputQueue>().operation(id.as_str())?.is_some() => {},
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

    let queue = self.get::<SessionInputQueue>();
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
    let session = self.context.view.session_id();
    let warnings =
      crate::session::prepare_provisional_input(&mut operation, queue.workspace(), session).await?;
    let update = match queue.apply_provisional(command, operation)? {
      None => return Ok(None),
      Some(ProvisionalInputUpdate::Replay(update)) => return Ok(Some(update)),
      Some(ProvisionalInputUpdate::Applied(update)) => update,
    };
    if update.error.is_none() || update.error_code == Some(InputRejectedError::MissingContent) {
      for event in warnings {
        self.context.output.send(event)?;
      }
    }
    self.context.output.input_changed(&update)?;
    Ok(Some(update))
  }

  fn input_operation_receipt(&self, id: &str) -> Result<Option<InputUpdate>> {
    let queue = self.get::<SessionInputQueue>();
    if let Some(update) = queue.operation(id)? {
      return Ok(Some(update));
    }
    if self
      .get::<SessionQuestions>()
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
    self.get::<SessionInputQueue>().start_delivery();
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
      let session_id = started_handle.context.view.session_id().to_owned();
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
      let catalog = match result {
        Ok(catalog) => catalog,
        Err(_) => return,
      };
      let applied =
        crate::session::provider_settings::apply_startup_catalog(&handle.context.live, catalog).await;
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
      let _ = handle.context.output.send(event);
    }));
  }

  /// Start the provider and let the session record its native thread ID.
  pub(super) async fn start_provider(self: &Arc<Self>, sink: &outbound::Sender) {
    if let Err(error) = self.attach_editor(sink) {
      tracing::warn!(%error, session_id = self.context.view.session_id(), "could not attach editor output");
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

impl Drop for SessionHandle {
  fn drop(&mut self) {
    if let Some(task) = self.provider_startup.get_mut().take() {
      task.task.abort();
    }
    self.input_stopping.store(true, Ordering::Release);
    self.get::<SessionInputQueue>().retire();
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
