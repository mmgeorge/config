#[cfg(test)]
use crate::history::HistoryStore;
use {
  forge_rpc_macros::commands,
  crate::{
    error::{Context, Result, ensure},
    plan::analysis::PlanCacheCounts,
    protocol::{RuntimeMethod, configuration::ConfigurationAction, session::InitializeSession},
    session::{
      InitializeRequest, Session, SessionQueue, SessionUnavailableError, WorkspaceRuntime,
      event::provider_error,
      provider::SessionProvider,
      timeline::{SessionTimeline, ViewRequest},
    },
    settings::TextGenerationConfig,
  },
  commit_message::{AdmittedGeneration, GenerationRequest, GenerationResponse},
  forge_diff::engine::DiffEngine,
  forge_git::store::RepositoryStore,
  forge_protocol::{
    message::{Request, Response, SessionEvent},
    outbound::MessageSender,
  },
  forge_syntax::syntax::SourceAnalysis,
  serde::Deserialize,
  serde_json::Value,
  std::{
    collections::{BTreeMap, HashMap},
    path::{Path, PathBuf},
    sync::{
      Arc,
      atomic::{AtomicBool, AtomicU64, Ordering},
    },
    time::Duration,
  },
  tokio::sync::{Mutex, MutexGuard, RwLock, RwLockReadGuard},
};

/// Keep omitted keys distinct from explicitly supplied nulls in RPC parameters.
fn supplied<'de, D: serde::Deserializer<'de>, T: Deserialize<'de>>(
  input: D,
) -> Result<Option<T>, D::Error> {
  T::deserialize(input).map(Some)
}

/// Ignore malformed optional hints independently in an in-memory RPC request.
fn advisory<'de, D: serde::Deserializer<'de>, T: Deserialize<'de> + Default>(
  input: D,
) -> Result<T, D::Error> {
  Ok(T::deserialize(input).unwrap_or_default())
}

#[derive(Deserialize)]
struct RepositoryPreferences {
  paths: Vec<PathBuf>,
}

#[derive(Deserialize)]
struct ProviderSelection<'a> {
  provider: &'a str,
}

#[derive(Deserialize)]
struct OperationIdentity {
  #[serde(default, deserialize_with = "supplied")]
  operation_id: Option<String>,
}

/// Identify the client's command and the host lifetime it was written for.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct CommandIdentity {
  id: String,
  runtime_epoch: Option<String>,
}

impl CommandIdentity {
  fn validate_epoch(&self, handle: &SessionHandle) -> Result<()> {
    if let Some(epoch) = &self.runtime_epoch {
      ensure!(
        epoch == handle.services.view.runtime_epoch(),
        "command belongs to a previous host lifetime"
      );
    }
    Ok(())
  }
}

/// Session registered by initialization, with the event position read before
/// its snapshot.
struct StartedSession {
  handle: Arc<SessionHandle>,
  event_cursor: crate::protocol::input::EventCursor<uuid::Uuid>,
  reply: Value,
}

/// Bound reply for service initialization with an optional first session.
pub type InitializeMessage = forge_protocol::Message<InitializeSession, attachment::SessionReply<Value>>;

/// Outcome of starting services alone or together with a session.
enum Initialized {
  Services,
  Session(Box<StartedSession>),
}

#[cfg(test)]
/// Create a mock-backed request with the normal session defaults.
fn mock_session(root: &Path, client_id: &str) -> InitializeRequest {
  InitializeRequest {
    config_dir: None,
    source_locations: Default::default(),
    permission_file: None,
    workspace: root.display().to_string(),
    data_root: root.join("data").display().to_string(),
    client_id: client_id.to_owned(),
    provider: crate::session::provider::ProviderLaunch {
      kind: forge_provider_fixtures::catalog()
        .nonselectable_id()
        .unwrap(),
      command: Vec::new(),
    },
    provider_launch_by_provider: Default::default(),
    model: "default".into(),
    effort: "medium".into(),
    session_id: None,
    new_session_name: None,
    goal_max_turns: 20,
  }
}

mod live_reads;
mod request_queue;
mod runtime_message;
pub use runtime_message::RuntimeMessage;
use runtime_message::{InputRequest, QuestionPayload, QuestionRequest, RuntimeRequest};
mod session_handle;
use session_handle::SessionHandle;
mod session_registry;
use session_registry::SessionRegistry;
mod fork;
use fork::start_session_fork;
mod delete_session;
use delete_session::delete_session;
mod cancellation;
mod command;
use command::requested_action;
/// Repository prompt previews and independent utility generation.
pub mod commit_message;
mod compaction;

mod attachment;
/// Own the read-only context inspection for an open Harness session.
mod context;
mod view;
pub use {
  forge_plan_review::review_document::{OpenedReview, ReviewResponse},
  tokio_util::sync::CancellationToken,
  view::SessionViewReply,
};
mod configuration;
#[cfg(test)]
mod plan_question_event_test;
mod provider_lifecycle;
#[cfg(test)]
mod question_event_test;
#[cfg(test)]
mod question_wait_test;
mod reconnect;
mod rollback;
mod saved_transcript;
mod utility_provider;
pub use saved_transcript::SessionHistory;
mod host_requests;
mod review_thread;
#[cfg(test)]
mod session_events_test;
mod settings_defaults;
mod stop_session;
mod task_state;
mod usage_breakdown;

/// Open a session or initialize only the workspace-wide services.
#[derive(Clone, Copy, PartialEq, Eq)]
enum InitializationMode {
  /// Initialize the shared runtime without acquiring a session lease.
  Services,
  /// Open the requested session and acquire its lease.
  Session,
  /// Attach a view that can accept input before native creation commits.
  Interactive,
}


/// Route work to independent sessions and manage shared host resources.
pub struct HarnessHost {
  check_commands: Arc<dyn crate::session::checks::CheckCommandExecutor>,
  /// Adapter declarations supplied by the executable.
  pub providers: forge_provider_api::registry::ProviderCatalog,
  pub default_log_level: std::sync::OnceLock<forge_trace::LogLevel>,
  provider_instances: forge_provider_api::registry::ProviderInstanceRegistry,
  repositories: Arc<RepositoryStore>,
  diff: Arc<DiffEngine>,
  syntax: Arc<SourceAnalysis>,
  markdown_math: Option<Arc<crate::markdown_math::MarkdownMath>>,
  registry: Mutex<Option<Arc<SessionRegistry>>>,
  requests: request_queue::RequestQueue,
  utility_providers: utility_provider::UtilityProviders,
  utility: commit_message::UtilityAdmission,
  accepting: AtomicBool,
  activity: RwLock<()>,
}

#[commands]
impl HarnessHost {
  #[command("repository.preferences")]
  async fn repository_preferences(&self, params: RepositoryPreferences) -> Result<BTreeMap<String, Value>> {
    tokio::task::spawn_blocking(move || {
      crate::settings::PortableSettings::repository_preferences(params.paths)
    }).await?
  }

  #[command("text.harper.settings")]
  async fn harper_settings(
    &self,
    params: crate::harper_settings::Request,
  ) -> Result<BTreeMap<String, bool>> {
    tokio::task::spawn_blocking(move || params.apply()).await?
  }

  #[command("utility.settings")]
  async fn utility_settings(
    &self,
    params: crate::settings::utility::SettingsRequest,
  ) -> Result<crate::settings::utility::SettingsSnapshot> {
    crate::settings::utility::apply_async(self.providers, params).await
  }

  /// Validate the provider before updating preferences with or without an
  /// initialized workspace.
  pub fn provider_preference(
    &self,
    root: &Path,
    selection: Option<crate::protocol::settings::SetProvider>,
  ) -> Result<Option<String>> {
    if let Some(selected) = selection {
      self.ensure_open()?;
      let provider = selected.provider.as_str();
      self.providers.select(provider)?;
      forge_history::history_file::History::update(root, |history| {
        history.provider = Some(provider.into());
        Ok(())
      })?;
    }
    Ok(forge_history::history_file::History::load(root)?.provider)
  }

  /// Snapshot live plan caches without opening sessions or acquiring session
  /// state locks.
  pub async fn plan_cache_counts(&self) -> PlanCacheCounts {
    let mut counts = PlanCacheCounts::default();
    let registry = self.registry.lock().await.clone();
    if let Some(registry) = registry {
      let caches: Vec<_> = registry
        .sessions
        .read()
        .await
        .handles
        .values()
        .map(|handle| handle.services.view.plan_file.analysis.clone())
        .collect();
      for cache in caches {
        cache.account(&mut counts);
      }
    }
    counts
  }

  /// Generate isolated text using provider settings without opening an
  /// interactive session.
  pub async fn generate_text(
    &self,
    mut config: TextGenerationConfig,
    workspace: &str,
    purpose: crate::session::provider::TextGeneration,
    input: &str,
    cancellation: CancellationToken,
  ) -> Result<String> {
    let _activity = self.admit().await?;
    let workspace = match crate::workspace::resolve(Path::new(workspace))? {
      crate::workspace::WorkspaceKind::Git(path)
      | crate::workspace::WorkspaceKind::Untracked(path) => path,
    };
    let workspace = workspace.to_string_lossy();
    let registry = self.registry.lock().await.clone();
    if let Some(registry) = registry.filter(|registry| {
      let root = Path::new(&registry.initialize.data_root);
      root == config.data_root
        || dunce::canonicalize(root)
          .ok()
          .zip(dunce::canonicalize(&config.data_root).ok())
          .is_some_and(|(left, right)| left == right)
    }) {
      config.provider = registry
        .runtime
        .configured_provider_launch_for_workspace(config.provider, &workspace)?;
    }
    else {
      let (_, features) =
        crate::settings::ProviderFeatures::read_workspace(&config.data_root, &workspace)?;
      features.apply(self.providers, &mut config.provider);
    }
    self
      .utility_providers
      .generate(&config, &workspace, purpose, input, Some(cancellation))
      .await
  }

  /// Analyze outside the timeline lock and publish through the normal visual
  /// batch.
  fn schedule_syntax(
    &self,
    handle: &Arc<SessionHandle>,
    timeline: &mut crate::session::timeline::SessionTimeline,
  ) {
    use crate::session::timeline::{
      SessionTimeline,
      syntax::{self, SyntaxSource},
    };

    let Some((document, token)) = syntax::reserve_queue(timeline)
    else {
      return;
    };
    let engine = self.syntax.clone();
    let math = self.markdown_math.clone();
    let repositories = self.repositories.clone();
    let diff = self.diff.clone();
    let weak_handle = Arc::downgrade(handle);
    tokio::spawn(async move {
      let Some(handle) = weak_handle.upgrade()
      else {
        return;
      };
      let workspace = PathBuf::from(&handle.services.provider.catalog.read().await.workspace);
      let session = handle.services.view.session_id().to_owned();
      let editor = handle.services.editor.clone();
      let timeline = handle.services.view.timeline.clone();
      let data_root = handle.services.view.data_root.clone();
      drop(handle);
      let result: Result<()> = async {
        loop {
          let source = {
            let mut state = SessionTimeline::lock(&timeline)?;
            if !syntax::owns_queue(&state, &token) || weak_handle.strong_count() == 0 {
              return Ok(());
            }
            let Some(source) = SyntaxSource::next(&mut state, &document)?
            else {
              // Release before unlocking so a concurrent sync can claim new
              // work.
              drop(token);
              return Ok(());
            };
            source
          };
          let analysis = source
            .analyze(
              &engine,
              Some(&workspace),
              math.as_deref(),
              crate::session::timeline::linked_diff::Reader {
                root: &data_root,
                workspace: &workspace,
                repositories: &repositories,
                engine: &diff,
              },
            )
            .await?;
          {
            let mut state = SessionTimeline::lock(&timeline)?;
            if !syntax::owns_queue(&state, &token) || weak_handle.strong_count() == 0 {
              return Ok(());
            }
            source.install(&mut state, analysis)?;
            editor.send(crate::session::timeline::TimelineChange::status_changed(
              session.clone(),
              state.revision(),
            ))?;
          }
          tokio::task::yield_now().await;
        }
      }
      .await;
      if let Err(error) = result {
        editor.refresh(provider_error(
          &session,
          &format!("Transcript highlighting failed: {error:#}"),
          None,
        ));
      }
    });
  }

  /// Construct the host without opening stores, discovering repositories or
  /// launching providers.
  pub fn new(
    source: impl Into<forge_provider_api::registry::ProviderSource>,
    repositories: Arc<RepositoryStore>,
    diff: Arc<DiffEngine>,
    syntax: Arc<SourceAnalysis>,
  ) -> Self {
    let source = source.into();
    let provider_instances = forge_provider_api::registry::ProviderInstanceRegistry::new(source);
    Self {
      providers: provider_instances.catalog(),
      default_log_level: Default::default(),
      provider_instances: provider_instances.clone(),
      check_commands: Arc::new(crate::session::checks::LocalCheckCommands),
      repositories,
      diff,
      syntax,
      markdown_math: None,
      registry: Mutex::new(None),
      requests: Default::default(),
      utility_providers: utility_provider::UtilityProviders::new(provider_instances),
      utility: Default::default(),
      accepting: AtomicBool::new(true),
      activity: RwLock::new(()),
    }
  }

  /// Select the executor for configured check commands before opening
  /// interactive sessions.
  #[cfg(any(test, feature = "test-fixtures"))]
  pub fn with_check_commands(
    mut self,
    executor: Arc<dyn crate::session::checks::CheckCommandExecutor>,
  ) -> Self {
    self.check_commands = executor;
    self
  }

  /// Share the host's asynchronous formula converter with generated session
  /// documents.
  pub fn with_markdown_math(mut self, convert: Arc<crate::markdown_math::MarkdownMath>) -> Self {
    self.markdown_math = Some(convert);
    self
  }

  /// Start shared services or a session, attach the requested view, and reply.
  /// Admission is held until the reply is sent.
  pub async fn initialize_session(
    &self,
    message: InitializeMessage,
  ) -> Result<()> {
    let _activity = self.admit().await?;
    let (request, responder) = message.into_parts();
    let InitializeSession {
      services_only,
      use_saved_provider,
      attachment,
      mut initialize,
    } = request;
    if use_saved_provider {
      self.select_saved_provider(&mut initialize)?;
    }
    let mode = match &attachment {
      _ if services_only => InitializationMode::Services,
      Some(_) => InitializationMode::Interactive,
      None => InitializationMode::Session,
    };
    let started = match self.initialize(initialize, mode).await {
      Ok(Initialized::Session(started)) => started,
      Ok(Initialized::Services) => {
        responder.send(attachment::SessionReply::Services { initialized: true }).await?;
        return Ok(());
      },
      Err(error) => {
        eprintln!("Forge initialization failed: {error:#}");
        let request_id = responder.id();
        let failure = lease_conflict_response(request_id, &error).unwrap_or_else(|| {
          Response::failure(request_id, "initialize_failed", error.display_message())
        });
        responder.sender().send_response(failure).await.map_err(forge_protocol::DeliveryError::from)?;
        return Ok(());
      },
    };
    let attached = attachment.is_some();
    let StartedSession {
      handle,
      event_cursor,
      reply,
    } = *started;
    let sink = responder.sender().clone();
    attachment::send_attached(&handle, responder, event_cursor, reply, attachment).await?;
    if !attached {
      handle.start_provider(&sink).await;
    }
    Ok(())
  }

  /// Use the provider saved for new conversations when the editor can launch
  /// it.
  fn select_saved_provider(&self, initialize: &mut InitializeRequest) -> Result<()> {
    if initialize.session_id.is_some() {
      return Ok(());
    }
    let saved = self.provider_preference(Path::new(&initialize.data_root), None)?;
    let launch = saved.and_then(|saved| {
      initialize
        .provider_launch_by_provider
        .iter()
        .find(|(id, _)| id.as_str() == saved)
        .map(|(_, launch)| launch.clone())
    });
    if let Some(launch) = launch {
      initialize.provider = launch;
    }
    Ok(())
  }

  /// Reject new service operations after shutdown starts.
  pub fn ensure_open(&self) -> Result<()> {
    ensure!(self.accepting.load(Ordering::Acquire), "Harness service is closed");
    Ok(())
  }

  /// Reserve a request's place before it can race other requests on the executor.
  pub fn enqueue_message(
    &self,
    session_id: Option<String>,
    method: RuntimeMethod,
    request: Request,
    sender: MessageSender,
  ) -> Result<RuntimeMessage> {
    forge_protocol::contract::method_policy(&request.method).context("unknown Forge method")?;
    let turn = self.requests.enqueue(session_id.as_deref(), &request.method);
    let request = RuntimeRequest::decode(method, request);
    Ok(RuntimeMessage { session_id, request, turn, sender })
  }

  /// Queue and run an in-process request when the caller owns the response wait.
  pub fn handle_request<'a>(
    &'a self,
    session_id: Option<String>,
    method: RuntimeMethod,
    request: Request,
    sink: &'a MessageSender,
  ) -> impl Future<Output = Result<()>> + 'a {
    let message = self.enqueue_message(session_id, method, request, sink.clone());
    async move { self.handle_message(message?).await }
  }

  /// Hold admission until the operation has sent its response.
  pub async fn handle_message(&self, message: RuntimeMessage) -> Result<()> {
    let RuntimeMessage { session_id, request, turn, sender } = message;
    let turn = match turn {
      Some(wait) => Some(wait.await),
      None => None,
    };
    match request {
      RuntimeRequest::Input(input) => self.handle_input(session_id, input, &sender, turn).await,
      RuntimeRequest::Question(QuestionRequest { method, request, payload }) => {
        self.handle_active_request(session_id, method, request, payload?, &sender, turn).await
      },
      RuntimeRequest::Preview(id, params) => {
        let history = self.history(&sender).await?;
        let preview = history.preview(id, params?).await?;
        sender.send_response(preview).await.map_err(forge_protocol::DeliveryError::from)?;
        Ok(())
      },
      RuntimeRequest::Transcript(id, params) => {
        let history = self.history(&sender).await?;
        let session = session_id.context("an explicit session_id is required")?;
        let message = forge_protocol::Message::<_, saved_transcript::SavedTranscript>::new(
          id, None, params?, sender,
        );
        let (params, reply) = message.into_parts();
        reply.send(history.transcript(session, params).await?).await?;
        Ok(())
      },
      RuntimeRequest::Host { method, mut request } => {
        let (_activity, registry) = self.admit_initialized(&sender).await?;
        ensure!(
          request.take_command::<CommandIdentity>()?.is_none(),
          "command requires a local session"
        );
        Box::pin(host_requests::handle_host_request(
          self, registry, session_id, request, &sender, method, turn,
        )).await
      },
      RuntimeRequest::Active { method, request } => {
        self.handle_active_request(session_id, method, request, None, &sender, turn).await
      },
    }
  }

  async fn handle_input(
    &self,
    session_id: Option<String>,
    input: InputRequest,
    sink: &MessageSender,
    turn: crate::session::RequestTurn,
  ) -> Result<()> {
    let (_activity, registry) = self.admit_initialized(sink).await?;
    let session_id = session_id.context("an explicit session_id is required")?;
    let handle = registry.open_session(&session_id).await?;
    ensure!(!handle.input_stopping.load(Ordering::Acquire), SessionUnavailableError::Closing);
    if let Some(identity) = input.command? {
      identity.validate_epoch(&handle)?;
    }
    registry.retain_client_sink(sink);
    handle.input_request(input.id, input.input?, sink, turn).await
  }

  async fn handle_active_request(
    &self,
    session_id: Option<String>,
    method: RuntimeMethod,
    mut request: Request,
    question: Option<QuestionPayload>,
    sink: &MessageSender,
    turn: crate::session::RequestTurn,
  ) -> Result<()> {
    let (_activity, registry) = self.admit_initialized(sink).await?;
    let session_id = session_id.context("an explicit session_id is required")?;
    let handle = registry.open_session(&session_id).await?;
    ensure!(!handle.input_stopping.load(Ordering::Acquire), SessionUnavailableError::Closing);
    if let Some(identity) = request.take_command::<CommandIdentity>()? {
      identity.validate_epoch(&handle)?;
      if question.is_none() {
        request.supply_operation_id(&identity.id)?;
      }
    }
    Box::pin(self.handle_session(registry, handle, method, request, question, sink, turn)).await
  }

  async fn admit_initialized(
    &self,
    sink: &MessageSender,
  ) -> Result<(RwLockReadGuard<'_, ()>, Arc<SessionRegistry>)> {
    let activity = self.admit().await?;
    let registry = self.registry().await?;
    registry.runtime.lsp.attach(sink.clone());
    Ok((activity, registry))
  }

  /// Close all sessions and utility providers under one deadline. If shutdown
  /// times out, keep the registry and unfinished joins for another shutdown
  /// attempt.
  pub async fn shutdown(&self, deadline: Duration) -> Result<()> {
    self.accepting.store(false, Ordering::Release);
    let collect_by = tokio::time::Instant::now() + deadline;
    let (sessions, utilities) = tokio::join!(self.shutdown_sessions(deadline), async {
      tokio::time::timeout(deadline, self.utility_providers.shutdown())
        .await
        .context("Utility provider shutdown timed out")?
    },);
    match (sessions, utilities) {
      (Ok(()), utilities) => utilities,
      (Err(error), Ok(())) => Err(error),
      (Err(error), Err(utilities)) => {
        Err(error.context(format!("Utility provider shutdown also failed: {utilities:#}")))
      },
    }?;
    let context = crate::session::provider::operation::OperationControl::fresh(
      forge_provider_api::ProviderOperation::Shutdown,
    )?
    .context()
    .bounded_by(collect_by);
    tokio::time::timeout_at(collect_by, self.provider_instances.shutdown(context))
      .await
      .context("Provider instance shutdown timed out")??;
    Ok(())
  }

  /// Stop session work before releasing provider runtimes, timelines and
  /// leases.
  async fn shutdown_sessions(&self, deadline: Duration) -> Result<()> {
    tokio::time::timeout(deadline, async {
      let registry = self.registry.lock().await.clone();
      if let Some(registry) = &registry {
        registry.fork_wait_shutdown.send_replace(true);
        registry.runtime.lsp.close();
        let sessions: Vec<_> = registry
          .sessions
          .read()
          .await
          .handles
          .values()
          .cloned()
          .collect();
        // Stop accepting new input before collecting work already in flight.
        for handle in &sessions {
          handle.begin_shutdown();
          handle.services.view.input.pending.retire();
          handle.plan_review.close_all()?;
          handle.sender.close().await;
        }
        for handle in &sessions {
          handle.finish_session_task().await?;
          // Cancelling a held fixture before Stop is recorded would produce an
          // interruption with no matching provider invocation.
          if let Some(control) = handle.provider_handle().mock_response_control() {
            control.cancel_session(handle.services.view.session_id());
          }
          let mut startup = handle.provider_startup.lock().await;
          if let Some(pending) = startup.as_mut() {
            (&mut pending.task)
              .await
              .context("provider startup failed during shutdown")?;
            startup.take();
          }
          handle.services.view.input.retire();
        }
      }
      let _quiescence = self.activity.write().await;
      let mut registry_slot = self.registry.lock().await;
      if let Some(registry) = registry_slot.as_ref() {
        // A request admitted before shutdown could attach a writer after the
        // first close.
        registry.runtime.lsp.close();
        registry.release_client_sink();
        let sessions: Vec<_> = registry
          .sessions
          .read()
          .await
          .handles
          .values()
          .cloned()
          .collect();
        for handle in &sessions {
          handle.begin_shutdown();
          handle.finish_session_task().await?;
        }
        registry
          .runtime
          .shutdown()
          .await
          .context("collect Harness provider runtime")?;
        for handle in sessions {
          handle
            .services
            .view
            .timeline
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("session timeline lock poisoned"))?
            .close_all()?;
          handle.session.lock().await.release_lease()?;
        }
        let trace = registry.runtime.trace();
        tokio::task::spawn_blocking(move || trace.close())
          .await
          .context("collect Harness trace writer")??;
      }
      registry_slot.take();
      Ok(())
    })
    .await
    .context("Harness shutdown deadline expired before all sessions stopped")?
  }

  async fn admit(&self) -> Result<RwLockReadGuard<'_, ()>> {
    self.ensure_open()?;
    let activity = self.activity.read().await;
    self.ensure_open()?;
    Ok(activity)
  }

  async fn registry(&self) -> Result<Arc<SessionRegistry>> {
    self
      .registry
      .lock()
      .await
      .clone()
      .context("Harness is not initialized")
  }

  async fn initialize(
    &self,
    initialize: InitializeRequest,
    mode: InitializationMode,
  ) -> Result<Initialized> {
    crate::history::layout::prepare(PathBuf::from(&initialize.data_root).as_path())?;
    if let Some(path) = initialize.permission_file.as_deref().map(Path::new)
      && path
        .file_name()
        .is_some_and(|name| name == "permissions.toml")
    {
      crate::settings::register_config_directory(
        Path::new(&initialize.data_root),
        path.parent().context("missing Forge config directory")?,
      )?;
    }
    let mut harness = self.registry.lock().await;
    if let Some(registry) = harness.as_ref() {
      ensure!(
        registry.initialize.data_root == initialize.data_root
          && registry.initialize.workspace == initialize.workspace,
        "runtime is already initialized for a different workspace or data root"
      );
      if mode == InitializationMode::Services {
        return Ok(Initialized::Services);
      }
      ensure!(registry.initial_session_id.get().is_none(), "Harness is already initialized");
    }
    let repository = self
      .repositories
      .open(PathBuf::from(&initialize.workspace))
      .await?;
    let workspace_kind = repository
      .as_ref()
      .and_then(|repository| repository.identity.worktree_root.clone())
      .map(crate::workspace::WorkspaceKind::Git)
      .unwrap_or_else(|| {
        crate::workspace::WorkspaceKind::Untracked(PathBuf::from(&initialize.workspace))
      });
    let runtime = if let Some(registry) = harness.as_ref() {
      registry.runtime.clone()
    }
    else {
      let request = initialize.clone();
      let providers = self.provider_instances.clone();
      let repositories = Arc::clone(&self.repositories);
      let diff = Arc::clone(&self.diff);
      let syntax = Arc::clone(&self.syntax);
      let check_commands = self.check_commands.clone();
      tokio::task::spawn_blocking(move || {
        WorkspaceRuntime::initialize(
          providers,
          &request,
          workspace_kind,
          repositories,
          diff,
          syntax,
          check_commands,
        )
      })
      .await
      .context("Harness runtime initialization worker failed")??
    };
    if harness.is_none()
      && let Some(level) = self.default_log_level.get()
    {
      runtime.trace().configure_default(*level)?;
    }
    if let Some(root) = &initialize.config_dir {
      let root = dunce::canonicalize(root).context("config_dir does not exist")?;
      let workspace = match runtime.workspace_kind() {
        crate::workspace::WorkspaceKind::Git(path)
        | crate::workspace::WorkspaceKind::Untracked(path) => path,
      };
      let settings = runtime
        .settings_cache
        .workspace(&workspace.to_string_lossy(), initialize.provider.kind.as_str())?;
      if settings.config_root.as_ref() != Some(&root) {
        crate::settings::SettingsStore::open(Path::new(&initialize.data_root))?
          .configure_catalog(&root)?;
      }
    }
    if mode == InitializationMode::Services {
      *harness = Some(SessionRegistry::new(None, runtime, initialize));
      return Ok(Initialized::Services);
    }
    // Services-only initialization may already have resolved sessions in this
    // registry, each holding its session lock. Selecting one of them adopts its
    // live handle, because a second session state would collide with this
    // process's own lock.
    let existing = harness.clone();
    let force_new_session = initialize.new_session_name.is_some();
    let mut adopted = match (&existing, &initialize.session_id) {
      (Some(registry), Some(session_id)) if !force_new_session => registry.get(session_id).await,
      _ => None,
    };
    if adopted.is_none() {
      let startup_request = initialize.clone();
      let startup_runtime = runtime.clone();
      let live = tokio::task::spawn_blocking(move || {
        let opening = if mode == InitializationMode::Interactive {
          crate::session::SessionOpening::Interactive
        }
        else {
          crate::session::SessionOpening::Resume
        };
        Session::open(startup_request, startup_runtime, opening)
      })
      .await
      .context("Harness session startup worker failed")?;
      match live {
        Ok(live) => adopted = Some(SessionHandle::start(live)?),
        Err(error) => {
          // The default selection can pick a session this registry already
          // owns.
          let owned = match (&existing, error.kind()) {
            (Some(registry), crate::error::HarnessError::SessionLeaseConflictError(conflict)) => {
              registry.get(&conflict.session_id).await
            },
            _ => None,
          };
          adopted = Some(owned.ok_or(error)?);
        },
      }
    }
    let handle = adopted.expect("session selection produced a handle");
    // Events after this position reach the view, so none can fall between it
    // and the snapshot.
    let event_cursor = handle.services.editor.event_cursor();
    let snapshot = handle.attachment_snapshot()?;
    // Detect serialization failures before registering the session.
    let reply = serde_json::to_value(&snapshot)?;
    match &existing {
      // Retain existing session handles when attaching another view.
      Some(registry) => {
        registry
          .sessions
          .write()
          .await
          .handles
          .entry(snapshot.session.id.clone())
          .or_insert_with(|| handle.clone());
        registry
          .initial_session_id
          .set(snapshot.session.id.clone())
          .map_err(|_| {
            crate::error::HarnessError::Rejected("Harness is already initialized".to_owned())
          })?;
      },
      None => {
        *harness = Some(SessionRegistry::new(
          Some((snapshot.session.id.clone(), handle.clone())),
          runtime,
          initialize,
        ));
      },
    }
    Ok(Initialized::Session(Box::new(StartedSession {
      handle,
      event_cursor,
      reply,
    })))
  }

  /// Read saved transcript data without opening a live session.
  pub async fn history(&self, sink: &MessageSender) -> Result<SessionHistory<'_>> {
    let (activity, registry) = self.admit_initialized(sink).await?;
    Ok(SessionHistory {
      runtime: self,
      _activity: activity,
      registry,
    })
  }

  /// Use the addressed session until its reply has left the timeline lock.
  pub async fn view(
    &self,
    session_id: Option<String>,
    request: ViewRequest,
  ) -> Result<SessionViewReply> {
    let _activity = self.admit().await?;
    let registry = self.registry().await?;
    let session_id = session_id.context("an explicit session_id is required")?;
    let (session, timeline) = registry.transcript(&session_id, request.document()).await?;
    if let Some(result) = crate::session::timeline::diff_view::update(
      timeline.clone(),
      &request,
      PathBuf::from(&registry.initialize.data_root),
      self.diff.clone(),
      self.syntax.clone(),
      self.repositories.clone(),
    )
    .await?
    {
      return Ok(SessionViewReply::Diff(result));
    }
    let Some(session) = session
    else {
      let closing = matches!(request, ViewRequest::Close { .. });
      let reply = view::render_transcript(self, &registry, None, &timeline, request).await?;
      if closing {
        registry.release_closed_timelines().await;
      }
      return Ok(reply);
    };
    Ok(match request {
      ViewRequest::Recap { model } => SessionViewReply::Generated {
        text: view::generate_recap(self, &registry, &session, model).await?,
      },
      ViewRequest::SessionName {
        generation,
        opening_exchange_id,
      } => SessionViewReply::Generated {
        text: view::generate_session_name(
          self,
          &registry,
          &session,
          *generation,
          opening_exchange_id,
        )
        .await?,
      },
      ViewRequest::TerminateTerminal { id } => {
        view::terminate_terminal(&session, id).await?;
        SessionViewReply::Empty {}
      },
      ViewRequest::BackgroundTerminals => match view::terminals(&session).await? {
        Some(snapshot) => SessionViewReply::Terminals(snapshot),
        None => SessionViewReply::Unavailable {
          supported: false,
          reason: "Provider does not expose background terminal inventory",
          terminal: [],
        },
      },
      request => view::render_view(self, &registry, &session, request).await?,
    })
  }

  /// Read the saved source selected by the transcript.
  pub async fn saved_diff(
    &self,
    session_id: Option<String>,
    input: forge_buffer::input::DocumentInput,
  ) -> Result<forge_diff::saved_source::SavedDiffSource> {
    let _activity = self.admit().await?;
    let registry = self.registry().await?;
    let session_id = session_id.context("an explicit session_id is required")?;
    let (_session, timeline) = registry
      .transcript(&session_id, Some(&input.document))
      .await?;
    let action = SessionTimeline::lock(&timeline)?.action(input)?;
    let forge_transcript::action::TranscriptAction::Diff { source, .. } = action
    else {
      crate::error::bail!("transcript target is not a saved diff")
    };
    crate::session::timeline::saved_diff::load(
      source,
      Path::new(&registry.initialize.data_root),
      &self.repositories.reads,
      &self.diff,
    )
    .await
  }

  /// Register or cancel generation in transport order before request tasks can
  /// run.
  pub fn admit_generation(
    &self,
    id: u64,
    request: GenerationRequest,
  ) -> Result<AdmittedGeneration> {
    self.utility.admit(id, request)
  }

  /// Execute admitted work using shared repository and provider services.
  pub async fn generate_commit_message(
    &self,
    admitted: AdmittedGeneration,
  ) -> Result<GenerationResponse> {
    admitted.run(self).await
  }

  /// Close utility admission before draining outstanding requests.
  pub fn close_generation(&self) {
    self.utility.close()
  }

  /// Wait for utility jobs to release their permits.
  pub async fn drain_generation(&self, timeout: Duration) -> Result<()> {
    self.utility.drain(timeout).await
  }

  async fn handle_session(
    &self,
    registry: Arc<SessionRegistry>,
    handle: Arc<SessionHandle>,
    method: RuntimeMethod,
    mut request: Request,
    question: Option<QuestionPayload>,
    message_sink: &MessageSender,
    mut turn: crate::session::RequestTurn,
  ) -> Result<()> {
    let view = &handle.services.view;
    let session_id = view.session_id().to_owned();
    let syntax = &self.syntax;
    // Capture the reviewed digest so a newer revision cannot be accepted by
    // mistake.
    let review = if matches!(
      method,
      RuntimeMethod::SessionPlanAccept
        | RuntimeMethod::SessionPlanChangesRequest
        | RuntimeMethod::SessionPlanCancel
        | RuntimeMethod::SessionPlanEntityRename
        | RuntimeMethod::SessionPlanTestDelete
        | RuntimeMethod::SessionPlanCheckUpdate
    ) {
      task_state::CapturedReview::capture(&handle, &request)?
    }
    else {
      None
    };
    registry.retain_client_sink(message_sink);
    if matches!(
      method,
      RuntimeMethod::SessionLspAuthorize
        | RuntimeMethod::SessionLspRespond
        | RuntimeMethod::SessionLspAnalyze
    ) {
      use crate::protocol::lsp::{Accepted, Analyze, Authorize};
      let lsp = &registry.runtime.lsp;
      use forge_protocol::Message;
      let id = request.id;
      match method {
        RuntimeMethod::SessionLspAuthorize => {
          let message = Message::<Authorize>::new(id, None, request.take_params()?, message_sink.clone());
          let (params, reply) = message.into_parts();
          reply.send(lsp.authorize(&session_id, &params.id, params.paths).await?).await?;
        },
        RuntimeMethod::SessionLspAnalyze => {
          let message = Message::<Analyze>::new(id, None, request.take_params()?, message_sink.clone());
          let (params, reply) = message.into_parts();
          reply.send(lsp.analyze(&session_id, &params.id, &params.path, params.source, syntax).await?).await?;
        },
        _ => {
          let message = Message::<crate::protocol::lsp::Respond<Value>>::new(
            id, None, request.take_params()?, message_sink.clone(),
          );
          let (params, reply) = message.into_parts();
          lsp.respond(&session_id, params)?;
          reply.send(Accepted { accepted: true }).await?;
        },
      }
      return Ok(());
    }
    let route = command::classify(method, &request, &session_id, message_sink)?;
    if method == RuntimeMethod::SessionCommandApply {
      ensure!(route.is_some(), "unsupported session task action");
    }
    if route.is_none() && method != RuntimeMethod::SessionQuestionAnswer {
      drop(turn.take());
    }
    ensure!(!handle.input_stopping.load(Ordering::Acquire), SessionUnavailableError::Closing);
    if method == RuntimeMethod::SessionStateGet {
      return reconnect::respond(&handle, request, message_sink).await;
    }
    if method == RuntimeMethod::SessionProviderUsageGet {
      let provider = handle.provider_handle();
      let catalog = handle.services.provider.catalog.read().await.clone();
      let result = provider.usage_read(&catalog).await;
      ensure!(
        Arc::ptr_eq(&provider, &handle.provider_handle()),
        "Provider changed while reading usage"
      );
      forge_protocol::Responder::new(request.id, None, message_sink.clone()).send(result?).await?;
      return Ok(());
    }
    if method == RuntimeMethod::SessionUsageBillingGet {
      return usage_breakdown::respond_billing(&handle, session_id, request, message_sink).await;
    }
    if method == RuntimeMethod::SessionProviderContextGet {
      return context::respond(&handle, request, message_sink).await;
    }
    if method == RuntimeMethod::SessionPlanFreshness {
      let message = forge_protocol::Message::new(
        request.id, Some(session_id), request.decode_params()?, message_sink.clone(),
      );
      return task_state::respond_plan_freshness(&handle, message).await;
    }
    if view.input.is_provisional() && route.as_ref().is_some_and(command::CommandMessage::is_cancel) {
      return route.expect("matched cancellation").apply(&handle, review, syntax, turn).await;
    }
    if method == RuntimeMethod::SessionConfigure && view.session_cache.configuration_is_uncertain()
    {
      handle.recover_session_events().await?;
    }
    handle.attach_input(message_sink)?;
    if let Some(message) = route {
      return message.apply(&handle, review, syntax, turn).await;
    }
    if let Some(question) = question {
      return respond_question(&handle, request.id, question, message_sink, turn).await;
    }
    if method == RuntimeMethod::SessionQuestionAnswer && request.params.get("target").is_some() {
      return respond_plan_answer(&handle, request, message_sink, turn).await;
    }
    live_reads::handle(
      &handle, Path::new(&registry.initialize.data_root), method, request, message_sink,
    ).await
  }
}

async fn respond_question(
  handle: &SessionHandle,
  id: u64,
  question: QuestionPayload,
  sender: &MessageSender,
  turn: crate::session::RequestTurn,
) -> Result<()> {
  let (question, reply) = forge_protocol::Message::<_, _>::new(id, None, question, sender.clone())
    .into_parts();
  let events = handle.sender.question_events();
  let answer = match question {
    QuestionPayload::Batch(batch) => events
      .change_ordered(crate::session::QuestionChange::batch(batch), turn)
      .await
      .map_err(|error| (error.code(), format!("{:#}", crate::error::HarnessError::from(error)))),
    QuestionPayload::Command(command) => {
      let result = match crate::session::QuestionChange::user(command) {
        Ok(change) => events.change_ordered(change, turn).await,
        Err(error) => Err(error),
      };
      result.map_err(|error| (error.code(), error.to_string()))
    },
  };
  match answer {
    Ok(snapshot) => reply.send_control(snapshot).await?,
    Err((code, message)) => {
      reply.fail_control(code, message).await?;
    },
  }
  Ok(())
}

async fn respond_plan_answer(
  handle: &SessionHandle,
  request: Request,
  sender: &MessageSender,
  turn: crate::session::RequestTurn,
) -> Result<()> {
  let answer = crate::plan_answer::PlanQuestionAnswerRequest::parse(&request);
  let (answer, reply) = forge_protocol::Message::<_, _>::new(request.id, None, answer, sender.clone())
    .into_parts();
  let result = match answer {
    Ok(answer) => handle.sender.question_events().answer_plan_ordered(answer, turn).await,
    Err(error) => Err(crate::session::QuestionEventError::PlanAnswer(error)),
  };
  match result {
    Ok(receipt) => reply.send_control(receipt).await?,
    Err(error) => {
      reply.fail_control(error.code(), error.to_string()).await?;
    },
  }
  Ok(())
}

async fn resume_session(
  registry: Arc<SessionRegistry>,
  request: Request,
  message_sink: &MessageSender,
) -> Result<()> {
  let params: crate::protocol::session::ResumeSession = request
    .decode_params()
    .context("session.resume requires session_id")?;
  let attachment = attachment::requested(&request)?;
  let handle = registry
    .resolve_reopening(&params.session_id, attachment.is_some())
    .await?;
  let event_cursor = handle.services.editor.event_cursor();
  let snapshot = handle.attachment_snapshot()?;
  let reply = forge_protocol::Responder::new(request.id, None, message_sink.clone());
  attachment::send_attached(&handle, reply, event_cursor, snapshot, attachment).await
}

/// Encode session recovery details or the application error code.
pub fn request_failure_response(request_id: u64, error: &crate::HarnessError) -> Response {
  lease_conflict_response(request_id, error).unwrap_or_else(|| {
    Response::failure(request_id, error.request_failure_code(), error.display_message())
  })
}

/// Encode a lease failure with the session that another host owns.
fn lease_conflict_response(request_id: u64, error: &crate::HarnessError) -> Option<Response> {
  let crate::HarnessError::SessionLeaseConflictError(conflict) = error.kind()
  else {
    return None;
  };
  Some(
    Response::failure_with_details(
      request_id,
      "session_lease_conflict",
      conflict.to_string(),
      conflict,
    )
    .expect("session lease conflicts contain a single identity"),
  )
}

async fn lock_session(handle: &SessionHandle) -> Result<MutexGuard<'_, Session>> {
  tokio::time::timeout(Duration::from_secs(10), handle.session.lock())
    .await
    .context("Session maintenance did not release the session lock within 10 seconds")
}

#[cfg(test)]
pub(crate) mod tests;
#[cfg(test)]
use tests::bootstrap::SessionFixture;
