#[cfg(test)]
use crate::history::HistoryStore;
use {
  forge_rpc_macros::commands,
  crate::{
    error::{Context, HarnessError, Result, ensure},
    history::{PruneHistory, PruneReport, prune_history_until},
    protocol::{RuntimeMethod, configuration::ConfigurationAction, session::InitializeSession},
    session::{
      InitializeRequest, Execution, SessionUnavailableError, WorkspaceRuntime,
      event::provider_error,
      timeline::{SessionTimeline, SharedTimeline, ViewRequest},
    },
    settings::TextGenerationConfig,
  },
  forge_diff::engine::DiffEngine,
  forge_git::store::RepositoryStore,
  forge_protocol::{
    CommandOutput, Commands, DecodeError, DeliveryError, Handler, RequestContext, RpcRequest,
    message::{Request, Response, SessionEvent},
    method_policy::SessionAccess,
    outbound,
  },
  forge_syntax::syntax::SourceAnalysis,
  serde::Deserialize,
  serde_json::Value,
  std::{
    collections::{BTreeMap, HashMap},
    path::{Path, PathBuf},
    sync::{
      Arc,
      atomic::{AtomicBool, Ordering},
    },
    time::Duration,
  },
  tokio::sync::{Mutex, RwLock, RwLockReadGuard},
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
  fn validate_epoch(&self, handle: &Session) -> Result<()> {
    if let Some(epoch) = &self.runtime_epoch {
      ensure!(
        epoch == handle.state.runtime_epoch(),
        "command belongs to a previous host lifetime"
      );
    }
    Ok(())
  }
}

/// Session registered by initialization, with the event position read before
/// its snapshot.
struct StartedSession {
  handle: Arc<Session>,
  event_cursor: crate::protocol::input::EventCursor<uuid::Uuid>,
  reply: Value,
}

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

mod active_request;
mod request_queue;
mod session;
pub(crate) use session::Session;
mod open_sessions;
use open_sessions::SessionEntries;
mod fork;
use fork::start_session_fork;
mod delete_session;
use delete_session::delete_session;
mod cancellation;
mod command;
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
pub struct HarnessService {
  check_commands: Arc<dyn crate::session::checks::CheckCommandExecutor>,
  /// Adapter declarations supplied by the executable.
  providers: forge_provider_api::registry::ProviderCatalog,
  default_log_level: Option<forge_trace::LogLevel>,
  provider_instances: forge_provider_api::registry::ProviderInstanceRegistry,
  repositories: Arc<RepositoryStore>,
  diff: Arc<DiffEngine>,
  syntax: Arc<SourceAnalysis>,
  markdown_math: Option<Arc<forge_markdown::math::MarkdownMath>>,
  workspace: Mutex<Option<Arc<InitializedWorkspace>>>,
  sessions: RwLock<SessionEntries>,
  openings: request_queue::SessionLocks,
  /// Serialize lookup and creation of discussion reservations.
  thread_open: Mutex<()>,
  /// Editor sender for calls without a request, such as an origin message.
  client_sink: std::sync::Mutex<Option<outbound::Sender>>,
  /// First full initialization, which may follow services-only startup.
  initial_session_id: std::sync::OnceLock<String>,
  requests: request_queue::RequestQueue,
  utility_providers: utility_provider::UtilityProviders,
  utility: commit_message::UtilityAdmission,
  history_data_root: Option<PathBuf>,
  stop_pruning: Arc<AtomicBool>,
  accepting: AtomicBool,
  activity: RwLock<()>,
}

struct InitializedWorkspace {
  runtime: Arc<WorkspaceRuntime>,
  initialize: InitializeRequest,
}

struct SettingsCommands(forge_provider_api::registry::ProviderCatalog);

#[commands]
impl SettingsCommands {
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
    crate::settings::utility::apply_async(self.0, params).await
  }
}

impl<E> Commands<E> for HarnessService
where
  E: From<HarnessError> + From<DecodeError> + From<DeliveryError>,
{
  fn register(self: Arc<Self>, mut add: impl FnMut(&'static str, Handler<E>)) {
    Arc::new(SettingsCommands(self.providers)).register(&mut add);
    let host = self.clone();
    add("session.active.document", Box::new(move |context, mut request| {
      let view = request.take_params()?;
      let host = host.clone();
      Ok(Box::pin(async move {
        let result = host.view(context.session_id().map(str::to_owned), view).await?;
        context.reply(result).await?;
        Ok(())
      }))
    }));
    let host = self.clone();
    add("session.initialize", Box::new(move |context, mut request| {
      let params = request.take_params()?;
      let host = host.clone();
      Ok(Box::pin(async move {
        host.initialize_session(context.id(), params, context.sender()).await?;
        Ok(())
      }))
    }));
    let host = self.clone();
    add("repository.generation", Box::new(move |context, mut request| {
      let work = host.utility.admit(request.id, request.take_params()?)?;
      let host = host.clone();
      Ok(Box::pin(async move {
        let result = work.run(&host).await?;
        context.reply(result).await?;
        Ok(())
      }))
    }));
    let host = self.clone();
    add(PruneHistory::METHOD, Box::new(move |context, mut request| {
      let PruneHistory {} = request.take_params()?;
      let host = host.clone();
      Ok(Box::pin(async move {
        let report = host.prune_history().await?;
        context.reply(report).await?;
        Ok(())
      }))
    }));
    for &(name, ref policy) in forge_protocol::contract::METHODS {
      let Ok(method) = RuntimeMethod::decode(name) else { continue };
      let host = self.clone();
      add(name, Box::new(move |context, request| {
        let turn = host.requests.enqueue(context.session_id(), policy.ordered);
        let host = host.clone();
        Ok(Box::pin(async move {
          let turn = match turn {
            Some(wait) => Some(wait.await),
            None => None,
          };
          host.run_request(context, method, policy.session_access, request, turn).await?;
          Ok(())
        }))
      }));
    }
  }
}

impl HarnessService {
  /// Validate the provider before updating preferences with or without an
  /// initialized workspace.
  fn provider_preference(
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

  /// Generate isolated text using provider settings without opening an
  /// interactive session.
  async fn generate_text(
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
    let initialized = self.workspace.lock().await.clone();
    if let Some(initialized) = initialized.filter(|initialized| {
      let root = Path::new(&initialized.initialize.data_root);
      root == config.data_root
        || dunce::canonicalize(root)
          .ok()
          .zip(dunce::canonicalize(&config.data_root).ok())
          .is_some_and(|(left, right)| left == right)
    }) {
      config.provider = initialized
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
    handle: &Arc<Session>,
    timeline: &mut crate::session::timeline::SessionTimeline,
  ) {
    use crate::session::timeline::syntax::{self, SyntaxSource};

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
      let workspace = PathBuf::from(&handle.state.provider.catalog.read().await.workspace);
      let session = handle.state.session_id().to_owned();
      let output = handle.state.output.clone();
      let timeline = handle.state.timeline.clone();
      let data_root = handle.state.data_root.clone();
      drop(handle);
      let mut token = Some(token);
      let result: Result<()> = async {
        loop {
          let source = timeline.update(|state| {
            let Some(queue) = token.as_ref() else { return Ok(None) };
            if !syntax::owns_queue(state, queue) || weak_handle.strong_count() == 0 {
              return Ok(None);
            }
            let source = SyntaxSource::next(state, &document)?;
            if source.is_none() {
              // Release the queue before a concurrent sync can claim new work.
              drop(token.take());
            }
            Ok(source)
          })?;
          let Some(source) = source else { return Ok(()) };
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
          let installed = timeline.update(|state| {
            let Some(queue) = token.as_ref() else { return Ok(false) };
            if !syntax::owns_queue(state, queue) || weak_handle.strong_count() == 0 {
              return Ok(false);
            }
            source.install(state, analysis)?;
            output.send(crate::session::timeline::TimelineChange::status_changed(
              session.clone(),
              state.revision(),
            ))?;
            Ok(true)
          })?;
          if !installed {
            return Ok(());
          }
          tokio::task::yield_now().await;
        }
      }
      .await;
      if let Err(error) = result {
        output.refresh(provider_error(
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
    markdown_math: Option<Arc<forge_markdown::math::MarkdownMath>>,
    default_log_level: Option<forge_trace::LogLevel>,
  ) -> Self {
    let source = source.into();
    let provider_instances = forge_provider_api::registry::ProviderInstanceRegistry::new(source);
    Self {
      providers: provider_instances.catalog(),
      default_log_level,
      provider_instances: provider_instances.clone(),
      check_commands: Arc::new(crate::session::checks::LocalCheckCommands),
      repositories,
      diff,
      syntax,
      markdown_math,
      workspace: Mutex::new(None),
      sessions: RwLock::default(),
      openings: Default::default(),
      thread_open: Mutex::new(()),
      client_sink: std::sync::Mutex::new(None),
      initial_session_id: std::sync::OnceLock::new(),
      requests: Default::default(),
      utility_providers: utility_provider::UtilityProviders::new(provider_instances),
      utility: Default::default(),
      history_data_root: None,
      stop_pruning: Arc::default(),
      accepting: AtomicBool::new(true),
      activity: RwLock::new(()),
    }
  }

  /// Configure the history root that explicit pruning can use before session
  /// initialization.
  pub fn with_history_root(mut self, root: Option<PathBuf>) -> Self {
    self.history_data_root = root;
    self
  }

  async fn prune_history(&self) -> Result<PruneReport> {
    let root = self.history_data_root.clone().context("Missing history data root")?;
    let stop = Arc::clone(&self.stop_pruning);
    tokio::task::spawn_blocking(move || prune_history_until(&root, &stop))
      .await
      .context("Join history maintenance")?
  }

  /// Start shared services or a session, attach the requested view, and reply.
  /// Admission is held until the reply is sent.
  async fn initialize_session(
    self: &Arc<Self>,
    request_id: u64,
    request: InitializeSession,
    sink: &outbound::Sender,
  ) -> Result<()> {
    let _activity = self.admit().await?;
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
        CommandOutput::encode(attachment::InitializedServices { initialized: true })?
          .send(request_id, sink).await?;
        return Ok(());
      },
      Err(error) => {
        eprintln!("Forge initialization failed: {error:#}");
        let failure = Response::failure(request_id, error.protocol_error("initialize_failed"));
        sink.send(failure).await.map_err(forge_protocol::DeliveryError::from)?;
        return Ok(());
      },
    };
    let attached = attachment.is_some();
    let StartedSession {
      handle,
      event_cursor,
      reply,
    } = *started;
    attachment::send_attached(&handle, request_id, sink, event_cursor, reply, attachment).await?;
    if !attached {
      handle.start_provider(sink).await;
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
  fn ensure_open(&self) -> Result<()> {
    ensure!(self.accepting.load(Ordering::Acquire), "Harness service is closed");
    Ok(())
  }

  async fn run_request(
    &self,
    context: RequestContext,
    method: RuntimeMethod,
    access: SessionAccess,
    mut request: Request,
    turn: crate::session::RequestTurn,
  ) -> Result<()> {
    let (id, session_id, sender) = context.into_parts();
    // Explicit null still requires command validation.
    let saved = request.params.get("_command").is_none();
    let output = match method {
      RuntimeMethod::SessionPreview if saved => {
        let (_activity, workspace) = self.admit_initialized(&sender).await?;
        let root = PathBuf::from(&workspace.initialize.data_root);
        Some(saved_transcript::preview(&self.repositories.reads, root, request.take_params()?).await?)
      },
      RuntimeMethod::SessionTranscriptGet if saved => {
        let (_activity, workspace) = self.admit_initialized(&sender).await?;
        let session = session_id.context("an explicit session_id is required")?;
        let opened =
          saved_transcript::transcript(self, workspace, session, request.take_params()?).await?;
        Some(CommandOutput::encode(opened)?)
      },
      _ if method != RuntimeMethod::SessionStop && access == SessionAccess::Required => {
        self.handle_active_request(session_id, method, request, &sender, turn).await?
      },
      _ => Box::pin(host_requests::handle_host_request(
        self, session_id, request, &sender, method, turn,
      )).await?,
    };
    if let Some(output) = output {
      output.send(id, &sender).await?;
    }
    Ok(())
  }

  async fn handle_active_request(
    &self,
    session_id: Option<String>,
    method: RuntimeMethod,
    mut request: Request,
    sink: &outbound::Sender,
    turn: crate::session::RequestTurn,
  ) -> Result<Option<CommandOutput>> {
    let question = QuestionPayload::decode(method, &mut request)?;
    let (_activity, workspace) = self.admit_initialized(sink).await?;
    let session_id = session_id.context("an explicit session_id is required")?;
    let handle = self.open_session(&session_id).await?;
    ensure!(!handle.input_stopping.load(Ordering::Acquire), SessionUnavailableError::Closing);
    if let Some(identity) = request.take_command::<CommandIdentity>()? {
      identity.validate_epoch(&handle)?;
      if question.is_none() {
        request.supply_operation_id(&identity.id)?;
      }
    }
    active_request::respond(self, &workspace.runtime.lsp, &handle, method, request, question, sink, turn)
      .await
  }

  async fn admit_initialized(
    &self,
    sink: &outbound::Sender,
  ) -> Result<(RwLockReadGuard<'_, ()>, Arc<InitializedWorkspace>)> {
    let activity = self.admit().await?;
    let workspace = self.workspace().await?;
    workspace.runtime.lsp.attach(sink.clone());
    Ok((activity, workspace))
  }

  /// Close sessions, generation jobs and providers under one deadline. If shutdown
  /// times out, keep the sessions and unfinished joins for another shutdown
  /// attempt.
  pub async fn shutdown(&self, timeout: Duration) -> Result<()> {
    self.accepting.store(false, Ordering::Release);
    self.stop_pruning.store(true, Ordering::Release);
    self.utility.close();
    let deadline = tokio::time::Instant::now() + timeout;
    let (sessions, utilities) = tokio::join!(self.shutdown_sessions(deadline), async {
      tokio::time::timeout_at(deadline, self.utility_providers.shutdown())
        .await
        .context("Utility provider shutdown timed out")?
    });
    let (instances, generation) = tokio::join!(self.shutdown_instances(deadline), self.utility.drain(deadline));
    [sessions, utilities, instances, generation]
      .into_iter()
      .filter_map(Result::err)
      .reduce(|primary, error| primary.with_secondary(error))
      .map_or(Ok(()), Err)
  }

  async fn shutdown_instances(&self, deadline: tokio::time::Instant) -> Result<()> {
    let context = crate::session::provider::operation::OperationControl::fresh(
      forge_provider_api::ProviderOperation::Shutdown,
    )?
    .context()
    .bounded_by(deadline);
    tokio::time::timeout_at(deadline, self.provider_instances.shutdown(context))
      .await
      .context("Provider instance shutdown timed out")??;
    Ok(())
  }

  /// Stop session work before releasing provider runtimes, timelines and
  /// leases.
  async fn shutdown_sessions(&self, deadline: tokio::time::Instant) -> Result<()> {
    tokio::time::timeout_at(deadline, async {
      let workspace = self.workspace.lock().await.clone();
      if let Some(workspace) = workspace {
        workspace.runtime.lsp.close();
        self.stop_open_sessions().await?;
      }
      let _quiescence = self.activity.write().await;
      let mut workspace_slot = self.workspace.lock().await;
      if let Some(workspace) = workspace_slot.as_ref() {
        // A request admitted before shutdown could attach a writer after the
        // first close.
        workspace.runtime.lsp.close();
        self.release_client_sink();
        let sessions = self.stop_open_sessions().await?;
        workspace
          .runtime
          .shutdown()
          .await
          .context("collect Harness provider runtime")?;
        for handle in sessions {
          handle.release_session()?;
        }
        let trace = workspace.runtime.trace();
        tokio::task::spawn_blocking(move || trace.close())
          .await
          .context("collect Harness trace writer")??;
      }
      *self.sessions.write().await = SessionEntries::default();
      workspace_slot.take();
      Ok(())
    })
    .await
    .context("Harness shutdown deadline expired before all sessions stopped")?
  }

  async fn stop_open_sessions(&self) -> Result<Vec<Arc<Session>>> {
    let sessions: Vec<_> = self.sessions.read().await.handles.values().cloned().collect();
    // Close admission for every session before waiting on any session's work.
    for handle in &sessions {
      handle.begin_shutdown();
    }
    for handle in &sessions {
      handle.close_for_shutdown().await?;
    }
    for handle in &sessions {
      handle.finish_shutdown().await?;
    }
    Ok(sessions)
  }

  async fn admit(&self) -> Result<RwLockReadGuard<'_, ()>> {
    self.ensure_open()?;
    let activity = self.activity.read().await;
    self.ensure_open()?;
    Ok(activity)
  }

  async fn workspace(&self) -> Result<Arc<InitializedWorkspace>> {
    self
      .workspace
      .lock()
      .await
      .clone()
      .context("Harness is not initialized")
  }

  async fn initialize(
    self: &Arc<Self>,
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
    let mut workspace = self.workspace.lock().await;
    if let Some(current) = workspace.as_ref() {
      ensure!(
        current.initialize.data_root == initialize.data_root
          && current.initialize.workspace == initialize.workspace,
        "runtime is already initialized for a different workspace or data root"
      );
      if mode == InitializationMode::Services {
        return Ok(Initialized::Services);
      }
      ensure!(self.initial_session_id.get().is_none(), "Harness is already initialized");
    }
    let runtime = if let Some(current) = workspace.as_ref() {
      current.runtime.clone()
    }
    else {
      self.initialize_workspace(&initialize).await?
    };
    if workspace.is_none()
      && let Some(level) = self.default_log_level
    {
      runtime.trace().configure_default(level)?;
    }
    configure_catalog(&runtime, &initialize)?;
    if mode == InitializationMode::Services {
      self.ensure_open()?;
      self.install_workspace(&mut workspace, runtime, initialize);
      return Ok(Initialized::Services);
    }
    let started = self.open_initial_session(&initialize, &runtime, mode).await?;
    self.install_workspace(&mut workspace, runtime, initialize);
    Ok(Initialized::Session(Box::new(started)))
  }

  async fn initialize_workspace(&self, initialize: &InitializeRequest) -> Result<Arc<WorkspaceRuntime>> {
    let workspace_path = PathBuf::from(&initialize.workspace);
    let repository = self.repositories.open(workspace_path.clone()).await?;
    let workspace_kind = repository
      .as_ref()
      .and_then(|repository| repository.identity.worktree_root.clone())
      .map(crate::workspace::WorkspaceKind::Git)
      .unwrap_or(crate::workspace::WorkspaceKind::Untracked(workspace_path));
    let request = initialize.clone();
    let providers = self.provider_instances.clone();
    let repositories = Arc::clone(&self.repositories);
    let diff = Arc::clone(&self.diff);
    let syntax = Arc::clone(&self.syntax);
    let check_commands = self.check_commands.clone();
    tokio::task::spawn_blocking(move || {
      WorkspaceRuntime::initialize(providers, &request, workspace_kind, repositories, diff, syntax, check_commands)
    })
    .await
    .context("Harness runtime initialization worker failed")?
  }

  async fn open_initial_session(
    &self,
    initialize: &InitializeRequest,
    runtime: &Arc<WorkspaceRuntime>,
    mode: InitializationMode,
  ) -> Result<StartedSession> {
    let addressed = initialize.session_id.as_deref().filter(|_| initialize.new_session_name.is_none());
    let mut opening = match addressed {
      Some(id) => Some(self.openings.for_session(id).lock_owned().await),
      None => None,
    };
    // Reuse any session opened after services-only initialization.
    let mut adopted = match addressed {
      Some(id) => self.find_session(id).await,
      None => None,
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
        Execution::open(startup_request, startup_runtime, opening)
      })
      .await
      .context("Harness session startup worker failed")?;
      match live {
        Ok(live) => {
          self.ensure_open()?;
          adopted = Some(Session::start(live)?);
        },
        Err(error) => {
          // Default selection can pick an opening already owned by Harness.
          let owned = match error.kind() {
            crate::error::HarnessError::SessionLeaseConflictError(conflict) => {
              if addressed != Some(conflict.session_id.as_str()) {
                drop(opening.take());
                opening = Some(self.openings.for_session(&conflict.session_id).lock_owned().await);
              }
              self.find_session(&conflict.session_id).await
            },
            _ => None,
          };
          adopted = Some(owned.ok_or(error)?);
        },
      }
    }
    let handle = adopted.expect("session selection produced a handle");
    ensure!(!handle.input_stopping.load(Ordering::Acquire), SessionUnavailableError::Closing);
    // Events after this position reach the view, so none can fall between it
    // and the snapshot.
    let event_cursor = handle.state.output.event_cursor();
    let snapshot = handle.attachment_snapshot()?;
    // Detect serialization failures before registering the session.
    let reply = serde_json::to_value(&snapshot)?;
    {
      let mut sessions = self.sessions.write().await;
      self.ensure_open()?;
      let id = snapshot.session.details.id.clone();
      ensure!(!sessions.stopped_epochs.contains_key(&id), "Harness session is stopped. Resume it before using it.");
      sessions.handles.entry(id.clone()).or_insert_with(|| handle.clone());
      self.initial_session_id.get_or_init(|| id);
    }
    drop(opening);
    Ok(StartedSession {
      handle,
      event_cursor,
      reply,
    })
  }

  fn install_workspace(
    self: &Arc<Self>,
    workspace: &mut Option<Arc<InitializedWorkspace>>,
    runtime: Arc<WorkspaceRuntime>,
    initialize: InitializeRequest,
  ) {
    if workspace.is_none() {
      let origin = Arc::downgrade(self);
      runtime.origin_sessions.get_or_init(|| origin);
      *workspace = Some(Arc::new(InitializedWorkspace { runtime, initialize }));
    }
  }

  /// Use the addressed session until its reply has left the timeline lock.
  pub async fn view(
    &self,
    session_id: Option<String>,
    request: ViewRequest,
  ) -> Result<SessionViewReply> {
    let _activity = self.admit().await?;
    let workspace = self.workspace().await?;
    let session_id = session_id.context("an explicit session_id is required")?;
    let (session, timeline) = self.transcript(&session_id, request.document()).await?;
    if let Some(result) = crate::session::timeline::diff_view::update(
      timeline.clone(),
      &request,
      PathBuf::from(&workspace.initialize.data_root),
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
      let reply = view::render_transcript(self, &workspace, None, &timeline, request).await?;
      if closing {
        self.release_closed_timelines().await;
      }
      return Ok(reply);
    };
    Ok(match request {
      ViewRequest::Recap { model } => SessionViewReply::Generated {
        text: view::generate_recap(self, &workspace.runtime, &session, model).await?,
      },
      ViewRequest::SessionName {
        generation,
        opening_exchange_id,
      } => SessionViewReply::Generated {
        text: view::generate_session_name(
          self,
          &workspace.runtime,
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
      request => view::render_view(self, &workspace, &session, request).await?,
    })
  }

  /// Read the saved source selected by the transcript.
  pub async fn saved_diff(
    &self,
    session_id: Option<String>,
    input: forge_buffer::input::DocumentInput,
  ) -> Result<forge_diff::saved_source::SavedDiffSource> {
    let _activity = self.admit().await?;
    let workspace = self.workspace().await?;
    let session_id = session_id.context("an explicit session_id is required")?;
    let (_session, timeline) = self
      .transcript(&session_id, Some(&input.document))
      .await?;
    let action = timeline.update(|timeline| timeline.action(input))?;
    let forge_transcript::action::TranscriptAction::Diff { source, .. } = action
    else {
      crate::error::bail!("transcript target is not a saved diff")
    };
    crate::session::timeline::saved_diff::load(
      source,
      Path::new(&workspace.initialize.data_root),
      &self.repositories.reads,
      &self.diff,
    )
    .await
  }

}

fn configure_catalog(runtime: &WorkspaceRuntime, initialize: &InitializeRequest) -> Result<()> {
  let Some(root) = &initialize.config_dir
  else {
    return Ok(());
  };
  let root = dunce::canonicalize(root).context("config_dir does not exist")?;
  let workspace = runtime.workspace_kind().path().to_string_lossy();
  let settings = runtime.settings_cache.workspace(&workspace, initialize.provider.kind.as_str())?;
  if settings.config_root.as_ref() != Some(&root) {
    crate::settings::SettingsStore::open(Path::new(&initialize.data_root))?
      .configure_catalog(&root)?;
  }
  Ok(())
}

/// Decode user answers at the protocol boundary. Batch receipts belong to the
/// whole answer set.
enum QuestionPayload {
  Command(crate::session::questions::QuestionCommand),
  Batch(crate::session::questions::QuestionBatch),
}

impl QuestionPayload {
  fn decode(method: RuntimeMethod, request: &mut Request) -> Result<Option<Self>> {
    match method {
      RuntimeMethod::SessionQuestionAnswerBatch => Ok(Some(Self::Batch(request.take_params()?))),
      RuntimeMethod::SessionQuestionAnswer if request.params.get("command").is_some() => {
        let answer: crate::protocol::question::Answer = request.decode_params()?;
        if let Some(fields) = request.params.as_object_mut() {
          fields.retain(|key, _| key == "_command");
        }
        Ok(Some(Self::Command(answer.command)))
      },
      _ => Ok(None),
    }
  }
}

async fn respond_question(
  handle: &Session,
  question: QuestionPayload,
  turn: crate::session::RequestTurn,
) -> Result<CommandOutput> {
  let events = handle.question_events();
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
    Ok(snapshot) => Ok(CommandOutput::encode(snapshot)?),
    Err((code, message)) => Ok(CommandOutput::failure(code, message)),
  }
}

async fn respond_plan_answer(
  handle: &Session,
  request: Request,
  turn: crate::session::RequestTurn,
) -> Result<CommandOutput> {
  let answer = crate::plan_answer::PlanQuestionAnswerRequest::parse(&request);
  let result = match answer {
    Ok(answer) => handle.question_events().answer_plan_ordered(answer, turn).await,
    Err(error) => Err(crate::session::QuestionEventError::PlanAnswer(error)),
  };
  match result {
    Ok(receipt) => Ok(CommandOutput::encode(receipt)?),
    Err(error) => Ok(CommandOutput::failure(error.code(), error.to_string())),
  }
}

async fn resume_session(
  host: &HarnessService,
  request: Request,
  message_sink: &outbound::Sender,
) -> Result<()> {
  let params: crate::protocol::session::ResumeSession = request
    .decode_params()
    .context("session.resume requires session_id")?;
  let attachment = attachment::requested(&request)?;
  let handle = host
    .resolve_reopening(&params.session_id, attachment.is_some())
    .await?;
  let event_cursor = handle.state.output.event_cursor();
  let snapshot = handle.attachment_snapshot()?;
  attachment::send_attached(&handle, request.id, message_sink, event_cursor, snapshot, attachment).await
}

#[cfg(test)]
pub(crate) mod tests;
#[cfg(test)]
use tests::bootstrap::SessionFixture;

/// Exercise isolated generation without preparing repository changes.
#[cfg(feature = "test-fixtures")]
pub mod fixtures {
  use super::*;

  /// Install a fixture check executor before opening interactive sessions.
  pub fn with_check_commands(
    mut host: HarnessService,
    executor: Arc<dyn crate::session::checks::CheckCommandExecutor>,
  ) -> HarnessService {
    host.check_commands = executor;
    host
  }

  /// Generate isolated text with the production settings and cancellation path.
  pub async fn generate_text(
    host: &HarnessService,
    config: TextGenerationConfig,
    workspace: &str,
    purpose: crate::session::provider::TextGeneration,
    input: &str,
    cancellation: CancellationToken,
  ) -> Result<String> {
    host.generate_text(config, workspace, purpose, input, cancellation).await
  }
}
