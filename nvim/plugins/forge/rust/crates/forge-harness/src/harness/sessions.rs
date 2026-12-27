use std::collections::HashMap;
use std::path::{Path, PathBuf};
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, AtomicU64, Ordering};
use std::time::Duration;

use crate::error::{Context, Result, ensure};
use forge_diff::engine::DiffEngine;
use forge_git::store::RepositoryStore;
use forge_protocol::message::{Request, Response, SessionEvent};
use forge_protocol::outbound::MessageSender;
use forge_syntax::syntax::SourceAnalysis;
use serde::Deserialize;
use serde_json::Value;

use tokio::sync::{Mutex, MutexGuard, RwLock, RwLockReadGuard};

#[cfg(test)]
use crate::history::HistoryStore;
use crate::plan::analysis::PlanCacheCounts;
use crate::protocol::RuntimeMethod;
use crate::protocol::configuration::ConfigurationAction;
use crate::protocol::session::InitializeSession;
use crate::session::SessionUnavailableError;
use crate::session::event::provider_error;
use crate::session::ordering;
use crate::session::provider::SessionProvider;
use crate::session::{InitializeRequest, WorkspaceRuntime};
use crate::session::{Session, SessionQueue};
use crate::session::timeline::{SessionTimeline, ViewRequest};
use crate::settings::TextGenerationConfig;
use commit_message::{AdmittedGeneration, GenerationRequest, GenerationResponse};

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

/// Answer session requests that run outside the session's update loop.
fn session_read_response(
    handle: &SessionHandle,
    method: RuntimeMethod,
    request: &Request,
) -> Result<Option<Response>> {
    let view = &handle.services.view;
    let id = request.id;
    let session = view.session_id();
    let response = match method {
        RuntimeMethod::SessionInputGet => Response::success(id, view.input.snapshot()?)?,
        RuntimeMethod::SessionRename => Response::success(
            id,
            handle
                .services
                .name
                .rename(session, request.decode_params()?)?,
        )?,
        RuntimeMethod::SessionExchangeRollbackPreview => {
            #[derive(Deserialize)]
            struct PreviewPage {
                preview_id: String,
                #[serde(default, deserialize_with = "advisory")]
                offset: u64,
            }
            let page: PreviewPage = request.decode_params()?;
            let store = crate::history::ReadStore::current(&view.data_root)?;
            let preview = crate::session::checkpoints::RestorePreview::load(
                &store.objects,
                session,
                &page.preview_id,
            )?;
            Response::success(
                id,
                crate::protocol::rollback::RestorePreview::page(
                    &preview.id,
                    preview.path.len(),
                    &preview.warning,
                    page.offset as usize,
                ),
            )?
        }
        RuntimeMethod::SessionExchangeRecovery => {
            #[derive(Default, Deserialize)]
            struct Recovery {
                action: Option<String>,
            }
            // Continue and undo go through the session command queue.
            match request
                .decode_params::<Recovery>()
                .unwrap_or_default()
                .action
                .as_deref()
            {
                None | Some("status") => {
                    let store = crate::history::ReadStore::current(&view.data_root)?;
                    Response::success(
                        id,
                        crate::session::checkpoints::RestoreJournal::status(
                            &store.objects,
                            session,
                        )?,
                    )?
                }
                Some("continue" | "undo") => return Ok(None),
                Some(_) => crate::error::bail!("unknown restore recovery action"),
            }
        }
        RuntimeMethod::SessionPromptHistoryRecord => {
            let crate::protocol::session::RecordPrompt(draft) = request.decode_params()?;
            let mut store = crate::history::writer::HistoryWriter::lease_for(&view.data_root)?;
            store.record_prompt_history(session, view.input.workspace(), &draft)?;
            Response::success(
                id,
                crate::protocol::session::RecordedPrompt { recorded: true },
            )?
        }
        _ => return Ok(None),
    };
    Ok(Some(response))
}

/// Session registered by initialization, with the event position read before its snapshot.
struct StartedSession {
    handle: Arc<SessionHandle>,
    event_cursor: crate::protocol::input::EventCursor<uuid::Uuid>,
    reply: Value,
}

/// Reply for shared services started without a session.
#[derive(serde::Serialize)]
struct ServicesReply {
    initialized: bool,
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
pub use forge_plan_review::review_document::OpenedReview;
pub use forge_plan_review::review_document::ReviewResponse;
pub use tokio_util::sync::CancellationToken;
pub use view::SessionViewReply;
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

/// Decode user answers at the protocol boundary. Batch receipts belong to the whole answer set.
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
                Ok(Some(Self::Command(answer.command)))
            }
            _ => Ok(None),
        }
    }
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
    utility_providers: utility_provider::UtilityProviders,
    utility: commit_message::UtilityAdmission,
    accepting: AtomicBool,
    activity: RwLock<()>,
}

impl HarnessHost {
    /// Validate the provider before updating preferences with or without an initialized workspace.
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

    /// Snapshot live plan caches without opening sessions or acquiring session state locks.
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

    /// Generate isolated text using provider settings without opening an interactive session.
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
        } else {
            let (_, features) =
                crate::settings::ProviderFeatures::read_workspace(&config.data_root, &workspace)?;
            features.apply(self.providers, &mut config.provider);
        }
        self.utility_providers
            .generate(&config, &workspace, purpose, input, Some(cancellation))
            .await
    }

    /// Analyze outside the timeline lock and publish through the normal visual batch.
    fn schedule_syntax(
        &self,
        handle: &Arc<SessionHandle>,
        timeline: &mut crate::session::timeline::SessionTimeline,
    ) {
        use crate::session::timeline::{
            SessionTimeline,
            syntax::{self, SyntaxSource},
        };

        let Some((document, token)) = syntax::reserve_queue(timeline) else {
            return;
        };
        let engine = self.syntax.clone();
        let math = self.markdown_math.clone();
        let repositories = self.repositories.clone();
        let diff = self.diff.clone();
        let weak_handle = Arc::downgrade(handle);
        tokio::spawn(async move {
            let Some(handle) = weak_handle.upgrade() else {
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
                        let Some(source) = SyntaxSource::next(&mut state, &document)? else {
                            // Release before unlocking so a concurrent sync can claim new work.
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

    /// Construct the host without opening stores, discovering repositories or launching providers.
    pub fn new(
        source: impl Into<forge_provider_api::registry::ProviderSource>,
        repositories: Arc<RepositoryStore>,
        diff: Arc<DiffEngine>,
        syntax: Arc<SourceAnalysis>,
    ) -> Self {
        let source = source.into();
        let provider_instances =
            forge_provider_api::registry::ProviderInstanceRegistry::new(source);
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
            utility_providers: utility_provider::UtilityProviders::new(provider_instances),
            utility: Default::default(),
            accepting: AtomicBool::new(true),
            activity: RwLock::new(()),
        }
    }

    /// Select the executor for configured check commands before opening interactive sessions.
    #[cfg(any(test, feature = "test-fixtures"))]
    pub fn with_check_commands(
        mut self,
        executor: Arc<dyn crate::session::checks::CheckCommandExecutor>,
    ) -> Self {
        self.check_commands = executor;
        self
    }

    /// Share the host's asynchronous formula converter with generated session documents.
    pub fn with_markdown_math(mut self, convert: Arc<crate::markdown_math::MarkdownMath>) -> Self {
        self.markdown_math = Some(convert);
        self
    }

    /// Start shared services or a session, attach the requested view, and reply.
    /// Admission is held until the reply is sent.
    pub async fn initialize_session(
        &self,
        request_id: u64,
        request: InitializeSession,
        sink: &MessageSender,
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
                let reply = ServicesReply { initialized: true };
                sink.send_response(Response::success(request_id, reply)?)
                    .await?;
                return Ok(());
            }
            Err(error) => {
                eprintln!("Forge initialization failed: {error:#}");
                let failure = lease_conflict_response(request_id, &error).unwrap_or_else(|| {
                    Response::failure(request_id, "initialize_failed", error.display_message())
                });
                sink.send_response(failure).await?;
                return Ok(());
            }
        };
        let attached = attachment.is_some();
        let StartedSession {
            handle,
            event_cursor,
            reply,
        } = *started;
        attachment::send_attached(&handle, request_id, event_cursor, reply, attachment, sink)
            .await?;
        if !attached {
            handle.start_provider(sink).await;
        }
        Ok(())
    }

    /// Use the provider saved for new conversations when the editor can launch it.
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
        ensure!(
            self.accepting.load(Ordering::Acquire),
            "Harness service is closed"
        );
        Ok(())
    }

    /// Hold admission until the operation has sent its response.
    pub async fn handle_request(
        &self,
        session_id: Option<String>,
        method: RuntimeMethod,
        mut request: Request,
        sink: &MessageSender,
    ) -> Result<()> {
        use forge_protocol::method_policy::SessionAccess;
        // The session must validate a supplied command, including null.
        if request.params.get("_command").is_none() {
            if method == RuntimeMethod::SessionPreview {
                let history = self.history(sink).await?;
                let preview = history
                    .preview(request.id, request.decode_params()?)
                    .await?;
                sink.send_response(preview).await?;
                return Ok(());
            }
            if method == RuntimeMethod::SessionTranscriptGet {
                let history = self.history(sink).await?;
                let id = session_id.context("an explicit session_id is required")?;
                let transcript = history.transcript(id, request.decode_params()?).await?;
                sink.send_response(Response::success(request.id, transcript)?)
                    .await?;
                return Ok(());
            }
        }
        let question = QuestionPayload::decode(method, &mut request)?;
        let (_activity, registry) = self.admit_initialized(sink).await?;
        let policy = forge_protocol::contract::method_policy(&request.method)
            .context("unknown Forge method")?;
        if policy.session_access != SessionAccess::Required || method == RuntimeMethod::SessionStop
        {
            ensure!(
                request.take_command::<CommandIdentity>()?.is_none(),
                "command requires a local session"
            );
            return Box::pin(host_requests::handle_host_request(
                self, registry, session_id, request, sink, method,
            ))
            .await;
        }
        let session_id = session_id.context("an explicit session_id is required")?;
        let handle = registry.open_session(&session_id).await?;
        ensure!(
            !handle.input_stopping.load(Ordering::Acquire),
            SessionUnavailableError::Closing
        );
        if let Some(identity) = request.take_command::<CommandIdentity>()? {
            if let Some(epoch) = &identity.runtime_epoch {
                ensure!(
                    epoch == handle.services.view.runtime_epoch(),
                    "command belongs to a previous host lifetime"
                );
            }
            if question.is_none() {
                request.supply_operation_id(&identity.id)?;
            }
        }
        Box::pin(self.handle_session(registry, handle, method, request, question, sink))
            .await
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

    /// Close all sessions and utility providers under one deadline. If shutdown times out,
    /// keep the registry and unfinished joins for another shutdown attempt.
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
            (Err(error), Err(utilities)) => Err(error.context(format!(
                "Utility provider shutdown also failed: {utilities:#}"
            ))),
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

    /// Stop session work before releasing provider runtimes, timelines and leases.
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
                // A request admitted before shutdown could attach a writer after the first close.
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
                        .map_err(|_| {
                            crate::error::HarnessError::Poisoned("session timeline lock poisoned")
                        })?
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
        self.registry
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
            ensure!(
                registry.initial_session_id.get().is_none(),
                "Harness is already initialized"
            );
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
        } else {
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
            let settings = runtime.settings_cache.workspace(
                &workspace.to_string_lossy(),
                initialize.provider.kind.as_str(),
            )?;
            if settings.config_root.as_ref() != Some(&root) {
                crate::settings::SettingsStore::open(Path::new(&initialize.data_root))?
                    .configure_catalog(&root)?;
            }
        }
        if mode == InitializationMode::Services {
            *harness = Some(SessionRegistry::new(None, runtime, initialize));
            return Ok(Initialized::Services);
        }
        // Services-only initialization may already have resolved sessions in this registry, each
        // holding its session lock. Selecting one of them adopts its live handle, because a
        // second session state would collide with this process's own lock.
        let existing = harness.clone();
        let force_new_session = initialize.new_session_name.is_some();
        let mut adopted = match (&existing, &initialize.session_id) {
            (Some(registry), Some(session_id)) if !force_new_session => {
                registry.get(session_id).await
            }
            _ => None,
        };
        if adopted.is_none() {
            let startup_request = initialize.clone();
            let startup_runtime = runtime.clone();
            let live = tokio::task::spawn_blocking(move || {
                let opening = if mode == InitializationMode::Interactive {
                    crate::session::SessionOpening::Interactive
                } else {
                    crate::session::SessionOpening::Resume
                };
                Session::open(startup_request, startup_runtime, opening)
            })
            .await
            .context("Harness session startup worker failed")?;
            match live {
                Ok(live) => adopted = Some(SessionHandle::start(live)?),
                Err(error) => {
                    // The default selection can pick a session this registry already owns.
                    let owned = match (&existing, error.kind()) {
                        (
                            Some(registry),
                            crate::error::HarnessError::SessionLeaseConflictError(conflict),
                        ) => registry.get(&conflict.session_id).await,
                        _ => None,
                    };
                    adopted = Some(owned.ok_or(error)?);
                }
            }
        }
        let handle = adopted.expect("session selection produced a handle");
        // Events after this position reach the view, so none can fall between it and the snapshot.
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
                        crate::error::HarnessError::Rejected(
                            "Harness is already initialized".to_owned(),
                        )
                    })?;
            }
            None => {
                *harness = Some(SessionRegistry::new(
                    Some((snapshot.session.id.clone(), handle.clone())),
                    runtime,
                    initialize,
                ));
            }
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
        let Some(session) = session else {
            let closing = matches!(request, ViewRequest::Close { .. });
            let reply = view::render_transcript(self, &registry, None, &timeline, request)
                .await?;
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
                text: view::generate_session_name(self, &registry, &session, *generation, opening_exchange_id)
                    .await?,
            },
            ViewRequest::TerminateTerminal { id } => {
                view::terminate_terminal(&session, id).await?;
                SessionViewReply::Empty {}
            }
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
        let forge_transcript::action::TranscriptAction::Diff { source, .. } = action else {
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

    /// Register or cancel generation in transport order before request tasks can run.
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
    ) -> Result<()> {
        let view = &handle.services.view;
        use command::CommandRoute::*;
        let session_id = view.session_id().to_owned();
        let syntax = &self.syntax;
        // Capture the reviewed digest so a newer revision cannot be accepted by mistake.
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
        } else {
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
            let response = if method == RuntimeMethod::SessionLspAuthorize {
                let params: Authorize = request.decode_params()?;
                let result = lsp.authorize(&session_id, &params.id, params.paths).await?;
                Response::success(request.id, result)?
            } else if method == RuntimeMethod::SessionLspAnalyze {
                let params: Analyze = request.take_params()?;
                let result = lsp
                    .analyze(&session_id, &params.id, &params.path, params.source, syntax)
                    .await?;
                Response::success(request.id, result)?
            } else {
                lsp.respond(&session_id, request.take_params()?)?;
                Response::success(request.id, Accepted { accepted: true })?
            };
            message_sink.send_response(response).await?;
            return Ok(());
        }
        if method == RuntimeMethod::SessionInputApply {
            return handle.input_request(request.id, request.take_params()?, message_sink).await;
        }
        let route = command::classify(method, &request)?;
        if method == RuntimeMethod::SessionCommandApply {
            ensure!(route.is_some(), "unsupported session task action");
        }
        if route.is_none() && method != RuntimeMethod::SessionQuestionAnswer {
            ordering::release_next_request();
        }
        ensure!(
            !handle.input_stopping.load(Ordering::Acquire),
            SessionUnavailableError::Closing
        );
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
            message_sink
                .send_response(Response::success(request.id, result?)?)
                .await?;
            return Ok(());
        }
        if method == RuntimeMethod::SessionUsageBillingGet {
            return usage_breakdown::respond_billing(&handle, session_id, request, message_sink)
                .await;
        }
        if method == RuntimeMethod::SessionProviderContextGet {
            return context::respond(&handle, request, message_sink).await;
        }
        if method == RuntimeMethod::SessionPlanFreshness {
            return task_state::respond_plan_freshness(&handle, request, message_sink).await;
        }
        if view.input.is_provisional() && matches!(route, Some(Cancel)) {
            cancellation::apply(&handle, &request, message_sink).await?;
            return Ok(());
        }
        if method == RuntimeMethod::SessionConfigure
            && view.session_cache.configuration_is_uncertain()
        {
            handle.recover_session_events().await?;
        }
        handle.attach_input(message_sink)?;
        if let Some(route) = route {
            return match route {
                Rollback => rollback::apply(&handle, &request, method, message_sink).await,
                Permission => {
                    configuration::apply_native(
                        &handle,
                        &request,
                        ConfigurationAction::Permission,
                        message_sink,
                    )
                    .await
                }
                Local(policy) => {
                    configuration::apply_local(&handle, &request, policy, message_sink).await
                }
                Configure => {
                    configuration::apply_native(
                        &handle,
                        &request,
                        ConfigurationAction::Configure,
                        message_sink,
                    )
                    .await
                }
                Compact => compaction::apply(&handle, &request, message_sink).await,
                Continue => task_state::continue_questions(&handle, &request, message_sink).await,
                Cancel => cancellation::apply(&handle, &request, message_sink).await,
                EditPlan => {
                    task_state::apply_plan_edit(&handle, &request, review, message_sink, syntax)
                        .await
                }
                Task(action) => {
                    let mut command =
                        crate::session::tasks::command::SessionCommand::parse_request(
                            &request, action,
                        )?;
                    if let Some(review) = review {
                        review.bind(&mut command);
                    }
                    task_state::apply_command(&handle, &command, request.id, message_sink).await
                }
            };
        }
        if method == RuntimeMethod::SessionProviderMockResponse {
            let mock_provider = handle.provider_handle();
            let control = mock_provider
                .mock_response_control()
                .context("provider.mock_response requires the mock provider")?;
            let command = request.decode_params()?;
            let reply = control.apply_command(&session_id, command).await?;
            let response = Response::success(request.id, reply)?;
            message_sink.send_response(response).await?;
            return Ok(());
        }
        if let Some(response) = session_read_response(&handle, method, &request)? {
            message_sink.send_response(response).await?;
            return Ok(());
        }
        if let Some(question) = question {
            let events = handle.sender.question_events();
            let response = match question {
                QuestionPayload::Batch(batch) => {
                    let result = events
                        .change(crate::session::QuestionChange::batch(batch))
                        .await;
                    match result {
                        Ok(snapshot) => Response::success(request.id, &snapshot)?,
                        Err(error) => Response::failure(
                            request.id,
                            error.code(),
                            format!("{:#}", crate::error::HarnessError::from(error)),
                        ),
                    }
                }
                QuestionPayload::Command(command) => {
                    let result = match crate::session::QuestionChange::user(command) {
                        Ok(change) => events.change(change).await,
                        Err(error) => Err(error),
                    };
                    match result {
                        Ok(snapshot) => Response::success(request.id, &snapshot)?,
                        Err(error) => {
                            Response::failure(request.id, error.code(), error.to_string())
                        }
                    }
                }
            };
            message_sink.send_control_response(response).await?;
            return Ok(());
        }
        if method == RuntimeMethod::SessionQuestionAnswer && request.params.get("target").is_some()
        {
            let answer = crate::plan_answer::PlanQuestionAnswerRequest::parse(&request);
            let result = match answer {
                Ok(answer) => handle.sender.question_events().answer_plan(answer).await,
                Err(error) => Err(crate::session::QuestionEventError::PlanAnswer(error)),
            };
            let response = match result {
                Ok(result) => Response::success(request.id, &result)?,
                Err(error) => Response::failure(request.id, error.code(), error.to_string()),
            };
            message_sink.send_control_response(response).await?;
            return Ok(());
        }
        let response = match method {
            RuntimeMethod::SessionProviderModelList => {
                let catalog = handle.services.provider.catalog.read().await.clone();
                let selected = crate::history::writer::HistoryWriter::lease_for(
                    PathBuf::from(&registry.initialize.data_root).as_path(),
                )?
                .load_session(&session_id)?
                .context("model catalog session is missing")?;
                let mut model_list = tokio::time::timeout(
                    Duration::from_secs(30),
                    handle
                        .provider_handle()
                        .model_list(handle.provider_handle().query_context(&catalog).await?),
                )
                .await
                .context("model catalog exceeded 30 seconds")??;
                let preference = crate::history::writer::HistoryWriter::lease_for(
                    PathBuf::from(&registry.initialize.data_root).as_path(),
                )?
                .load_preference(&selected.workspace, &selected.provider)?;
                crate::session::provider::select_model_settings(
                    &mut model_list,
                    preference.as_ref(),
                );
                Response::success(request.id, model_list)?
            }
            RuntimeMethod::SessionProviderCapabilitiesGet => {
                let provider = handle.provider_handle();
                let thread = handle
                    .services
                    .provider
                    .catalog
                    .read()
                    .await
                    .inspection_thread()?;
                let manifest = tokio::time::timeout(
                    Duration::from_secs(30),
                    provider.capability_report(&thread),
                )
                .await
                .context("capability discovery exceeded 30 seconds")??;
                ensure!(
                    Arc::ptr_eq(&provider, &handle.provider_handle()),
                    "Provider changed while reading capabilities"
                );
                let menu = crate::session::capabilities::CapabilityMenu::compose(
                    provider.descriptor().label.clone(),
                    manifest,
                    &view.snapshot()?.permission_state,
                );
                Response::success(request.id, menu)?
            }
            RuntimeMethod::SessionCheckList => {
                let task = handle.services.tasks.current()?;
                let task_id = task.as_ref().map(|task| task.id.as_str());
                Response::success(request.id, view.check_runner.catalog(task_id)?)?
            }
            RuntimeMethod::SessionApprovalResolve => {
                use crate::protocol::approval::{Resolution, Resolve};
                let params: Resolve = request.take_params()?;
                view.approvals.resolve_for_session(
                    view.session_id(),
                    &params.approval_id,
                    &params.answer_list,
                )?;
                Response::success(request.id, Resolution { resolved: true })?
            }
            RuntimeMethod::SessionProviderSkillList => {
                let provider = handle.provider_handle();
                let catalog_request = handle.services.provider.catalog.read().await.clone();
                let context = provider.query_context(&catalog_request).await?;
                let skills = provider.reported_skills(context).await?;
                Response::success(request.id, skills)?
            }
            RuntimeMethod::SessionProviderInstructionsList
            | RuntimeMethod::SessionProviderInstructionsSet => {
                let selection = if method == RuntimeMethod::SessionProviderInstructionsSet {
                    Some(request.take_params()?)
                } else {
                    None
                };
                let catalog_request = handle.services.provider.catalog.read().await.clone();
                let instructions = handle
                    .provider_handle()
                    .instruction_catalog(&catalog_request, selection)
                    .await?;
                Response::success(request.id, instructions)?
            }
            RuntimeMethod::SessionProviderMcpList => {
                if let Some(error) = handle
                    .provider_startup_error
                    .lock()
                    .expect("provider startup state poisoned")
                    .clone()
                {
                    crate::error::bail!(error);
                }
                let params: crate::protocol::settings::ListMcp = request.take_params()?;
                let provider = handle.provider_handle();
                let catalog_request = handle.services.provider.catalog.read().await.clone();
                let context = provider.query_context(&catalog_request).await?;
                let server_list = crate::session::provider::mcp::snapshot(
                    &provider,
                    context,
                    None,
                    params.details,
                )
                .await?;
                Response::success(request.id, server_list)?
            }
            RuntimeMethod::SessionCheckIgnoreSet => {
                let catalog = view
                    .check_runner
                    .set_definition_ignore(request.take_params()?)?;
                Response::success(request.id, catalog)?
            }
            RuntimeMethod::SessionCheckDelete => {
                let params: crate::protocol::settings::DeleteCheck = request.take_params()?;
                let catalog = view
                    .check_runner
                    .delete_definition(&params.check_id, &params.expected_revision)?;
                Response::success(request.id, catalog)?
            }
            RuntimeMethod::SessionAgentHistoryList => {
                let agents = lock_session(&handle).await?.agent_history()?;
                Response::success(request.id, agents)?
            }
            _ => crate::error::bail!("unsupported session operation {}", request.method),
        };
        message_sink.send_response(response).await?;
        Ok(())
    }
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
    attachment::send_attached(&handle, request.id, event_cursor, snapshot, attachment, message_sink)
        .await
}

/// Encode session recovery details or the application error code.
pub fn request_failure_response(request_id: u64, error: &crate::HarnessError) -> Response {
    lease_conflict_response(request_id, error).unwrap_or_else(|| {
        Response::failure(
            request_id,
            error.request_failure_code(),
            error.display_message(),
        )
    })
}

/// Encode a lease failure with the session that another host owns.
fn lease_conflict_response(request_id: u64, error: &crate::HarnessError) -> Option<Response> {
    let crate::HarnessError::SessionLeaseConflictError(conflict) = error.kind() else {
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
