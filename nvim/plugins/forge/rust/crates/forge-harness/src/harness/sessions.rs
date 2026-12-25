use std::collections::HashMap;
use std::path::{Path, PathBuf};
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, AtomicU64, Ordering};
use std::time::{Duration, Instant};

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
use crate::protocol::{RuntimeMethod, validate_root_target};
use crate::protocol::configuration::ConfigurationAction;
use crate::session::event::provider_error;
use crate::session::SessionUnavailableError;
use crate::plan::analysis::PlanCacheCounts;
use crate::session::provider::SessionProvider;
use crate::session::receipts::{
    CommandAdmission, CommandIdentity, RequestReceipts,
};
use crate::session::{Session, SessionQueue};
use crate::session::{InitializeRequest, WorkspaceRuntime};
use crate::settings::TextGenerationConfig;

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
    #[serde(default, rename = "_command", deserialize_with = "advisory")]
    command: Option<CommandIdentity>,
}

impl OperationIdentity {
    fn id(self) -> Option<String> {
        self.operation_id
            .or_else(|| self.command.map(|command| command.id))
    }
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
        RuntimeMethod::SessionTaskGet => {
            let runtime = view.session_cache.runtime()?;
            Response::success(id, &runtime.active_task)?
        }
        RuntimeMethod::SessionRename => {
            Response::success(id, handle.services.name.rename(session, request.decode_params()?)?)?
        }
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
            Response::success(id, crate::protocol::rollback::RestorePreview::page(
                &preview.id, preview.path.len(), &preview.warning, page.offset as usize,
            ))?
        }
        RuntimeMethod::SessionExchangeRecovery => {
            #[derive(Default, Deserialize)]
            struct Recovery {
                action: Option<String>,
            }
            // Continue and undo go through the session command queue.
            match request.decode_params::<Recovery>().unwrap_or_default().action.as_deref() {
                None | Some("status") => {
                    let store = crate::history::ReadStore::current(&view.data_root)?;
                    Response::success(id, crate::session::checkpoints::RestoreJournal::status(
                        &store.objects,
                        session,
                    )?)?
                }
                Some("continue" | "undo") => return Ok(None),
                Some(_) => crate::error::bail!("unknown restore recovery action"),
            }
        }
        RuntimeMethod::SessionPromptHistoryRecord => {
            let crate::protocol::session::RecordPrompt(draft) = request.decode_params()?;
            let mut store = crate::history::writer::HistoryWriter::lease_for(&view.data_root)?;
            store.record_prompt_history(session, view.input.workspace(), &draft)?;
            Response::success(id, crate::protocol::session::RecordedPrompt { recorded: true })?
        }
        _ => return Ok(None),
    };
    Ok(Some(response))
}

#[derive(serde::Serialize)]
struct DocumentChange<'a> {
    session_id: &'a str,
    revision: u64,
}

#[derive(serde::Serialize)]
struct CommandRevision<'a> {
    id: &'a str,
    revision: u64,
}

#[derive(Default, serde::Serialize)]
struct StartupPhases {
    registry_ready_ms: f64,
    repository_ready_ms: f64,
    runtime_ready_ms: f64,
    settings_catalog_ms: f64,
    #[serde(rename = "broker_ready_ms", skip_serializing_if = "Option::is_none")]
    handle_ready_ms: Option<f64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    snapshot_serialized_ms: Option<f64>,
    #[serde(rename = "controller_ready_ms", skip_serializing_if = "Option::is_none")]
    session_ready_ms: Option<f64>,
}

#[derive(serde::Serialize)]
struct StartupTiming {
    phases: StartupPhases,
    #[serde(skip_serializing_if = "Option::is_none")]
    broker: Option<Option<crate::session::SessionStartupTiming>>,
}

#[derive(serde::Serialize)]
pub struct StartedSession {
    #[serde(flatten)]
    snapshot: Value,
    #[serde(rename = "opening_publication", skip_serializing_if = "Option::is_none")]
    opening_event_cursor: Option<crate::protocol::input::EventCursor<uuid::Uuid>>,
    startup_timing: StartupTiming,
    #[serde(skip_serializing_if = "Option::is_none")]
    storage_notice: Option<String>,
}

/// Initialization may only start shared services or also select an active session.
#[derive(serde::Serialize)]
#[serde(untagged)]
pub enum InitializationReply {
    Services(Initialization),
    Session(StartedSession),
}

#[derive(serde::Serialize)]
pub struct Initialization {
    initialized: bool,
    #[serde(skip_serializing_if = "Option::is_none")]
    startup_timing: Option<StartupTiming>,
}

#[cfg(test)]
#[derive(serde::Serialize)]
struct GoalFixture<'a> {
    operation_id: &'a str,
    objective: &'a str,
}

#[cfg(test)]
/// Create a mock-backed request with the normal session defaults.
fn mock_session(root: &Path, client_id: &str) -> InitializeRequest {
    InitializeRequest {
        background: false,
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
use fork::{record_fork_timing, start_session_fork};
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
pub use view::SessionViewReply;
pub use forge_plan_review::review_document::{OpenedReview, ReviewResponse};
mod utility_provider;
mod inherited_model_settings;
mod input;
mod configuration;
#[cfg(test)]
mod plan_question_event_test;
mod prompt;
mod provider_lifecycle;
#[cfg(test)]
mod question_event_test;
#[cfg(test)]
mod question_wait_test;
mod reconnect;
mod rollback;
mod saved_transcript;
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
pub enum InitializationMode {
    /// Initialize the shared runtime without acquiring a session lease.
    Services,
    /// Open the requested session and acquire its lease.
    Session,
    /// Attach a view that can accept input before native creation commits.
    Interactive,
}

/// Normalize question aliases before binding a receipt to its request.
#[derive(serde::Serialize)]
#[serde(rename_all = "snake_case")]
enum QuestionPayload {
    Command(crate::session::questions::QuestionCommand),
    Batch(crate::session::questions::QuestionBatch),
}

fn normalize_request(
    method: &mut RuntimeMethod,
    request: &mut Request,
) -> Result<Option<QuestionPayload>> {
    use crate::protocol::question::Answer;
    use forge_protocol::RpcRequest;

    if *method == RuntimeMethod::SessionQuestionAnswerBatch {
        let batch = QuestionPayload::Batch(request.take_params()?);
        *method = RuntimeMethod::SessionQuestionAnswer;
        *request = Request::new(request.id, Answer::METHOD, &batch)?;
        return Ok(Some(batch));
    }
    if matches!(
        *method,
        RuntimeMethod::SessionQuestionAnswer | RuntimeMethod::SessionQuestionSkip
    ) && request.params.get("command").is_some()
    {
        let answer = request.decode_params::<Answer>()?;
        *method = RuntimeMethod::SessionQuestionAnswer;
        request.method = Answer::METHOD.into();
        return Ok(Some(QuestionPayload::Command(answer.command)));
    }
    if request.params.get("operation_id").is_none()
        && let Some(id) = request
            .params
            .get("_command")
            .and_then(|command| command.get("id"))
            .and_then(Value::as_str)
            .map(str::to_owned)
    {
        request.supply_operation_id(&id)?;
    }
    Ok(None)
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
    /// Persistent sessions for non-interactive work.
    pub background: Arc<crate::background::BackgroundSessions>,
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
        cancellation: crate::background::CancellationToken,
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
    /// Background previews fetch their own updates outside the live editor connection.
    fn schedule_syntax(
        &self,
        handle: &Arc<SessionHandle>,
        timeline: &mut crate::session::timeline::SessionTimeline,
    ) {
        use crate::session::timeline::{SessionTimeline, syntax::{self, SyntaxSource}};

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
                        editor.send(
                            SessionEvent::new(
                                session.clone(),
                                forge_protocol::contract::SessionEventName::DocumentChanged,
                                DocumentChange {
                                    session_id: &session,
                                    revision: state.revision(),
                                },
                            )?,
                        )?;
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
            background: crate::background::BackgroundSessions::new(
                provider_instances.clone(),
                Arc::clone(&repositories),
                Arc::clone(&diff),
                Arc::clone(&syntax),
            ),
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
    pub fn with_check_commands(
        mut self,
        executor: Arc<dyn crate::session::checks::CheckCommandExecutor>,
    ) -> Self {
        self.check_commands = executor;
        self
    }

    /// Share the host's asynchronous formula converter with generated session documents.
    pub fn with_markdown_math(mut self, convert: Arc<crate::markdown_math::MarkdownMath>) -> Self {
        self.background.set_markdown_math(Arc::clone(&convert));
        self.markdown_math = Some(convert);
        self
    }

    /// Hold admission while converting startup failures to the caller's response.
    pub async fn initialize_session(
        &self,
        initialize: InitializeRequest,
        mode: InitializationMode,
        respond: impl FnOnce(Result<InitializationReply>) -> Result<Response>,
    ) -> Result<Response> {
        let _activity = self.admit().await?;
        respond(self.initialize(initialize, mode).await)
    }

    /// Check whether shutdown will retire an initialized registry.
    pub async fn initialized(&self) -> bool {
        self.registry.lock().await.is_some()
    }

    /// Start the session's provider without waiting for network initialization.
    pub async fn start_provider_session(
        &self,
        session_id: &str,
        sink: &MessageSender,
    ) -> Result<()> {
        let registry = self.registry().await?;
        let handle = registry.open_session(session_id).await?;
        handle.start_provider(sink).await;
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
        mut method: RuntimeMethod,
        mut request: Request,
        sink: &MessageSender,
    ) -> Result<()> {
        use forge_protocol::method_policy::SessionAccess;
        let question = normalize_request(&mut method, &mut request)?;
        let (_activity, registry) = self.admit_initialized(sink).await?;
        let policy = forge_protocol::contract::method_policy(&request.method)
            .context("unknown Forge method")?;
        if policy.session_access != SessionAccess::Required || method == RuntimeMethod::SessionStop {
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
        if method == RuntimeMethod::SessionCommandStatusGet {
            return command::respond_status(&handle, &request, sink).await;
        }
        let identity = request.take_command::<CommandIdentity>()?;
        let route = command::classify(method, &request)?;
        if let Some(identity) = &identity {
            if let Some(epoch) = &identity.runtime_epoch {
                ensure!(
                    epoch == handle.services.view.runtime_epoch(),
                    "command belongs to a previous host lifetime"
                );
            }
            if route.is_some() {
                request.supply_operation_id(&identity.id)?;
            }
        }
        let request_id = request.id;
        let mut receipt = None;
        let recorded;
        let sink = if let Some(identity) = identity.filter(|_| route.is_none()) {
            let lease = match handle.receipts.admit(&identity, &request)? {
                CommandAdmission::Recorded(response) => {
                    sink.send_response(response).await?;
                    return Ok(());
                }
                CommandAdmission::Pending => {
                    sink.send_response(Response::failure(
                        request.id,
                        "outcome_unknown",
                        "The original command is still being reconciled",
                    ))
                    .await?;
                    return Ok(());
                }
                CommandAdmission::Execute(lease) => lease,
            };
            let attempt = lease.attempt;
            let command_id = identity.id;
            let complete = {
                let handle = handle.clone();
                move |response: &Response| -> Result<()> {
                    handle.receipts.complete(&command_id, attempt, response)?;
                    handle.services.editor.send(
                        SessionEvent::new(
                            handle.services.view.session_id().into(),
                            forge_protocol::contract::SessionEventName::CommandCompleted,
                            CommandRevision {
                                id: &command_id,
                                revision: 0,
                            },
                        )?,
                    )?;
                    Ok(())
                }
            };
            receipt = Some((lease, complete.clone()));
            recorded = sink.record_responses(move |response| {
                if response.id == request_id {
                    complete(response).map_err(std::io::Error::other)?;
                }
                Ok(())
            });
            &recorded
        } else {
            sink
        };
        let result = Box::pin(
            self.handle_session(registry, handle, method, request, route, question, sink),
        )
        .await;
        if let (Some((_lease, complete)), Err(error)) = (receipt, &result) {
            let code = if matches!(
                error.kind(),
                crate::error::HarnessError::RequestAdmissionError(_)
            ) {
                "not_admitted"
            } else {
                "outcome_unknown"
            };
            complete(&Response::failure(
                request_id,
                code,
                error.display_message(),
            ))?;
        }
        result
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
        let (background, sessions, utilities) = tokio::join!(
            async {
                tokio::time::timeout(deadline, self.background.shutdown())
                    .await
                    .context("Background shutdown timed out")?
            },
            self.shutdown_sessions(deadline),
            async {
                tokio::time::timeout(deadline, self.utility_providers.shutdown())
                    .await
                    .context("Utility provider shutdown timed out")?
            },
        );
        let result = match (background, sessions) {
            (Ok(()), sessions) => sessions,
            (Err(background), Ok(())) => Err(background),
            (Err(background), Err(sessions)) => {
                Err(sessions.context(format!("Background shutdown also failed: {background:#}")))
            }
        };
        match (result, utilities) {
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
                    handle.finish_prompt_workers().await?;
                    let mut startup = handle.provider_startup.lock().await;
                    if let Some(pending) = startup.as_mut() {
                        (&mut pending.task).await
                            .context("provider startup failed during shutdown")?;
                        startup.take();
                    }
                    let mut input = handle.input_task.lock().await;
                    if let Some(task) = input.as_mut() {
                        task.await.context("input worker shutdown failed")?;
                        input.take();
                    }
                    handle.services.view.input.retire();
                    {
                        let mut subscription = handle.timeout_task.lock().await;
                        if let Some(task) = subscription.as_mut() {
                            task.abort();
                            if let Err(error) = task.await
                                && !error.is_cancelled()
                            {
                                return Err(error).context("session subscription shutdown failed");
                            }
                            subscription.take();
                        }
                    }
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
                    handle.finish_prompt_workers().await?;
                }
                registry
                    .runtime
                    .shutdown()
                    .await
                    .context("collect Harness provider runtime")?;
                for handle in sessions {
                    handle.finish_session_events().await?;
                    handle
                        .services.view.timeline
                        .lock()
                        .map_err(|_| {
                            crate::error::HarnessError::Poisoned(
                                "session timeline lock poisoned",
                            )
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
    ) -> Result<InitializationReply> {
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
        let startup_started = std::time::Instant::now();
        let mut startup_timing = StartupPhases::default();
        let mut harness = self.registry.lock().await;
        startup_timing.registry_ready_ms = startup_started.elapsed().as_secs_f64() * 1000.0;
        if let Some(registry) = harness.as_ref() {
            ensure!(
                registry.initialize.data_root == initialize.data_root
                    && registry.initialize.workspace == initialize.workspace,
                "runtime is already initialized for a different workspace or data root"
            );
            if mode == InitializationMode::Services {
                return Ok(InitializationReply::Services(Initialization {
                    initialized: true,
                    startup_timing: None,
                }));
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
        startup_timing.repository_ready_ms = startup_started.elapsed().as_secs_f64() * 1000.0;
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
        startup_timing.runtime_ready_ms = startup_started.elapsed().as_secs_f64() * 1000.0;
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
        startup_timing.settings_catalog_ms = startup_started.elapsed().as_secs_f64() * 1000.0;
        if mode == InitializationMode::Services {
            *harness = Some(SessionRegistry::new(None, runtime, initialize));
            return Ok(InitializationReply::Services(Initialization {
                initialized: true,
                startup_timing: Some(StartupTiming {
                    phases: startup_timing,
                    broker: None,
                }),
            }));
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
        let mut state_timing = None;
        if adopted.is_none() {
            let startup_request = initialize.clone();
            let startup_runtime = runtime.clone();
            let live = tokio::task::spawn_blocking(move || {
                if mode == InitializationMode::Interactive {
                    Session::initialize_interactive(startup_request, startup_runtime)
                } else {
                    Session::initialize_with_runtime(startup_request, startup_runtime)
                }
            })
            .await
            .context("Harness session startup worker failed")?;
            match live {
                Ok(mut live) => {
                    state_timing = Some(std::mem::take(&mut live.startup_timing));
                    adopted = Some(SessionHandle::start(live)?);
                }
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
        startup_timing.handle_ready_ms = Some(startup_started.elapsed().as_secs_f64() * 1000.0);
        let opening_event_cursor = (mode == InitializationMode::Interactive)
            .then(|| handle.services.editor.event_cursor());
        let snapshot = handle.attachment_snapshot()?;
        // Detect serialization failures before registering the session or consuming the reset
        // notice. Reuse these fields so snapshot_serialized_ms measures the actual response.
        let serialized_snapshot = serde_json::to_value(&snapshot)?;
        let data_root = PathBuf::from(&initialize.data_root);
        startup_timing.snapshot_serialized_ms =
            Some(startup_started.elapsed().as_secs_f64() * 1000.0);
        match &existing {
            // Retain existing session handles when attaching another view.
            Some(registry) => {
                registry
                    .sessions
                    .write()
                    .await
                    .handles
                    .entry(snapshot.session.id.clone())
                    .or_insert(handle);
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
                    Some((snapshot.session.id.clone(), handle)),
                    runtime,
                    initialize,
                ));
            }
        }
        startup_timing.session_ready_ms = Some(startup_started.elapsed().as_secs_f64() * 1000.0);
        // The session is registered, so no later failure can discard a notice this start took.
        // A failed take leaves the session usable and the notice pending for the next start.
        let storage_notice =
            crate::history::layout::take_reset_notice(&data_root).unwrap_or_default();
        Ok(InitializationReply::Session(StartedSession {
            snapshot: serialized_snapshot,
            opening_event_cursor,
            startup_timing: StartupTiming {
                phases: startup_timing,
                broker: Some(state_timing),
            },
            storage_notice,
        }))
    }
}

impl HarnessHost {
    async fn handle_session(
        &self,
        registry: Arc<SessionRegistry>,
        handle: Arc<SessionHandle>,
        method: RuntimeMethod,
        mut request: Request,
        route: Option<command::CommandRoute>,
        question: Option<QuestionPayload>,
        message_sink: &MessageSender,
    ) -> Result<()> {
        let view = &handle.services.view;
        use command::CommandRoute::*;
        let session_id = view.session_id().to_owned();
        let syntax = &self.syntax;
        // Plan review sends the same execute command as direct input. Capture the reviewed
        // digest so a newer revision cannot be accepted by mistake.
        let reviewed_execute = method == RuntimeMethod::SessionCommandApply
            && matches!(
                route,
                Some(Task(crate::session::tasks::command::TaskRoute::Execute))
            )
            && request.params.get("review").is_some();
        if reviewed_execute
            || matches!(
                method,
                RuntimeMethod::SessionPlanAccept
                    | RuntimeMethod::SessionPlanChangesRequest
                    | RuntimeMethod::SessionPlanCancel
                    | RuntimeMethod::SessionPlanEntityRename
                    | RuntimeMethod::SessionPlanTestDelete
                    | RuntimeMethod::SessionPlanCheckUpdate
            )
        {
            task_state::normalize_review(&handle, &mut request, method, reviewed_execute)
                .await?;
        }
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
                let params: Analyze = request.decode_params()?;
                let position = match (params.source_offset, params.source_total) {
                    (None, None) => None,
                    (Some(offset), Some(total)) => Some((offset, total)),
                    _ => crate::error::bail!("source transfer requires offset and total"),
                };
                let result = lsp
                    .analyze_part(
                        &session_id,
                        &params.id,
                        &params.path,
                        params.source,
                        position,
                        syntax,
                    )
                    .await?;
                Response::success(request.id, result)?
            } else {
                lsp.respond(&session_id, &request)?;
                Response::success(request.id, Accepted { accepted: true })?
            };
            message_sink.send_response(response).await?;
            return Ok(());
        }
        if method == RuntimeMethod::SessionCommandApply {
            ensure!(route.is_some(), "unsupported session task action");
        }
        if route.is_none()
            && !matches!(
                method,
                RuntimeMethod::SessionQuestionAnswer | RuntimeMethod::SessionQuestionSkip
            )
        {
            crate::session::ordering::release_next_request();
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
            return usage_breakdown::respond_billing(
                &handle,
                session_id,
                request,
                message_sink,
            )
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
        if view.input.is_provisional()
            && matches!(
                method,
                RuntimeMethod::SessionInputApply
                    | RuntimeMethod::SessionInputGet
                    | RuntimeMethod::SessionInputOperationGet
            )
        {
            handle.attach_input(message_sink).await?;
            return handle
                .input_request(request, method, message_sink)
                .await;
        }
        // A retry or resume can send queued input immediately. Reconnect a closed provider
        // or resolve uncertain settings first, even when no new prompt is submitted.
        let starts_input = if method == RuntimeMethod::SessionInputApply
            && (handle.services.provider_events.current().is_closed()
                || view.session_cache.configuration_is_uncertain())
        {
            let operation: crate::session::input::InputOperation = request.decode_params()?;
            matches!(
                &operation.action,
                crate::session::input::InputAction::Submit { .. }
                    | crate::session::input::InputAction::Compact { .. }
                    | crate::session::input::InputAction::Retry { .. }
                    | crate::session::input::InputAction::Resume
            ) && view.input.operation(&operation.id)?.is_none()
        } else {
            false
        };
        if starts_input {
            handle
                .recover_session_events_for_queued_input(message_sink)
                .await?;
        } else if method == RuntimeMethod::SessionPromptSubmit
            || (method == RuntimeMethod::SessionConfigure
                && view.session_cache.configuration_is_uncertain())
        {
            handle.recover_session_events().await?;
        }
        handle.attach_session_events(message_sink).await?;
        handle.attach_input(message_sink).await?;
        if let Some(route) = route {
            return match route {
                Prompt => prompt::apply(&handle, request, message_sink).await,
                Rollback => rollback::apply(&handle, &request, method, message_sink).await,
                Input => {
                    handle
                        .input_request(request, method, message_sink)
                        .await
                }
                Permission => configuration::apply_native(
                    &handle, &request, ConfigurationAction::Permission, message_sink,
                ).await,
                Local(policy) => {
                    configuration::apply_local(&handle, &request, policy, message_sink).await
                }
                Configure => configuration::apply_native(
                    &handle, &request, ConfigurationAction::Configure, message_sink,
                ).await,
                Compact => compaction::apply(&handle, &request, message_sink).await,
                Continue => {
                    task_state::continue_questions(&handle, &request, message_sink).await
                }
                Cancel => cancellation::apply(&handle, &request, message_sink).await,
                EditPlan => {
                    task_state::apply_plan_edit(&handle, &request, message_sink, syntax).await
                }
                Task(action) => {
                    let command = crate::session::tasks::command::SessionCommand::parse_request(
                        &request, action,
                    )?;
                    task_state::apply_command(&handle, &command, Some(request.id), message_sink)
                        .await
                }
            };
        }
        if matches!(
            method,
            RuntimeMethod::SessionInputGet | RuntimeMethod::SessionInputOperationGet
        ) {
            return handle
                .input_request(request, method, message_sink)
                .await;
        }
        if method == RuntimeMethod::SessionProviderMockResponse {
            let mock_provider = handle.provider_handle();
            let control = mock_provider
                .mock_response_control()
                .context("provider.mock_response requires the mock provider")?;
            let command = request.decode_params()?;
            let response = match command {
                crate::session::provider::mock_response::MockResponseCommand::ExpireApproval => {
                    let root_thread = crate::session::provider::ThreadIdentity::root(&session_id);
                    let expired_count = view.approvals.expire_pending_for_thread(&root_thread)?;
                    crate::error::ensure!(
                        expired_count > 0,
                        "no timed approval is pending for {session_id}"
                    );
                    #[derive(serde::Serialize)]
                    struct ExpiredApprovals {
                        expired: usize,
                    }
                    Response::success(
                        request.id,
                        ExpiredApprovals {
                            expired: expired_count,
                        },
                    )?
                }
                command => {
                    Response::success(request.id, control.apply_command(&session_id, command).await?)?
                }
            };
            message_sink.send_response(response).await?;
            return Ok(());
        }
        if let Some(response) = session_read_response(&handle, method, &request)? {
            message_sink.send_response(response).await?;
            return Ok(());
        }
        if method == RuntimeMethod::SessionHealthGet {
            #[derive(serde::Serialize)]
            struct Health<'a> {
                session_id: &'a str,
                responsive: bool,
            }
            message_sink
                .send_control_response(Response::success(
                    request.id,
                    Health {
                        session_id: &session_id,
                        responsive: true,
                    },
                )?)
                .await?;
            return Ok(());
        }
        if method == RuntimeMethod::SessionCommandOperationGet {
            return command::respond_operation(&handle, request, message_sink).await;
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
        if matches!(
            method,
            RuntimeMethod::SessionQuestionAnswer | RuntimeMethod::SessionQuestionSkip
        ) && request.params.get("target").is_some()
        {
            let answer = if method == RuntimeMethod::SessionQuestionSkip {
                crate::plan_answer::PlanQuestionAnswerRequest::skip(&request)
            } else {
                crate::plan_answer::PlanQuestionAnswerRequest::parse(&request)
            };
            let result = match answer {
                Ok(answer) => {
                    handle
                        .sender
                        .question_events()
                        .answer_plan(answer)
                        .await
                }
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
                    .services.provider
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
                    &view.client_snapshot()?.permission_state,
                );
                Response::success(request.id, menu)?
            }
            RuntimeMethod::SessionCheckList => {
                let task = handle.services.tasks.current()?;
                let task_id = task.as_ref().map(|task| task.id.as_str());
                Response::success(request.id, view.check_runner.catalog(task_id)?)?
            }
            RuntimeMethod::SessionCheckStatus => {
                #[derive(Deserialize)]
                struct CheckStatus<'a> {
                    run_id: &'a str,
                    #[serde(default, rename = "wait_for_completion", deserialize_with = "advisory")]
                    until_finished: bool,
                    #[serde(default, deserialize_with = "advisory")]
                    wait_ms: Option<u64>,
                }
                let CheckStatus {
                    run_id,
                    until_finished,
                    wait_ms,
                } = request
                    .decode_params::<CheckStatus>()
                    .context("run_id required")?;
                let wait_ms = wait_ms.unwrap_or(if until_finished { 60000 } else { 0 });
                Response::success(
                    request.id,
                    view.check_runner
                        .status(run_id, wait_ms, until_finished)
                        .await?,
                )?
            }
            RuntimeMethod::SessionAgentModelList => {
                #[derive(serde::Serialize)]
                struct BackgroundCatalog {
                    models: Vec<crate::session::provider::ProviderModel>,
                    capability: forge_provider_api::ProviderCapability,
                }

                let ProviderSelection { provider } =
                    request
                        .decode_params::<ProviderSelection>()
                        .context("background model catalog requires provider")?;
                let workspace = handle.services.provider.catalog.read().await.workspace.clone();
                // Background sessions can use a different provider.
                let models = host_requests::query_catalog(
                    &registry,
                    None,
                    provider,
                    &workspace,
                    |adapter, query| async move {
                        Ok(BackgroundCatalog {
                            capability: adapter.descriptor().capability.clone(),
                            models: adapter.model_list(query).await?,
                        })
                    },
                )
                .await?;
                Response::success(request.id, models)?
            }
            RuntimeMethod::SessionApprovalResolve => {
                use crate::protocol::approval::{Resolution, Resolve};
                let params: Resolve = request.take_params()?;
                let approval = view.approvals
                    .resolve_for_session(
                        view.session_id(),
                        &params.approval_id,
                        &params.answer_list,
                    )?;
                Response::success(
                    request.id,
                    Resolution {
                        resolved: true,
                        approval,
                    },
                )?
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
            _ => return handle_state_request(&handle, method, request, message_sink).await,
        };
        message_sink.send_response(response).await?;
        Ok(())
    }
}

async fn handle_state_request(
    handle: &Arc<SessionHandle>,
    method: RuntimeMethod,
    request: Request,
    message_sink: &MessageSender,
) -> Result<()> {
    use crate::session::SessionReply;
    handle.attach_editor(message_sink)?;
    if method == RuntimeMethod::SessionCheckIgnoreSet {
        let result = request
            .decode_params()
            .map_err(crate::error::HarnessError::from)
            .and_then(|params| handle.services.view.check_runner.set_definition_ignore(params));
        let response = match result {
            Ok(catalog) => Response::success(request.id, catalog)?,
            Err(error) => Response::failure(request.id, "harness_error", error.to_string()),
        };
        message_sink.send_response(response).await?;
        return Ok(());
    }
    let _permit = if method.requires_provider_fork() {
        None
    } else {
        Some(handle.services.provider_slot.try_acquire()
            .map_err(|_| crate::session::RequestAdmissionError(
                "This operation requires a settled session. Use a session command while execution is active"))?)
    };
    let id = request.id;
    let mut result = if method == RuntimeMethod::SessionCheckComplete {
        let snapshot = snapshot_after_checks(handle, id).await;
        SessionReply {
            response: snapshot.unwrap_or_else(|error| {
                Response::failure(id, "request_failed", error.display_message())
            }),
            event: Vec::new(),
        }
    } else {
        let mut live = lock_session(handle).await?;
        let outcome = async {
            let mut event = Vec::new();
            let response = match method {
                RuntimeMethod::SessionCheckDelete => {
                    let params: crate::protocol::settings::DeleteCheck = request.decode_params()?;
                    let catalog = delete_check(handle, params, message_sink).await?;
                    Response::success(id, catalog)?
                }
                RuntimeMethod::SessionAgentHistoryList => {
                    Response::success(id, live.agent_history()?)?
                }
                RuntimeMethod::SessionQuestionAnswer | RuntimeMethod::SessionQuestionSkip => {
                    #[derive(Deserialize)]
                    struct Answer {
                        question_id: String,
                        response: forge_plan::PlanQuestionResponse,
                    }
                    let answer = if method == RuntimeMethod::SessionQuestionSkip {
                        #[derive(Deserialize)]
                        struct Skip {
                            question_id: String,
                        }
                        Answer {
                            question_id: request.decode_params::<Skip>()?.question_id,
                            response: forge_plan::PlanQuestionResponse::Skipped,
                        }
                    } else {
                        request.decode_params::<Answer>()?
                    };
                    let (snapshot, events) =
                        live.answer_question(answer.question_id, answer.response)?;
                    event = events;
                    Response::success(id, snapshot)?
                }
                _ => crate::error::bail!("unsupported session operation {}", request.method),
            };
            Ok(SessionReply { response, event })
        }
        .await;
        live.finish_request(id, outcome)
    };
    for event in result.event.drain(..) {
        handle
            .send_request_event(event, message_sink)
            .await?;
    }
    let catalog_request = handle
        .session
        .lock()
        .await
        .provider_session_settings()?;
    if catalog_request.provider_session_id.is_some() {
        *handle
            .provider_startup_error
            .lock()
            .expect("provider startup state poisoned") = None;
    }
    handle.services.provider.publish(catalog_request).await;
    handle.services.view.input.changed.notify_one();
    message_sink.send_response(result.response).await?;
    Ok(())
}

async fn delete_check(
    handle: &SessionHandle,
    params: crate::protocol::settings::DeleteCheck,
    sink: &MessageSender,
) -> Result<crate::session::checks::tools::Catalog> {
    let (updates, mut events) = crate::session::updates::channel();
    let edit = async move {
        handle
            .services.view.check_runner
            .edit_definition(
                params.check_id,
                params.expected_revision,
                crate::session::checks::UserDefinitionChange::Delete,
                Some(&updates),
            )
            .await
    };
    let forward = async {
        while let Some(event) = events.recv().await {
            let event = event.editor_event(handle.services.view.session_id())?;
            handle.send_request_event(event, sink).await?;
        }
        Ok::<(), crate::error::HarnessError>(())
    };
    let (result, published) = tokio::join!(edit, forward);
    published?;
    result
}

async fn resume_session(
    registry: Arc<SessionRegistry>,
    request: Request,
    message_sink: &MessageSender,
) -> Result<()> {
    let params: crate::protocol::session::ResumeSession = request
        .decode_params()
        .context("session.resume requires session_id")?;
    let handle = registry
        .resolve_reopening(
            &params.session_id,
            request.params.get("attachment").is_some(),
        )
        .await?;
    let event_cursor = handle.services.editor.event_cursor();
    let snapshot = handle.attachment_snapshot()?;
    handle
        .send_attached(
            request.id,
            event_cursor,
            snapshot,
            request.params.get("attachment"),
            message_sink,
        )
        .await?;
    Ok(())
}

async fn snapshot_after_checks(handle: &SessionHandle, id: u64) -> Result<Response> {
    let _permit = handle.services.provider_slot.acquire().await.map_err(|_| {
        crate::session::checks::tool_runs::CheckRequestError::Unavailable
    })?;
    let live = lock_session(handle).await?;
    live.require_restore_recovered()?;
    Ok(Response::success(id, live.snapshot()?)?)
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
