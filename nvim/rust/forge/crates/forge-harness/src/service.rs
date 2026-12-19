use std::collections::HashMap;
use std::path::{Path, PathBuf};
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, AtomicU64, Ordering};
use std::time::{Duration, Instant, SystemTime, UNIX_EPOCH};

use crate::error::{Context, Result, ensure};
use forge_diff::engine::DiffEngine;
use forge_git::store::RepositoryStore;
use forge_protocol::message::{Request, Response, SessionEvent};
use forge_protocol::outbound::MessageSender;
use forge_syntax::syntax::{ParseRequest, SourceAnalysis, SyntaxLanguage};
use serde::Deserialize;
use serde_json::Value;

use tokio::sync::{Mutex, MutexGuard, Notify, RwLock, RwLockReadGuard};
use tokio::task::JoinSet;

#[cfg(test)]
use crate::broker::prepare_new_session;
use crate::broker::{
    BrokerRuntime, HarnessBroker, InitializeRequest, TurnCancellation,
    prepare_new_session_with_model,
};
use crate::command::{CommandAdmission, CommandIdentity, ExecutionPermit, SessionCoordinator};
use crate::generation::TextGenerationConfig;
use crate::plan::analysis::PlanCacheCounts;
use crate::protocol::{RuntimeMethod, validate_root_control};
use crate::session::{ProviderForkState, SessionOwnerUnavailable, SessionStore};
#[cfg(test)]
use crate::storage::SqliteStore;
use crate::task::command as session_command;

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

#[derive(Deserialize)]
struct RequestedAction<'a> {
    action: &'a str,
}

fn requested_action(request: &Request) -> Option<&str> {
    request
        .decode_params::<RequestedAction>()
        .ok()
        .map(|request| request.action)
}

/// Supply the owner's default only when the caller omitted its identity.
pub fn identify_operation(request: &mut Request, id: &str) -> Result<()> {
    Ok(request.supply_operation_id(id)?)
}

/// A draft belongs to the open review document, never to the retained command intent.
#[derive(Deserialize)]
struct ReviewRequest {
    #[serde(default, deserialize_with = "supplied")]
    review: Option<forge_buffer::input::DocumentInput>,
}

#[derive(serde::Serialize)]
struct ReviewedCommand<Review> {
    #[serde(skip_serializing_if = "Option::is_none")]
    review_document: Option<forge_buffer::identity::DocumentId>,
    #[serde(flatten)]
    selection: Review,
}

/// Bound each phase of stopping a failed owner before it is reopened.
///
/// A failed owner's provider has already stopped, so no phase waits on native work that could
/// still finish usefully. Ten seconds is the shortest cleanup boundary the provider API defines,
/// the point at which a cancellation is first reported as pending, and it covers the five-second
/// exit grace a CLI adapter gives its process before killing it.
const FAILED_OWNER_STOP_BOUND: Duration = Duration::from_secs(10);
/// Retire a failed owner's binding this many times before force-terminating it.
const FAILED_OWNER_RETIREMENT_ATTEMPTS: u32 = 2;

#[derive(serde::Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
enum ProviderNotice {
    Error {
        text: String,
        #[serde(skip_serializing_if = "Option::is_none")]
        code: Option<&'static str>,
    },
}

impl ProviderNotice {
    /// Encode a local service failure for the provider event stream.
    fn error(text: String, code: Option<&'static str>) -> Self {
        Self::Error { text, code }
    }

    fn event(self, session_id: String) -> SessionEvent {
        SessionEvent::new(
            session_id,
            forge_protocol::contract::SessionEventName::ProviderEvent,
            self,
        )
        .expect("service error fields are strings")
    }
}

#[derive(serde::Serialize)]
struct DocumentChange<'a> {
    session_id: &'a str,
    revision: u64,
}

#[derive(serde::Serialize)]
struct CommandCompletionNotice<'a> {
    id: &'a str,
    revision: u64,
}

#[derive(Default, serde::Serialize)]
struct StartupPhases {
    registry_ready_ms: f64,
    repository_ready_ms: f64,
    runtime_ready_ms: f64,
    settings_catalog_ms: f64,
    #[serde(skip_serializing_if = "Option::is_none")]
    broker_ready_ms: Option<f64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    snapshot_serialized_ms: Option<f64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    controller_ready_ms: Option<f64>,
}

#[derive(serde::Serialize)]
struct StartupTiming {
    phases: StartupPhases,
    #[serde(skip_serializing_if = "Option::is_none")]
    broker: Option<Option<crate::broker::BrokerStartupTiming>>,
}

#[derive(serde::Serialize)]
pub struct StartedSession {
    #[serde(flatten)]
    snapshot: Value,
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
        permission_file: None,
        workspace: root.display().to_string(),
        data_root: root.join("data").display().to_string(),
        client_id: client_id.to_owned(),
        provider: crate::provider::ProviderLaunch {
            kind: forge_test::provider::catalog().nonselectable_id().unwrap(),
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

mod cancellation;
mod check_completion;
mod command;
mod compaction;

/// Own the read-only context inspection for an open Harness session.
mod context;
mod document;
pub use document::{DocumentReply, SessionDocument};
pub use forge_plan_review::review_document::{OpenedReview, ReviewDelivery};
mod fork_boundary;
mod generation;
mod inherited_model_settings;
mod input_delivery;
#[cfg(test)]
mod input_durability_test;
mod local_configuration;
mod native_permission;
mod native_settings;
mod owner_commands;
#[cfg(test)]
mod plan_question_event_test;
mod prompt;
mod provider_lifecycle;
#[cfg(test)]
mod question_event_test;
#[cfg(test)]
mod question_wait_test;
mod reconnect;
mod saved_transcript;
pub use saved_transcript::SessionHistory;
#[cfg(test)]
mod session_observation_test;
mod settings_defaults;
mod review_thread;
mod shared;
mod stop_session;
mod task_state;
mod usage_breakdown;
pub use usage_breakdown::{Report as UsageReport, Row as UsageRow};

#[derive(Clone, Copy)]
enum CheckOperation {
    List,
    Status,
}

/// Open a session or initialize only the workspace-wide services.
#[derive(Clone, Copy, PartialEq, Eq)]
pub enum InitializationMode {
    /// Initialize the shared runtime without acquiring a session lease.
    Services,
    /// Acquire the requested conversation and its controller.
    Session,
}

impl CheckOperation {
    fn from_method(method: RuntimeMethod) -> Option<Self> {
        Some(match method {
            RuntimeMethod::SessionCheckList => Self::List,
            RuntimeMethod::SessionCheckStatus => Self::Status,
            _ => return None,
        })
    }
}

/// Carry the validated question payload until the session owner accepts it.
#[derive(serde::Serialize)]
#[serde(transparent)]
pub struct SessionQuestion(QuestionPayload);

/// An existing local owner selected during request admission.
pub struct SessionHandle(Arc<SessionController>);

#[derive(serde::Serialize)]
#[serde(rename_all = "snake_case")]
enum QuestionPayload {
    Command(crate::question::QuestionCommand),
    Batch(crate::question::QuestionBatch),
}

/// Retain admission through publication of a committed child or rollback command.
#[must_use = "publish the command response before releasing admission"]
pub struct PendingCommandReply<'runtime> {
    _activity: RwLockReadGuard<'runtime, ()>,
    request_id: u64,
    reply: CommandReply,
}

/// Committed facts available for constructing a host response.
#[derive(serde::Serialize)]
pub struct CommandCompletion {
    #[serde(flatten)]
    body: owner_commands::OwnerReply,
    command_result: crate::exchange::command::CommandResult,
}

impl CommandCompletion {
    /// Return the durable command identity, independent of the request ID.
    pub fn id(&self) -> &str {
        self.command_result.id.as_str()
    }
}

enum CommandReply {
    Completed(Box<CommandCompletion>),
    Rejected { code: &'static str, message: String },
}

impl PendingCommandReply<'_> {
    /// Publish an owner result on the control lane before allowing shutdown to proceed.
    pub async fn publish<Reply: serde::Serialize>(
        self,
        sink: &MessageSender,
        project: impl FnOnce(CommandCompletion) -> Reply,
    ) -> Result<()> {
        let response = match self.reply {
            CommandReply::Completed(result) => {
                Response::success(self.request_id, project(*result))?
            }
            CommandReply::Rejected { code, message } => {
                Response::failure(self.request_id, code, message)
            }
        };
        sink.send_control_response(response).await?;
        Ok(())
    }
}

#[derive(Default, Deserialize)]
struct QuestionFields {
    #[serde(default, deserialize_with = "supplied")]
    batch: Option<serde::de::IgnoredAny>,
    #[serde(default, deserialize_with = "supplied")]
    command: Option<serde::de::IgnoredAny>,
    #[serde(default, deserialize_with = "supplied")]
    target: Option<serde::de::IgnoredAny>,
}

impl SessionQuestion {
    /// Validate the complete batch and reframe it for the single owner operation.
    pub fn prepare_batch(request: &mut Request) -> Result<Self> {
        use forge_protocol::RpcRequest;
        let batch = Self(QuestionPayload::Batch(request.take_params()?));
        *request = Request::new(
            request.id,
            crate::protocol::question::Answer::METHOD,
            &batch,
        )?;
        Ok(batch)
    }

    /// Leave plan answers unchanged so retries retain the exact receipt representation.
    pub fn prepare_command(request: &mut Request) -> Result<Option<Self>> {
        use crate::protocol::question::Answer;
        use forge_protocol::RpcRequest;
        if request
            .decode_params::<QuestionFields>()
            .unwrap_or_default()
            .command
            .is_none()
        {
            return Ok(None);
        }
        let answer = request.decode_params::<Answer>()?;
        request.method = Answer::METHOD.into();
        Ok(Some(Self(QuestionPayload::Command(answer.command))))
    }
}

/// Translate the task vocabulary into the canonical owner operation.
pub fn task_request(candidate: &Request) -> Result<Option<Request>> {
    session_command::SessionCommand::parse_request(candidate)?
        .map(|command| command.to_request(candidate.id))
        .transpose()
}

pub use shared::SharedReport;
type ReportResponse = fn(u64, SharedReport) -> Result<Response>;

/// Owns lazy Harness initialization and independently serialized session controllers.
pub struct SessionRuntime {
    check_commands: Arc<dyn crate::checks::CheckCommandExecutor>,
    /// Adapter declarations supplied by the executable.
    pub providers: forge_provider_api::registry::ProviderCatalog,
    source: forge_provider_api::registry::ProviderSource,
    repositories: Arc<RepositoryStore>,
    diff: Arc<DiffEngine>,
    syntax: Arc<SourceAnalysis>,
    markdown_math: Option<Arc<crate::markdown_math::MarkdownMath>>,
    registry: Mutex<Option<Arc<SessionControllerRegistry>>>,
    /// Independent owner for non-interactive persistent conversations.
    pub background: Arc<crate::generation::BackgroundManager>,
    generation: generation::GenerationRuntimes,
    accepting: AtomicBool,
    activity: RwLock<()>,
}

impl SessionRuntime {
    /// Validate the provider before updating preferences with or without an initialized workspace.
    pub fn provider_preference(
        &self,
        root: &Path,
        selection: Option<crate::protocol::settings::SetProvider>,
    ) -> Result<Option<String>> {
        if let Some(selected) = selection {
            let provider = selected.provider.as_str();
            self.providers.select(provider)?;
            crate::storage::preferences::host_set(root, "provider", &provider)?;
        }
        Ok(crate::storage::preferences::host_get::<String>(
            root, "provider",
        )?)
    }

    /// Snapshot live plan caches without opening sessions or acquiring broker locks.
    pub async fn plan_cache_counts(&self) -> PlanCacheCounts {
        let mut counts = PlanCacheCounts::default();
        let registry = self.registry.lock().await.clone();
        if let Some(registry) = registry {
            let caches: Vec<_> = registry
                .controller_by_id
                .read()
                .await
                .values()
                .map(|controller| controller.observer.plan_file.analysis.clone())
                .collect();
            for cache in caches {
                cache.account(&mut counts);
            }
        }
        counts
    }

    /// Prepare a repository generation spare while the caller collects its evidence.
    pub async fn prepare_generation(
        &self,
        config: &TextGenerationConfig,
        workspace: &str,
        purpose: crate::provider::TextGeneration,
        request_id: Option<u64>,
    ) {
        if let Ok(_activity) = self.admit().await {
            let _ = self
                .generation
                .prepare(config, workspace, purpose, request_id)
                .await;
        }
    }

    /// Generate isolated text from provider settings without resolving a conversation controller.
    pub async fn generate_text(
        &self,
        config: TextGenerationConfig,
        workspace: &str,
        purpose: crate::provider::TextGeneration,
        input: &str,
        cancellation: crate::generation::CancellationToken,
        request_id: Option<u64>,
    ) -> Result<String> {
        let _activity = self.admit().await?;
        self.generation
            .generate(&config, workspace, purpose, input, cancellation, request_id)
            .await
    }

    /// Analyze outside the presentation lock and publish through the normal visual batch.
    /// Background previews have no live publication channel and still pull their own work.
    fn schedule_syntax(
        &self,
        controller: &Arc<SessionController>,
        presentation: &mut crate::buffer::session::SessionPresentation,
    ) {
        let Some((document, token)) = presentation.reserve_syntax() else {
            return;
        };
        let engine = self.syntax.clone();
        let math = self.markdown_math.clone();
        let repositories = self.repositories.clone();
        let diff = self.diff.clone();
        let owner = Arc::downgrade(controller);
        tokio::spawn(async move {
            let Some(controller) = owner.upgrade() else {
                return;
            };
            let workspace = PathBuf::from(&controller.catalog_request.read().await.workspace);
            let session = controller.observer.session_id().to_owned();
            let publications = controller.publications.clone();
            let presentation = controller.presentation.clone();
            let data_root = controller.data_root.clone();
            drop(controller);
            let result: Result<()> = async {
                loop {
                    let job = {
                        let mut state = presentation.lock().map_err(|_| {
                            crate::error::HarnessError::Poisoned(
                                "session presentation lock poisoned",
                            )
                        })?;
                        if !state.owns_syntax(&token) || owner.strong_count() == 0 {
                            return Ok(());
                        }
                        let Some(job) = state.capture_syntax(&document)? else {
                            // Release before unlocking so a concurrent sync can claim new work.
                            drop(token);
                            return Ok(());
                        };
                        job
                    };
                    let analysis = job
                        .analyze(
                            &engine,
                            Some(&workspace),
                            math.as_deref(),
                            crate::buffer::linked_diff::Reader {
                                root: &data_root,
                                workspace: &workspace,
                                repositories: &repositories,
                                engine: &diff,
                            },
                        )
                        .await?;
                    {
                        let mut state = presentation.lock().map_err(|_| {
                            crate::error::HarnessError::Poisoned(
                                "session presentation lock poisoned",
                            )
                        })?;
                        if !state.owns_syntax(&token) || owner.strong_count() == 0 {
                            return Ok(());
                        }
                        state.apply_syntax(&document, &job, analysis)?;
                        publications.publish(
                            SessionEvent::new(
                                session.clone(),
                                forge_protocol::contract::SessionEventName::DocumentChanged,
                                DocumentChange {
                                    session_id: &session,
                                    revision: state.revision(),
                                },
                            )?,
                            None,
                        )?;
                    }
                    tokio::task::yield_now().await;
                }
            }
            .await;
            if let Err(error) = result {
                let _ = publications.publish(
                    ProviderNotice::error(
                        format!("Transcript highlighting failed: {error:#}"),
                        None,
                    )
                    .event(session),
                    None,
                );
            }
        });
    }

    /// Construct the owner without discovering repositories, opening stores, or launching providers.
    pub fn new(
        source: impl Into<forge_provider_api::registry::ProviderSource>,
        repositories: Arc<RepositoryStore>,
        diff: Arc<DiffEngine>,
        syntax: Arc<SourceAnalysis>,
    ) -> Self {
        let source = source.into();
        Self {
            providers: source.catalog(),
            source: source.clone(),
            check_commands: Arc::new(crate::checks::LocalCheckCommands),
            background: crate::generation::BackgroundManager::new(
                source.clone(),
                Arc::clone(&repositories),
                Arc::clone(&diff),
                Arc::clone(&syntax),
            ),
            repositories,
            diff,
            syntax,
            markdown_math: None,
            registry: Mutex::new(None),
            generation: generation::GenerationRuntimes::new(source),
            accepting: AtomicBool::new(true),
            activity: RwLock::new(()),
        }
    }

    /// Select the executor for configured check commands before opening interactive sessions.
    pub fn with_check_commands(
        mut self,
        executor: Arc<dyn crate::checks::CheckCommandExecutor>,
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

    /// Start the opened conversation's provider without waiting for network initialization.
    pub async fn start_provider_session(
        &self,
        session_id: &str,
        sink: &MessageSender,
    ) -> Result<()> {
        let registry = self.registry().await?;
        let controller = registry.owner(session_id).await?;
        fork_boundary::resume_waiting(&registry, &controller, sink).await?;
        controller.start_provider(sink).await;
        Ok(())
    }

    /// Validate an owned request against the existing controller before preparing its work.
    pub async fn prepare_owner(
        &self,
        session_id: Option<&str>,
        request: &Request,
    ) -> Result<Option<SessionHandle>> {
        use forge_protocol::method_policy::Ownership;

        let _activity = self.admit().await?;
        let policy = forge_protocol::contract::method_policy(&request.method)
            .context("unknown Forge method")?;
        if policy.ownership != Ownership::Required
            || matches!(
                request.method.as_str(),
                "session.active.stop" | "session.active.terminate"
            )
        {
            return Ok(None);
        }
        let session_id = session_id.context("an explicit session_id is required")?;
        let controller = self.registry().await?.owner(session_id).await?;
        if request.method == "session.active.command.apply" {
            let mut command = request.clone();
            command.take_command::<serde::de::IgnoredAny>()?;
            ensure!(
                command::handles_owner_command(&controller, &command)?,
                "unsupported owner task action"
            );
        }
        Ok(Some(SessionHandle(controller)))
    }

    /// Execute a normalized operation with the owner selected before admission.
    pub async fn dispatch(
        &self,
        session_id: Option<String>,
        mut request: Request,
        sink: &MessageSender,
        owner: Option<SessionHandle>,
        question: Option<SessionQuestion>,
        report: ReportResponse,
    ) -> Result<Option<PendingCommandReply<'_>>> {
        if let Some(SessionHandle(controller)) = &owner {
            ensure!(
                !controller.input_stopping.load(Ordering::Acquire),
                SessionOwnerUnavailable::Closing
            );
        }
        if request.method == "session.active.command.status.get" {
            let SessionHandle(controller) =
                owner.context("command status requires a local owner")?;
            command::respond_status(&controller, &request, sink).await?;
            return Ok(None);
        }
        let Some(identity) = request.take_command::<CommandIdentity>()? else {
            return Box::pin(
                self.dispatch_request(session_id, request, sink, owner, question, report),
            )
            .await;
        };
        if cancellation::handles(&request)
            || native_permission::handles(&request)
            || native_settings::handles(&request)
            || compaction::handles(&request)
            || local_configuration::handles(&request)
        {
            identify_operation(&mut request, &identity.id)?;
        }
        let owner_id = session_id
            .as_deref()
            .context("an explicit session_id is required")?;
        let controller = Arc::clone(&owner.as_ref().context("command requires a local owner")?.0);
        if let Some(epoch) = &identity.runtime_epoch {
            ensure!(
                epoch == controller.observer.runtime_epoch(),
                "command belongs to a previous host lifetime"
            );
        }
        if command::handles_owner_command(&controller, &request)? {
            identify_operation(&mut request, &identity.id)?;
            return Box::pin(
                self.dispatch_request(session_id, request, sink, owner, question, report),
            )
            .await;
        }
        let lease = match controller.coordinator.admit(&identity, &request)? {
            CommandAdmission::Recorded(response) => {
                sink.send_response(response).await?;
                return Ok(None);
            }
            CommandAdmission::Pending => {
                sink.send_response(Response::failure(
                    request.id,
                    "outcome_unknown",
                    "The original command is still being reconciled",
                ))
                .await?;
                return Ok(None);
            }
            CommandAdmission::Execute(lease) => lease,
        };
        let coordinator = controller.coordinator.clone();
        let command_id = identity.id.clone();
        let publications = controller.publications.clone();
        let publication_session = owner_id.to_owned();
        let attempt = lease.attempt;
        let request_id = request.id;
        let recorded = sink.observe_responses(move |response| {
            if response.id == request_id {
                coordinator
                    .complete(&command_id, attempt, response)
                    .map_err(std::io::Error::other)?;
                publications
                    .publish(
                        SessionEvent::new(
                            publication_session.clone(),
                            forge_protocol::contract::SessionEventName::CommandCompleted,
                            CommandCompletionNotice {
                                id: &command_id,
                                revision: 0,
                            },
                        )?,
                        None,
                    )
                    .map_err(std::io::Error::other)?;
            }
            Ok(())
        });
        let result = Box::pin(
            self.dispatch_request(session_id, request, &recorded, owner, question, report),
        )
        .await;
        if let Err(error) = &result {
            let code = if matches!(
                error.kind(),
                crate::error::HarnessError::RequestNotAdmitted(_)
            ) {
                "not_admitted"
            } else {
                "outcome_unknown"
            };
            controller.coordinator.complete(
                &identity.id,
                attempt,
                &Response::failure(request_id, code, crate::storage::error_message(error)),
            )?;
            controller.publications.publish(
                SessionEvent::new(
                    controller.observer.session_id().into(),
                    forge_protocol::contract::SessionEventName::CommandCompleted,
                    CommandCompletionNotice {
                        id: &identity.id,
                        revision: 0,
                    },
                )?,
                None,
            )?;
        }
        drop(lease);
        result
    }

    async fn admit_initialized(
        &self,
        sink: &MessageSender,
    ) -> Result<(RwLockReadGuard<'_, ()>, Arc<SessionControllerRegistry>)> {
        let activity = self.admit().await?;
        let registry = self.registry().await?;
        registry.runtime.lsp.attach(sink.clone());
        Ok((activity, registry))
    }

    async fn dispatch_request(
        &self,
        session_id: Option<String>,
        mut request: Request,
        sink: &MessageSender,
        owner: Option<SessionHandle>,
        question: Option<SessionQuestion>,
        report: ReportResponse,
    ) -> Result<Option<PendingCommandReply<'_>>> {
        let method = RuntimeMethod::decode(&request.method)?;
        let (_activity, registry) = self.admit_initialized(sink).await?;
        if shared::handles(method) {
            shared::dispatch(self, registry, session_id, request, sink, report).await?;
            return Ok(None);
        }
        let session_id = session_id.context("an explicit session_id is required")?;
        // Normalization rewrites `session.active.plan.accept` into the `execute` owner command,
        // so acceptance from PlanReview is recognized by its review document. Without
        // this capture the command carries no reviewed digest and would accept
        // whichever revision is latest instead of the one the user reviewed.
        #[derive(Deserialize)]
        struct ReviewSelection {
            #[serde(rename = "review")]
            _review: serde::de::IgnoredAny,
        }
        let reviewed_execute = method == RuntimeMethod::SessionCommandApply
            && requested_action(&request) == Some("execute")
            && request.decode_params::<ReviewSelection>().is_ok();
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
            let controller = &owner
                .as_ref()
                .context("plan review requires a local owner")?
                .0;
            if !task_state::normalize_review_retry(controller, &mut request).await? {
                let ReviewRequest { review } = request
                    .decode_params()
                    .context("plan review submission requires an object")?;
                request.detach_review();
                if let Some(input) = review {
                    #[derive(Deserialize)]
                    struct Draft {
                        #[serde(default, deserialize_with = "supplied")]
                        draft_annotation: Option<Vec<crate::plan::ReviewAnnotation>>,
                        #[serde(default, deserialize_with = "advisory")]
                        draft_source_digest: Option<String>,
                    }
                    let draft: Draft = request.decode_params()?;
                    if let Some(annotation) = draft.draft_annotation {
                        let digest = draft
                            .draft_source_digest
                            .context("plan annotation capture requires its saved source digest")?;
                        controller.plan_review.save_annotations(
                            &input.document,
                            &digest,
                            annotation,
                        )?;
                        request.discard_review_draft();
                    }
                    let review_document = matches!(
                        method,
                        RuntimeMethod::SessionPlanEntityRename
                            | RuntimeMethod::SessionPlanTestDelete
                            | RuntimeMethod::SessionPlanCheckUpdate
                    )
                    .then(|| input.document.clone());
                    let captured = controller.plan_review.submission(input)?;
                    // Acceptance carries only the identity. Comments remain draft annotations.
                    let source = forge_protocol::message::ReviewSource::Editor;
                    if reviewed_execute {
                        #[derive(serde::Serialize)]
                        struct ReviewedPlan {
                            plan_id: String,
                            digest: String,
                        }
                        request.bind_review(
                            ReviewedCommand {
                                review_document,
                                selection: ReviewedPlan {
                                    plan_id: captured.plan_id,
                                    digest: captured.digest,
                                },
                            },
                            source,
                        )?
                    } else {
                        request.bind_review(
                            ReviewedCommand {
                                review_document,
                                selection: captured,
                            },
                            source,
                        )?
                    };
                }
            }
        }
        let request_id = request.id;
        let mut admission = None;
        let result = Box::pin(dispatch_session(
            registry,
            session_id,
            request,
            method,
            sink,
            &self.syntax,
            RequestAdmission {
                owner,
                execution: &mut admission,
                question,
            },
        ))
        .await;
        Ok(result?.map(|reply| PendingCommandReply {
            _activity,
            request_id,
            reply,
        }))
    }

    /// Close each session owner and retain all effect handles until collection and dispatch finish.
    /// A deadline leaves the registry and unfinished joins available for a later shutdown attempt.
    ///
    /// Background generation owns separate runtimes, so it shuts down concurrently with the
    /// sessions under the same deadline. A slow or failed Background task must not skip closing
    /// session owners, provider runtimes, and leases.
    pub async fn shutdown(&self, deadline: Duration) -> Result<()> {
        self.accepting.store(false, Ordering::Release);
        let (background, sessions, generation) = tokio::join!(
            async {
                tokio::time::timeout(deadline, self.background.shutdown())
                    .await
                    .context("Background shutdown timed out")?
            },
            self.shutdown_sessions(deadline),
            async {
                tokio::time::timeout(deadline, self.generation.shutdown())
                    .await
                    .context("Repository generation shutdown timed out")?
            },
        );
        let result = match (background, sessions) {
            (Ok(()), sessions) => sessions,
            (Err(background), Ok(())) => Err(background),
            (Err(background), Err(sessions)) => {
                Err(sessions.context(format!("Background shutdown also failed: {background:#}")))
            }
        };
        match (result, generation) {
            (Ok(()), generation) => generation,
            (Err(error), Ok(())) => Err(error),
            (Err(error), Err(generation)) => Err(error.context(format!(
                "Repository generation shutdown also failed: {generation:#}"
            ))),
        }
    }

    /// Quiesce every session owner, then release provider runtimes, presentations, and leases.
    async fn shutdown_sessions(&self, deadline: Duration) -> Result<()> {
        tokio::time::timeout(deadline, async {
            let registry = self.registry.lock().await.clone();
            if let Some(registry) = &registry {
                registry.fork_wait_shutdown.send_replace(true);
                registry.runtime.lsp.close();
                let controllers: Vec<_> = registry
                    .controller_by_id
                    .read()
                    .await
                    .values()
                    .cloned()
                    .collect();
                for controller in &controllers {
                    controller.input_stopping.store(true, Ordering::Release);
                    controller.coordinator.submissions.changed.notify_one();
                    controller.stop_inherited_model_resolution();
                    controller.plan_review.close_all()?;
                    controller.exchange_owner.close().await;
                }
                for controller in &controllers {
                    controller.finish_exchange_owner().await?;
                    // Retire unclaimed fixture holds only after the owner has recorded and
                    // collected its shutdown stop. Cancelling them first fabricates a native
                    // interruption before that stop has an owning invocation.
                    if let Some(control) = controller.provider_handle().mock_response_control() {
                        control
                            .cancel_session(controller.observer.session_id())
                            .await?;
                    }
                    controller.finish_prompt_workers().await?;
                    let mut startup = controller.provider_startup.lock().await;
                    if let Some(task) = startup.as_mut() {
                        task.await
                            .context("provider startup failed during shutdown")?;
                        startup.take();
                    }
                    let mut input = controller.input_task.lock().await;
                    if let Some(task) = input.as_mut() {
                        task.await.context("input worker shutdown failed")?;
                        input.take();
                    }
                    for subscription in [&controller.timeout_task, &controller.agent_task] {
                        let mut subscription = subscription.lock().await;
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
            let mut owner = self.registry.lock().await;
            if let Some(registry) = owner.as_ref() {
                // Every admitted request has finished, so none can retain the connection again.
                registry.release_client_sink();
                let mut forks = registry.fork_task.lock().await;
                while let Some(result) = forks.join_next().await {
                    result.context("Harness provider fork task failed")?;
                }
                let controllers: Vec<_> = registry
                    .controller_by_id
                    .read()
                    .await
                    .values()
                    .cloned()
                    .collect();
                for controller in &controllers {
                    controller.input_stopping.store(true, Ordering::Release);
                    controller.coordinator.submissions.changed.notify_one();
                    controller.finish_exchange_owner().await?;
                    controller.finish_prompt_workers().await?;
                }
                registry
                    .runtime
                    .shutdown()
                    .await
                    .context("collect Harness provider runtime")?;
                for controller in controllers {
                    controller.finish_session_events().await?;
                    controller
                        .presentation
                        .lock()
                        .map_err(|_| {
                            crate::error::HarnessError::Poisoned(
                                "session presentation lock poisoned",
                            )
                        })?
                        .close_all()?;
                    controller.broker.lock().await.release_lease()?;
                }
                let trace = registry.runtime.trace();
                tokio::task::spawn_blocking(move || trace.close())
                    .await
                    .context("collect Harness trace writer")??;
            }
            owner.take();
            Ok(())
        })
        .await
        .context("Harness shutdown deadline expired before session owners quiesced")?
    }

    async fn admit(&self) -> Result<RwLockReadGuard<'_, ()>> {
        ensure!(
            self.accepting.load(Ordering::Acquire),
            "Harness service is closed"
        );
        let activity = self.activity.read().await;
        ensure!(
            self.accepting.load(Ordering::Acquire),
            "Harness service is closed"
        );
        Ok(activity)
    }

    async fn registry(&self) -> Result<Arc<SessionControllerRegistry>> {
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
        crate::storage::layout::prepare(PathBuf::from(&initialize.data_root).as_path())?;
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
            let providers = self.source.clone();
            let repositories = Arc::clone(&self.repositories);
            let diff = Arc::clone(&self.diff);
            let syntax = Arc::clone(&self.syntax);
            let check_commands = self.check_commands.clone();
            tokio::task::spawn_blocking(move || {
                BrokerRuntime::initialize(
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
        startup_timing.runtime_ready_ms = startup_started.elapsed().as_secs_f64() * 1000.0;
        if let Some(root) = &initialize.config_dir {
            crate::settings::SettingsStore::open(PathBuf::from(&initialize.data_root).as_path())?
                .configure_catalog(PathBuf::from(root).as_path())?;
        }
        startup_timing.settings_catalog_ms = startup_started.elapsed().as_secs_f64() * 1000.0;
        if mode == InitializationMode::Services {
            *harness = Some(SessionControllerRegistry::new(None, runtime, initialize));
            return Ok(InitializationReply::Services(Initialization {
                initialized: true,
                startup_timing: Some(StartupTiming {
                    phases: startup_timing,
                    broker: None,
                }),
            }));
        }
        // Services-only initialization may already have resolved sessions in this registry, each
        // holding its session lock. Selecting one of them adopts its live controller, because a
        // second broker would collide with this process's own lock.
        let existing = harness.clone();
        let force_new_session = initialize.new_session_name.is_some();
        let mut adopted = match (&existing, &initialize.session_id) {
            (Some(registry), Some(session_id)) if !force_new_session => registry
                .controller_by_id
                .read()
                .await
                .get(session_id)
                .cloned(),
            _ => None,
        };
        let mut broker_timing = None;
        if adopted.is_none() {
            let startup_request = initialize.clone();
            let startup_runtime = runtime.clone();
            let broker = tokio::task::spawn_blocking(move || {
                HarnessBroker::initialize_with_runtime(startup_request, startup_runtime)
            })
            .await
            .context("Harness session startup worker failed")?;
            match broker {
                Ok(mut broker) => {
                    broker_timing = Some(std::mem::take(&mut broker.startup_timing));
                    adopted = Some(SessionController::new(broker).await?);
                }
                Err(error) => {
                    // The default selection can pick a session this registry already owns.
                    let owned = match (&existing, error.kind()) {
                        (
                            Some(registry),
                            crate::error::HarnessError::SessionLeaseConflict(conflict),
                        ) => registry
                            .controller_by_id
                            .read()
                            .await
                            .get(&conflict.session_id)
                            .cloned(),
                        _ => None,
                    };
                    adopted = Some(owned.ok_or(error)?);
                }
            }
        }
        let controller = adopted.expect("session selection produced a controller");
        startup_timing.broker_ready_ms = Some(startup_started.elapsed().as_secs_f64() * 1000.0);
        let snapshot = controller.observer.client_snapshot()?;
        // Detect serialization failures before registering the owner or consuming the reset
        // notice. Reuse these fields so snapshot_serialized_ms measures the actual response.
        let serialized_snapshot = serde_json::to_value(&snapshot)?;
        let data_root = PathBuf::from(&initialize.data_root);
        startup_timing.snapshot_serialized_ms =
            Some(startup_started.elapsed().as_secs_f64() * 1000.0);
        match &existing {
            // Keep every live controller; replacing the registry would drop their owners.
            Some(registry) => {
                registry
                    .controller_by_id
                    .write()
                    .await
                    .entry(snapshot.session.id.clone())
                    .or_insert(controller);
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
                *harness = Some(SessionControllerRegistry::new(
                    Some((snapshot.session.id.clone(), controller)),
                    runtime,
                    initialize,
                ));
            }
        }
        startup_timing.controller_ready_ms = Some(startup_started.elapsed().as_secs_f64() * 1000.0);
        // The session is registered, so no later failure can discard a notice this start took.
        // A failed take leaves the session usable and the notice pending for the next start.
        let storage_notice =
            crate::storage::layout::take_reset_notice(&data_root).unwrap_or_default();
        Ok(InitializationReply::Session(StartedSession {
            snapshot: serialized_snapshot,
            startup_timing: StartupTiming {
                phases: startup_timing,
                broker: Some(broker_timing),
            },
            storage_notice,
        }))
    }
}

/// Owns one session's serialized state machine and out-of-band control lanes.
struct SessionController {
    publications: Arc<crate::exchange::SessionPublications>,
    prompt_workers: Mutex<prompt::PromptWorkers>,
    questions: Arc<crate::question::QuestionController>,
    provider_startup: Mutex<Option<provider_lifecycle::ProviderStartupTask>>,
    provider_startup_error:
        std::sync::Mutex<Option<crate::exchange::provider_lifecycle::ProviderLifecycleFailure>>,
    /// Retain the one background check of the inherited model settings against the catalog.
    inherited_model_resolution: std::sync::Mutex<Option<tokio::task::JoinHandle<()>>>,
    goal_max_turns: u32,
    task_controller: Arc<crate::task::SessionTaskController>,
    coordinator: Arc<SessionCoordinator>,
    submission_store: Arc<crate::provider::submission::SubmissionStore>,
    input_task: Mutex<Option<tokio::task::JoinHandle<()>>>,
    input_stopping: AtomicBool,
    /// Serialize shutdown of this controller with deletion and other stop requests.
    stop_request: Mutex<()>,
    /// Escalate shutdown of this controller without touching another runtime epoch.
    termination: tokio_util::sync::CancellationToken,
    /// Notify the caller when collection stops making progress and needs an explicit retry.
    shutdown_failure: tokio::sync::watch::Sender<Option<String>>,
    /// Ready is terminal for this session's native fork. Ordinary input reads it without the broker.
    provider_fork_ready: AtomicBool,
    /// Name the automatic plan acceptance whose stop was last reported, so input admission
    /// reports a journaled acceptance it will not resubmit once rather than on every pass.
    stopped_plan_acceptance: std::sync::Mutex<Option<String>>,
    data_root: PathBuf,
    observer: Arc<crate::broker::BrokerObserver>,
    timeout_task: Mutex<Option<tokio::task::JoinHandle<()>>>,
    agent_task: Mutex<Option<tokio::task::JoinHandle<()>>>,
    agent_coordinator: Arc<crate::agent::AgentCoordinator>,
    checks: Arc<crate::checks::CheckSupervisor>,
    agent_provider_factory: crate::agent::AgentProviderFactory,
    parent_input: crate::provider::SteeringLane,
    session_event_task: Mutex<Option<provider_lifecycle::SessionObservationTask>>,
    plan_review: Arc<crate::plan::review_document::PlanReviewStore>,
    /// Serialize lookup, fork creation, and answer turns within each saved annotation chain.
    broker: Arc<Mutex<HarnessBroker>>,
    exchange_owner: crate::exchange::ExchangeOwner,
    exchange_task: Mutex<Option<tokio::task::JoinHandle<()>>>,
    presentation: Arc<std::sync::Mutex<crate::buffer::session::SessionPresentation>>,
    cancellation: Arc<TurnCancellation>,
    provider: Arc<std::sync::RwLock<Arc<crate::provider::Provider>>>,
    provider_lane: Arc<tokio::sync::RwLock<()>>,
    catalog_request: Arc<RwLock<crate::provider::ProviderCatalogRequest>>,
    mcp_revision: Arc<AtomicU64>,
    permission: Arc<crate::provider::approval::PermissionCoordinator>,
}

impl SessionController {
    /// Route document changes through the session's visual publication queue.
    async fn publish_request_event(&self, event: SessionEvent, sink: &MessageSender) -> Result<()> {
        if event.event == "document_changed" && event.session_id == self.observer.session_id() {
            self.publications.publish(event, None)?;
        } else {
            sink.send_event(event).await?;
        }
        Ok(())
    }

    /// Snapshot the current provider without retaining the generation lock across I/O.
    fn provider_handle(&self) -> Arc<crate::provider::Provider> {
        self.provider
            .read()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .clone()
    }

    /// Gate dependent provider requests on completed, successful initialization.
    async fn provider_ready(&self) -> bool {
        self.provider_startup
            .lock()
            .await
            .as_ref()
            .is_some_and(|startup| startup.is_finished())
            && self
                .provider_startup_error
                .lock()
                .expect("provider startup state poisoned")
                .is_none()
    }

    async fn background_terminals(
        &self,
    ) -> Result<crate::provider::terminal_status::BackgroundTerminalStatus> {
        let pending = || {
            crate::provider::terminal_status::BackgroundTerminalStatus::pending_startup(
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
        let Ok(generation) = self.provider_lane.clone().try_read_owned() else {
            return Ok(pending());
        };
        if !self.provider_ready().await {
            return Ok(pending());
        }
        let request = self.catalog_request.read().await.clone();
        let revision = self.mcp_revision.load(Ordering::Acquire);
        let provider = self.provider_handle();
        let observed = provider.clone();
        let mut query = tokio::spawn(async move {
            // A caller timeout detaches this task; the generation remains leased until actual completion.
            let _generation = generation;
            observed.terminal_list(request).await
        });
        let result = tokio::time::timeout(Duration::from_secs(8), &mut query)
            .await
            .context("background terminal query timed out")
            .and_then(|result| result.context("background terminal query task failed"));
        if revision != self.mcp_revision.load(Ordering::Acquire)
            || !Arc::ptr_eq(&provider, &self.provider_handle())
            || !self.provider_ready().await
        {
            return Ok(pending());
        }
        Ok(crate::provider::terminal_status::BackgroundTerminalStatus::from_inventory(result??))
    }

    /// Build one independently serialized controller from a durable broker session.
    fn new(broker: HarnessBroker) -> impl std::future::Future<Output = Result<Arc<Self>>> {
        Box::pin(Self::start(broker))
    }

    /// Start the exchange owner with its check collection state.
    async fn start(mut broker: HarnessBroker) -> Result<Arc<Self>> {
        let check_runs = crate::checks::owner::CheckOwnerRuns::new(broker.checks());
        let observer = broker.observer();
        // The inherited model settings are checked against the catalog after the open, in
        // `resolve_inherited_model_settings`, because a slow model list must not hold the open.
        observer.publish_client_snapshot(&broker)?;
        let catalog_request = broker.provider_catalog_request()?;
        let store = crate::storage::HistoryReader::current(&broker.data_root)?;
        for plan in store.list_plan(observer.session_id())? {
            observer.plan_file.reconcile_plan_artifacts(&plan)?;
            if matches!(
                plan.state,
                crate::plan::PlanState::Generating
                    | crate::plan::PlanState::Revising
                    | crate::plan::PlanState::AwaitingInput
                    | crate::plan::PlanState::AwaitingReview
            ) {
                observer
                    .plan_file
                    .restore_baseline_copies(&plan.session_id, &plan.id)?;
            }
        }

        let input = observer.input.clone();
        broker.input_wakeup = Some(input.changed.clone());
        let history = broker.history_writer.clone();
        let pending = broker.pending.clone();
        let (exchange_owner, exchange_driver) = crate::exchange::ExchangeOwner::channel(
            &broker.data_root,
            &catalog_request.harness_session_id,
        )?;
        broker.question_events = Some(exchange_owner.question_events());
        let publications = Arc::new(crate::exchange::SessionPublications::new(
            &catalog_request.harness_session_id,
        )?);
        broker
            .presentation()
            .lock()
            .map_err(|_| {
                crate::error::HarnessError::Poisoned("session presentation lock poisoned")
            })?
            .enable_document_batching();
        let controller = Arc::new(Self {
            publications,
            prompt_workers: Mutex::new(prompt::PromptWorkers::default()),
            questions: broker.questions.clone(),
            provider_startup: Mutex::new(None),
            provider_startup_error: std::sync::Mutex::new(None),
            inherited_model_resolution: std::sync::Mutex::new(None),
            stopped_plan_acceptance: std::sync::Mutex::new(None),
            task_controller: broker.task_controller.clone(),
            goal_max_turns: broker.goal_max_turns,
            coordinator: SessionCoordinator::new(input),
            submission_store: broker.submission_store.clone(),
            input_task: Mutex::new(None),
            input_stopping: AtomicBool::new(false),
            stop_request: Mutex::new(()),
            termination: tokio_util::sync::CancellationToken::new(),
            shutdown_failure: tokio::sync::watch::Sender::new(None),
            provider_fork_ready: AtomicBool::new(matches!(
                broker.provider_fork_state(),
                ProviderForkState::Ready
            )),
            data_root: broker.data_root.clone(),
            observer,
            timeout_task: Mutex::new(None),
            agent_task: Mutex::new(None),
            agent_coordinator: broker.agent_coordinator(),
            checks: broker.checks(),
            agent_provider_factory: broker.agent_provider_factory.clone(),
            parent_input: broker.parent_input.clone(),
            session_event_task: Mutex::new(None),
            plan_review: Arc::clone(&broker.plan_review),
            presentation: broker.presentation(),
            cancellation: broker.turn_cancellation(),
            provider: Arc::new(std::sync::RwLock::new(broker.provider_handle())),
            provider_lane: Arc::new(tokio::sync::RwLock::new(())),
            catalog_request: Arc::new(RwLock::new(catalog_request)),
            mcp_revision: Arc::new(AtomicU64::new(0)),
            permission: broker.permission_coordinator(),
            broker: Arc::new(Mutex::new(broker)),
            exchange_owner,
            exchange_task: Mutex::new(None),
        });
        let task = tokio::spawn(exchange_driver.run(
            controller.broker.clone(),
            controller.observer.session_id().to_owned(),
            crate::exchange::OwnerServices {
                termination: controller.termination.clone(),
                shutdown_failure: controller.shutdown_failure.clone(),
                provider_lifecycle: controller.provider_lifecycle(),
                publications: controller.publications.clone(),
                input: controller.coordinator.submissions.clone(),
                pending,
                submissions: controller.submission_store.clone(),
                provider: controller.provider.clone(),
                provider_lane: controller.provider_lane.clone(),
                catalog: controller.catalog_request.clone(),
                resource_revision: controller.mcp_revision.clone(),
                root: controller.data_root.clone(),
                history,
                tasks: controller.task_controller.clone(),
                questions: controller.questions.clone(),
                observer: controller.observer.clone(),
                presentation: controller.presentation.clone(),
                execution: controller.coordinator.execution.clone(),
                control: controller.coordinator.control.clone(),
                cancellation: controller.cancellation.clone(),
                permissions: controller.permission.clone(),
                children: controller.agent_coordinator.clone(),
                checks: controller.checks.clone(),
                goal_max_turns: controller.goal_max_turns,
            },
            check_runs,
        ));
        *controller
            .exchange_task
            .try_lock()
            .expect("new controller has no exchange-task waiter") = Some(task);
        Ok(controller)
    }

    /// Drain the persistent transition owner before releasing its broker lease.
    /// Get whether the owner has failed for good and refuses all execution.
    fn execution_failed(&self) -> bool {
        self.observer
            .activity
            .read()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .phase
            == crate::exchange::ActivityPhase::Unavailable
    }

    /// Stop a failed owner and release its session, so a fresh controller can resume it.
    ///
    /// A failed owner never executes again, so its shutdown commits nothing: the exchange task is
    /// aborted rather than closed, which drops the broker lock and every resource it retained, and
    /// storage keeps the transcript and input queue as last committed. Retirement of the provider
    /// binding is retried `FAILED_OWNER_RETIREMENT_ATTEMPTS` times, each bounded by
    /// `FAILED_OWNER_STOP_BOUND`; when none succeeds the binding is force-terminated, so the
    /// replacement controller never shares the native conversation with a live old binding.
    ///
    /// Only a binding that could be neither retired nor terminated fails the stop. A lease that
    /// cannot be released is reported and left to the replacement, which takes over a lease this
    /// client holds once the old broker drops its runtime lock.
    async fn stop_failed_owner(&self) -> Result<()> {
        let session_id = self.observer.session_id().to_owned();
        let mut failure = None;
        if let Some(mut startup) = self.provider_startup.lock().await.take() {
            match tokio::time::timeout(FAILED_OWNER_STOP_BOUND, &mut startup.task).await {
                Ok(Ok(())) => {
                    if let Some(error) = startup.failure() {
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
        self.stop_inherited_model_resolution();
        self.input_stopping.store(true, Ordering::Release);
        self.coordinator.submissions.changed.notify_one();
        if let Err(error) = self.plan_review.close_all() {
            retain_shutdown_failure(&mut failure, error);
        }
        if let Some(task) = self.exchange_task.lock().await.take() {
            task.abort();
            if let Err(error) = task.await
                && !error.is_cancelled()
            {
                retain_shutdown_failure(
                    &mut failure,
                    crate::error::HarnessError::from(error)
                        .context("failed exchange owner did not stop before reopening"),
                );
            }
        }
        match tokio::time::timeout(FAILED_OWNER_STOP_BOUND, self.finish_prompt_workers()).await {
            Ok(Ok(())) => {}
            Ok(Err(error)) => retain_shutdown_failure(&mut failure, error),
            Err(error) => retain_shutdown_failure(
                &mut failure,
                crate::error::HarnessError::from(error)
                    .context("prompt workers did not stop before reopening"),
            ),
        }
        match tokio::time::timeout(
            FAILED_OWNER_STOP_BOUND,
            self.stop_session_tasks("before reopening"),
        )
        .await
        {
            Ok(Ok(())) => {}
            Ok(Err(error)) => retain_shutdown_failure(&mut failure, error),
            Err(error) => retain_shutdown_failure(
                &mut failure,
                crate::error::HarnessError::from(error)
                    .context("session tasks did not stop before reopening"),
            ),
        }
        let owner = crate::provider::ThreadOwner::root(&session_id);
        let registry = self.broker.lock().await.execution_registry();
        let mut retired = false;
        let mut retirement_failure = None;
        for _ in 1..=FAILED_OWNER_RETIREMENT_ATTEMPTS {
            match tokio::time::timeout(FAILED_OWNER_STOP_BOUND, registry.forget(&owner)).await {
                Ok(Ok(())) => {
                    retired = true;
                    break;
                }
                Ok(Err(error)) => retain_shutdown_failure(&mut retirement_failure, error),
                Err(error) => retain_shutdown_failure(
                    &mut retirement_failure,
                    crate::error::HarnessError::from(error)
                        .context("provider binding retirement attempt expired"),
                ),
            }
        }
        if !retired {
            match tokio::time::timeout(FAILED_OWNER_STOP_BOUND, registry.terminate(&owner)).await {
                Ok(Ok(())) => {}
                Ok(Err(error)) => retain_shutdown_failure(
                    &mut failure,
                    crate::error::HarnessError::from(error)
                        .context("terminate the failed provider binding"),
                ),
                Err(error) => retain_shutdown_failure(
                    &mut failure,
                    crate::error::HarnessError::from(error)
                        .context("the failed provider binding did not terminate in time"),
                ),
            }
        }
        if let Some(error) = retirement_failure {
            retain_shutdown_failure(&mut failure, error);
        }
        match self.presentation.lock() {
            Ok(mut presentation) => {
                if let Err(error) = presentation.close_all() {
                    retain_shutdown_failure(&mut failure, error);
                }
            }
            Err(_) => retain_shutdown_failure(
                &mut failure,
                crate::error::HarnessError::Poisoned("session presentation lock poisoned"),
            ),
        }
        if let Err(error) = self.broker.lock().await.release_lease() {
            retain_shutdown_failure(&mut failure, error);
        }
        self.coordinator.execution.close();
        self.coordinator.control.close();
        match failure {
            Some(error) => Err(error),
            None => Ok(()),
        }
    }

    /// Join the input worker and stop the session's subscriptions and observation listener.
    ///
    /// The caller has marked input as stopping and collected the exchange owner, so the input
    /// worker ends by itself. The listeners have no work to finish and are aborted. `stage`
    /// names the caller's purpose in each failure, such as "before deletion".
    async fn stop_session_tasks(&self, stage: &str) -> Result<()> {
        let mut failure = None;
        {
            let mut input = self.input_task.lock().await;
            if let Some(task) = input.as_mut() {
                if let Err(error) = task
                    .await
                    .with_context(|| format!("input worker failed {stage}"))
                {
                    retain_shutdown_failure(&mut failure, error);
                }
                input.take();
            }
        }
        for subscription in [&self.timeout_task, &self.agent_task] {
            let mut slot = subscription.lock().await;
            if let Some(task) = slot.as_mut() {
                task.abort();
                if let Err(error) = task.await
                    && !error.is_cancelled()
                {
                    retain_shutdown_failure(
                        &mut failure,
                        crate::error::HarnessError::from(error)
                            .context(format!("session subscription failed {stage}")),
                    );
                }
                slot.take();
            }
        }
        let mut observation = self.session_event_task.lock().await;
        if let Some(task) = observation.as_mut() {
            task.abort();
            match task.await {
                Ok(Ok(())) => {}
                Ok(Err(error)) => retain_shutdown_failure(
                    &mut failure,
                    error.context(format!("session observation failed {stage}")),
                ),
                Err(error) if error.is_cancelled() => {}
                Err(error) => retain_shutdown_failure(
                    &mut failure,
                    crate::error::HarnessError::from(error)
                        .context(format!("session observation failed {stage}")),
                ),
            }
            observation.take();
        }
        match failure {
            Some(error) => Err(error),
            None => Ok(()),
        }
    }

    async fn finish_exchange_owner(&self) -> Result<()> {
        let mut task = self.exchange_task.lock().await;
        if let Some(pending) = task.as_mut() {
            let mut failures = self.shutdown_failure.subscribe();
            self.exchange_owner.close().await;
            tokio::select! {
                result = &mut *pending => {
                    task.take();
                    result.context("exchange owner failed during shutdown")?;
                }
                _ = failures.changed() => {
                    let failure = failures.borrow_and_update().clone();
                    return Err(crate::HarnessError::Rejected(failure.context("session shutdown lost its result")?));
                }
            }
        }
        Ok(())
    }

    /// Await owner-controlled recovery, then retain the replacement observation listener.
    async fn recover_session_events(self: &Arc<Self>, message_sink: &MessageSender) -> Result<()> {
        let selected = self.observer.session_events();
        if !selected.is_closed() && !self.task_controller.configuration_is_uncertain() {
            return Ok(());
        }
        self.exchange_owner.recover_observation(selected).await?;
        self.attach_session_events(message_sink).await
    }

    /// Request owner-controlled recovery for an input the owner will queue, without waiting.
    ///
    /// The input reaches the owner's durable queue while the provider recovers, so a prompt
    /// sent during a stop's cleanup or a restart is never held outside the owner, where an
    /// editor exit would lose it and where it would block the requests behind it. The owner
    /// starts no delivery until the recovery ends, and a failed recovery leaves the input
    /// queued beside the reported cause.
    async fn recover_session_events_for_queued_input(
        self: &Arc<Self>,
        message_sink: &MessageSender,
    ) -> Result<()> {
        let selected = self.observer.session_events();
        if !selected.is_closed() && !self.task_controller.configuration_is_uncertain() {
            return Ok(());
        }
        let recovery = self
            .exchange_owner
            .request_observation_recovery(selected)
            .await?;
        let controller = self.clone();
        let message_sink = message_sink.clone();
        tokio::spawn(async move {
            let attached = match recovery.await {
                Ok(()) => controller.attach_session_events(&message_sink).await,
                Err(error) => Err(error.into()),
            };
            let _ = attached;
        });
        Ok(())
    }

    async fn attach_timeout(self: &Arc<Self>, _message_sink: &MessageSender) -> Result<()> {
        let mut task = self.timeout_task.lock().await;
        if task.is_some() {
            return Ok(());
        }
        let mut schedule = self.observer.input_schedule.subscribe();
        let owner = crate::provider::ThreadOwner::root(
            self.catalog_request.read().await.harness_session_id.clone(),
        );
        let mut feedback = self.permission.subscribe_timeout_feedback(&owner)?;
        let mut cancellation = self.cancellation.subscribe();
        let controller = Arc::downgrade(self);
        *task = Some(tokio::spawn(async move {
            let mut attempted = None;
            loop {
                let current = schedule.borrow_and_update().clone();
                let pending_feedback = *feedback.borrow_and_update();
                let cancelled = *cancellation.borrow_and_update();
                let identity = (current.revision, pending_feedback);
                let ready = async {
                    if cancelled || attempted == Some(identity) {
                        return std::future::pending::<()>().await;
                    }
                    if current.approval_allowed && pending_feedback {
                        return;
                    }
                    if let Some(mut deadline) = current.deadline.clone() {
                        tokio::time::sleep_until(deadline.instant(0)).await;
                    } else {
                        std::future::pending::<()>().await;
                    }
                };
                tokio::select! {
                    biased;
                    changed = schedule.changed() => { if changed.is_err() { return; } continue; }
                    changed = feedback.changed() => { if changed.is_err() { return; } attempted = None; continue; }
                    changed = cancellation.changed() => {
                        // `TurnCancellation::arm` installs a fresh signal for every invocation and
                        // closes the one this watcher observed, so a closed signal means a new
                        // turn began, not that the session ended. Follow the current invocation.
                        if changed.is_err() {
                            let Some(controller) = controller.upgrade() else {
                                return;
                            };
                            cancellation = controller.cancellation.subscribe();
                        }
                        attempted = None;
                        continue;
                    }
                    () = ready => {}
                }
                let Some(controller) = controller.upgrade() else {
                    return;
                };
                attempted = Some(identity);
                if controller
                    .exchange_owner
                    .approval_timeout(current.revision)
                    .await
                    .is_err()
                {
                    return;
                }
            }
        }));
        Ok(())
    }

    async fn attach_agents(self: &Arc<Self>, message_sink: &MessageSender) -> Result<()> {
        let mut task = self.agent_task.lock().await;
        if task.is_some() {
            return Ok(());
        }
        let mut revision = self.agent_coordinator.subscribe();
        let controller = Arc::downgrade(self);
        let message_sink = message_sink.clone();
        *task = Some(tokio::spawn(async move {
            loop {
                let Some(controller) = controller.upgrade() else {
                    return;
                };
                // Take the broker for one command at a time, so session requests and root event
                // intake can run between commands instead of waiting for the whole queue.
                let mut event = Vec::new();
                let drained = controller
                    .broker
                    .lock()
                    .await
                    .drain_next_agent_command(None, &mut event)
                    .await;
                drop(controller);
                for event in event {
                    if message_sink.send_event(event).await.is_err() {
                        return;
                    }
                }
                if drained {
                    continue;
                }
                if revision.changed().await.is_err() {
                    return;
                }
            }
        }));
        Ok(())
    }
}

fn retain_shutdown_failure(
    failure: &mut Option<crate::error::HarnessError>,
    secondary: impl Into<crate::error::HarnessError>,
) {
    let secondary = secondary.into();
    *failure = Some(match failure.take() {
        Some(primary) => primary.with_secondary(secondary),
        None => secondary,
    });
}

impl Drop for SessionController {
    fn drop(&mut self) {
        if let Some(task) = self.provider_startup.get_mut().take() {
            task.task.abort();
        }
        self.input_stopping.store(true, Ordering::Release);
        self.coordinator.submissions.changed.notify_one();
        if let Some(task) = self.timeout_task.get_mut().take() {
            task.abort();
        }
        if let Some(task) = self.agent_task.get_mut().take() {
            task.abort();
        }
        if let Some(task) = self.session_event_task.get_mut().take() {
            task.abort();
        }
    }
}

/// Stores live session controllers for one persistent broker process.
struct SessionControllerRegistry {
    controller_by_id: RwLock<HashMap<String, Arc<SessionController>>>,
    /// Epochs fenced by an explicit stop. Access under the controller map lock.
    stopped_epoch_by_id: std::sync::Mutex<HashMap<String, String>>,
    /// Serialize replacing failed owners, so concurrent resumes stop one controller once.
    reopen: Mutex<()>,
    /// Serialize lookup and creation of a discussion reservation.
    thread_open: Mutex<()>,
    provider_fork_by_id: RwLock<HashMap<String, Arc<ProviderForkGate>>>,
    fork_task: Mutex<JoinSet<()>>,
    /// Release source-turn waits before shutdown waits for request activity.
    fork_wait_shutdown: tokio::sync::watch::Sender<bool>,
    /// The editor connection, retained from requests so work no request started, such as a
    /// message one session sends another, can publish the events it causes.
    client_sink: std::sync::Mutex<Option<MessageSender>>,
    runtime: Arc<BrokerRuntime>,
    initialize: InitializeRequest,
    /// Set once by the first full initialization, which may follow services-only initialization.
    initial_session_id: std::sync::OnceLock<String>,
}

/// Delivers messages between the sessions one registry owns.
struct RegistryMessageRoute {
    /// Weak, because the registry owns the runtime that holds this route.
    registry: std::sync::Weak<SessionControllerRegistry>,
}

#[async_trait::async_trait]
impl crate::broker::session_message::SessionMessageRoute for RegistryMessageRoute {
    async fn deliver(&self, message: crate::broker::session_message::SessionMessage) -> Result<()> {
        self.registry
            .upgrade()
            .context("Harness is shutting down")?
            .deliver_session_message(message)
            .await
    }
}

/// Coordinates queued child work with one asynchronous provider fork.
struct ProviderForkGate {
    outcome: Mutex<Option<std::result::Result<(), Arc<crate::error::HarnessError>>>>,
    notify: Notify,
    cancellation: tokio_util::sync::CancellationToken,
}

impl ProviderForkGate {
    /// Build a pending gate before the child snapshot reaches the client.
    fn new() -> Arc<Self> {
        Arc::new(Self {
            outcome: Mutex::new(None),
            notify: Notify::new(),
            cancellation: tokio_util::sync::CancellationToken::new(),
        })
    }

    /// Publish provider preparation once durable child state reflects the outcome.
    async fn complete(&self, outcome: Result<()>) {
        self.complete_shared(outcome.map_err(Arc::new)).await;
    }

    /// Publish a shared failure so the gate and its initiating caller retain the same cause.
    async fn complete_shared(
        &self,
        outcome: std::result::Result<(), Arc<crate::error::HarnessError>>,
    ) {
        *self.outcome.lock().await = Some(outcome);
        self.notify.notify_waiters();
    }

    /// Wait for provider preparation without blocking unrelated session controllers.
    async fn wait(&self) -> Result<()> {
        loop {
            let notified = self.notify.notified();
            if let Some(outcome) = self.outcome.lock().await.clone() {
                return outcome.map_err(shared_fork_failure);
            }
            notified.await;
        }
    }
}

impl SessionControllerRegistry {
    /// Build the registry with the session selected by broker initialization.
    fn new(
        initial: Option<(String, Arc<SessionController>)>,
        runtime: Arc<BrokerRuntime>,
        initialize: InitializeRequest,
    ) -> Arc<Self> {
        let initial_session_id = std::sync::OnceLock::new();
        if let Some((session_id, _)) = &initial {
            initial_session_id.get_or_init(|| session_id.clone());
        }
        let registry = Arc::new(Self {
            controller_by_id: RwLock::new(initial.into_iter().collect()),
            stopped_epoch_by_id: std::sync::Mutex::default(),
            reopen: Mutex::new(()),
            thread_open: Mutex::new(()),
            provider_fork_by_id: RwLock::new(HashMap::new()),
            fork_task: Mutex::new(JoinSet::new()),
            fork_wait_shutdown: tokio::sync::watch::channel(false).0,
            client_sink: std::sync::Mutex::new(None),
            runtime,
            initialize,
            initial_session_id,
        });
        registry
            .runtime
            .session_messages
            .bind(Arc::new(RegistryMessageRoute {
                registry: Arc::downgrade(&registry),
            }));
        registry
    }

    /// Keep an open editor connection for work that no request carries a sink for.
    fn retain_client_sink(&self, message_sink: &MessageSender) {
        let mut client_sink = self
            .client_sink
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        if client_sink.as_ref().is_none_or(MessageSender::is_closed) {
            *client_sink = Some(message_sink.clone());
        }
    }

    /// Release the retained editor connection at shutdown, so its channel closes once the
    /// editor's own senders drop instead of staying open for as long as the registry lives.
    fn release_client_sink(&self) {
        self.client_sink
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .take();
    }

    /// Queue one message in its target session, as that session's editor queues user input.
    ///
    /// The target is resolved, waits for its own fork, and attaches its publishers first, so a
    /// target that no tab has opened in this process still runs the message and reports it.
    async fn deliver_session_message(
        self: &Arc<Self>,
        message: crate::broker::session_message::SessionMessage,
    ) -> Result<()> {
        use crate::broker::session_message::SessionMessageDelivery;
        let client_sink = self
            .client_sink
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .clone()
            .context("no editor connection can show the message")?;
        let target_session_id = message.target_session_id;
        let controller = self
            .resolve(&target_session_id)
            .await
            .with_context(|| format!("open target session {target_session_id}"))?;
        ensure!(
            !controller.input_stopping.load(Ordering::Acquire),
            "target session {target_session_id} is closing"
        );
        self.await_provider_fork(&target_session_id, &controller, &client_sink)
            .await?;
        controller.recover_session_events(&client_sink).await?;
        controller.attach_session_events(&client_sink).await?;
        controller.attach_input(&client_sink).await?;
        // Steering carries the queue's current control revision, as the editor's own input does,
        // so it resumes a queue the user suspended. Queued delivery never resumes one.
        let (intent, control_revision) = match message.delivery {
            SessionMessageDelivery::Queue => (crate::input::InputIntent::Queue, 0),
            SessionMessageDelivery::Steer => (
                crate::input::InputIntent::Auto,
                controller
                    .coordinator
                    .submissions
                    .snapshot()?
                    .control_revision,
            ),
        };
        // The queue shows the turn's label, which names the sender; the model receives the
        // typed `<session_message>` turn.
        let turn = forge_provider_api::forge::TurnInput::new(
            forge_provider_api::forge::TurnKind::SessionMessage {
                message: message.content,
            },
        );
        let mut operation =
            crate::protocol::input::ApplyInput::submit(&message.input_id, &turn.label(), intent)
                .operation;
        operation.control_revision = control_revision;
        let command = crate::exchange::command::CommandRequest::from_host_input(operation, turn)?;
        let operation_id = command.id.clone();
        let admitted = controller.execute_command(command, &client_sink).await;
        let receipt = controller
            .coordinator
            .submissions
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

    #[cfg(test)]
    fn initial_session_id(&self) -> &str {
        self.initial_session_id
            .get()
            .expect("test requires an opened session")
    }

    /// Resolve an existing controller or resume its durable session into this process.
    /// Select an already-open controller without running recovery or acquiring its lease.
    async fn owner(&self, session_id: &str) -> Result<Arc<SessionController>> {
        let controller = self
            .controller_by_id
            .read()
            .await
            .get(session_id)
            .cloned()
            .ok_or(SessionOwnerUnavailable::Absent)?;
        ensure!(
            !controller.input_stopping.load(Ordering::Acquire),
            SessionOwnerUnavailable::Closing
        );
        Ok(controller)
    }

    async fn resolve(&self, session_id: &str) -> Result<Arc<SessionController>> {
        self.resolve_with(session_id, HarnessBroker::initialize_local).await
    }

    /// Keep implicit owner lookups local. Only a user resume can change workspaces.
    async fn resolve_with(
        &self,
        session_id: &str,
        open: fn(InitializeRequest, Arc<BrokerRuntime>) -> Result<HarnessBroker>,
    ) -> Result<Arc<SessionController>> {
        {
            let controllers = self.controller_by_id.read().await;
            ensure!(
                self.stopped_epoch(session_id)?.is_none(),
                "Harness session is stopped. Resume it before using it."
            );
            if let Some(controller) = controllers.get(session_id) {
                return Ok(controller.clone());
            }
        }
        let mut controllers = self.controller_by_id.write().await;
        ensure!(
            self.stopped_epoch(session_id)?.is_none(),
            "Harness session is stopped. Resume it before using it."
        );
        if let Some(controller) = controllers.get(session_id) {
            return Ok(controller.clone());
        }
        let controller = self.load_controller(session_id, open).await?;
        controllers.insert(session_id.to_owned(), controller.clone());
        Ok(controller)
    }

    /// Get the owner epoch fenced by a user stop while holding the controller map lock.
    fn stopped_epoch(&self, session_id: &str) -> Result<Option<String>> {
        let stopped = self
            .stopped_epoch_by_id
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("stopped session map poisoned"))?;
        Ok(stopped.get(session_id).cloned())
    }

    /// Load a saved session while the controller map writer excludes other owners.
    async fn load_controller(
        &self,
        session_id: &str,
        open: fn(InitializeRequest, Arc<BrokerRuntime>) -> Result<HarnessBroker>,
    ) -> Result<Arc<SessionController>> {
        let mut initialize = self.initialize.clone();
        initialize.session_id = Some(session_id.to_owned());
        initialize.new_session_name = None;
        let runtime = self.runtime.clone();
        let broker = tokio::task::spawn_blocking(move || {
            open(initialize, runtime)
        })
        .await
        .context("Harness session resume worker failed")??;
        crate::error::ensure!(
            broker.observer().session_id() == session_id,
            "resolved Harness controller does not own requested session {session_id}"
        );
        let controller = SessionController::new(broker).await?;
        self.fail_interrupted_provider_fork(session_id, &controller)
            .await?;
        Ok(controller)
    }

    /// Read a source session without waiting on its execution owner.
    fn saved_root(&self, session_id: &str) -> Result<crate::session::HarnessSession> {
        let data_root = Path::new(&self.initialize.data_root);
        let session = crate::storage::HistoryReader::current(data_root)?
            .load_session(session_id)?
            .context("source session not found")?;
        crate::error::ensure!(
            !session.background,
            "source session is a Background conversation"
        );
        let workspace = match self.runtime.workspace_kind() {
            crate::workspace::WorkspaceKind::Git(path)
            | crate::workspace::WorkspaceKind::Untracked(path) => path,
        };
        crate::error::ensure!(
            crate::workspace::same(&session.workspace, &workspace.to_string_lossy()),
            "session uses a different workspace"
        );
        Ok(session)
    }

    /// Resolve a session for the editor to show, reopening a loaded owner that has failed.
    ///
    /// An owner whose provider stopped and could not be restarted never executes again, and the
    /// cached controller would keep answering every prompt with that failure. Resuming such a
    /// session stops its controller, retires its binding, and resolves a fresh controller from
    /// storage, which keeps the transcript and the saved input queue. A healthy owner is returned
    /// unchanged. Only this session's binding is rebuilt: a provider runtime that the host shares
    /// between sessions and that cannot start again stays failed until the host restarts.
    async fn resolve_reopening(&self, session_id: &str) -> Result<Arc<SessionController>> {
        let _reopen = self.reopen.lock().await;
        let stopped = {
            let _controllers = self.controller_by_id.read().await;
            self.stopped_epoch(session_id)?.is_some()
        };
        if stopped {
            let mut controllers = self.controller_by_id.write().await;
            ensure!(
                !controllers.contains_key(session_id),
                "Harness session stop has not completed"
            );
            let controller = self.load_controller(session_id, HarnessBroker::initialize_with_runtime).await?;
            controllers.insert(session_id.to_owned(), controller.clone());
            self.stopped_epoch_by_id
                .lock()
                .map_err(|_| crate::error::HarnessError::Poisoned("stopped session map poisoned"))?
                .remove(session_id);
            return Ok(controller);
        }
        let controller = self.resolve_with(session_id, HarnessBroker::initialize_with_runtime).await?;
        if !controller.execution_failed() {
            return Ok(controller);
        }
        // Every phase of the stop is bounded inside it, so it cannot hold the reopen lock forever.
        let stopped = Box::pin(controller.stop_failed_owner()).await;
        // A stopping controller refuses every request whether or not it stopped cleanly, so it is
        // evicted either way, as a failed deletion evicts its controller.
        {
            let mut controllers = self.controller_by_id.write().await;
            if controllers
                .get(session_id)
                .is_some_and(|current| Arc::ptr_eq(current, &controller))
            {
                controllers.remove(session_id);
            }
        }
        stopped.context("reopen the failed session")?;
        drop(controller);
        self.resolve(session_id).await
    }

    /// Record a `Preparing` fork that has no live gate as failed.
    ///
    /// Only `start_session_fork` creates a gate, before it resolves the child, and the gate lives
    /// until the fork task records its outcome. A gateless `Preparing` child therefore belongs to a
    /// fork that a previous host quit or that failed before its task started, and nothing else
    /// will ever complete it.
    async fn fail_interrupted_provider_fork(
        &self,
        session_id: &str,
        controller: &SessionController,
    ) -> Result<()> {
        let mut broker = controller.broker.lock().await;
        if !matches!(
            broker.provider_fork_state(),
            ProviderForkState::Preparing { .. }
        ) || self
            .provider_fork_by_id
            .read()
            .await
            .contains_key(session_id)
        {
            return Ok(());
        }
        broker.complete_provider_fork(Err(
            "provider fork preparation was interrupted before this broker resumed".into(),
        ))?;
        // The controller's status was drawn while the fork still read as preparing; no editor
        // has attached to it yet, so redrawing it is enough.
        broker.provider_fork_status_events().map(drop)
    }

    /// Queue provider-bound child work until its native fork reaches durable readiness.
    ///
    /// A request that finds the fork failed starts a new native attempt instead of reporting the
    /// stored failure, so a child whose fork failed recovers on its next input. A request that
    /// waited on an attempt reports that attempt's failure and leaves the retry to the next one.
    async fn await_provider_fork(
        self: &Arc<Self>,
        session_id: &str,
        controller: &Arc<SessionController>,
        message_sink: &MessageSender,
    ) -> Result<()> {
        if controller.provider_fork_ready.load(Ordering::Acquire) {
            return Ok(());
        }
        let provider_fork_state = controller.broker.lock().await.provider_fork_state();
        match provider_fork_state {
            ProviderForkState::Ready => return Ok(()),
            ProviderForkState::Failed { .. } => {}
            ProviderForkState::BoundaryUnavailable { message, .. } => {
                crate::error::bail!("{message}")
            }
            ProviderForkState::WaitingForTurn { turn_id, .. } => {
                let gate = fork_boundary::resume_waiting(self, controller, message_sink).await?;
                if let Some(gate) = gate {
                    return gate.wait().await;
                }
                match controller.broker.lock().await.provider_fork_state() {
                    ProviderForkState::Ready => return Ok(()),
                    ProviderForkState::BoundaryUnavailable { message, .. } => {
                        crate::error::bail!("{message}")
                    }
                    ProviderForkState::WaitingForTurn { .. } => {
                        crate::error::bail!("fork is waiting for source turn {turn_id}")
                    }
                    ProviderForkState::Preparing { .. } | ProviderForkState::Failed { .. } => {}
                }
            }
            ProviderForkState::Preparing { .. } => {
                let gate = self
                    .provider_fork_by_id
                    .read()
                    .await
                    .get(session_id)
                    .cloned();
                if let Some(gate) = gate {
                    return gate.wait().await;
                }
                // The initial session is opened without `resolve`, so its interrupted fork is
                // recorded here instead. A fork that finished since the state read has already
                // removed its gate, so the retry below reads the state again.
                self.fail_interrupted_provider_fork(session_id, controller)
                    .await?;
            }
        }
        self.retry_provider_fork(session_id, controller, message_sink)
            .await
    }

    /// Start a new native attempt for a child whose fork failed, or join the one already running.
    async fn retry_provider_fork(
        self: &Arc<Self>,
        session_id: &str,
        controller: &Arc<SessionController>,
        message_sink: &MessageSender,
    ) -> Result<()> {
        controller
            .exchange_owner
            .attach_publications(message_sink.clone())
            .await?;
        let gate = {
            // The fork task lock serializes retries, so concurrent requests share one attempt.
            let mut fork_task = self.fork_task.lock().await;
            ensure!(
                !controller.input_stopping.load(Ordering::Acquire),
                "Harness session is closing"
            );
            let running = self
                .provider_fork_by_id
                .read()
                .await
                .get(session_id)
                .cloned();
            match running {
                Some(gate) => gate,
                None => {
                    // The gate exists before the state leaves `Failed`, so no other request
                    // mistakes this attempt for one interrupted by a previous host.
                    let gate = ProviderForkGate::new();
                    self.provider_fork_by_id
                        .write()
                        .await
                        .insert(session_id.to_owned(), Arc::clone(&gate));
                    // The retry reopens the fork, so the status names the preparation the input
                    // now waits on before the attempt starts.
                    let provider_request = {
                        let mut broker = controller.broker.lock().await;
                        broker.retry_provider_fork().and_then(|provider_request| {
                            let status_events = match provider_request {
                                Some(_) => broker.provider_fork_status_events()?,
                                None => Vec::new(),
                            };
                            Ok(provider_request.map(|request| (request, status_events)))
                        })
                    };
                    match provider_request {
                        Ok(Some((provider_request, status_events))) => {
                            let mut publication_failures = Vec::new();
                            for event in status_events {
                                // A closed editor connection leaves nothing to show the row to;
                                // the attempt still runs for the input that waits on it.
                                if let Err(error) =
                                    controller.publish_request_event(event, message_sink).await
                                {
                                    publication_failures
                                        .push(error.context("publish provider fork retry status"));
                                }
                            }
                            fork_task.spawn(run_provider_fork(
                                Arc::clone(self),
                                Arc::clone(controller),
                                Arc::clone(&gate),
                                provider_request,
                                Ok(None),
                                ProviderForkPublication {
                                    announcement: None,
                                    failures: publication_failures,
                                    message_sink: message_sink.clone(),
                                },
                            ));
                        }
                        Ok(None) => {
                            self.provider_fork_by_id.write().await.remove(session_id);
                            return Ok(());
                        }
                        Err(error) => {
                            self.provider_fork_by_id.write().await.remove(session_id);
                            return Err(error);
                        }
                    }
                    gate
                }
            }
        };
        gate.wait().await
    }
}

/// Report whether a native fork failed only because its source conversation is executing.
fn fork_source_is_executing(error: &crate::error::HarnessError) -> bool {
    match error.kind() {
        crate::error::HarnessError::ProviderError(error) => {
            provider_fork_source_is_executing(error)
        }
        _ => false,
    }
}

fn provider_fork_source_is_executing(error: &crate::provider::ProviderError) -> bool {
    match error {
        crate::provider::ProviderError::Failure { failure, .. } => {
            failure.operation() == forge_provider_api::ProviderOperation::ThreadFork
                && failure.kind() == forge_provider_api::ProviderFailureKind::ExecutionActive
                && failure.disposition() == forge_provider_api::FailureDisposition::Unchanged
        }
        crate::provider::ProviderError::PreparationFailed(source) => {
            provider_fork_source_is_executing(source)
        }
        _ => false,
    }
}

fn shared_fork_failure(error: Arc<crate::error::HarnessError>) -> crate::error::HarnessError {
    if let crate::error::HarnessError::ProviderError(provider) = error.kind() {
        return crate::error::HarnessError::from(provider.as_ref().clone());
    }
    let kind = if matches!(error.kind(), crate::error::HarnessError::TurnCancelled(_)) {
        forge_provider_api::ProviderFailureKind::Cancelled
    } else {
        forge_provider_api::ProviderFailureKind::Unknown
    };
    crate::provider::ProviderError::failure(forge_provider_api::ProviderOperation::ThreadFork, kind)
        .with_source(error)
        .into()
}

/// Keep the fork response and session creation ahead of the provider outcome.
struct ProviderForkPublication {
    /// A dropped sender also releases the outcome after a failed announcement.
    announcement: Option<tokio::sync::oneshot::Receiver<()>>,
    failures: Vec<crate::HarnessError>,
    message_sink: MessageSender,
}

/// Run one native fork attempt for a durable child and publish its outcome through the gate.
async fn run_provider_fork(
    registry: Arc<SessionControllerRegistry>,
    child_controller: Arc<SessionController>,
    gate: Arc<ProviderForkGate>,
    provider_request: crate::provider::ProviderForkRequest,
    source_reservation: Result<Option<ExecutionPermit>>,
    publication: ProviderForkPublication,
) {
    let provider = child_controller.provider_handle();
    let provider_started = Instant::now();
    let copies_live_conversation = provider_request.checkpoint_id.is_none();
    let (mut result, reservation) = match source_reservation {
        Ok(reservation) => (
            provider
                .thread_fork_with_cancellation(provider_request, Some(&gate.cancellation))
                .await
                .map_err(|error| Arc::new(error.into())),
            reservation,
        ),
        Err(message) => {
            return publish_provider_fork(
                registry,
                child_controller,
                gate,
                Err(Arc::new(message)),
                publication,
            )
            .await;
        }
    };
    // The source started a turn after the fork selected its live conversation. The recorded
    // checkpoint names the same history the child inherited, and stays readable meanwhile.
    if copies_live_conversation
        && result
            .as_ref()
            .is_err_and(|error| fork_source_is_executing(error))
    {
        let checkpoint_request = child_controller
            .broker
            .lock()
            .await
            .provider_fork_checkpoint_request();
        match checkpoint_request {
            Ok(Some(checkpoint_request)) => {
                result = provider
                    .thread_fork_with_cancellation(checkpoint_request, Some(&gate.cancellation))
                    .await
                    .map_err(|error| Arc::new(error.into()));
            }
            Ok(None) => {
                let primary = Arc::clone(
                    result
                        .as_ref()
                        .expect_err("fallback is requested after a failed fork"),
                );
                result = Err(Arc::new(shared_fork_failure(primary).context(
                    "the source session is running and recorded no checkpoint to fork from",
                )));
            }
            Err(secondary) => {
                let primary = Arc::clone(
                    result
                        .as_ref()
                        .expect_err("fallback is requested after a failed fork"),
                );
                result = Err(Arc::new(
                    shared_fork_failure(primary).with_secondary(secondary),
                ));
            }
        }
    }
    drop(reservation);
    let mut result = result;
    if let Ok(result) = &mut result {
        result.timing.push(crate::provider::ProviderTimingRecord {
            phase: "broker.provider_total".into(),
            duration_ms: provider_started.elapsed().as_secs_f64() * 1000.0,
        });
    }
    publish_provider_fork(registry, child_controller, gate, result, publication).await;
}

async fn publish_provider_fork(
    registry: Arc<SessionControllerRegistry>,
    child_controller: Arc<SessionController>,
    gate: Arc<ProviderForkGate>,
    result: std::result::Result<
        crate::provider::ProviderForkResult,
        Arc<crate::error::HarnessError>,
    >,
    publication: ProviderForkPublication,
) {
    let ProviderForkPublication {
        announcement,
        failures: publication_failures,
        message_sink,
    } = publication;
    let child_session_id = child_controller.observer.session_id().to_owned();
    if let Some(announcement) = announcement {
        let _ = announcement.await;
    }
    let mut readiness = result.as_ref().map(|_| ()).map_err(Arc::clone);
    for error in publication_failures {
        readiness = merge_fork_failure(readiness, error);
    }
    let transport = child_controller
        .exchange_owner
        .attach_publications(message_sink.clone())
        .await;
    // The status that no longer names the preparation follows the outcome under the same
    // lock, so no turn's publication falls between them. A status that cannot be redrawn
    // leaves the committed outcome standing and is recorded instead.
    let completion = {
        let mut broker = child_controller.broker.lock().await;
        match broker.complete_provider_fork(
            result.map_err(|error| crate::storage::error_message(error.as_ref())),
        ) {
            Ok(event) => Ok((event, broker.provider_fork_status_events())),
            Err(error) => Err(error),
        }
    };
    if let Err(error) = transport {
        readiness =
            merge_fork_failure(readiness, error.context("attach provider fork publication"));
    }
    match completion {
        Ok((event, status_events)) => {
            if matches!(
                child_controller.broker.lock().await.provider_fork_state(),
                ProviderForkState::Ready
            ) {
                child_controller
                    .provider_fork_ready
                    .store(true, Ordering::Release);
            }
            let status_events = match status_events {
                Ok(events) => events,
                Err(error) => {
                    readiness = merge_fork_failure(
                        readiness,
                        error.context("read provider fork status after settlement"),
                    );
                    Vec::new()
                }
            };
            for event in std::iter::once(event).chain(status_events) {
                if let Err(error) = child_controller
                    .publish_request_event(event, &message_sink)
                    .await
                {
                    readiness = merge_fork_failure(
                        readiness,
                        error.context("deliver provider fork outcome"),
                    );
                }
            }
        }
        Err(error) => {
            readiness =
                merge_fork_failure(readiness, error.context("persist provider fork outcome"));
        }
    }
    if readiness.is_ok() {
        child_controller.start_provider(&message_sink).await;
    }
    complete_fork_gate(
        &registry,
        &child_session_id,
        &gate,
        readiness.map_err(shared_fork_failure),
    )
    .await;
}

async fn complete_fork_gate(
    registry: &SessionControllerRegistry,
    child_session_id: &str,
    gate: &Arc<ProviderForkGate>,
    readiness: Result<()>,
) {
    let mut provider_fork_by_id = registry.provider_fork_by_id.write().await;
    gate.complete(readiness).await;
    if provider_fork_by_id
        .get(child_session_id)
        .is_some_and(|registered| Arc::ptr_eq(registered, gate))
    {
        provider_fork_by_id.remove(child_session_id);
    }
}

fn merge_fork_failure(
    readiness: std::result::Result<(), Arc<crate::error::HarnessError>>,
    secondary: crate::error::HarnessError,
) -> std::result::Result<(), Arc<crate::error::HarnessError>> {
    Err(Arc::new(match readiness {
        Ok(()) => secondary,
        Err(primary) => shared_fork_failure(primary).with_secondary(secondary),
    }))
}

async fn analyze_plan_source(
    source: &mut crate::plan::review_source::ReviewSourceData,
    syntax: &Arc<SourceAnalysis>,
    check: impl Fn() -> Result<()> + Send + Sync,
) -> Result<()> {
    let review_check =
        || check().map_err(|error| forge_plan_review::PlanReviewError::Callback(Box::new(error)));
    source.analyze_narrative(syntax, &review_check).await?;
    if let Some(design) = &source.revision.document.design {
        let parsed = design.parsed()?;
        let paths = match &source.files {
            Some(inventory) => inventory
                .files
                .iter()
                .filter(|file| inventory.loaded.contains(&file.id))
                .flat_map(|file| [&file.before, &file.after])
                .cloned()
                .collect::<std::collections::BTreeSet<_>>(),
            None => design.changed_paths().into_iter().collect(),
        };
        for path in paths {
            for (side, text) in [
                (
                    "baseline",
                    design.baseline.get(&path).map(|file| &file.text),
                ),
                ("proposed", parsed.proposed.get(&path)),
            ] {
                let Some(text) = text else { continue };
                if source
                    .syntax
                    .declaration
                    .contains_key(&(path.clone(), side.into()))
                {
                    continue;
                }
                let calls = if side == "baseline" {
                    &design.baseline_calls
                } else {
                    &parsed.proposed_calls
                };
                let presentation = source.analysis.clone().run(|| {
                    crate::plan::calls::present(
                        &path,
                        text,
                        calls.get(&path).map(Vec::as_slice).unwrap_or_default(),
                    )
                })?;
                check()?;
                if let Some(handle) = forge_plan_review::review_source::analyze_review_side(
                    &path,
                    &presentation,
                    syntax,
                    &review_check,
                )
                .await?
                {
                    source
                        .syntax
                        .declaration
                        .insert((path.clone(), side.into()), handle);
                } else {
                    continue;
                }
            }
        }
    } else {
        source.syntax.legacy = Some(
            syntax
                .analyze(ParseRequest {
                    source: forge_syntax::source::SourceVersion::new(
                        source.rendered.markdown.as_bytes().to_vec(),
                        forge_syntax::source::Representation::Raw,
                    )?,
                    language: SyntaxLanguage::Markdown,
                    priority: forge_syntax::workers::WorkPriority::Visible,
                    deadline: Some(Instant::now() + Duration::from_secs(10)),
                })
                .await
                .map_err(|error| {
                    crate::error::HarnessError::Rejected(format!(
                        "PlanReview syntax analysis failed: {error:?}"
                    ))
                })?,
        );
    }
    Ok(())
}

struct RequestAdmission<'request> {
    owner: Option<SessionHandle>,
    execution: &'request mut Option<ExecutionPermit>,
    question: Option<SessionQuestion>,
}

async fn dispatch_session(
    registry: Arc<SessionControllerRegistry>,
    session_id: String,
    request: Request,
    method: RuntimeMethod,
    message_sink: &MessageSender,
    syntax: &Arc<SourceAnalysis>,
    permits: RequestAdmission<'_>,
) -> Result<Option<CommandReply>> {
    let RequestAdmission {
        owner,
        execution: admission,
        question,
    } = permits;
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
        return Ok(None);
    }
    if method == RuntimeMethod::SessionResume {
        return Box::pin(resume_session(registry, request, message_sink))
            .await
            .map(|_| None);
    }
    if matches!(
        method,
        RuntimeMethod::SessionStop | RuntimeMethod::SessionTerminate
    ) {
        return Box::pin(stop_session::respond(
            &registry,
            method == RuntimeMethod::SessionTerminate,
            &session_id,
            request.id,
            message_sink,
        ))
        .await
        .map(|_| None);
    }
    if method == RuntimeMethod::SessionDelete {
        return delete_session(registry, &session_id, request, message_sink)
            .await
            .map(|_| None);
    }
    if method == RuntimeMethod::SessionFork {
        start_session_fork(
            registry,
            session_id,
            request
                .decode_params::<Option<crate::protocol::session::ForkSession>>()?
                .unwrap_or_default(),
            Some(request.id),
            crate::broker::ForkTarget::Conversation,
            message_sink,
        )
        .await?;
        return Ok(None);
    }
    if matches!(method, RuntimeMethod::SessionNew) {
        return shared::create_session(registry, Some(session_id), request, message_sink)
            .await
            .map(|_| None);
    }
    let SessionHandle(controller) = owner.context("request requires a local owner")?;
    if !command::handles_owner_command(&controller, &request)? {
        crate::admission::complete();
    }
    ensure!(
        !controller.input_stopping.load(Ordering::Acquire),
        SessionOwnerUnavailable::Closing
    );
    if method == RuntimeMethod::SessionStateGet {
        drop(admission.take());
        return reconnect::respond(&controller, request, message_sink)
            .await
            .map(|_| None);
    }
    if method == RuntimeMethod::SessionProviderUsageGet {
        drop(admission.take());
        let provider = controller.provider_handle();
        let catalog = controller.catalog_request.read().await.clone();
        let result = provider.usage_read(&catalog).await;
        ensure!(
            Arc::ptr_eq(&provider, &controller.provider_handle()),
            "Provider changed while reading usage"
        );
        message_sink
            .send_response(Response::success(request.id, result?)?)
            .await?;
        return Ok(None);
    }
    if method == RuntimeMethod::SessionUsageBillingGet {
        drop(admission.take());
        return usage_breakdown::respond_billing(&controller, session_id, request, message_sink)
            .await
            .map(|_| None);
    }
    if method == RuntimeMethod::SessionProviderContextGet {
        drop(admission.take());
        return context::respond(&controller, request, message_sink)
            .await
            .map(|_| None);
    }
    if method == RuntimeMethod::SessionPlanFreshness {
        return task_state::respond_plan_freshness(&controller, request, message_sink)
            .await
            .map(|_| None);
    }
    // A submission, retry, or queue resume can start delivery, so it recovers a closed or
    // uncertain provider generation first, as a prompt does. A resumed queue in a session
    // loaded with an uncertain configuration otherwise waits for a later submission.
    let starts_delivery = if method == RuntimeMethod::SessionInputApply
        && (!controller.provider_fork_ready.load(Ordering::Acquire)
            || controller.observer.session_events().is_closed()
            || controller.task_controller.configuration_is_uncertain())
    {
        let operation: crate::input::InputOperation = request.decode_params()?;
        matches!(
            &operation.action,
            crate::input::InputAction::Submit { .. }
                | crate::input::InputAction::Compact { .. }
                | crate::input::InputAction::Retry { .. }
                | crate::input::InputAction::Resume
        ) && controller
            .coordinator
            .submissions
            .operation(&operation.id)?
            .is_none()
    } else {
        false
    };
    // Provider-bound child work waits for its native fork, or it would open fresh history.
    if method.requires_provider_fork() || starts_delivery {
        registry
            .await_provider_fork(&session_id, &controller, message_sink)
            .await?;
    }
    if starts_delivery {
        controller
            .recover_session_events_for_queued_input(message_sink)
            .await?;
    } else if method == RuntimeMethod::SessionPromptSubmit
        || (method == RuntimeMethod::SessionConfigure
            && controller.task_controller.configuration_is_uncertain())
    {
        controller.recover_session_events(message_sink).await?;
    }
    controller.attach_session_events(message_sink).await?;
    controller.attach_input(message_sink).await?;
    if method == RuntimeMethod::SessionPromptSubmit {
        drop(admission.take());
        return prompt::apply(&controller, request, message_sink)
            .await
            .map(|_| None);
    }
    if owner_commands::handles(method, &request) {
        drop(admission.take());
        controller.attach_agents(message_sink).await?;
        return owner_commands::apply(&controller, &request, method, message_sink)
            .await
            .map(Some);
    }

    dispatch_attached(
        registry,
        session_id,
        request,
        method,
        message_sink,
        syntax,
        AttachedOwner {
            controller,
            admission,
            question,
        },
    )
    .await?;
    Ok(None)
}

/// Keep execution admission and question ownership attached to this controller.
struct AttachedOwner<'request> {
    controller: Arc<SessionController>,
    admission: &'request mut Option<ExecutionPermit>,
    question: Option<SessionQuestion>,
}

/// Dispatch work after restoring the binding's event and input workers.
async fn dispatch_attached(
    registry: Arc<SessionControllerRegistry>,
    session_id: String,
    mut request: Request,
    method: RuntimeMethod,
    message_sink: &MessageSender,
    syntax: &Arc<SourceAnalysis>,
    attached: AttachedOwner<'_>,
) -> Result<()> {
    let AttachedOwner {
        controller,
        admission,
        question,
    } = attached;
    if matches!(
        method,
        RuntimeMethod::SessionInputApply
            | RuntimeMethod::SessionInputGet
            | RuntimeMethod::SessionInputOperationGet
            | RuntimeMethod::SessionTurnSteer
    ) {
        return controller
            .input_request(request, method, message_sink)
            .await;
    }
    if method == RuntimeMethod::SessionProviderMockResponse {
        let mock_provider = controller.provider_handle();
        let control = mock_provider
            .mock_response_control()
            .context("provider.mock_response requires the mock provider")?;
        let command = request.decode_params()?;
        let response = match command {
            crate::provider::mock_response::MockResponseCommand::ExpireApproval => {
                let owner = crate::provider::ThreadOwner::root(&session_id);
                let expired_count = controller.permission.expire_pending_for_owner(&owner)?;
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
                Response::success(request.id, control.dispatch(&session_id, command).await?)?
            }
        };
        message_sink.send_response(response).await?;
        return Ok(());
    }
    if native_permission::handles(&request) {
        return native_permission::apply(&controller, &request, message_sink).await;
    }
    if local_configuration::handles(&request) {
        return local_configuration::apply(&controller, &request, message_sink).await;
    }
    if native_settings::handles(&request) {
        native_settings::apply(&controller, &request, message_sink).await?;
        return Ok(());
    }
    if compaction::handles(&request) {
        drop(admission.take());
        return compaction::apply(&controller, &request, message_sink).await;
    }
    if let Some(value) = controller.observer.query(method, &request)? {
        message_sink
            .send_response(Response::success(request.id, value)?)
            .await?;
        return Ok(());
    }
    if method == RuntimeMethod::SessionProviderModelList {
        let catalog = controller.catalog_request.read().await.clone();
        let selected = crate::storage::writer::HistoryWriter::lease_for(
            PathBuf::from(&registry.initialize.data_root).as_path(),
        )?
        .load_session(&session_id)?
        .context("model catalog session is missing")?;
        let mut model_list = tokio::time::timeout(
            Duration::from_secs(30),
            controller
                .provider_handle()
                .model_list(controller.provider_handle().query_context(&catalog).await?),
        )
        .await
        .context("model catalog exceeded 30 seconds")??;
        let preference = crate::storage::writer::HistoryWriter::lease_for(
            PathBuf::from(&registry.initialize.data_root).as_path(),
        )?
        .load_preference(&selected.workspace, &selected.provider)?;
        crate::provider::select_model_settings(&mut model_list, preference.as_ref());
        message_sink
            .send_response(Response::success(request.id, model_list)?)
            .await?;
        return Ok(());
    }
    if method == RuntimeMethod::SessionProviderCapabilitiesGet {
        let provider = controller.provider_handle();
        let owner = controller.catalog_request.read().await.inspection_owner()?;
        let manifest = tokio::time::timeout(Duration::from_secs(30), provider.capabilities(&owner))
            .await
            .context("capability discovery exceeded 30 seconds")?;
        let menu = crate::provider::capability_menu::CapabilityMenu::compose(
            provider.descriptor().label.clone(),
            manifest,
        );
        message_sink
            .send_response(Response::success(request.id, menu)?)
            .await?;
        return Ok(());
    }
    if let Some(operation) = CheckOperation::from_method(method) {
        let task = controller.task_controller.current()?;
        let task_id = task.as_ref().map(|task| task.id.as_str());
        let response = match operation {
            CheckOperation::List => {
                Response::success(request.id, controller.checks.catalog(task_id)?)?
            }
            CheckOperation::Status => {
                #[derive(Deserialize)]
                struct CheckStatus<'a> {
                    run_id: &'a str,
                    #[serde(default, deserialize_with = "advisory")]
                    wait_for_completion: bool,
                    #[serde(default, deserialize_with = "advisory")]
                    wait_ms: Option<u64>,
                }
                let CheckStatus {
                    run_id,
                    wait_for_completion,
                    wait_ms,
                } = request
                    .decode_params::<CheckStatus>()
                    .context("run_id required")?;
                let wait_ms = wait_ms.unwrap_or(if wait_for_completion { 60000 } else { 0 });
                Response::success(
                    request.id,
                    controller
                        .checks
                        .status(run_id, wait_ms, wait_for_completion)
                        .await?,
                )?
            }
        };
        message_sink.send_response(response).await?;
        return Ok(());
    }
    if method == RuntimeMethod::SessionAgentModelList {
        let ProviderSelection { provider } = request
            .decode_params::<ProviderSelection>()
            .context("child model catalog requires provider")?;
        let provider = controller.observer.providers.select(provider)?;
        let catalog = controller.catalog_request.read().await.clone();
        let models = tokio::time::timeout(
            Duration::from_secs(30),
            controller.agent_provider_factory.catalog(
                provider,
                crate::provider::ProviderRequest {
                    dispatch: forge_provider_api::submission::DispatchTracker::default(),
                    execution_owner: catalog.execution_owner,
                    harness_session_id: catalog.harness_session_id,
                    workspace: catalog.workspace,
                    input: crate::provider::ProviderInput::from_user_text(String::new()),
                    mode: crate::provider::PromptMode::Chat,
                    model: "default".into(),
                    effort: "default".into(),
                    context_window: None,
                    service_tier: Default::default(),
                    access: catalog.access,
                    approval_mode: catalog.approval_mode,
                    provider_session_id: None,
                    submission: None,
                    pending_inputs: Default::default(),
                    pending_message_ids: Vec::new(),
                    recovered_input: Default::default(),
                    control_context: None,
                    child_agent: None,
                },
            ),
        )
        .await
        .context("child model catalog exceeded 30 seconds")??;
        message_sink
            .send_response(Response::success(request.id, models)?)
            .await?;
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
        #[derive(Deserialize)]
        struct OperationQuery<'a> {
            operation_id: &'a str,
        }
        let OperationQuery { operation_id: id } = request
            .decode_params::<OperationQuery>()
            .context("operation_id is required")?;
        let command_id = crate::exchange::command::CommandId::new(id)?;
        #[derive(serde::Serialize)]
        struct Operation<'a> {
            id: &'a str,
            state: &'static str,
            sequence: u64,
            revision: u64,
            outcome: Option<&'a crate::exchange::command::CommandOutcome>,
            error: Option<String>,
            error_code: Option<&'static str>,
            progress: &'a crate::exchange::journal::CommandState,
        }
        if let Some(record) = controller.exchange_owner.command_status(command_id).await? {
            let (state, outcome, error, error_code) = match &record.state {
                crate::exchange::journal::CommandState::Queued { .. } => {
                    ("queued", None, None, None)
                }
                crate::exchange::journal::CommandState::Active { .. } => {
                    ("active", None, None, None)
                }
                crate::exchange::journal::CommandState::Finished {
                    outcome: Ok(outcome),
                    ..
                } => ("completed", Some(outcome), None, None),
                crate::exchange::journal::CommandState::Finished {
                    outcome: Err(error),
                    ..
                } => ("failed", None, Some(error.to_string()), Some(error.code())),
            };
            message_sink
                .send_control_response(Response::success(
                    request.id,
                    Operation {
                        id: record.request.id.as_str(),
                        state,
                        sequence: record.sequence,
                        revision: record.state.revision(),
                        outcome,
                        error,
                        error_code,
                        progress: &record.state,
                    },
                )?)
                .await?;
            return Ok(());
        }
        message_sink
            .send_control_response(Response::success(request.id, Option::<Operation>::None)?)
            .await?;
        return Ok(());
    }
    // Release transport admission before the owner can collect the current exchange.
    if method == RuntimeMethod::SessionQuestionContinue
        || cancellation::handles(&request)
        || task_state::handles(&controller, &request)?
    {
        drop(admission.take());
        if task_state::apply_continuation(&controller, &request, message_sink).await? {
            return Ok(());
        }
        if cancellation::handles(&request) {
            return cancellation::apply(&controller, &request, message_sink).await;
        }
        if task_state::apply_plan_edit_review(&controller, &request, message_sink, syntax).await? {
            return Ok(());
        }
        if task_state::apply(
            &controller,
            &session_id,
            &request,
            registry.initialize.goal_max_turns,
            message_sink,
        )
        .await?
        {
            return Ok(());
        }
    }
    if method == RuntimeMethod::SessionCommandApply {
        message_sink
            .send_response(Response::failure(
                request.id,
                "unsupported_session_command",
                "The requested session command is not supported",
            ))
            .await?;
        return Ok(());
    }
    if route_control_request(&controller, &mut request, method, message_sink, question).await? {
        return Ok(());
    }

    controller
        .exchange_owner
        .attach_publications(message_sink.clone())
        .await?;
    let (event_sink, mut event_stream) = crate::broker::publication::channel();
    let broker = if method == RuntimeMethod::SessionCheckIgnoreSet {
        None
    } else {
        Some(acquire_request_broker(&controller, method).await?)
    };
    let message_sink_for_event = message_sink.clone();
    let routed_session_id = session_id.clone();
    let event_controller = Arc::clone(&controller);
    let event_forwarder = tokio::spawn(async move {
        while let Some(event) = event_stream.recv().await? {
            let event =
                crate::broker::publication::encode_session_event(&routed_session_id, &event)?;
            event_controller
                .publish_request_event(event, &message_sink_for_event)
                .await?;
        }
        Ok::<(), crate::error::HarnessError>(())
    });
    let shutdown = method == RuntimeMethod::HostShutdown;
    let Some((mut broker, _admission)) = broker else {
        let result = request
            .decode_params()
            .map_err(crate::error::HarnessError::from)
            .and_then(|params| controller.checks.set_definition_ignore(params));
        drop(event_sink);
        event_forwarder.await??;
        let response = match result {
            Ok(catalog) => Response::success(request.id, catalog)?,
            Err(error) => Response::failure(request.id, "harness_error", error.to_string()),
        };
        message_sink.send_response(response).await?;
        return Ok(());
    };
    let mut result = if method == RuntimeMethod::SessionCheckComplete {
        check_completion::drive(&controller, broker, request, event_sink, message_sink).await
    } else {
        let result = Box::pin(broker.dispatch_stream(request, event_sink)).await;
        drop(broker);
        result
    };
    event_forwarder.await??;
    for event in result.event.drain(..) {
        controller
            .publish_request_event(event, message_sink)
            .await?;
    }
    let catalog_request = controller.broker.lock().await.provider_catalog_request()?;
    if catalog_request.provider_session_id.is_some() {
        *controller
            .provider_startup_error
            .lock()
            .expect("provider startup state poisoned") = None;
    }
    *controller.catalog_request.write().await = catalog_request;

    #[derive(Deserialize)]
    struct SessionResult<'a> {
        #[serde(borrow)]
        session: ChildSession<'a>,
    }
    #[derive(Deserialize)]
    struct ChildSession<'a> {
        id: &'a str,
    }
    if let Some(child_session_id) = result
        .response
        .decode_result::<SessionResult>()
        .ok()
        .flatten()
        .map(|result| result.session.id)
        .filter(|child_session_id| *child_session_id != session_id)
    {
        registry.resolve(child_session_id).await?;
    }
    controller.coordinator.submissions.changed.notify_one();
    publish_execution_completion(message_sink, result.response, admission, shutdown).await
}

/// Release finalized execution ownership before its response can admit the next prompt.
async fn publish_execution_completion(
    sink: &MessageSender,
    response: Response,
    admission: &mut Option<ExecutionPermit>,
    terminal: bool,
) -> Result<()> {
    drop(admission.take());
    if terminal {
        sink.send_terminal_response(response)?;
    } else {
        sink.send_response(response).await?;
    }
    Ok(())
}

async fn route_new_session(
    registry: Arc<SessionControllerRegistry>,
    session_id: String,
    provider: &str,
    model: Option<crate::broker::NewSessionModel>,
    request_id: u64,
    params: crate::protocol::session::NewSessionRequest,
    message_sink: &MessageSender,
) -> Result<()> {
    let model_verified = model.is_some();
    let child = prepare_new_session_with_model(
        registry.runtime.providers,
        PathBuf::from(&registry.initialize.data_root).as_path(),
        &registry.initialize.client_id,
        provider,
        registry
            .runtime
            .provider_handle(provider)?
            .descriptor()
            .capability
            .native_compact,
        &session_id,
        params.name.as_deref(),
        SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .unwrap_or_default()
            .as_millis() as i64,
        model,
    )?;
    let child_controller = registry.resolve(&child.id).await?;
    if model_verified {
        child_controller
            .broker
            .lock()
            .await
            .mark_new_session_model_verified();
    }
    if params.wait_for_provider {
        child_controller.wait_for_provider(message_sink).await?;
    }
    let snapshot = child_controller.broker.lock().await.snapshot()?;
    message_sink
        .send_response(Response::success(request_id, snapshot)?)
        .await?;
    message_sink
        .send_event(SessionEvent::new(
            child.id.clone(),
            forge_protocol::contract::SessionEventName::SessionCreated,
            child,
        )?)
        .await?;
    child_controller.start_provider(message_sink).await;
    Ok(())
}

async fn start_session_fork(
    registry: Arc<SessionControllerRegistry>,
    session_id: String,
    params: crate::protocol::session::ForkSession,
    response_id: Option<u64>,
    target: crate::broker::ForkTarget,
    message_sink: &MessageSender,
) -> Result<(Arc<SessionController>, Arc<ProviderForkGate>)> {
    let mut task = registry.fork_task.lock().await;
    while let Some(result) = task.try_join_next() {
        result.context("Harness provider fork task failed")?;
    }
    drop(task);
    let source_session_id = params.session_id.as_deref().unwrap_or(&session_id);
    let source = registry
        .controller_by_id
        .read()
        .await
        .get(source_session_id)
        .cloned();
    let provider = match &source {
        Some(controller) => controller.provider_handle(),
        None => registry
            .runtime
            .provider_handle(&registry.saved_root(source_session_id)?.provider)?,
    };
    let descriptor = provider.descriptor();
    let data_root = std::path::Path::new(&registry.initialize.data_root);
    let (preparation, mut idle_reservation) = {
        let mut store = crate::storage::writer::HistoryWriter::lease_for(data_root)?;
        let source_execution = source
            .as_ref()
            .map(|source| source.coordinator.execution.as_ref());
        HarnessBroker::prepare_event_fork(
            &mut store,
            descriptor.kind.as_str(),
            &descriptor.capability,
            &session_id,
            &params,
            target,
            source_execution,
        )?
    };
    let child_session_id = preparation.child.id.clone();
    // The gate exists before the child controller, so resolution never mistakes this live fork for
    // one interrupted by a previous host and fails it.
    let gate = ProviderForkGate::new();
    registry
        .provider_fork_by_id
        .write()
        .await
        .insert(child_session_id.clone(), Arc::clone(&gate));
    let child_started = std::time::Instant::now();
    let child_controller = match registry.resolve(&child_session_id).await {
        Ok(controller) => controller,
        Err(error) => {
            // The persisted child stays `Preparing` without a gate, and its next resolution
            // records the interrupted fork as failed.
            let error = Arc::new(error.context("open forked session"));
            gate.complete_shared(Err(Arc::clone(&error))).await;
            registry
                .provider_fork_by_id
                .write()
                .await
                .remove(&child_session_id);
            return Err(shared_fork_failure(error));
        }
    };
    let child_start_ms = child_started.elapsed().as_secs_f64() * 1000.0;

    // Spawn the fork before any fallible delivery, so a failed response or event cannot leave the
    // gate pending forever. The task holds its outcome until the child is announced.
    let (announced, announcement) = tokio::sync::oneshot::channel::<()>();
    let child_result = Arc::clone(&child_controller);
    let gate_result = Arc::clone(&gate);
    let provider_pending = !matches!(
        &preparation.child.provider_fork_state,
        ProviderForkState::Ready
    );
    let mut task = registry.fork_task.lock().await;
    match (
        preparation.provider_request,
        &preparation.child.provider_fork_state,
    ) {
        (Some(provider_request), _) => {
            let reservation = if provider_request.checkpoint_id.is_none() {
                idle_reservation.take().map(Some).ok_or_else(|| {
                    "source advanced before the inherited fork head could be reserved".into()
                })
            } else {
                Ok(None)
            };
            drop(idle_reservation.take());
            task.spawn(run_provider_fork(
                Arc::clone(&registry),
                child_controller,
                gate,
                provider_request,
                reservation,
                ProviderForkPublication {
                    announcement: Some(announcement),
                    failures: Vec::new(),
                    message_sink: message_sink.clone(),
                },
            ));
        }
        (
            None,
            ProviderForkState::WaitingForTurn {
                source_session_id,
                turn_id,
            },
        ) => {
            match fork_boundary::waiting(
                &registry,
                Arc::clone(&child_controller),
                source_session_id.clone(),
                turn_id.clone(),
            ) {
                Ok(waiting) => fork_boundary::spawn_waiting(
                    &registry,
                    &mut task,
                    child_controller,
                    gate,
                    waiting,
                    Some(announcement),
                    message_sink.clone(),
                ),
                Err(error) => {
                    complete_fork_gate(&registry, &child_session_id, &gate, Err(error)).await
                }
            }
        }
        // The source held no native history, so the child is ready without provider work.
        (None, ProviderForkState::Ready) => {
            gate.complete(Ok(())).await;
            registry
                .provider_fork_by_id
                .write()
                .await
                .remove(&child_session_id);
        }
        (None, _) => {
            complete_fork_gate(
                &registry,
                &child_session_id,
                &gate,
                Err(crate::error::HarnessError::Rejected(
                    "fork admission produced no runnable boundary".into(),
                )),
            )
            .await;
        }
    }
    drop(idle_reservation);
    drop(task);

    if let Some(response_id) = response_id {
        let snapshot_started = std::time::Instant::now();
        let snapshot = child_result.broker.lock().await.snapshot()?;
        let mut timing = preparation.timing;
        timing.push(crate::provider::ProviderTimingRecord {
            phase: "service.resolve_child".into(),
            duration_ms: child_start_ms,
        });
        timing.push(crate::provider::ProviderTimingRecord {
            phase: "service.snapshot".into(),
            duration_ms: snapshot_started.elapsed().as_secs_f64() * 1000.0,
        });
        let snapshot = crate::protocol::session::ForkSnapshot {
            snapshot,
            fork_performance: crate::protocol::session::ForkPerformance {
                total_ms: preparation.total_duration_ms,
                timing,
                provider_pending,
            },
        };
        message_sink
            .send_response(Response::success(response_id, snapshot)?)
            .await?;
    }
    message_sink
        .send_event(SessionEvent::new(
            child_result.observer.session_id().to_owned(),
            forge_protocol::contract::SessionEventName::SessionCreated,
            &preparation.child,
        )?)
        .await?;
    let _ = announced.send(());
    if !provider_pending {
        child_result.start_provider(message_sink).await;
    }
    Ok((child_result, gate_result))
}

/// Close the selected idle owner before deleting its durable session records.
async fn delete_session(
    registry: Arc<SessionControllerRegistry>,
    source_session_id: &str,
    request: Request,
    message_sink: &MessageSender,
) -> Result<()> {
    let target = request
        .decode_params::<crate::protocol::session::DeleteSession>()
        .context("session.delete requires session_id")?
        .session_id;
    ensure!(
        target != source_session_id,
        "cannot delete the active session"
    );
    let selected = registry.controller_by_id.read().await.get(&target).cloned();
    let _stop = selected
        .as_ref()
        .map(|controller| controller.stop_request.try_lock())
        .transpose()
        .context("cannot delete a session while its stop is in progress")?;
    if let Some(controller) = &selected {
        ensure!(
            !controller.input_stopping.load(Ordering::Acquire),
            "cannot delete a session while its stop is incomplete"
        );
        require_idle_deletion(controller)?;
        {
            let mut startup = controller.provider_startup.lock().await;
            if let Some(task) = startup.as_mut() {
                tokio::time::timeout(Duration::from_secs(60), &mut task.task)
                    .await
                    .context("session startup did not settle before deletion")?
                    .context("session startup failed before deletion")?;
                startup.take();
            }
        }
        controller.input_stopping.store(true, Ordering::Release);
        controller.coordinator.submissions.changed.notify_one();
    }
    let deleted = delete_stopping_session(&registry, &target, selected.as_ref()).await;
    if let Err(error) = deleted {
        // Evict the closed controller so a later deletion or explicit resume can take its lease.
        if let Some(controller) = &selected {
            let mut controllers = registry.controller_by_id.write().await;
            if controllers
                .get(&target)
                .is_some_and(|current| Arc::ptr_eq(current, controller))
            {
                controllers.remove(&target);
            }
        }
        return Err(error);
    }
    message_sink
        .send_response(Response::success(
            request.id,
            crate::protocol::session::DeletedSession {
                deleted: target,
                provider_session_preserved: true,
            },
        )?)
        .await?;
    Ok(())
}

/// Quiesce a controller already marked stopping, then delete the session's durable records.
async fn delete_stopping_session(
    registry: &SessionControllerRegistry,
    target: &str,
    selected: Option<&Arc<SessionController>>,
) -> Result<()> {
    if let Some(controller) = selected {
        // The owner retains every admitted command and collection effect when this wait is cancelled.
        tokio::time::timeout(Duration::from_secs(60), controller.finish_exchange_owner())
            .await
            .context("session owner did not settle before deletion")??;
        controller.finish_prompt_workers().await?;
        require_idle_deletion(controller)?;
        controller.stop_session_tasks("before deletion").await?;
    }
    let mut controllers = registry.controller_by_id.write().await;
    ensure!(
        match (selected, controllers.get(target)) {
            (Some(selected), Some(current)) => Arc::ptr_eq(selected, current),
            (None, None) => true,
            _ => false,
        },
        "session controller changed while deletion waited for its owner"
    );
    if let Some(controller) = selected {
        require_idle_deletion(controller)?;
        controller.broker.lock().await.release_lease()?;
    }
    crate::storage::writer::HistoryWriter::lease_for(Path::new(&registry.initialize.data_root))?
        .delete_session(target)?;
    if let Some(controller) = selected {
        controller.coordinator.execution.close();
        controller.coordinator.control.close();
        controllers.remove(target);
    }
    registry
        .stopped_epoch_by_id
        .lock()
        .map_err(|_| crate::error::HarnessError::Poisoned("stopped session map poisoned"))?
        .remove(target);
    Ok(())
}

/// Reject deletion while any local execution, input, child, or check still owns session work.
fn require_idle_deletion(controller: &SessionController) -> Result<()> {
    // A closed semaphore means a failed collection fenced the session, not that work is running.
    let blocked = |error: tokio::sync::TryAcquireError, work: &str| {
        match error {
        tokio::sync::TryAcquireError::NoPermits => {
            crate::error::HarnessError::Rejected(format!("cannot delete a session with active {work}"))
        }
        tokio::sync::TryAcquireError::Closed => crate::error::HarnessError::Rejected("cannot delete this session because its last execution could not be confirmed stopped; restart Harness and delete it again".to_string()),
    }
    };
    let _control = controller
        .coordinator
        .control
        .clone()
        .try_acquire_owned()
        .map_err(|error| blocked(error, "control work"))?;
    let _execution = controller
        .coordinator
        .execution
        .clone()
        .try_acquire_owned()
        .map_err(|error| blocked(error, "execution"))?;
    ensure!(
        controller
            .coordinator
            .submissions
            .snapshot()?
            .messages
            .is_empty(),
        "cannot delete a session with queued input"
    );
    ensure!(
        controller.agent_coordinator.active_count() == 0,
        "cannot delete a session with active agents"
    );
    ensure!(
        controller.checks.active()?.is_none(),
        "cannot delete a session with active checks"
    );
    Ok(())
}

async fn resume_session(
    registry: Arc<SessionControllerRegistry>,
    request: Request,
    message_sink: &MessageSender,
) -> Result<()> {
    let params: crate::protocol::session::ResumeSession = request
        .decode_params()
        .context("session.resume requires session_id")?;
    let controller = registry.resolve_reopening(&params.session_id).await?;
    let snapshot = controller.observer.client_snapshot()?;
    message_sink
        .send_response(Response::success(request.id, snapshot)?)
        .await?;
    Ok(())
}

async fn acquire_request_broker(
    controller: &SessionController,
    method: RuntimeMethod,
) -> Result<(MutexGuard<'_, HarnessBroker>, Option<ExecutionPermit>)> {
    let admission = if method.requires_provider_fork() {
        None
    } else {
        Some(Arc::clone(&controller.coordinator.execution).try_acquire_owned()
            .map_err(|_| crate::broker::RequestNotAdmitted(
                "This operation requires a settled session. Use a session command while execution is active"))?)
    };
    let broker = tokio::time::timeout(Duration::from_secs(10), controller.broker.lock())
        .await
        .context("Session maintenance did not release the broker within 10 seconds")?;
    Ok((broker, admission))
}

async fn route_control_request(
    controller: &SessionController,
    request: &mut Request,
    method: RuntimeMethod,
    message_sink: &MessageSender,
    question: Option<SessionQuestion>,
) -> Result<bool> {
    if cancellation::handles(request) {
        cancellation::apply(controller, request, message_sink).await?;
        return Ok(true);
    }
    let question_fields = if matches!(
        method,
        RuntimeMethod::SessionQuestionAnswer | RuntimeMethod::SessionQuestionSkip
    ) {
        request
            .decode_params::<QuestionFields>()
            .unwrap_or_default()
    } else {
        QuestionFields::default()
    };
    if method == RuntimeMethod::SessionQuestionAnswer && question_fields.batch.is_some() {
        #[derive(Deserialize)]
        struct BatchRequest {
            batch: crate::question::QuestionBatch,
        }
        let batch = match question {
            Some(SessionQuestion(QuestionPayload::Batch(batch))) => batch,
            _ => request.decode_params::<BatchRequest>()?.batch,
        };
        let result = controller
            .exchange_owner
            .question_events()
            .change(crate::exchange::QuestionChange::batch(batch))
            .await;
        let response = match result {
            Ok(snapshot) => Response::success(request.id, &snapshot)?,
            Err(error) => Response::failure(
                request.id,
                error.code(),
                format!("{:#}", crate::error::HarnessError::from(error)),
            ),
        };
        message_sink.send_control_response(response).await?;
        return Ok(true);
    }
    if matches!(
        method,
        RuntimeMethod::SessionQuestionAnswer | RuntimeMethod::SessionQuestionSkip
    ) && question_fields.command.is_some()
    {
        let command = match question {
            Some(SessionQuestion(QuestionPayload::Command(command))) => command,
            _ => {
                request
                    .decode_params::<crate::protocol::question::Answer>()?
                    .command
            }
        };
        let result = match crate::exchange::QuestionChange::user(command) {
            Ok(change) => {
                controller
                    .exchange_owner
                    .question_events()
                    .change(change)
                    .await
            }
            Err(error) => Err(error),
        };
        let response = match result {
            Ok(snapshot) => Response::success(request.id, &snapshot)?,
            Err(error) => Response::failure(request.id, error.code(), error.to_string()),
        };
        message_sink.send_control_response(response).await?;
        return Ok(true);
    }
    if matches!(
        method,
        RuntimeMethod::SessionQuestionAnswer | RuntimeMethod::SessionQuestionSkip
    ) && question_fields.target.is_some()
    {
        let answer = if method == RuntimeMethod::SessionQuestionSkip {
            crate::plan::PlanQuestionAnswerRequest::skip(request)
        } else {
            crate::plan::PlanQuestionAnswerRequest::parse(request)
        };
        let result = match answer {
            Ok(answer) => {
                controller
                    .exchange_owner
                    .question_events()
                    .answer_plan(answer)
                    .await
            }
            Err(error) => Err(crate::exchange::QuestionEventError::PlanAnswer(error)),
        };
        let response = match result {
            Ok(result) => Response::success(request.id, &result)?,
            Err(error) => Response::failure(request.id, error.code(), error.to_string()),
        };
        message_sink.send_control_response(response).await?;
        return Ok(true);
    }
    let catalog_request = controller.catalog_request.read().await.clone();
    let response = match method {
        RuntimeMethod::SessionApprovalResolve => {
            use crate::protocol::approval::{Resolution, Resolve};
            let params: Resolve = request.take_params()?;
            let approval = controller
                .permission
                .resolve(&params.approval_id, &params.answer_list, None)
                .await?;
            Some(Response::success(
                request.id,
                Resolution {
                    resolved: true,
                    approval,
                },
            )?)
        }
        RuntimeMethod::SessionProviderSkillList => {
            let provider = controller.provider_handle();
            let (context, configured) = provider.configured_resources(&catalog_request).await?;
            let mut skills = configured.as_ref().map(|resources| resources.skill.clone()).unwrap_or_default();
            if configured.is_none() || (matches!(context, forge_provider_api::QueryContext::Binding(_))
                && provider.descriptor().capability.catalog.skill)
            {
                let discovered = tokio::time::timeout(Duration::from_secs(30), provider.skill_list(context))
                    .await
                    .context("skill discovery exceeded 30 seconds")?;
                match discovered {
                    Ok(native) => {
                        for mut skill in native {
                            if let Some(existing) = skills.iter_mut().find(|entry| entry.name == skill.name) {
                                skill.resource_id = existing.resource_id.clone();
                                skill.scope = skill.scope.or(existing.scope);
                                skill.path = skill.path.or_else(|| existing.path.clone());
                                if skill.description.is_empty() {
                                    skill.description.clone_from(&existing.description);
                                }
                                *existing = skill;
                            } else {
                                skill.resource_id = Some(format!("native:{}:{}",provider.descriptor().kind, skill.name));
                                skills.push(skill);
                            }
                        }
                    }
                    Err(forge_provider_api::ProviderError::Unsupported(_)) if configured.is_some() => {}
                    Err(error) => return Err(error.into()),
                }
            }
            Some(Response::success(request.id, skills)?)
        }
        RuntimeMethod::SessionProviderInstructionsList
        | RuntimeMethod::SessionProviderInstructionsSet => {
            let selection = if method == RuntimeMethod::SessionProviderInstructionsSet {
                Some(request.take_params()?)
            } else {
                None
            };
            let instructions = controller
                .provider_handle()
                .instruction_catalog(&catalog_request, selection)
                .await?;
            Some(Response::success(request.id, instructions)?)
        }
        RuntimeMethod::SessionProviderMcpList => {
            if let Some(error) = controller
                .provider_startup_error
                .lock()
                .expect("provider startup state poisoned")
                .clone()
            {
                crate::error::bail!(error);
            }
            let params: crate::protocol::settings::ListMcp = request.take_params()?;
            let provider = controller.provider_handle();
            let (context, configured) = provider.configured_resources(&catalog_request).await?;
            let server_list = crate::provider::mcp::snapshot(
                &provider,
                context,
                configured.map(|resources| resources.mcp.clone()),
                params.details,
            )
            .await?;
            Some(Response::success(request.id, server_list)?)
        }
        _ => None,
    };
    if let Some(response) = response {
        message_sink.send_response(response).await?;
        return Ok(true);
    }
    Ok(false)
}

#[cfg(test)]
pub(crate) mod tests;
#[cfg(test)]
use tests::bootstrap::SessionFixture;
