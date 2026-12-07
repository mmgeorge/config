use std::collections::HashMap;
use std::path::{Path, PathBuf};
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, AtomicU64, Ordering};
use std::time::{Duration, Instant, SystemTime, UNIX_EPOCH};

use anyhow::{Context, Result, ensure};
use forge_diff::engine::DiffEngine;
use forge_diff::syntax::{SyntaxEngine, SyntaxLanguage, SyntaxRequest};
use forge_git::store::RepositoryStore;
use forge_protocol::message::{Request, Response, SessionEvent};
use forge_protocol::outbound::MessageSender;
use serde_json::{Value, json};
use tokio::sync::{Mutex, MutexGuard, Notify, RwLock, RwLockReadGuard};
use tokio::task::JoinSet;

use crate::broker::{
    BrokerRuntime, ForkOptions, HarnessBroker, InitializeRequest, TurnCancellation,
    prepare_new_session, prepare_provider_fork,
};
use crate::command::{CommandAdmission, CommandIdentity, ExecutionPermit, SessionCoordinator};
use crate::protocol::{RuntimeMethod, validate_root_control};
use crate::session::{ProviderForkState, SessionLeaseConflict, SessionStore};
use crate::storage::SqliteStore;
use crate::task::command as session_command;

/// Bound each phase of stopping a failed owner before it is reopened.
///
/// A failed owner's provider has already stopped, so no phase waits on native work that could
/// still finish usefully. Ten seconds is the shortest cleanup boundary the provider API defines,
/// the point at which a cancellation is first reported as pending, and it covers the five-second
/// exit grace a CLI adapter gives its process before killing it.
const FAILED_OWNER_STOP_BOUND: Duration = Duration::from_secs(10);
/// Retire a failed owner's binding this many times before force-terminating it.
const FAILED_OWNER_RETIREMENT_ATTEMPTS: u32 = 2;

mod cancellation;
mod check_completion;
mod command;
mod compaction;

/// Own the read-only context inspection for an open Harness session.
mod context;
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
mod provider_startup_test;
#[cfg(test)]
mod question_event_test;
#[cfg(test)]
mod question_wait_test;
mod reconnect;
mod review_questions;
mod review_standby;
#[cfg(test)]
mod session_observation_test;
mod settings_defaults;
mod shared;
mod stop_session;
mod task_state;

#[derive(Clone, Copy)]
enum CheckOperation {
    List,
    Status,
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum InitializationMode {
    Services,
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

/// Defines provider settings for one-shot generation without a conversation lease.
#[derive(Clone, Debug, serde::Deserialize)]
#[serde(deny_unknown_fields)]
pub struct TextGenerationConfig {
    #[serde(alias = "backend")]
    pub provider: crate::provider::ProviderLaunch,
    pub model: String,
    /// Explicit effort for the isolated request, independent of the active conversation.
    pub reasoning_effort: Option<String>,
    #[serde(default)]
    /// Provider speed for Background requests, independent of the active conversation.
    pub service_tier: crate::provider::ServiceTier,
    /// Background default, overridden by saved per-session policy.
    #[serde(default = "background_compaction")]
    pub auto_compaction: crate::session::AutoCompaction,
    pub data_root: PathBuf,
}

fn background_compaction() -> crate::session::AutoCompaction {
    crate::session::AutoCompaction {
        enabled: true,
        ..Default::default()
    }
}

/// Carry the validated question payload until the session owner accepts it.
pub struct PreparedQuestionRequest(QuestionPayload);

enum QuestionPayload {
    Command(crate::question::QuestionCommand),
    Batch(crate::question::QuestionBatch),
}

/// Owns lazy Harness initialization and independently serialized session controllers.
pub struct HarnessService {
    repositories: Arc<RepositoryStore>,
    diff: Arc<DiffEngine>,
    syntax: Arc<SyntaxEngine>,
    markdown_math: Option<Arc<crate::markdown_math::MarkdownMath>>,
    registry: Mutex<Option<Arc<SessionControllerRegistry>>>,
    /// Independent owner for non-interactive persistent conversations.
    pub background: Arc<crate::background::BackgroundManager>,
    generation: generation::GenerationRuntimes,
    accepting: AtomicBool,
    activity: RwLock<()>,
}

impl HarnessService {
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
        cancellation: crate::background::CancellationToken,
        request_id: Option<u64>,
    ) -> Result<String> {
        let _activity = self.admit().await?;
        self.generation
            .generate(&config, workspace, purpose, input, cancellation, request_id)
            .await
    }

    pub async fn saved_diff(
        &self,
        session_id: Option<String>,
        input: forge_buffer::input::DocumentInput,
    ) -> Result<forge_diff::saved_source::SavedDiffSource> {
        let _activity = self.admit().await?;
        let registry = self.registry().await?;
        let session_id = session_id.context("an explicit session_id is required")?;
        let controller = registry.resolve(&session_id).await?;
        let action = controller
            .presentation
            .lock()
            .map_err(|_| anyhow::anyhow!("session presentation lock poisoned"))?
            .action(input)?;
        match action {
            crate::buffer::projection::TranscriptAction::Diff {
                text, checkpoint, ..
            } => {
                let data_root = controller.data_root.clone();
                tokio::task::spawn_blocking(move || {
                    crate::buffer::saved_diff::capture(&data_root, checkpoint.as_ref(), text)
                })
                .await
                .context("saved diff source worker failed")
            }
            crate::buffer::projection::TranscriptAction::CheckpointDiff { source } => {
                crate::buffer::saved_diff::capture_indexed(
                    &controller.data_root,
                    source,
                    &self.repositories.reads,
                    &self.diff,
                )
                .await
            }
            crate::buffer::projection::TranscriptAction::ProviderChanges { source } => {
                crate::buffer::saved_diff::capture_reported(
                    &controller.data_root,
                    source,
                    &self.repositories.reads,
                )
                .await
            }
            crate::buffer::projection::TranscriptAction::IndexedPlanPatch { source } => {
                crate::buffer::saved_diff::capture_plan_patch(
                    &controller.data_root,
                    source,
                    &self.repositories.reads,
                )
                .await
            }
            _ => anyhow::bail!("transcript target is not a saved diff"),
        }
    }

    pub async fn document(
        &self,
        session_id: Option<String>,
        request: crate::buffer::session::PresentationRequest,
        sink: &MessageSender,
    ) -> Result<Value> {
        let _activity = self.admit().await?;
        let registry = self.registry().await?;
        let session_id = session_id.context("an explicit session_id is required")?;
        let controller = registry.resolve(&session_id).await?;
        if let Some(result) = crate::buffer::session::diff_view::update(
            controller.presentation.clone(),
            &request,
            controller.data_root.clone(),
            self.diff.clone(),
            self.syntax.clone(),
            self.repositories.clone(),
        )
        .await?
        {
            return Ok(result);
        }
        match &request {
            crate::buffer::session::PresentationRequest::Recap { model }
            | crate::buffer::session::PresentationRequest::SessionName { model } => {
                let purpose = if matches!(
                    &request,
                    crate::buffer::session::PresentationRequest::SessionName { .. }
                ) {
                    crate::provider::TextGeneration::SessionName
                } else {
                    crate::provider::TextGeneration::Recap
                };
                let history = {
                    let store = crate::storage::HistoryReader::current(&controller.data_root)?;
                    if store.uses_event_history() {
                        crate::provider::text_generation::indexed_history(&store, &session_id)?
                    } else {
                        controller
                            .presentation
                            .lock()
                            .map_err(|_| anyhow::anyhow!("session presentation lock poisoned"))?
                            .conversation_history()?
                    }
                };
                let request = controller.catalog_request.read().await.clone();
                let text = controller
                    .provider_handle()
                    .generate_text(
                        request,
                        purpose,
                        forge_provider_api::ModelSelection {
                            model: Some(model.clone()),
                            ..Default::default()
                        },
                        &history,
                    )
                    .await?;
                return Ok(json!({"text": purpose.validate(&text)?}));
            }
            crate::buffer::session::PresentationRequest::TerminateTerminal { id } => {
                let request = controller.catalog_request.read().await.clone();
                tokio::time::timeout(
                    Duration::from_secs(8),
                    controller.provider_handle().terminal_terminate(
                        request,
                        &crate::provider::terminal::TerminalId::new(id.clone())?,
                    ),
                )
                .await
                .context("background terminal termination timed out")??;
                return Ok(json!({}));
            }
            crate::buffer::session::PresentationRequest::BackgroundTerminals => {
                if !controller
                    .provider_handle()
                    .descriptor()
                    .capability
                    .background_terminals
                {
                    return Ok(
                        json!({"supported":false,"reason":"Provider does not expose background terminal inventory","terminal":[]}),
                    );
                }
                let snapshot = controller.background_terminals().await?;
                return Ok(serde_json::to_value(snapshot)?);
            }
            crate::buffer::session::PresentationRequest::Highlight { document } => {
                let job = controller
                    .presentation
                    .lock()
                    .map_err(|_| anyhow::anyhow!("session presentation lock poisoned"))?
                    .capture_syntax(document)?;
                if let Some(job) = job {
                    let workspace =
                        PathBuf::from(&controller.catalog_request.read().await.workspace);
                    let highlighted = job
                        .analyze(
                            &self.syntax,
                            Some(&workspace),
                            self.markdown_math.as_deref(),
                        )
                        .await?;
                    controller
                        .presentation
                        .lock()
                        .map_err(|_| anyhow::anyhow!("session presentation lock poisoned"))?
                        .apply_syntax(document, &job, highlighted)?;
                }
                return Ok(json!({}));
            }
            crate::buffer::session::PresentationRequest::PlanOpen {
                expanded_files,
                document,
                view,
                plan_id,
                digest,
                revision,
                width,
                saved_source_digest,
                focused_annotation,
            } => {
                let capture_started = Instant::now();
                let admission = controller.plan_review.admit(document.clone())?;
                let mut source = if let Some(revision) = revision {
                    let source = controller
                        .observer
                        .capture_plan_revision(plan_id, *revision)?;
                    ensure!(
                        crate::plan::digest(&serde_json::to_vec(&source.document)?) == *digest,
                        "plan revision changed before opening"
                    );
                    source
                } else {
                    controller.observer.capture_plan_review(plan_id, digest)?
                };
                if source.document.design.is_some() {
                    let trace = registry.runtime.trace();
                    if trace.is_enabled() {
                        let trace = crate::plan::review_source::ReviewTrace {
                            store: trace,
                            session_id: session_id.clone(),
                        };
                        source.trace = Some(trace);
                    }
                }
                if let Some(trace) = &source.trace {
                    trace.record(
                        "plan.review.capture",
                        capture_started.elapsed(),
                        source
                            .document
                            .design
                            .as_ref()
                            .map_or(0, |design| design.proposed_source.len()),
                    );
                }
                admission.check()?;
                if let Some(expected) = saved_source_digest {
                    ensure!(
                        expected == &source.saved_digest,
                        "saved plan source changed before recovering annotations"
                    );
                }
                if let Some(design) = &source.document.design {
                    source.files = Some(crate::plan::review_files::ReviewFiles::new(
                        design,
                        &source.rendered,
                        expanded_files,
                    )?);
                }
                let syntax_started = Instant::now();
                analyze_plan_source(&mut source, &self.syntax, || Ok(admission.check()?), None)
                    .await?;
                if let Some(trace) = &source.trace {
                    trace.record(
                        "plan.review.syntax",
                        syntax_started.elapsed(),
                        source.declaration_syntax.len(),
                    );
                }
                admission.check()?;
                controller.plan_review.reuse_symbols(&mut source)?;
                let warm = !source.is_historical() && source.document.design.is_some();
                let review_id = document.clone();
                let document = crate::plan::review_document::ReadOnlyPlanReview::new(
                    document.clone(),
                    view.clone(),
                    source,
                    width.clone(),
                    focused_annotation.clone(),
                )?;
                let opened = controller.plan_review.insert(document, admission)?;
                if warm {
                    review_standby::activate(&registry, &controller, review_id, sink).await;
                } else {
                    registry
                        .review_standby
                        .lock()
                        .await
                        .close_view(&session_id, &review_id);
                }
                return Ok(opened);
            }
            crate::buffer::session::PresentationRequest::PlanBody {
                document,
                saved_source_digest,
                file,
            } => {
                return controller
                    .plan_review
                    .load_body(document, saved_source_digest, file, &self.syntax)
                    .await;
            }
            crate::buffer::session::PresentationRequest::PlanAction {
                input,
                selected_blocks,
            } => {
                if matches!(
                    input.action.as_str(),
                    "walkthrough_next" | "walkthrough_previous"
                ) {
                    return controller
                        .plan_review
                        .walkthrough(input, &self.syntax)
                        .await;
                }
                let preview_trace = (input.action == "rename_entity").then(|| crate::plan::edit_trace::PlanEditTrace::new(
                    registry.runtime.trace(), &session_id, "plan.rename.preview",
                    &json!({"operation_id":format!("preview:{}:{}", input.document.0, input.sequence.0),
                        "document":input.document,"expected_version":input.revision})));
                let preview = preview_trace
                    .as_ref()
                    .map(|trace| trace.stage("preview.total"));
                let trace = if matches!(input.action.as_str(), "jump_entity" | "open") {
                    crate::declaration::trace::DeclarationTrace::new(
                        registry.runtime.trace(),
                        &session_id,
                        input,
                    )
                } else {
                    None
                };
                let total = trace.as_ref().map(|trace| trace.stage("total", None));
                if matches!(input.action.as_str(), "jump_entity" | "open") {
                    controller
                        .plan_review
                        .prepare_declaration_jump(input, trace.as_ref())
                        .await?;
                }
                let stage = trace.as_ref().map(|trace| trace.stage("action", None));
                let result = controller
                    .plan_review
                    .action(input.clone(), selected_blocks.as_deref())?;
                if let Some(stage) = preview {
                    stage.complete(json!({"count":result.get("rename").and_then(|rename|rename.get("preview")).and_then(Value::as_array).map_or(0,Vec::len)}));
                }
                if let Some(stage) = stage {
                    stage.complete(json!({}));
                }
                let result = serde_json::to_value(result)?;
                if let Some(stage) = total {
                    stage.complete(json!({}));
                }
                return Ok(result);
            }
            crate::buffer::session::PresentationRequest::PlanDefinition {
                input,
                source,
                target,
            } => {
                return controller.plan_review.definition(input, source, target);
            }
            crate::buffer::session::PresentationRequest::PlanSaveAnnotations {
                document,
                saved_source_digest,
                annotation,
            } => {
                controller.plan_review.save_annotations(
                    document,
                    saved_source_digest,
                    annotation.clone(),
                )?;
                return Ok(json!({"saved":true}));
            }
            crate::buffer::session::PresentationRequest::PlanView {
                document,
                view,
                width,
            } => {
                return controller
                    .plan_review
                    .view(document, view.clone(), width.clone());
            }
            crate::buffer::session::PresentationRequest::PlanClose { document } => {
                controller.plan_review.close(document).await?;
                registry
                    .review_standby
                    .lock()
                    .await
                    .close_view(&session_id, document);
                return Ok(json!({}));
            }
            _ => {}
        }
        if let crate::buffer::session::PresentationRequest::ToolExport { document } = request {
            let directory = PathBuf::from(&registry.initialize.data_root).join("tool-output");
            let path = controller
                .presentation
                .lock()
                .map_err(|_| anyhow::anyhow!("session presentation lock poisoned"))?
                .export_tool(&document, &directory, controller.trace.clone(), &session_id)?;
            return Ok(json!({"path":path}));
        }
        use crate::buffer::session::PresentationRequest;
        let indexed = if crate::storage::database::EVENT_HISTORY_ACTIVE
            && matches!(&request, PresentationRequest::Open { .. })
        {
            Some(crate::storage::HistoryReader::current(
                &controller.data_root,
            )?)
        } else {
            None
        };
        let mut presentation = controller
            .presentation
            .lock()
            .map_err(|_| anyhow::anyhow!("session presentation lock poisoned"))?;
        if matches!(
            &request,
            PresentationRequest::Open { .. } | PresentationRequest::Sync { .. }
        ) {
            // Read under the document lock so overlapping syncs cannot apply an older queue.
            let admitted = controller.exchange_owner.admitted_prompts()?;
            let input = controller.coordinator.submissions.snapshot()?;
            let route = controller.automatic_prompt_status_route()?;
            let steering = controller
                .parent_input
                .capture()
                .filter(crate::provider::SteeringTarget::is_open);
            let exchange = steering
                .as_ref()
                .and_then(|target| target.exchange())
                .cloned();
            presentation.replace_pending_input(admitted, &input, route, exchange)?;
        }
        if let Some(store) = &indexed
            && let PresentationRequest::Open {
                document,
                view,
                width,
            } = request
        {
            let opened = presentation.open_with_history(store, document, view, width)?;
            return Ok(serde_json::to_value(opened)?);
        }
        presentation.dispatch(request)
    }

    /// Construct the owner without discovering repositories, opening stores, or launching providers.
    pub fn new(
        repositories: Arc<RepositoryStore>,
        diff: Arc<DiffEngine>,
        syntax: Arc<SyntaxEngine>,
    ) -> Self {
        Self {
            background: crate::background::BackgroundManager::new(
                Arc::clone(&repositories),
                Arc::clone(&diff),
                Arc::clone(&syntax),
            ),
            repositories,
            diff,
            syntax,
            markdown_math: None,
            registry: Mutex::new(None),
            generation: Default::default(),
            accepting: AtomicBool::new(true),
            activity: RwLock::new(()),
        }
    }

    /// Share the host's asynchronous formula converter with generated session documents.
    pub fn with_markdown_math(mut self, convert: Arc<crate::markdown_math::MarkdownMath>) -> Self {
        self.background.set_markdown_math(Arc::clone(&convert));
        self.markdown_math = Some(convert);
        self
    }

    /// Open the first session and preserve structured lease-conflict recovery in the response.
    pub async fn open_session(
        &self,
        request_id: u64,
        initialize: InitializeRequest,
    ) -> Result<Response> {
        let _activity = self.admit().await?;
        match self
            .initialize(initialize, InitializationMode::Session)
            .await
        {
            Ok(snapshot) => Ok(Response::success(request_id, snapshot)?),
            Err(error) => Ok(initialize_failure(request_id, &error)),
        }
    }

    /// Start the opened conversation's provider without waiting for network initialization.
    pub async fn start_provider_session(
        &self,
        session_id: &str,
        sink: &MessageSender,
    ) -> Result<()> {
        let registry = self.registry().await?;
        let controller = registry.resolve(session_id).await?;
        fork_boundary::resume_waiting(&registry, &controller, sink).await?;
        controller.start_provider(sink).await;
        Ok(())
    }

    /// Initialize shared runtime services without creating or selecting a session.
    pub async fn initialize_services(
        &self,
        request_id: u64,
        initialize: InitializeRequest,
    ) -> Result<Response> {
        let _activity = self.admit().await?;
        match self
            .initialize(initialize, InitializationMode::Services)
            .await
        {
            Ok(result) => Ok(Response::success(request_id, result)?),
            Err(error) => Ok(initialize_failure(request_id, &error)),
        }
    }

    /// Keep caller transport preparation free of lifecycle mutation and execution ownership.
    pub async fn prepare(
        &self,
        _session_id: Option<&str>,
        _method: RuntimeMethod,
    ) -> Result<Option<ExecutionPermit>> {
        let _activity = self.admit().await?;
        Ok(None)
    }

    /// Resolve task commands before choosing provider execution admission.
    ///
    /// Preserves command identity across repeated normalization and resolves
    /// acceptance replay from its receipt before consulting the current task.
    pub async fn normalize_request(
        &self,
        _session_id: Option<&str>,
        request: &mut Request,
    ) -> Result<Option<PreparedQuestionRequest>> {
        use serde::Deserialize;
        use session_command::SessionCommand;
        let method = RuntimeMethod::decode(&request.method)?;
        if method == RuntimeMethod::SessionQuestionAnswerBatch {
            let batch: crate::question::QuestionBatch =
                serde_json::from_value(std::mem::take(&mut request.params))?;
            request.method = "session.question.answer".into();
            request.params = json!({"batch": &batch});
            return Ok(Some(PreparedQuestionRequest(QuestionPayload::Batch(batch))));
        }
        if matches!(
            method,
            RuntimeMethod::SessionQuestionAnswer | RuntimeMethod::SessionQuestionSkip
        ) && let Some(command) = request.params.get("command")
        {
            let command = crate::question::QuestionCommand::deserialize(command)?;
            request.method = "session.question.answer".into();
            return Ok(Some(PreparedQuestionRequest(QuestionPayload::Command(
                command,
            ))));
        }
        if matches!(
            method,
            RuntimeMethod::SessionQuestionAnswer | RuntimeMethod::SessionQuestionSkip
        ) {
            normalize_operation_id(&mut request.params);
            return Ok(None);
        }
        let mut candidate = request.clone();
        normalize_operation_id(&mut candidate.params);
        if method == RuntimeMethod::SessionQuestionContinue {
            request.params = candidate.params;
            return Ok(None);
        }
        let command = SessionCommand::parse_request(&candidate)?;
        if let Some(command) = command {
            let identity = request.params.get("_command").cloned();
            *request = command.to_request(request.id)?;
            if let Some(identity) = identity {
                request.params["_command"] = identity;
            }
        } else {
            request.params = candidate.params;
        }
        Ok(None)
    }

    /// Persist transition ordering before the admitted request begins execution.
    pub async fn prepare_task(&self, session_id: Option<&str>, request: &Request) -> Result<()> {
        let _activity = self.admit().await?;
        let registry = self.registry().await?;
        let session_id = session_id.context("an explicit session_id is required")?;
        let controller = registry.resolve(session_id).await?;
        let mut request = request.clone();
        if let Some(params) = request.params.as_object_mut() {
            params.remove("_command");
        }
        // Share the owner-command alias set with the transport coordinator, so an alias such as
        // conversation-only undo is never admitted by one boundary and rejected by the other.
        anyhow::ensure!(
            command::handles_owner_command(&controller, &request)?,
            "unsupported owner task action"
        );
        Ok(())
    }

    /// Route an operation without transferring a host-held execution permit.
    /// Provider-bound host requests use `dispatch_admitted` with the permit from `prepare`.
    pub async fn dispatch(
        &self,
        session_id: Option<String>,
        request: Request,
        sink: &MessageSender,
    ) -> Result<()> {
        self.dispatch_admitted(session_id, request, sink, None, None)
            .await
    }

    /// Publish completion only after the admitted execution and composer capture are released.
    pub async fn dispatch_admitted(
        &self,
        session_id: Option<String>,
        mut request: Request,
        sink: &MessageSender,
        admission: Option<ExecutionPermit>,
        question: Option<PreparedQuestionRequest>,
    ) -> Result<()> {
        let question = match question {
            Some(question) => Some(question),
            None => {
                self.normalize_request(session_id.as_deref(), &mut request)
                    .await?
            }
        };
        let identity = request
            .params
            .as_object_mut()
            .and_then(|params| params.remove("_command"));
        if request.method == "session.command.status.get" {
            let registry = self.registry().await?;
            let session_id = session_id
                .as_deref()
                .context("an explicit session_id is required")?;
            let controller = registry.resolve(session_id).await?;
            return command::respond_status(&controller, &request, sink).await;
        }
        let Some(identity) = identity else {
            return Box::pin(self.dispatch_request(session_id, request, sink, admission, question))
                .await;
        };
        let identity: CommandIdentity = serde_json::from_value(identity)?;
        if cancellation::handles(&request)
            || native_permission::handles(&request)
            || native_settings::handles(&request)
            || compaction::handles(&request)
            || local_configuration::handles(&request)
        {
            request
                .params
                .as_object_mut()
                .context("command parameters must be an object")?
                .entry("operation_id")
                .or_insert_with(|| json!(identity.id));
        }
        let registry = self.registry().await?;
        let owner_id = session_id
            .as_deref()
            .context("an explicit session_id is required")?;
        let controller = registry.resolve(owner_id).await?;
        if let Some(epoch) = &identity.runtime_epoch {
            ensure!(
                epoch == controller.observer.runtime_epoch(),
                "command belongs to a previous host lifetime"
            );
        }
        if command::handles_owner_command(&controller, &request)? {
            request
                .params
                .as_object_mut()
                .context("command parameters must be an object")?
                .entry("operation_id")
                .or_insert_with(|| json!(identity.id));
            return Box::pin(self.dispatch_request(session_id, request, sink, admission, question))
                .await;
        }
        let lease = match controller.coordinator.admit(&identity, &request)? {
            CommandAdmission::Recorded(response) => {
                return Ok(sink.send_response(response).await?);
            }
            CommandAdmission::Pending => {
                return Ok(sink
                    .send_response(Response::failure(
                        request.id,
                        "outcome_unknown",
                        "The original command is still being reconciled",
                    ))
                    .await?);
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
                        SessionEvent {
                            session_id: publication_session.clone(),
                            event: "command_completed".into(),
                            payload: json!({"id":command_id,"revision":0}),
                        },
                        None,
                    )
                    .map_err(std::io::Error::other)?;
            }
            Ok(())
        });
        let result =
            Box::pin(self.dispatch_request(session_id, request, &recorded, admission, question))
                .await;
        if let Err(error) = &result {
            let code = if error.is::<crate::broker::RequestNotAdmitted>() {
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
                SessionEvent {
                    session_id: controller.observer.session_id().into(),
                    event: "command_completed".into(),
                    payload: json!({"id":identity.id,"revision":0}),
                },
                None,
            )?;
        }
        drop(lease);
        result
    }

    async fn dispatch_request(
        &self,
        session_id: Option<String>,
        mut request: Request,
        sink: &MessageSender,
        mut admission: Option<ExecutionPermit>,
        question: Option<PreparedQuestionRequest>,
    ) -> Result<()> {
        let method = RuntimeMethod::decode(&request.method)?;
        if method == RuntimeMethod::HostShutdown {
            let initialized = self.registry.lock().await.is_some();
            self.shutdown(Duration::from_secs(2)).await?;
            let result = if initialized {
                json!({"shutdown":true})
            } else {
                json!({"stopped":true})
            };
            sink.send_terminal_response(Response::success(request.id, result)?)?;
            return Ok(());
        }
        if method == RuntimeMethod::ProviderRegistryList {
            let result = json!({
                "default_provider": forge_providers::registry::default_id(),
                "providers": forge_providers::registry::descriptors(),
            });
            sink.send_response(Response::success(request.id, result)?)
                .await?;
            return Ok(());
        }
        if matches!(
            method,
            RuntimeMethod::SettingsProviderGet | RuntimeMethod::SettingsProviderSet
        ) && let Some(root) = request.params.get("data_root").and_then(Value::as_str)
        {
            let root = PathBuf::from(root);
            if method == RuntimeMethod::SettingsProviderSet {
                let provider = request.params["provider"]
                    .as_str()
                    .context("provider is required")?;
                forge_providers::registry::select(provider)?;
                crate::storage::preferences::host_set(&root, "provider", &provider)?;
            }
            let provider = crate::storage::preferences::host_get::<String>(&root, "provider")?;
            sink.send_response(Response::success(request.id, json!({"provider":provider}))?)
                .await?;
            return Ok(());
        }
        let _activity = self.admit().await?;
        let registry = self.registry().await?;
        registry.runtime.lsp.attach(sink.clone());
        if shared::handles(method) {
            return shared::dispatch(registry, session_id, request, sink).await;
        }
        if method == RuntimeMethod::SessionPreview {
            let root = PathBuf::from(&registry.initialize.data_root);
            let preview: crate::broker::SessionPreviewRequest =
                serde_json::from_value(request.params)?;
            let request_id = Some(request.id);
            let submitted = Instant::now();
            let result = self
                .repositories
                .reads
                .submit_wait(
                    root.as_os_str().len() + preview.session_id.len(),
                    move |cancellation| {
                        cancellation.check()?;
                        preview.trace_phase(request_id, "read_queue", submitted);
                        let snapshot = preview.read(&root, request_id)?;
                        let started = Instant::now();
                        let result = serde_json::to_value(snapshot)?;
                        preview.trace_phase(request_id, "encode_result", started);
                        Ok(result)
                    },
                )
                .await?
                .finish()
                .await?;
            sink.send_response(Response::success(request.id, result)?)
                .await?;
            return Ok(());
        }
        let session_id = session_id.context("an explicit session_id is required")?;
        if method == RuntimeMethod::SessionAttachmentImport {
            registry.resolve(&session_id).await?;
            let root = PathBuf::from(&registry.initialize.data_root);
            let path = PathBuf::from(
                request
                    .params
                    .get("path")
                    .and_then(Value::as_str)
                    .context("attachment path is required")?,
            );
            ensure!(path.is_absolute(), "attachment path must be absolute");
            let number = request
                .params
                .get("number")
                .and_then(Value::as_u64)
                .unwrap_or(1);
            let input_bytes = path.as_os_str().len() + root.as_os_str().len();
            let result = self
                .repositories
                .reads
                .submit_wait(input_bytes, move |cancellation| {
                    cancellation.check()?;
                    let objects = crate::storage::writer::HistoryWriter::lease_for(&root)?
                        .objects
                        .clone();
                    let attachment = crate::attachment::Attachment::import_in(&objects, &path)?;
                    cancellation.check()?;
                    Ok(serde_json::to_value(attachment.selection(number)?)?)
                })
                .await?
                .finish()
                .await?;
            sink.send_response(Response::success(request.id, result)?)
                .await?;
            return Ok(());
        }
        let edit_trace = if matches!(
            method,
            RuntimeMethod::SessionPlanEntityRename
                | RuntimeMethod::SessionPlanTestDelete
                | RuntimeMethod::SessionPlanCheckUpdate
        ) {
            let params = request
                .params
                .as_object_mut()
                .context("plan edit requires an object")?;
            params
                .entry("operation_id")
                .or_insert_with(|| json!(format!("request:{}", request.id)));
            Some(crate::plan::edit_trace::PlanEditTrace::new(
                registry.runtime.trace(),
                &session_id,
                &request.method,
                &request.params,
            ))
        } else {
            None
        };
        let edit_total = edit_trace
            .as_ref()
            .map(|trace| trace.stage("service.total"));
        let capture_stage = edit_trace
            .as_ref()
            .map(|trace| trace.stage("service.capture_submission"));
        // Normalization rewrites `session.plan.accept` into the `execute` owner command,
        // so acceptance from PlanReview is recognized by its review document. Without
        // this capture the command carries no reviewed digest and would accept
        // whichever revision is latest instead of the one the user reviewed.
        let reviewed_execute = method == RuntimeMethod::SessionCommandApply
            && request.params["action"] == "execute"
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
            let controller = registry.resolve(&session_id).await?;
            if !task_state::normalize_review_retry(&controller, &mut request).await? {
                let params = request
                    .params
                    .as_object_mut()
                    .context("plan review submission requires an object")?;
                params.remove("review_document");
                if let Some(review) = params.remove("review") {
                    let input =
                        serde_json::from_value::<forge_buffer::input::DocumentInput>(review)?;
                    if matches!(
                        method,
                        RuntimeMethod::SessionPlanTestDelete
                            | RuntimeMethod::SessionPlanCheckUpdate
                            | RuntimeMethod::SessionPlanEntityRename
                    ) {
                        params.insert(
                            "review_document".into(),
                            serde_json::to_value(&input.document)?,
                        );
                    }
                    if let Some(annotation) = params.remove("draft_annotation") {
                        let digest = params
                            .remove("draft_source_digest")
                            .and_then(|value| value.as_str().map(str::to_owned))
                            .context("plan annotation capture requires its saved source digest")?;
                        let annotation_stage = edit_trace
                            .as_ref()
                            .map(|trace| trace.stage("service.save_draft_annotations"));
                        controller.plan_review.save_annotations(
                            &input.document,
                            &digest,
                            serde_json::from_value(annotation)?,
                        )?;
                        if let Some(stage) = annotation_stage {
                            stage.complete(json!({}));
                        }
                    }
                    let captured = controller.plan_review.submission(input)?;
                    for (key, value) in captured
                        .as_object()
                        .context("plan review capture is not an object")?
                    {
                        // Acceptance needs only the reviewed identity. Its saved comments
                        // travel as draft annotations; passing them as execute
                        // annotations would turn the acceptance into a revision request.
                        if reviewed_execute && !matches!(key.as_str(), "plan_id" | "digest") {
                            continue;
                        }
                        params.insert(key.clone(), value.clone());
                    }
                }
            }
        }
        if let Some(stage) = capture_stage {
            stage.complete(json!({}));
        }
        let result = Box::pin(route_request(
            registry,
            session_id,
            request,
            method,
            sink,
            &self.syntax,
            RequestAdmission {
                execution: &mut admission,
                question,
            },
        ))
        .await;
        if let Some(stage) = edit_total {
            stage.complete(json!({"status":if result.is_ok() { "completed" } else { "failed" }}));
        }
        result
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

    /// Capture the initialized storage root before detached shutdown releases the registry.
    pub async fn initialized_data_root(&self) -> Option<PathBuf> {
        self.registry
            .lock()
            .await
            .as_ref()
            .map(|registry| PathBuf::from(&registry.initialize.data_root))
    }

    /// Quiesce every session owner, then release provider runtimes, presentations, and leases.
    async fn shutdown_sessions(&self, deadline: Duration) -> Result<()> {
        tokio::time::timeout(deadline, async {
            let registry = self.registry.lock().await.clone();
            if let Some(registry) = &registry {
                registry.fork_wait_shutdown.send_replace(true);
                review_standby::shutdown(registry).await?;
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
                    let session = controller.observer.session_id();
                    controller.trace.record(
                        session,
                        "service.shutdown.stage",
                        json!({"stage":"exchange_owner"}),
                    );
                    controller.finish_exchange_owner().await?;
                    // Retire unclaimed fixture holds only after the owner has recorded and
                    // collected its shutdown stop. Cancelling them first fabricates a native
                    // interruption before that stop has an owning invocation.
                    if let Some(control) = controller.provider_handle().mock_response_control() {
                        control
                            .cancel_session(controller.observer.session_id())
                            .await?;
                    }
                    controller.trace.record(
                        session,
                        "service.shutdown.stage",
                        json!({"stage":"prompt_settlement"}),
                    );
                    controller.finish_prompt_workers().await?;
                    controller.trace.record(
                        session,
                        "service.shutdown.stage",
                        json!({"stage":"provider_startup"}),
                    );
                    let mut startup = controller.provider_startup.lock().await;
                    if let Some(task) = startup.as_mut() {
                        task.await
                            .context("provider startup failed during shutdown")?;
                        startup.take();
                    }
                    controller.trace.record(
                        session,
                        "service.shutdown.stage",
                        json!({"stage":"input_worker"}),
                    );
                    let mut input = controller.input_task.lock().await;
                    if let Some(task) = input.as_mut() {
                        task.await.context("input worker shutdown failed")?;
                        input.take();
                    }
                    controller.trace.record(
                        session,
                        "service.shutdown.stage",
                        json!({"stage":"subscriptions"}),
                    );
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
            if let Some(registry) = &registry {
                for controller in registry.controller_by_id.read().await.values() {
                    controller.trace.record(
                        controller.observer.session_id(),
                        "service.shutdown.stage",
                        json!({"stage":"service_activity"}),
                    );
                }
            }
            let _quiescence = self.activity.write().await;
            if let Some(registry) = &registry {
                for controller in registry.controller_by_id.read().await.values() {
                    controller.trace.record(
                        controller.observer.session_id(),
                        "service.shutdown.stage",
                        json!({"stage":"service_activity_collected"}),
                    );
                }
            }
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
                for controller in &controllers {
                    controller.trace.record(
                        controller.observer.session_id(),
                        "service.shutdown.stage",
                        json!({"stage":"provider_runtime"}),
                    );
                }
                registry
                    .runtime
                    .shutdown()
                    .await
                    .context("collect Harness provider runtime")?;
                for controller in controllers {
                    controller.trace.record(
                        controller.observer.session_id(),
                        "service.shutdown.stage",
                        json!({"stage":"session_observation"}),
                    );
                    controller.finish_session_events().await?;
                    controller
                        .presentation
                        .lock()
                        .map_err(|_| anyhow::anyhow!("session presentation lock poisoned"))?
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
    ) -> Result<Value> {
        crate::storage::layout::prepare(PathBuf::from(&initialize.data_root).as_path())?;
        let startup_started = std::time::Instant::now();
        let mut startup_timing = serde_json::Map::new();
        let mut harness = self.registry.lock().await;
        startup_timing.insert(
            "registry_ready_ms".into(),
            json!(startup_started.elapsed().as_secs_f64() * 1000.0),
        );
        if let Some(registry) = harness.as_ref() {
            ensure!(
                registry.initialize.data_root == initialize.data_root
                    && registry.initialize.workspace == initialize.workspace,
                "runtime is already initialized for a different workspace or data root"
            );
            if mode == InitializationMode::Services {
                return Ok(json!({"initialized":true}));
            }
            ensure!(
                registry.initial_session_id.get().is_none(),
                "Harness is already initialized"
            );
        }
        let bootstrap_trace =
            crate::trace::TraceStore::open(PathBuf::from(&initialize.data_root).as_path())?;
        if let Some(root) = &initialize.config_dir {
            crate::settings::SettingsStore::open(PathBuf::from(&initialize.data_root).as_path())?
                .configure_catalog(PathBuf::from(root).as_path())?;
        }
        startup_timing.insert(
            "settings_catalog_ms".into(),
            json!(startup_started.elapsed().as_secs_f64() * 1000.0),
        );
        let repository = self
            .repositories
            .open(PathBuf::from(&initialize.workspace))
            .await?;
        startup_timing.insert(
            "repository_ready_ms".into(),
            json!(startup_started.elapsed().as_secs_f64() * 1000.0),
        );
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
            BrokerRuntime::initialize(
                &initialize,
                workspace_kind,
                Arc::clone(&self.repositories),
                Arc::clone(&self.diff),
            )?
        };
        drop(bootstrap_trace);
        startup_timing.insert(
            "runtime_ready_ms".into(),
            json!(startup_started.elapsed().as_secs_f64() * 1000.0),
        );
        if mode == InitializationMode::Services {
            crate::storage::writer::HistoryWriter::lease_for(
                PathBuf::from(&initialize.data_root).as_path(),
            )?;
            *harness = Some(SessionControllerRegistry::new(None, runtime, initialize));
            return Ok(json!({"initialized":true,"startup_timing":{"phases":startup_timing}}));
        }
        // Services-only initialization may already have resolved sessions in this registry, each
        // holding its session lock. Selecting one of them adopts its live controller, because a
        // second broker would collide with this process's own lock.
        let existing = harness.clone();
        let force_new_session = initialize.new_session_name.is_some()
            || initialize.lease_conflict_action.as_deref() == Some("new");
        let mut adopted = match (&existing, &initialize.session_id) {
            (Some(registry), Some(session_id)) if !force_new_session => registry
                .controller_by_id
                .read()
                .await
                .get(session_id)
                .cloned(),
            _ => None,
        };
        let mut broker_timing = Value::Null;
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
                    broker_timing =
                        serde_json::to_value(std::mem::take(&mut broker.startup_timing))?;
                    adopted = Some(SessionController::new(broker).await?);
                }
                Err(error) => {
                    // The default selection can pick a session this registry already owns.
                    let owned = match (&existing, error.downcast_ref::<SessionLeaseConflict>()) {
                        (Some(registry), Some(conflict)) => registry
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
        startup_timing.insert(
            "broker_ready_ms".into(),
            json!(startup_started.elapsed().as_secs_f64() * 1000.0),
        );
        let snapshot = controller.observer.client_snapshot()?;
        let mut result = serde_json::to_value(&snapshot)?;
        let data_root = PathBuf::from(&initialize.data_root);
        startup_timing.insert(
            "snapshot_serialized_ms".into(),
            json!(startup_started.elapsed().as_secs_f64() * 1000.0),
        );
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
                    .map_err(|_| anyhow::anyhow!("Harness is already initialized"))?;
            }
            None => {
                *harness = Some(SessionControllerRegistry::new(
                    Some((snapshot.session.id.clone(), controller)),
                    runtime,
                    initialize,
                ));
            }
        }
        startup_timing.insert(
            "controller_ready_ms".into(),
            json!(startup_started.elapsed().as_secs_f64() * 1000.0),
        );
        result["startup_timing"] = json!({"phases":startup_timing,"broker":broker_timing});
        // The session is registered, so no later failure can discard a notice this start took.
        // A failed take leaves the session usable and the notice pending for the next start.
        match crate::storage::layout::take_reset_notice(&data_root) {
            Ok(Some(notice)) => result["storage_notice"] = json!(notice),
            Ok(None) => {}
            Err(error) => {
                tracing::warn!(target: "forge::harness", event_name = "storage.reset_notice.failed",
                    error = %format_args!("{error:#}"));
            }
        }
        Ok(result)
    }
}

/// Owns one session's serialized state machine and out-of-band control lanes.
struct SessionController {
    publications: Arc<crate::exchange::SessionPublications>,
    prompt_workers: Mutex<prompt::PromptWorkers>,
    questions: Arc<crate::question::QuestionController>,
    provider_startup: Mutex<Option<provider_lifecycle::ProviderStartupTask>>,
    provider_startup_error: std::sync::Mutex<Option<String>>,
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
    /// Ready is terminal for this session's native fork. Ordinary input reads it without the broker.
    provider_fork_ready: AtomicBool,
    /// Name the automatic plan acceptance whose stop was last reported, so input admission
    /// reports a journaled acceptance it will not resubmit once rather than on every pass.
    stopped_plan_acceptance: std::sync::Mutex<Option<String>>,
    /// Fail every later provider initialization, so tests reach a restart that cannot finish.
    ///
    /// No provider boundary fails restart initialization, because it opens no native session.
    #[cfg(test)]
    initialization_fails: AtomicBool,
    trace: Arc<crate::trace::TraceStore>,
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
    review_answer_lane: Mutex<HashMap<uuid::Uuid, Arc<Mutex<()>>>>,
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
    async fn new(broker: HarnessBroker) -> Result<Arc<Self>> {
        let check_runs = crate::checks::owner::CheckOwnerRuns::new(broker.checks());
        Self::with_check_runs(broker, check_runs).await
    }

    /// Start the exchange owner with its check collection state.
    async fn with_check_runs(
        mut broker: HarnessBroker,
        check_runs: crate::checks::owner::CheckOwnerRuns,
    ) -> Result<Arc<Self>> {
        let observer = broker.observer();
        let session_id = observer.session_id().to_owned();
        // The inherited model settings are checked against the catalog after the open, in
        // `resolve_inherited_model_settings`, because a slow model list must not hold the open.
        // Recovery leaves an exchange interrupted by host loss finalizing; capture its closing
        // checkpoint before the first snapshot, so no client observes it as still saving.
        let started = Instant::now();
        broker.settle_recovered_finalization().await;
        tracing::info!(target: "forge::harness", event_name = "session.startup.phase",
            session_id, phase = "recovered_finalization",
            elapsed_ms = started.elapsed().as_secs_f64() * 1000.0);
        let started = Instant::now();
        observer.publish_client_snapshot(&broker)?;
        tracing::info!(target: "forge::harness", event_name = "session.startup.phase",
            session_id, phase = "controller_snapshot",
            elapsed_ms = started.elapsed().as_secs_f64() * 1000.0);
        let started = Instant::now();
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
        let (exchange_owner, exchange_driver) = crate::exchange::ExchangeOwner::channel(
            &broker.data_root,
            &catalog_request.harness_session_id,
        )?;
        broker.question_events = Some(exchange_owner.question_events());
        let publications = Arc::new(crate::exchange::SessionPublications::open(
            &broker.data_root,
            &catalog_request.harness_session_id,
        )?);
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
            provider_fork_ready: AtomicBool::new(matches!(
                broker.provider_fork_state(),
                ProviderForkState::Ready
            )),
            #[cfg(test)]
            initialization_fails: AtomicBool::new(false),
            trace: broker.trace.clone(),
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
            review_answer_lane: Mutex::default(),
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
            controller.trace.clone(),
            controller.observer.session_id().to_owned(),
            crate::exchange::OwnerServices {
                provider_lifecycle: controller.provider_lifecycle(),
                publications: controller.publications.clone(),
                input: controller.coordinator.submissions.clone(),
                check_inbox: controller.observer.check_inbox.clone(),
                submissions: controller.submission_store.clone(),
                provider: controller.provider.clone(),
                provider_lane: controller.provider_lane.clone(),
                catalog: controller.catalog_request.clone(),
                resource_revision: controller.mcp_revision.clone(),
                root: controller.data_root.clone(),
                history: crate::storage::writer::HistoryWriter::for_root(&controller.data_root)?,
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
        tracing::info!(target: "forge::harness", event_name = "session.startup.phase",
            session_id, phase = "controller_services",
            elapsed_ms = started.elapsed().as_secs_f64() * 1000.0);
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
        if let Some(mut startup) = self.provider_startup.lock().await.take()
            && tokio::time::timeout(FAILED_OWNER_STOP_BOUND, &mut startup.task)
                .await
                .is_err()
        {
            startup.task.abort();
        }
        self.stop_inherited_model_resolution();
        self.input_stopping.store(true, Ordering::Release);
        self.coordinator.submissions.changed.notify_one();
        self.plan_review.close_all()?;
        if let Some(task) = self.exchange_task.lock().await.take() {
            task.abort();
            if let Err(error) = task.await
                && !error.is_cancelled()
            {
                tracing::warn!(target: "forge::harness", event_name = "service.reopen.owner_panicked",
                    session_id = %session_id, error = %error);
            }
        }
        for (stage, stopped) in [
            (
                "prompt_workers",
                tokio::time::timeout(FAILED_OWNER_STOP_BOUND, self.finish_prompt_workers())
                    .await
                    .map_err(anyhow::Error::from)
                    .and_then(|stopped| stopped),
            ),
            (
                "session_tasks",
                tokio::time::timeout(
                    FAILED_OWNER_STOP_BOUND,
                    self.stop_session_tasks("before reopening"),
                )
                .await
                .map_err(anyhow::Error::from)
                .and_then(|stopped| stopped),
            ),
        ] {
            if let Err(error) = stopped {
                tracing::warn!(target: "forge::harness", event_name = "service.reopen.task_unfinished",
                    session_id = %session_id, stage, error = %format_args!("{error:#}"));
            }
        }
        let owner = crate::provider::ThreadOwner::root(&session_id);
        let registry = self.broker.lock().await.execution_registry();
        let mut retired = false;
        for attempt in 1..=FAILED_OWNER_RETIREMENT_ATTEMPTS {
            match tokio::time::timeout(FAILED_OWNER_STOP_BOUND, registry.forget(&owner)).await {
                Ok(Ok(())) => {
                    retired = true;
                    break;
                }
                Ok(Err(error)) => self.trace.record(
                    &session_id,
                    "service.session.reopen.retirement_failed",
                    json!({"attempt": attempt, "cause": "provider_error",
                        "kind": format!("{:?}", crate::provider::lifecycle_error::diagnostic(
                            forge_provider_api::ProviderOperation::ThreadClose, &error).kind())}),
                ),
                Err(_) => self.trace.record(
                    &session_id,
                    "service.session.reopen.retirement_failed",
                    json!({"attempt": attempt, "cause": "timeout"}),
                ),
            }
        }
        if !retired {
            self.trace.record(
                &session_id,
                "service.session.reopen.terminated",
                json!({"attempts": FAILED_OWNER_RETIREMENT_ATTEMPTS}),
            );
            tokio::time::timeout(FAILED_OWNER_STOP_BOUND, registry.terminate(&owner))
                .await
                .context("the failed provider binding did not terminate in time")?
                .context("terminate the failed provider binding")?;
        }
        self.presentation
            .lock()
            .map_err(|_| anyhow::anyhow!("session presentation lock poisoned"))?
            .close_all()?;
        if let Err(error) = self.broker.lock().await.release_lease() {
            tracing::warn!(target: "forge::harness", event_name = "service.reopen.lease_retained",
                session_id = %session_id, error = %format_args!("{error:#}"));
        }
        self.coordinator.execution.close();
        self.coordinator.control.close();
        Ok(())
    }

    /// Join the input worker and stop the session's subscriptions and observation listener.
    ///
    /// The caller has marked input as stopping and collected the exchange owner, so the input
    /// worker ends by itself. The listeners have no work to finish and are aborted. `stage`
    /// names the caller's purpose in each failure, such as "before deletion".
    async fn stop_session_tasks(&self, stage: &str) -> Result<()> {
        {
            let mut input = self.input_task.lock().await;
            if let Some(task) = input.as_mut() {
                task.await
                    .with_context(|| format!("input worker failed {stage}"))?;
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
                    return Err(error)
                        .with_context(|| format!("session subscription failed {stage}"));
                }
                slot.take();
            }
        }
        let mut observation = self.session_event_task.lock().await;
        if let Some(task) = observation.as_mut() {
            task.abort();
            if let Err(error) = task.await
                && !error.is_cancelled()
            {
                return Err(error).with_context(|| format!("session observation failed {stage}"));
            }
            observation.take();
        }
        Ok(())
    }

    async fn finish_exchange_owner(&self) -> Result<()> {
        let mut task = self.exchange_task.lock().await;
        if let Some(pending) = task.as_mut() {
            self.exchange_owner.close().await;
            pending
                .await
                .context("exchange owner failed during shutdown")?;
            task.take();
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
            if let Err(error) = attached {
                tracing::warn!(
                    session_id = controller.observer.session_id(),
                    %error,
                    "provider recovery behind a queued input did not finish"
                );
            }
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
    provider_fork_by_id: RwLock<HashMap<String, Arc<ProviderForkGate>>>,
    review_standby: Mutex<review_standby::ReviewStandbyPool>,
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
    outcome: Mutex<Option<std::result::Result<(), String>>>,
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
    async fn complete(&self, outcome: std::result::Result<(), String>) {
        *self.outcome.lock().await = Some(outcome);
        self.notify.notify_waiters();
    }

    /// Wait for provider preparation without blocking unrelated session controllers.
    async fn wait(&self) -> Result<()> {
        loop {
            let notified = self.notify.notified();
            if let Some(outcome) = self.outcome.lock().await.clone() {
                return outcome.map_err(anyhow::Error::msg);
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
            provider_fork_by_id: RwLock::new(HashMap::new()),
            review_standby: Mutex::default(),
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
            SessionMessageDelivery::Queue => ("queue", 0),
            SessionMessageDelivery::Steer => (
                "auto",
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
        let operation: crate::input::InputOperation = crate::codec::from_value(json!({
            "id": message.input_id,
            "control_revision": control_revision,
            "action": {"kind": "submit", "message": {
                "id": message.input_id, "text": turn.label(), "intent": intent, "attachments": [],
            }},
        }))?;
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
                    anyhow::bail!(
                        "target session {target_session_id} rejected the message: {rejection}"
                    )
                }
                None => Ok(()),
            },
            (Err(error), None) => Err(anyhow::Error::new(error).context(format!(
                "target session {target_session_id} did not accept the message"
            ))),
            (Ok(_), None) => {
                anyhow::bail!(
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
    async fn resolve(&self, session_id: &str) -> Result<Arc<SessionController>> {
        {
            let controllers = self.controller_by_id.read().await;
            ensure!(
                self.stopped_epoch(session_id).is_none(),
                "Harness session is stopped. Resume it before using it."
            );
            if let Some(controller) = controllers.get(session_id) {
                return Ok(controller.clone());
            }
        }
        let mut controllers = self.controller_by_id.write().await;
        ensure!(
            self.stopped_epoch(session_id).is_none(),
            "Harness session is stopped. Resume it before using it."
        );
        if let Some(controller) = controllers.get(session_id) {
            return Ok(controller.clone());
        }
        let controller = self.load_controller(session_id).await?;
        controllers.insert(session_id.to_owned(), controller.clone());
        Ok(controller)
    }

    /// Get the owner epoch fenced by a user stop while holding the controller map lock.
    fn stopped_epoch(&self, session_id: &str) -> Option<String> {
        self.stopped_epoch_by_id
            .lock()
            .expect("stopped session map poisoned")
            .get(session_id)
            .cloned()
    }

    /// Load a saved session while the controller map writer excludes other owners.
    async fn load_controller(&self, session_id: &str) -> Result<Arc<SessionController>> {
        let mut initialize = self.initialize.clone();
        initialize.session_id = Some(session_id.to_owned());
        initialize.new_session_name = None;
        initialize.lease_conflict_action = None;
        let runtime = self.runtime.clone();
        let broker = tokio::task::spawn_blocking(move || {
            HarnessBroker::initialize_with_runtime(initialize, runtime)
        })
        .await
        .context("Harness session resume worker failed")??;
        anyhow::ensure!(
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
        anyhow::ensure!(
            session.background.is_none(),
            "source session is a Background conversation"
        );
        let workspace = match self.runtime.workspace_kind() {
            crate::workspace::WorkspaceKind::Git(path)
            | crate::workspace::WorkspaceKind::Untracked(path) => path,
        };
        anyhow::ensure!(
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
            self.stopped_epoch(session_id).is_some()
        };
        if stopped {
            let mut controllers = self.controller_by_id.write().await;
            ensure!(
                !controllers.contains_key(session_id),
                "Harness session stop has not completed"
            );
            let controller = self.load_controller(session_id).await?;
            controllers.insert(session_id.to_owned(), controller.clone());
            self.stopped_epoch_by_id
                .lock()
                .expect("stopped session map poisoned")
                .remove(session_id);
            return Ok(controller);
        }
        let controller = self.resolve(session_id).await?;
        if !controller.execution_failed() {
            return Ok(controller);
        }
        controller
            .trace
            .record(session_id, "service.session.reopen", json!({}));
        // Every phase of the stop is bounded inside it, so it cannot hold the reopen lock forever.
        let stopped = controller.stop_failed_owner().await;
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
            ProviderForkState::BoundaryUnavailable { message, .. } => anyhow::bail!("{message}"),
            ProviderForkState::WaitingForTurn { turn_id, .. } => {
                let gate = fork_boundary::resume_waiting(self, controller, message_sink).await?;
                if let Some(gate) = gate {
                    return gate.wait().await;
                }
                match controller.broker.lock().await.provider_fork_state() {
                    ProviderForkState::Ready => return Ok(()),
                    ProviderForkState::BoundaryUnavailable { message, .. } => {
                        anyhow::bail!("{message}")
                    }
                    ProviderForkState::WaitingForTurn { .. } => {
                        anyhow::bail!("fork is waiting for source turn {turn_id}")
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
                            for event in status_events {
                                // A closed editor connection leaves nothing to show the row to;
                                // the attempt still runs for the input that waits on it.
                                let _ = message_sink.send_event(event).await;
                            }
                            fork_task.spawn(run_provider_fork(
                                Arc::clone(self),
                                Arc::clone(controller),
                                Arc::clone(&gate),
                                provider_request,
                                None,
                                Ok(None),
                                message_sink.clone(),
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
fn fork_source_is_executing(error: &crate::provider::ProviderError) -> bool {
    match error {
        crate::provider::ProviderError::Failure(failure) => {
            failure.operation() == forge_provider_api::ProviderOperation::ThreadFork
                && failure.kind() == forge_provider_api::ProviderFailureKind::ExecutionActive
                && failure.disposition() == forge_provider_api::FailureDisposition::Unchanged
        }
        crate::provider::ProviderError::PreparationFailed(source) => {
            fork_source_is_executing(source)
        }
        _ => false,
    }
}

/// Run one native fork attempt for a durable child and publish its outcome through the gate.
///
/// `announcement` holds the outcome until the client has learned of the child, keeping the fork
/// response and `session_created` ahead of the ready or failed event. A dropped sender releases
/// the outcome, so a failed announcement still records it.
async fn run_provider_fork(
    registry: Arc<SessionControllerRegistry>,
    child_controller: Arc<SessionController>,
    gate: Arc<ProviderForkGate>,
    provider_request: crate::provider::ProviderForkRequest,
    announcement: Option<tokio::sync::oneshot::Receiver<()>>,
    source_reservation: std::result::Result<Option<ExecutionPermit>, String>,
    message_sink: MessageSender,
) {
    let provider = child_controller.provider_handle();
    let provider_started = Instant::now();
    let copies_live_conversation = provider_request.checkpoint_id.is_none();
    let (mut result, reservation) = match source_reservation {
        Ok(reservation) => (
            provider
                .thread_fork_with_cancellation(provider_request, Some(&gate.cancellation))
                .await,
            reservation,
        ),
        Err(message) => {
            return publish_provider_fork(
                registry,
                child_controller,
                gate,
                Err(message),
                announcement,
                message_sink,
            )
            .await;
        }
    };
    // The source started a turn after the fork selected its live conversation. The recorded
    // checkpoint names the same history the child inherited, and stays readable meanwhile.
    if copies_live_conversation && result.as_ref().is_err_and(fork_source_is_executing) {
        let checkpoint_request = child_controller
            .broker
            .lock()
            .await
            .provider_fork_checkpoint_request();
        if let Ok(Some(checkpoint_request)) = checkpoint_request {
            result = provider
                .thread_fork_with_cancellation(checkpoint_request, Some(&gate.cancellation))
                .await;
        }
    }
    drop(reservation);
    let mut result = result.map_err(|error| {
        if fork_source_is_executing(&error) {
            format!(
                "the source session is running and recorded no checkpoint to fork from; send again when its turn finishes ({error:#})"
            )
        } else {
            format!("{error:#}")
        }
    });
    if let Ok(result) = &mut result {
        result.timing.push(crate::provider::ProviderTimingRecord {
            phase: "broker.provider_total".into(),
            duration_ms: provider_started.elapsed().as_secs_f64() * 1000.0,
        });
    }
    publish_provider_fork(
        registry,
        child_controller,
        gate,
        result,
        announcement,
        message_sink,
    )
    .await;
}

async fn publish_provider_fork(
    registry: Arc<SessionControllerRegistry>,
    child_controller: Arc<SessionController>,
    gate: Arc<ProviderForkGate>,
    result: std::result::Result<crate::provider::ProviderForkResult, String>,
    announcement: Option<tokio::sync::oneshot::Receiver<()>>,
    message_sink: MessageSender,
) {
    let child_session_id = child_controller.observer.session_id().to_owned();
    if let Some(announcement) = announcement {
        let _ = announcement.await;
    }
    let mut readiness = result.as_ref().map(|_| ()).map_err(ToOwned::to_owned);
    // The status that no longer names the preparation follows the outcome under the same
    // lock, so no turn's publication falls between them. A status that cannot be redrawn
    // leaves the committed outcome standing and is recorded instead.
    let completion = {
        let mut broker = child_controller.broker.lock().await;
        broker.complete_provider_fork(result).map(|event| {
            if matches!(broker.provider_fork_state(), ProviderForkState::Ready) {
                child_controller
                    .provider_fork_ready
                    .store(true, Ordering::Release);
            }
            let mut events = vec![event];
            match broker.provider_fork_status_events() {
                Ok(status_events) => events.extend(status_events),
                Err(error) => child_controller.trace.record(
                    &child_session_id,
                    "service.fork.status_failed",
                    json!({ "error": format!("{error:#}") }),
                ),
            }
            events
        })
    };
    match completion {
        Ok(events) => {
            for event in events {
                if let Err(error) = message_sink.send_event(event).await {
                    readiness = Err(format!("deliver provider fork outcome: {error:#}"));
                    break;
                }
            }
        }
        Err(error) => {
            readiness = Err(format!("persist provider fork outcome: {error:#}"));
        }
    }
    if readiness.is_ok() {
        child_controller.start_provider(&message_sink).await;
    }
    complete_fork_gate(&registry, &child_session_id, &gate, readiness).await;
}

async fn complete_fork_gate(
    registry: &SessionControllerRegistry,
    child_session_id: &str,
    gate: &Arc<ProviderForkGate>,
    readiness: std::result::Result<(), String>,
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

#[cfg(test)]
async fn generate_isolated_text(
    provider: &crate::provider::Provider,
    request: crate::provider::ProviderCatalogRequest,
    purpose: crate::provider::TextGeneration,
    selection: forge_provider_api::ModelSelection,
    input: &str,
    cancellation: crate::background::CancellationToken,
) -> Result<String> {
    let provider_label = &provider.descriptor().label;
    let result = provider
        .generate_text_with_cancellation(request, purpose, selection, input, Some(cancellation))
        .await;
    let cleanup = match tokio::time::timeout(Duration::from_secs(8), provider.shutdown()).await {
        Ok(result) => result,
        Err(source) => Err(crate::provider::lifecycle_error::classify_source(
            forge_provider_api::error::ProviderOperation::Shutdown,
            &source,
        )),
    };
    let result = match (result, cleanup) {
        (Err(primary), Err(cleanup)) => Err(crate::provider::ProviderError::Combined {
            primary: Box::new(primary),
            secondary: vec![cleanup],
        }),
        (Err(error), Ok(())) | (Ok(_), Err(error)) => Err(error),
        (Ok(text), Ok(())) => Ok(text),
    };
    result.with_context(|| format!("{provider_label} {} generation failed", purpose.name()))
}

async fn analyze_plan_source(
    source: &mut crate::plan::review_source::ReviewSourceData,
    syntax: &Arc<SyntaxEngine>,
    check: impl Fn() -> Result<()> + Send + Sync,
    trace: Option<&crate::plan::edit_trace::PlanEditTrace>,
) -> Result<()> {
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
                let stage = trace.map(|trace| trace.stage(&format!("syntax.{side}.{path}")));
                if source
                    .declaration_syntax
                    .contains_key(&(path.clone(), side.into()))
                {
                    if let Some(stage) = stage {
                        stage.complete(json!({"cached":true,"source_bytes":text.len()}));
                    }
                    continue;
                }
                let calls = if side == "baseline" {
                    &design.baseline_calls
                } else {
                    &parsed.proposed_calls
                };
                let presentation = crate::plan::calls::present(
                    &path,
                    text,
                    calls.get(&path).map(Vec::as_slice).unwrap_or_default(),
                )?;
                check()?;
                if let Some(handle) =
                    analyze_review_side(&path, &presentation, syntax, &check).await?
                {
                    source
                        .declaration_syntax
                        .insert((path.clone(), side.into()), handle);
                } else {
                    if let Some(stage) = stage {
                        stage.complete(json!({"status":"unsupported"}));
                    }
                    continue;
                }
                if let Some(stage) = stage {
                    stage.complete(json!({"cached":false,"source_bytes":text.len()}));
                }
            }
        }
    } else {
        source.syntax = Some(
            syntax
                .analyze(SyntaxRequest {
                    source: forge_diff::source::SourceVersion::new(
                        source.rendered.markdown.as_bytes().to_vec(),
                        forge_diff::source::Representation::Raw,
                    )?,
                    language: SyntaxLanguage::Markdown,
                    priority: forge_diff::workers::WorkPriority::Visible,
                    deadline: Some(Instant::now() + Duration::from_secs(10)),
                })
                .await
                .map_err(|error| anyhow::anyhow!("PlanReview syntax analysis failed: {error:?}"))?,
        );
    }
    Ok(())
}

pub(crate) async fn analyze_review_side(
    path: &str,
    presentation: &crate::plan::calls::CallPresentation,
    syntax: &Arc<SyntaxEngine>,
    check: impl Fn() -> Result<()> + Send + Sync,
) -> Result<Option<crate::plan::review_source::ReviewSyntax>> {
    let Some(language) = forge_diff::syntax::DeclarationOverview::language(path) else {
        return Ok(None);
    };
    let handle = syntax
        .analyze(SyntaxRequest {
            source: forge_diff::source::SourceVersion::new(
                presentation.plain.as_bytes().to_vec(),
                forge_diff::source::Representation::DisplayOnly,
            )?,
            language,
            priority: forge_diff::workers::WorkPriority::Visible,
            deadline: Some(Instant::now() + Duration::from_secs(10)),
        })
        .await
        .map_err(|error| anyhow::anyhow!("Declaration syntax analysis failed: {error:?}"))?;
    check()?;
    let algorithm = if let Some(algorithm) = presentation.algorithm_source() {
        Some(
            syntax
                .analyze(SyntaxRequest {
                    source: forge_diff::source::SourceVersion::new(
                        algorithm.into_bytes(),
                        forge_diff::source::Representation::DisplayOnly,
                    )?,
                    language: SyntaxLanguage::Algorithm,
                    priority: forge_diff::workers::WorkPriority::Visible,
                    deadline: Some(Instant::now() + Duration::from_secs(10)),
                })
                .await
                .map_err(|error| anyhow::anyhow!("Algorithm syntax analysis failed: {error:?}"))?,
        )
    } else {
        None
    };
    check()?;
    Ok(Some(crate::plan::review_source::ReviewSyntax {
        declaration: handle,
        algorithm,
    }))
}

struct RequestAdmission<'request> {
    execution: &'request mut Option<ExecutionPermit>,
    question: Option<PreparedQuestionRequest>,
}

async fn route_request(
    registry: Arc<SessionControllerRegistry>,
    session_id: String,
    mut request: Request,
    method: RuntimeMethod,
    message_sink: &MessageSender,
    syntax: &Arc<SyntaxEngine>,
    permits: RequestAdmission<'_>,
) -> Result<()> {
    let RequestAdmission {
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
        let id = request.params["id"]
            .as_str()
            .context("LSP response requires id")?;
        let result = if method == RuntimeMethod::SessionLspAuthorize {
            registry
                .runtime
                .lsp
                .authorize(
                    &session_id,
                    id,
                    serde_json::from_value(request.params["paths"].clone())?,
                )
                .await?
        } else if method == RuntimeMethod::SessionLspAnalyze {
            registry
                .runtime
                .lsp
                .analyze_part(
                    &session_id,
                    id,
                    request.params["path"]
                        .as_str()
                        .context("analysis requires path")?,
                    request.params["source"]
                        .as_str()
                        .context("analysis requires source")?
                        .to_owned(),
                    match (
                        request.params.get("source_offset"),
                        request.params.get("source_total"),
                    ) {
                        (None, None) => None,
                        (Some(offset), Some(total)) => Some((
                            usize::try_from(offset.as_u64().context("invalid source offset")?)?,
                            usize::try_from(total.as_u64().context("invalid source size")?)?,
                        )),
                        _ => anyhow::bail!("source transfer requires offset and total"),
                    },
                    syntax,
                )
                .await?
        } else {
            registry.runtime.lsp.respond(
                &session_id,
                id,
                request.params["result"].clone(),
                request.params["failure"].as_str().map(str::to_owned),
            )?;
            json!({"accepted":true})
        };
        message_sink
            .send_response(Response::success(request.id, result)?)
            .await?;
        return Ok(());
    }
    if method == RuntimeMethod::SessionResume {
        return resume_session(registry, request, message_sink).await;
    }
    if method == RuntimeMethod::SessionStop {
        return Box::pin(stop_session::respond(
            &registry,
            &session_id,
            request.id,
            message_sink,
        ))
        .await;
    }
    if method == RuntimeMethod::SessionDelete {
        return delete_session(registry, &session_id, request, message_sink).await;
    }
    if method == RuntimeMethod::SessionFork {
        start_session_fork(
            registry,
            session_id,
            request.params,
            Some(request.id),
            crate::broker::ForkTarget::Conversation,
            message_sink,
        )
        .await?;
        return Ok(());
    }
    if matches!(method, RuntimeMethod::SessionNew) {
        return shared::create_session(registry, Some(session_id), request, message_sink).await;
    }
    let controller = registry.resolve(&session_id).await?;
    if !command::handles_owner_command(&controller, &request)? {
        crate::admission::complete();
    }
    ensure!(
        !controller.input_stopping.load(Ordering::Acquire),
        "Harness session is closing"
    );
    if method == RuntimeMethod::SessionStateGet {
        drop(admission.take());
        return reconnect::respond(&controller, request, message_sink).await;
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
        return Ok(());
    }
    if method == RuntimeMethod::SessionProviderContextGet {
        drop(admission.take());
        return context::respond(&controller, request, message_sink).await;
    }
    if method == RuntimeMethod::SessionPlanFreshness {
        return task_state::respond_plan_freshness(&controller, request, message_sink).await;
    }
    // A submission, retry, or queue resume can start delivery, so it recovers a closed or
    // uncertain provider generation first, as a prompt does. A resumed queue in a session
    // loaded with an uncertain configuration otherwise waits for a later submission.
    let starts_delivery = if method == RuntimeMethod::SessionInputApply
        && (!controller.provider_fork_ready.load(Ordering::Acquire)
            || controller.observer.session_events().is_closed()
            || controller.task_controller.configuration_is_uncertain())
    {
        let operation: crate::input::InputOperation =
            crate::codec::from_value(request.params.clone())?;
        matches!(
            &operation.action,
            crate::input::InputAction::Submit { .. }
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
        return prompt::apply(&controller, request, message_sink).await;
    }
    if owner_commands::handles(method, &request) {
        drop(admission.take());
        controller.attach_agents(message_sink).await?;
        return owner_commands::apply(&controller, &request, method, message_sink).await;
    }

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
    if method == RuntimeMethod::SessionPlanQuestionAnswer {
        return review_questions::answer(registry, controller, request, message_sink).await;
    }
    if method == RuntimeMethod::SessionProviderMockResponse {
        let mock_provider = controller.provider_handle();
        let control = mock_provider
            .mock_response_control()
            .context("provider.mock_response requires the mock provider")?;
        let command = serde_json::from_value(request.params)?;
        let result = match command {
            crate::provider::mock_response::MockResponseCommand::ExpireApproval => {
                let owner = crate::provider::ThreadOwner::root(&session_id);
                let expired_count = controller.permission.expire_pending_for_owner(&owner)?;
                anyhow::ensure!(
                    expired_count > 0,
                    "no timed approval is pending for {session_id}"
                );
                serde_json::json!({ "expired": expired_count })
            }
            command => control.dispatch(&session_id, command).await?,
        };
        message_sink
            .send_response(Response::success(request.id, result)?)
            .await?;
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
        review_standby::refresh_open(&registry, message_sink).await;
        return Ok(());
    }
    if compaction::handles(&request) {
        drop(admission.take());
        return compaction::apply(&controller, &request, message_sink).await;
    }
    if let Some(value) = controller.observer.query(method, request.params.clone())? {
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
        let result = match operation {
            CheckOperation::List => controller.checks.catalog(task_id)?,
            CheckOperation::Status => {
                let wait_for_completion = request.params["wait_for_completion"]
                    .as_bool()
                    .unwrap_or(false);
                let wait_ms = request.params["wait_ms"]
                    .as_u64()
                    .unwrap_or(if wait_for_completion { 60000 } else { 0 });
                serde_json::to_value(
                    controller
                        .checks
                        .status(
                            request.params["run_id"]
                                .as_str()
                                .context("run_id required")?,
                            wait_ms,
                            wait_for_completion,
                        )
                        .await?,
                )?
            }
        };
        message_sink
            .send_response(Response::success(request.id, result)?)
            .await?;
        return Ok(());
    }
    if method == RuntimeMethod::SessionAgentModelList {
        let provider = request.params["provider"]
            .as_str()
            .context("child model catalog requires provider")?;
        let provider = forge_providers::registry::select(provider)?;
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
                    acknowledged_child_reports: Vec::new(),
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
        message_sink
            .send_control_response(Response::success(
                request.id,
                json!({"session_id":session_id,"responsive":true}),
            )?)
            .await?;
        return Ok(());
    }
    if method == RuntimeMethod::SessionCommandOperationGet {
        let id = request
            .params
            .get("operation_id")
            .and_then(Value::as_str)
            .context("operation_id is required")?;
        let command_id = crate::exchange::command::CommandId::new(id)?;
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
                    json!({
                        "id":record.request.id.as_str(),"state":state,"sequence":record.sequence,
                        "revision":record.state.revision(),"outcome":outcome,"error":error,"error_code":error_code,
                        "progress":record.state,
                    }),
                )?)
                .await?;
            return Ok(());
        }
        message_sink
            .send_control_response(Response::success(request.id, Value::Null)?)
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

    let (event_sink, mut event_stream) = crate::broker::publication::channel();
    let broker = if method == RuntimeMethod::SessionCheckIgnoreSet {
        None
    } else {
        Some(acquire_request_broker(&controller, method).await?)
    };
    let message_sink_for_event = message_sink.clone();
    let routed_session_id = session_id.clone();
    let event_forwarder = tokio::spawn(async move {
        while let Some(event) = event_stream.recv().await? {
            message_sink_for_event
                .send_event(crate::broker::publication::encode_session_event(
                    &routed_session_id,
                    &event,
                )?)
                .await?;
        }
        Ok::<(), anyhow::Error>(())
    });
    let shutdown = method == RuntimeMethod::HostShutdown;
    let Some((mut broker, _admission)) = broker else {
        let result = controller.checks.set_definition_ignore(request.params);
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
        message_sink.send_event(event).await?;
    }
    let catalog_request = controller.broker.lock().await.provider_catalog_request()?;
    if catalog_request.provider_session_id.is_some() {
        *controller
            .provider_startup_error
            .lock()
            .expect("provider startup state poisoned") = None;
    }
    *controller.catalog_request.write().await = catalog_request;

    if let Some(child_session_id) = result
        .response
        .result()
        .and_then(|value| value.pointer("/session/id"))
        .and_then(Value::as_str)
        .filter(|child_session_id| *child_session_id != session_id)
    {
        registry.resolve(child_session_id).await?;
    }
    for event in result.event {
        message_sink.send_event(event).await?;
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
    request: Request,
    message_sink: &MessageSender,
) -> Result<()> {
    let started = Instant::now();
    let child = prepare_new_session(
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
        &request.params,
        SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .unwrap_or_default()
            .as_millis() as i64,
    )?;
    tracing::info!(target: "forge::harness", event_name = "session.startup.phase",
        session_id = child.id, phase = "persist_new_session",
        elapsed_ms = started.elapsed().as_secs_f64() * 1000.0);
    let child_controller = registry.resolve(&child.id).await?;
    if request.params["wait_for_provider"] == true {
        child_controller.wait_for_provider(message_sink).await?;
    }
    let started = Instant::now();
    let snapshot = child_controller.broker.lock().await.snapshot()?;
    tracing::info!(target: "forge::harness", event_name = "session.startup.phase",
        session_id = child.id, phase = "response_snapshot",
        elapsed_ms = started.elapsed().as_secs_f64() * 1000.0);
    message_sink
        .send_response(Response::success(request.id, snapshot)?)
        .await?;
    message_sink
        .send_event(SessionEvent {
            session_id: child.id.clone(),
            event: "session_created".into(),
            payload: serde_json::to_value(child)?,
        })
        .await?;
    child_controller.start_provider(message_sink).await;
    Ok(())
}

async fn start_session_fork(
    registry: Arc<SessionControllerRegistry>,
    session_id: String,
    params: Value,
    response_id: Option<u64>,
    target: crate::broker::ForkTarget,
    message_sink: &MessageSender,
) -> Result<(Arc<SessionController>, Arc<ProviderForkGate>)> {
    let mut task = registry.fork_task.lock().await;
    while let Some(result) = task.try_join_next() {
        result.context("Harness provider fork task failed")?;
    }
    drop(task);
    let source_session_id = params
        .get("session_id")
        .and_then(Value::as_str)
        .unwrap_or(&session_id);
    let source = registry
        .controller_by_id
        .read()
        .await
        .get(source_session_id)
        .cloned();
    // A held execution permit means the source owns a running turn, which a native fork of its
    // live conversation rejects and whose unfinished exchange the child must not copy.
    let source_holds_turn = || {
        source
            .as_ref()
            .is_some_and(|source| source.coordinator.execution.available_permits() == 0)
    };
    if let Some(source) = &source {
        // Native fork rejects a thread whose children still execute, and the optimistic child
        // session would otherwise inherit their live rows with no runtime left to settle them.
        anyhow::ensure!(
            source.agent_coordinator.active_count() == 0,
            "cannot fork while child agents are running; wait for them to finish or interrupt them"
        );
    }
    // A turn that ends while the fork waits for the history writer may not have saved its
    // finished exchange yet, so a source seen executing here stays executing for this fork.
    let held_turn_before_preparation = source_holds_turn();
    let provider = match &source {
        Some(controller) => controller.provider_handle(),
        None => registry
            .runtime
            .provider_handle(&registry.saved_root(source_session_id)?.provider)?,
    };
    let descriptor = provider.descriptor();
    let data_root = std::path::Path::new(&registry.initialize.data_root);
    let inherited = if crate::storage::database::EVENT_HISTORY_ACTIVE
        && descriptor.capability.native_fork
        && let Some(controller) = &source
        && let Some(exchange) = params.get("retained_exchange_id").and_then(Value::as_str)
        && !exchange.is_empty()
    {
        let candidate = crate::storage::HistoryReader::current(data_root)?
            .event_inherited_fork_candidate(
                source_session_id,
                exchange,
                descriptor.kind.as_str(),
            )?;
        if let Some(candidate) = candidate {
            let reservation = controller
                .coordinator
                .execution
                .try_acquire()
                .map_err(|_| {
                    anyhow::anyhow!(
                        "the inherited native checkpoint requires an idle source reservation"
                    )
                })?;
            let owner = crate::provider::ThreadOwner::root(source_session_id);
            let unavailable =
                "inherited checkpoint is unavailable in the selected native conversation";
            let binding = provider
                .checkpoint_binding(
                    &owner,
                    &candidate.provider_session_id,
                    &candidate.checkpoint,
                )
                .await
                .with_context(|| unavailable)?
                .context(unavailable)?;
            Some((candidate, binding, reservation))
        } else {
            None
        }
    } else {
        None
    };
    let (mut preparation, mut idle_reservation, event_history) = {
        let mut store = crate::storage::writer::HistoryWriter::lease_for(data_root)?;
        if store.uses_event_history() {
            let source_execution = source
                .as_ref()
                .map(|source| source.coordinator.execution.as_ref());
            let checkpoint = inherited.as_ref().map(|(candidate, _, _)| {
                crate::storage::InheritedForkCheckpoint {
                    event_id: candidate.finish_event_id,
                    thread_id: candidate.provider_session_id.as_str(),
                    checkpoint_id: &candidate.checkpoint,
                }
            });
            let (preparation, reservation) = HarnessBroker::prepare_event_fork(
                &mut store,
                descriptor.kind.as_str(),
                &descriptor.capability,
                &session_id,
                &params,
                (target, source_execution, checkpoint),
            )?;
            (preparation, reservation, true)
        } else {
            drop(store);
            let preparation = prepare_provider_fork(
                data_root,
                &registry.initialize.client_id,
                descriptor.kind.as_str(),
                &descriptor.capability,
                &session_id,
                &params,
                ForkOptions {
                    target,
                    source_is_executing: &|| held_turn_before_preparation || source_holds_turn(),
                },
            )?;
            (preparation, None, false)
        }
    };
    if let Some((_, binding, reservation)) = inherited {
        let request = preparation
            .provider_request
            .as_mut()
            .expect("admitted inherited checkpoint has a native fork request");
        request.checkpoint_binding = Some(binding);
        idle_reservation = Some(reservation);
    }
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
            gate.complete(Err(format!("open forked session: {error:#}")))
                .await;
            registry
                .provider_fork_by_id
                .write()
                .await
                .remove(&child_session_id);
            return Err(error);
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
            let reservation = if event_history
                && (provider_request.checkpoint_id.is_none()
                    || provider_request.checkpoint_binding.is_some())
            {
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
                Some(announcement),
                reservation,
                message_sink.clone(),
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
                    complete_fork_gate(
                        &registry,
                        &child_session_id,
                        &gate,
                        Err(format!("{error:#}")),
                    )
                    .await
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
                Err("fork admission produced no runnable boundary".into()),
            )
            .await;
        }
    }
    drop(idle_reservation);
    drop(task);

    if let Some(response_id) = response_id {
        let snapshot_started = std::time::Instant::now();
        let mut snapshot = serde_json::to_value(child_result.broker.lock().await.snapshot()?)?;
        let mut timing = preparation.timing;
        timing.push(crate::provider::ProviderTimingRecord {
            phase: "service.resolve_child".into(),
            duration_ms: child_start_ms,
        });
        timing.push(crate::provider::ProviderTimingRecord {
            phase: "service.snapshot".into(),
            duration_ms: snapshot_started.elapsed().as_secs_f64() * 1000.0,
        });
        snapshot["fork_performance"] = json!({
            "total_ms": preparation.total_duration_ms,
            "timing": timing,
            "provider_pending": provider_pending,
        });
        message_sink
            .send_response(Response::success(response_id, snapshot)?)
            .await?;
    }
    message_sink
        .send_event(SessionEvent {
            session_id: child_result.observer.session_id().to_owned(),
            event: "session_created".into(),
            payload: serde_json::to_value(&preparation.child)?,
        })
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
        .params
        .get("session_id")
        .and_then(Value::as_str)
        .context("session.delete requires session_id")?
        .to_owned();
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
    registry.review_standby.lock().await.close_session(&target);
    let deleted = delete_stopping_session(&registry, &target, selected.as_ref()).await;
    if let Err(error) = deleted {
        // A stopping controller has closed its exchange owner and refuses every request, and
        // nothing clears that state. Evict it so the next request or retried deletion resolves a
        // fresh owner from storage; that owner can take the lease once the old one drops.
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
            json!({"deleted":target,"provider_session_preserved":true}),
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
    // Deletion runs the plan and input owners inside its transaction, and the input owner
    // takes the writer's lease, so this store keeps a connection of its own.
    #[expect(
        clippy::disallowed_methods,
        reason = "deletion runs owners that take the writer's lease inside its transaction"
    )]
    let mut store = SqliteStore::open(std::path::Path::new(&registry.initialize.data_root))?;
    let session = crate::broker::SessionNotFound::require(store.load_session(target)?, target)?;
    let plans = crate::plan::PlanFileStore::new(
        std::path::Path::new(&registry.initialize.data_root),
        &session.workspace,
    )?;
    store.delete_session_with(target, || {
        plans.delete_session(target)?;
        crate::input::SessionInputQueue::delete_persisted(
            std::path::Path::new(&registry.initialize.data_root),
            target,
        )
    })?;
    if let Some(controller) = selected {
        controller.coordinator.execution.close();
        controller.coordinator.control.close();
        controllers.remove(target);
    }
    registry
        .stopped_epoch_by_id
        .lock()
        .expect("stopped session map poisoned")
        .remove(target);
    Ok(())
}

/// Reject deletion while any local execution, input, child, or check still owns session work.
fn require_idle_deletion(controller: &SessionController) -> Result<()> {
    // A closed semaphore means a failed collection fenced the session, not that work is running.
    let blocked = |error: tokio::sync::TryAcquireError, work: &str| match error {
        tokio::sync::TryAcquireError::NoPermits => {
            anyhow::anyhow!("cannot delete a session with active {work}")
        }
        tokio::sync::TryAcquireError::Closed => anyhow::anyhow!(
            "cannot delete this session because its last execution could not be confirmed stopped; restart Harness and delete it again"
        ),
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
    let target_session_id = request
        .params
        .get("session_id")
        .and_then(Value::as_str)
        .context("session.resume requires session_id")?;
    let controller = registry.resolve_reopening(target_session_id).await?;
    let wait_for_provider = request.params["wait_for_provider"] == true;
    if wait_for_provider {
        registry
            .await_provider_fork(target_session_id, &controller, message_sink)
            .await?;
        controller.wait_for_provider(message_sink).await?;
    }
    let snapshot = controller.observer.client_snapshot()?;
    message_sink
        .send_response(Response::success(request.id, snapshot)?)
        .await?;
    if !wait_for_provider {
        fork_boundary::resume_waiting(&registry, &controller, message_sink).await?;
        controller.start_provider(message_sink).await;
    }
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

fn normalize_operation_id(params: &mut Value) {
    if params.get("operation_id").is_none()
        && let Some(id) = params.pointer("/_command/id").and_then(Value::as_str)
    {
        params["operation_id"] = json!(id);
    }
}

async fn route_control_request(
    controller: &SessionController,
    request: &mut Request,
    method: RuntimeMethod,
    message_sink: &MessageSender,
    question: Option<PreparedQuestionRequest>,
) -> Result<bool> {
    use serde::Deserialize;

    if cancellation::handles(request) {
        cancellation::apply(controller, request, message_sink).await?;
        return Ok(true);
    }
    if method == RuntimeMethod::SessionQuestionAnswer
        && let Some(batch) = request.params.get("batch")
    {
        let batch = match question {
            Some(PreparedQuestionRequest(QuestionPayload::Batch(batch))) => batch,
            _ => crate::question::QuestionBatch::deserialize(batch)?,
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
                format!("{:#}", anyhow::Error::new(error)),
            ),
        };
        message_sink.send_control_response(response).await?;
        return Ok(true);
    }
    if matches!(
        method,
        RuntimeMethod::SessionQuestionAnswer | RuntimeMethod::SessionQuestionSkip
    ) && let Some(command) = request.params.get("command")
    {
        let command = match question {
            Some(PreparedQuestionRequest(QuestionPayload::Command(command))) => command,
            _ => crate::question::QuestionCommand::deserialize(command)?,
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
    ) && request.params.get("target").is_some()
    {
        let mut params = std::mem::take(&mut request.params);
        if method == RuntimeMethod::SessionQuestionSkip {
            params["response"] = json!({"kind":"skipped"});
        }
        let result = match crate::plan::PlanQuestionAnswerRequest::parse(params) {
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
            let approval_id = request
                .params
                .get("approval_id")
                .and_then(Value::as_str)
                .context("approval.resolve requires approval_id")?;
            let answer_list = request
                .params
                .get("answer_list")
                .context("approval.resolve requires answer_list")?;
            let answer_list: Vec<crate::provider::approval::ApprovalAnswer> =
                serde_json::from_value(answer_list.clone())?;
            let approval = controller
                .permission
                .resolve(approval_id, &answer_list, None)
                .await?;
            Some(Response::success(
                request.id,
                json!({ "resolved": true, "approval": approval }),
            )?)
        }
        RuntimeMethod::SessionProviderSkillList => {
            let provider = controller.provider_handle();
            let (context, configured) = provider.configured_resources(&catalog_request).await?;
            let skills = match configured {
                Some(resources) => resources.skill.clone(),
                None => tokio::time::timeout(Duration::from_secs(30), provider.skill_list(context))
                    .await
                    .context("skill discovery exceeded 30 seconds")??,
            };
            Some(Response::success(request.id, skills)?)
        }
        RuntimeMethod::SessionProviderInstructionsList
        | RuntimeMethod::SessionProviderInstructionsSet => {
            let selection = if method == RuntimeMethod::SessionProviderInstructionsSet {
                Some(serde_json::from_value(std::mem::take(&mut request.params))?)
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
                anyhow::bail!(error);
            }
            #[derive(serde::Deserialize)]
            struct McpListParams {
                details: Option<String>,
            }
            let params: McpListParams =
                serde_json::from_value(std::mem::take(&mut request.params))?;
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

fn initialize_failure(request_id: u64, error: &anyhow::Error) -> Response {
    eprintln!("Forge initialization failed: {error:#}");
    tracing::error!(target: "forge::ipc", event_name = "ipc.initialize.failed",
        request_id, error = %format_args!("{error:#}"));
    error.downcast_ref::<SessionLeaseConflict>().map_or_else(
        || {
            Response::failure(
                request_id,
                "initialize_failed",
                crate::storage::error_message(error),
            )
        },
        |conflict| {
            Response::failure_with_data(
                request_id,
                "session_lease_conflict",
                conflict.to_string(),
                json!({
                    "session_id": conflict.session_id,
                    "native_fork": conflict.native_fork,
                }),
            )
        },
    )
}

#[cfg(test)]
mod tests;
