use super::{
    normalization::CodexNormalization,
    requests::{self, History, Model, OpenThread},
    resources::CodexResources,
    rpc::{MethodReply, NativeRpc, PendingRequest, RpcHandle},
    runtime::CodexRuntime,
    security::CodexSecurity,
};
use async_trait::async_trait;
use forge_provider_api::{
    AdapterActivity, OperationContext, ProviderError, ProviderFailure, ProviderModel,
    catalog::{McpQuery, QueryContext},
    error::{ProviderFailureKind, ProviderOperation},
    events::{self, ProviderEventSink, ProviderEventStream},
    generation::ReasoningSelection,
    input::PromptInput,
    permissions::{PermissionRequest, PermissionResponse, PermissionSubject, PermissionTarget},
    provider::Provider,
    session::{
        BindingId, InputAcceptance, ModelSelection, PromptRequest, SessionBinding, SessionRequest,
        SteeringAcceptance, SteeringRequest,
    },
    usage::{
        EarnedResets, ProviderUsage, SessionUsageAmount, SessionUsageUnit, UsageBalance,
        UsageGroup, UsageSource, UsageStatus, UsageWindow,
    },
};
use forge_provider_runtime::error::{LockUnpoisoned, now_ms};
use serde::Deserialize;
use serde_json::Value;
use std::{
    collections::HashMap,
    path::PathBuf,
    sync::{
        Arc,
        atomic::{AtomicBool, Ordering},
    },
};
use tokio::sync::{Mutex, mpsc, watch};
use tracing::{Instrument, instrument::WithSubscriber};

type BindingOperation = (
    BindingId,
    Arc<forge_provider_runtime::retained_task::RetainedTask>,
);

/// Own Codex app-server conversations, execution correlation, and native cleanup.
#[derive(Clone)]
pub struct CodexProvider {
    command: Vec<String>,
    runtime_root: PathBuf,
    runtime: Arc<CodexRuntime>,
    generation_only: bool,
    bindings: Arc<std::sync::Mutex<HashMap<BindingId, Arc<CodexBinding>>>>,
    owners: Arc<Mutex<HashMap<forge_provider_api::ThreadId, BindingId>>>,
    catalog: Arc<Mutex<Option<CatalogConnection>>>,
    discovery: Arc<Mutex<Vec<Arc<NativeRpc>>>>,
    shutdown_failure: Arc<Mutex<Option<ProviderError>>>,
    shutdown_lock: Arc<Mutex<()>>,
    closed: Arc<AtomicBool>,
    closed_bindings: Arc<Mutex<std::collections::HashSet<BindingId>>>,
    opening: Arc<Mutex<()>>,
    operations: Arc<Mutex<Vec<BindingOperation>>>,
    pending: Arc<Mutex<HashMap<BindingId, Arc<PendingOpen>>>>,
    preparing: Arc<Mutex<HashMap<forge_provider_api::OperationId, Arc<PreparedProfile>>>>,
    fork_targets: Arc<Mutex<HashMap<forge_provider_api::OperationId, Arc<PendingFork>>>>,
    pending_inputs: Arc<forge_provider_runtime::pending_input::PendingInputs>,
    records: Arc<super::operations::Records>,
}

/// Create an adapter for a caller-owned Codex app-server on IPv4 loopback.
///
/// Each operation uses the same handshake as a spawned server. The caller owns
/// the server process and must keep it available until adapter shutdown.
pub fn local_app_server(
    port: std::num::NonZeroU16,
    runtime_root: PathBuf,
) -> impl Provider + Clone {
    CodexProvider::from_runtime(
        vec!["app-server".into()],
        runtime_root,
        CodexRuntime::local(port),
    )
}

impl CodexProvider {
    /// Create the native owner with its configured command and private resource root.
    pub fn new(command: Vec<String>, runtime_root: PathBuf) -> Result<Self, ProviderError> {
        if command.is_empty() {
            return Err(failure(
                ProviderOperation::ThreadOpen,
                ProviderFailureKind::Rejected,
            ));
        }
        let runtime = CodexRuntime::new(command.clone());
        Ok(Self::from_runtime(command, runtime_root, runtime))
    }

    /// Retain the runtime used for discovery and subsequent conversations.
    fn from_runtime(command: Vec<String>, runtime_root: PathBuf, runtime: CodexRuntime) -> Self {
        Self {
            runtime: Arc::new(runtime),
            generation_only: false,
            command,
            runtime_root,
            bindings: Arc::new(std::sync::Mutex::new(HashMap::new())),
            owners: Arc::new(Mutex::new(HashMap::new())),
            catalog: Arc::new(Mutex::new(None)),
            discovery: Arc::new(Mutex::new(Vec::new())),
            shutdown_failure: Arc::new(Mutex::new(None)),
            shutdown_lock: Arc::new(Mutex::new(())),
            closed: Arc::new(AtomicBool::new(false)),
            closed_bindings: Arc::new(Mutex::new(std::collections::HashSet::new())),
            opening: Arc::new(Mutex::new(())),
            operations: Arc::new(Mutex::new(Vec::new())),
            pending: Arc::new(Mutex::new(HashMap::new())),
            preparing: Arc::new(Mutex::new(HashMap::new())),
            fork_targets: Arc::new(Mutex::new(HashMap::new())),
            pending_inputs: Arc::new(forge_provider_runtime::pending_input::PendingInputs::new()),
            records: Arc::new(super::operations::Records::new()),
        }
    }

    pub(crate) fn generation_only(mut self, enabled: bool) -> Self {
        self.generation_only = enabled;
        self
    }

    /// Initialize catalog discovery independently of any conversation or prompt.
    async fn catalog_connection(&self) -> Result<Arc<NativeRpc>, ProviderError> {
        if self.closed.load(Ordering::Acquire) {
            return Err(failure(
                ProviderOperation::Inspect,
                ProviderFailureKind::BindingClosed,
            ));
        }
        let started = std::time::Instant::now();
        let mut catalog = self.catalog.lock().await;
        tracing::info!(target: "forge::provider", event_name = "provider.startup.phase",
            provider = "codex", phase = "catalog_lock", elapsed_ms = started.elapsed().as_secs_f64() * 1000.0);
        super::operations::check()?;
        if catalog.is_none() {
            let runtime = self.runtime.clone();
            let discovery = self.discovery.clone();
            let command = self.command.clone();
            let native = super::operations::current();
            *catalog = Some(CatalogConnection::Starting(tokio::spawn(
                async move {
                    let connect = async move {
                        let connection = runtime.connect().await.map_err(|error| {
                            connection_failure(ProviderOperation::Inspect, error)
                        })?;
                        let rpc = Arc::new(NativeRpc::new(connection));
                        discovery.lock().await.push(rpc.clone());
                        let initialized =
                            initialize_connection(&rpc, &command, ProviderOperation::Inspect).await;
                        if let Err(primary) = initialized {
                            return Err(match rpc.close().await {
                                Ok(()) => primary,
                                Err(secondary) => ProviderError::Combined {
                                    primary: Box::new(primary),
                                    secondary: vec![secondary],
                                },
                            });
                        }
                        Ok(rpc)
                    };
                    match native {
                        Some(native) => super::operations::scope(native, connect).await,
                        None => connect.await,
                    }
                }
                .instrument(tracing::Span::current())
                .with_current_subscriber(),
            )));
        }
        let result = match catalog.as_mut().expect("catalog initialization installed") {
            CatalogConnection::Ready(rpc) => return Ok(rpc.clone()),
            CatalogConnection::Starting(task) => task.await.unwrap_or_else(|_| {
                Err(failure(
                    ProviderOperation::Inspect,
                    ProviderFailureKind::Runtime,
                ))
            }),
        };
        match result {
            Ok(rpc) => {
                *catalog = Some(CatalogConnection::Ready(rpc.clone()));
                Ok(rpc)
            }
            Err(error) => {
                *catalog = None;
                Err(error)
            }
        }
    }

    async fn binding(&self, id: &BindingId) -> Result<Arc<CodexBinding>, ProviderError> {
        if let Some(binding) = self.bindings.lock_unpoisoned().get(id).cloned() {
            return Ok(binding);
        }
        let kind = if self.closed_bindings.lock().await.contains(id) {
            ProviderFailureKind::BindingClosed
        } else {
            ProviderFailureKind::SessionMissing
        };
        Err(failure(ProviderOperation::TurnStart, kind))
    }

    /// Exclude a second writable generation until every previous live or pending native owner is collected.
    /// The shared opening mutex serializes this check with pending reservation and binding installation.
    async fn ensure_history_available(
        &self,
        history: &forge_provider_api::ProviderSessionId,
    ) -> Result<(), ProviderError> {
        if self
            .fork_targets
            .lock()
            .await
            .values()
            .any(|fork| &fork.target == history)
        {
            return Err(failure(
                ProviderOperation::ThreadOpen,
                ProviderFailureKind::ResourceConflict,
            ));
        }
        if self
            .bindings
            .lock_unpoisoned()
            .values()
            .any(|session| &session.history_id() == history)
        {
            return Err(failure(
                ProviderOperation::ThreadOpen,
                ProviderFailureKind::ResourceConflict,
            ));
        }
        let pending = self
            .pending
            .lock()
            .await
            .values()
            .cloned()
            .collect::<Vec<_>>();
        for pending in pending {
            if pending.history.lock().await.as_ref() == Some(history) {
                return Err(failure(
                    ProviderOperation::ThreadOpen,
                    ProviderFailureKind::ResourceConflict,
                ));
            }
        }
        Ok(())
    }

    async fn initialize(&self, request: SessionRequest) -> Result<SessionBinding, ProviderError> {
        super::operations::check()?;
        if self.closed.load(Ordering::Acquire) {
            return Err(failure(
                ProviderOperation::ThreadOpen,
                ProviderFailureKind::BindingClosed,
            ));
        }
        if request.workspace.trim().is_empty()
            || self.owners.lock().await.contains_key(&request.thread_id)
        {
            return Err(failure(
                ProviderOperation::ThreadOpen,
                ProviderFailureKind::Rejected,
            ));
        }
        if let Some(history) = request.history.resume_id() {
            self.ensure_history_available(history).await?;
        }
        let isolated = matches!(
            &request.history,
            forge_provider_api::session::SessionHistory::Temporary
        );
        if self.generation_only && !isolated {
            return Err(failure(
                ProviderOperation::ThreadOpen,
                ProviderFailureKind::Policy,
            ));
        }
        if isolated
            && (!request.tools.is_empty()
                || request.tool_endpoint.is_some()
                || !request.configuration.resources.skills.is_empty()
                || !request.configuration.resources.mcp.is_empty())
        {
            return Err(failure(
                ProviderOperation::ThreadOpen,
                ProviderFailureKind::Policy,
            ));
        }
        validate_model_selection(&request.configuration.model)?;
        let security = CodexSecurity::new(&request.configuration.access)?;
        let binding_id = BindingId::new(uuid::Uuid::new_v4().to_string())
            .map_err(|_| failure(ProviderOperation::ThreadOpen, ProviderFailureKind::Unknown))?;
        let session_scope = forge_provider_api::EventScope::Binding {
            thread_id: request.thread_id.clone(),
        };
        let (sink, stream) = events::channel(binding_id.clone(), session_scope);

        let operation_id = super::operations::current()
            .expect("open preparation has an operation owner")
            .context
            .id()
            .clone();
        let profile =
            forge_provider_runtime::profile::ResourceProfile::create(&self.runtime_root, "codex")
                .map_err(|error| error.into_provider_error(ProviderOperation::ThreadOpen))?;
        let prepared = Arc::new(PreparedProfile {
            profile: Mutex::new(Some(profile)),
        });
        self.preparing
            .lock()
            .await
            .insert(operation_id.clone(), prepared.clone());
        let mut prepared_profile = prepared.profile.lock().await;
        let profile = prepared_profile
            .as_mut()
            .expect("open retains its prepared profile until pending ownership transfers");
        profile
            .bind_skills(&request.configuration.resources.skills, "skills")
            .map_err(|error| error.into_provider_error(ProviderOperation::ThreadOpen))?;
        let profile_root = profile.path().to_path_buf();
        let resources = CodexResources::new(request.configuration.resources.clone(), profile_root);
        let runtime = if self.generation_only {
            self.runtime.clone()
        } else {
            Arc::new(
                self.runtime.conversation().owner_bind(
                    request
                        .resource_lease
                        .as_ref()
                        .and_then(|lease| lease.process_owner()),
                ),
            )
        };
        let pending = Arc::new(PendingOpen {
            operation_id: operation_id.clone(),
            runtime: runtime.clone(),
            rpc: Mutex::new(None),
            profile: Mutex::new(prepared_profile.take()),
            history: Mutex::new(request.history.resume_id().cloned()),
        });
        self.pending
            .lock()
            .await
            .insert(binding_id.clone(), pending.clone());
        drop(prepared_profile);
        self.preparing.lock().await.remove(&operation_id);
        super::operations::mark_changed();
        super::operations::check()?;
        let connection = runtime
            .connect()
            .await
            .map_err(|error| connection_failure(ProviderOperation::ThreadOpen, error))?;
        let rpc = Arc::new(NativeRpc::new(connection));
        *pending.rpc.lock().await = Some(rpc.clone());
        let validated =
            initialize_connection(&rpc, &self.command, ProviderOperation::ThreadOpen).await?;

        let resource_config = resources.configure(&rpc, &request.workspace, &[]).await?;
        // Codex writes a thread's rollout with the thread's first turn. A thread whose first
        // turn a Stop ended before that write has an id and nothing to resume, and every later
        // open failed with "no rollout found", which left the session refusing each prompt.
        // Codex holds no conversation for such an id, so the open starts a new thread.
        let mut resume = request.history.resume_id().cloned();
        let result = loop {
            let model = resolve_model(
                &rpc,
                &request.configuration.model,
                ProviderOperation::ThreadOpen,
            )
            .await?;
            let parameters = OpenThread::new(
                &request.workspace,
                History::open(
                    resume.as_ref().map(|id| id.as_str()),
                    &request.tools,
                    isolated,
                ),
                &request.system_instructions,
                &model,
                &security,
                Some(&resource_config),
                isolated,
            );
            let method = if resume.is_some() {
                "thread/resume"
            } else {
                "thread/start"
            };
            match rpc
                .request(method, parameters, ProviderOperation::ThreadOpen)
                .await
            {
                Err(error) if resume.is_some() && lacks_saved_conversation(&error) => {
                    tracing::warn!(target: "forge::provider", event_name = "provider.thread.restarted_without_history",
                    provider = "codex", "Codex has no saved conversation for this session; starting a new thread");
                    resume = None;
                }
                result => break result?,
            }
        };
        let result = ThreadReply::deserialize(&result)
            .map_err(|_| failure(ProviderOperation::ThreadOpen, ProviderFailureKind::Protocol))?;
        let thread_id = result
            .thread
            .as_ref()
            .and_then(|thread| thread.id)
            .or(result.thread_id)
            .or(result.legacy_id)
            .map(str::to_owned)
            .or_else(|| resume.as_ref().map(|id| id.as_str().to_owned()))
            .ok_or_else(|| failure(ProviderOperation::ThreadOpen, ProviderFailureKind::Protocol))?;
        let session_id = forge_provider_api::ProviderSessionId::try_from(thread_id)
            .map_err(|_| failure(ProviderOperation::ThreadOpen, ProviderFailureKind::Protocol))?;
        *pending.history.lock().await = Some(session_id.clone());
        let binding = SessionBinding {
            thread_id: request.thread_id.clone(),
            id: binding_id.clone(),
            provider_session_id: Some(session_id.clone()),
        };
        let mut mcp_context = super::protocol::McpContext::default();
        mcp_context.set_bindings(resources.mcp_aliases());
        let capabilities = negotiated_capabilities(&validated);
        let mut normalization = CodexNormalization::default();
        normalization.instructions.initialize(
            result
                .instruction_sources
                .as_deref()
                .unwrap_or_default()
                .iter()
                .copied()
                .map(str::to_owned)
                .collect(),
            Vec::new(),
            &request.workspace,
        );
        normalization.admit_thread(session_id.as_str(), &request.thread_id)?;
        let retained = Arc::new(CodexBinding {
            binding: binding.clone(),
            history: std::sync::Mutex::new(if resume.is_none() {
                NativeHistory::Virgin(session_id)
            } else {
                NativeHistory::Established(session_id)
            }),
            native_tools: request.tools,
            opened_by: super::operations::current()
                .expect("session open runs under a retained operation")
                .context
                .id()
                .clone(),
            owner: request.thread_id.clone(),
            workspace: request.workspace,
            model: Mutex::new(request.configuration.model.clone()),
            native_confirmation: Mutex::new(native_model_confirmation(&result)?),
            native_model_provider: Mutex::new(result.model_provider.map(str::to_owned)),
            runtime: Mutex::new(runtime),
            rpc: RpcHandle::from_shared(rpc),
            sink,
            stream: Mutex::new(Some(stream)),
            pending_messages: Mutex::new(Default::default()),
            normalization: Mutex::new(normalization),
            resources: Mutex::new(resources),
            mcp_context: Mutex::new(mcp_context),
            profile: Mutex::new(pending.profile.lock().await.take()),
            _lease: request.resource_lease,
            system_instructions: request.system_instructions,
            access: Mutex::new(request.configuration.access.clone()),
            approval: Mutex::new(request.configuration.approval),
            approval_context: super::approval::ApprovalContext::default(),
            active: Mutex::new(None),
            admitting: Mutex::new(None),
            background_reader: Mutex::new(None),
            terminal_observer: Mutex::new(None),
            pending_name: std::sync::Mutex::new(resume.is_none().then(String::new)),
            admission: Mutex::new(()),
            observations: Arc::new(tokio::sync::RwLock::new(false)),
            fenced: AtomicBool::new(false),
            invalidated: AtomicBool::new(false),
            closing: AtomicBool::new(false),
            forced: AtomicBool::new(false),
            provider_closed: self.closed.clone(),
            isolated,
            background: request.mode == forge_provider_api::session::SessionMode::Background,
            configuration: Mutex::new(request.configuration.clone()),
            capabilities,
            settlements: Mutex::new(HashMap::new()),
            native_results: Mutex::new(HashMap::new()),
            close_failure: Mutex::new(None),
            close_lock: Mutex::new(()),
            settlement_lock: Mutex::new(()),
            retired_rpcs: Mutex::new(Vec::new()),
            retired_profiles: Mutex::new(Vec::new()),
            rollback: Mutex::new(None),
            turn_context: Mutex::new(Default::default()),
        });
        self.bindings
            .lock_unpoisoned()
            .insert(binding_id.clone(), retained.clone());
        *retained.terminal_observer.lock().await = Some(start_terminal_observer(&retained));
        if let Some(start) = start_background_reader(&retained).await? {
            let _ = start.send(());
        }
        self.pending.lock().await.remove(&binding_id);
        self.owners
            .lock()
            .await
            .insert(request.thread_id, binding_id);
        Ok(binding)
    }

    async fn submit(
        &self,
        binding: &BindingId,
        request: PromptRequest,
        operation_id: String,
        pending: &forge_provider_runtime::pending_input::PendingInput,
    ) -> Result<InputAcceptance, ProviderError> {
        let session = self.binding(binding).await?;
        session.check_input_admission(ProviderOperation::TurnStart)?;
        pending.check_admission(ProviderOperation::TurnStart)?;
        if session.stream.lock().await.is_some() {
            return Err(failure(
                ProviderOperation::TurnStart,
                ProviderFailureKind::ResourceConflict,
            ));
        }
        if request.scope.thread_id != session.owner
            || request.receipt.id() != &request.submission_id
            || request.receipt.attempt_id()? != request.attempt_id
            || !request.dispatch.matches(
                binding,
                &request.scope,
                &request.submission_id,
                &request.attempt_id,
            )
        {
            return Err(failure(
                ProviderOperation::TurnStart,
                ProviderFailureKind::WrongInvocation,
            ));
        }
        validate_model_selection(&request.configuration.model)?;
        let security = CodexSecurity::new(&request.configuration.access)?;
        if session.isolated
            && (!request.tools.is_empty()
                || request.tool_endpoint.is_some()
                || !matches!(
                    request.input.kind(),
                    forge_provider_api::forge::TurnKind::Background {
                        input: PromptInput::Text(_)
                    } | forge_provider_api::forge::TurnKind::UserMessage {
                        input: PromptInput::Text(_)
                    }
                )
                || !request.recovered_inputs.is_empty())
        {
            return Err(failure(
                ProviderOperation::TurnStart,
                ProviderFailureKind::Policy,
            ));
        }
        let _admission = tokio::select! {
            biased;
            () = pending.cancelled() => return Err(pending.check_admission(ProviderOperation::TurnStart).expect_err("preparation cancellation is sticky")),
            admission = session.admission.lock() => admission,
        };
        pending.check_admission(ProviderOperation::TurnStart)?;
        super::operations::check()?;
        session.check_input_admission(ProviderOperation::TurnStart)?;
        collect_finished_execution(&session).await?;
        let mut active = session.active.lock().await;
        if active.is_some() {
            return Err(failure(
                ProviderOperation::TurnStart,
                ProviderFailureKind::ExecutionActive,
            ));
        }
        let admitting = Arc::new(AdmittingInput {
            scope: request.scope.clone(),
            operation_id,
            native_may_exist: AtomicBool::new(false),
            cancel: AtomicBool::new(false),
            done: watch::channel(false).0,
        });
        *session.admitting.lock().await = Some(admitting.clone());
        pending.registered();
        stop_background_reader(&session).await?;
        tokio::select! {
            biased;
            () = pending.cancelled() => return Err(pending.check_admission(ProviderOperation::TurnStart).expect_err("preparation cancellation is sticky")),
            result = request.turn_control.before_send(&request.scope) => result?,
        }
        session
            .normalization
            .lock()
            .await
            .bind(Some(request.scope.clone()));
        session.rollback.lock().await.take();
        // Codex carries `<permissions>`, `<instructions>`, and `<task>` in one developer message;
        // the turn's data elements start the user input, followed by the user's own words.
        let blocks = request.blocks(forge_provider_api::forge::ContextChannel::DeveloperMessage);
        let current = joined([blocks.user.clone(), user_text(&request.input)]);
        let recovered = request
            .recovered_inputs
            .iter()
            .map(|recovered| (&recovered.input, user_text(&recovered.input)));
        let prompt = forge_provider_api::input::recovered_text(&current, recovered);
        let attachments = request
            .recovered_inputs
            .iter()
            .flat_map(|recovered| recovered.attachments.iter())
            .chain(request.attachments.iter());
        let mut native_input = super::attachments::input(prompt, attachments);
        for recovered in &request.recovered_inputs {
            if let Some(PromptInput::Skill { name, .. }) = recovered.input.user_input() {
                let rpc = session.rpc.lock().await;
                let resources = session.resources.lock().await;
                let path = unless_cancelled(
                    pending,
                    resources.skill_path(&rpc, &session.workspace, name),
                )
                .await?;
                native_input.push(super::attachments::Input::Skill {
                    name: name.to_owned(),
                    path,
                });
            }
        }
        if let Some(PromptInput::Skill { name, .. }) = request.input.user_input() {
            let rpc = session.rpc.lock().await;
            let resources = session.resources.lock().await;
            let path = unless_cancelled(
                pending,
                resources.skill_path(&rpc, &session.workspace, name),
            )
            .await?;
            native_input.push(super::attachments::Input::Skill {
                name: name.to_owned(),
                path,
            });
        }
        let rpc = session.rpc.lock().await;
        let model = unless_cancelled(
            pending,
            resolve_model(
                &rpc,
                &request.configuration.model,
                ProviderOperation::TurnStart,
            ),
        )
        .await?;
        drop(rpc);
        // Harness tracks which standing sections the conversation already accepted, so the
        // developer message is empty when nothing changed and the input has no instructions.
        let developer = Some(blocks.lead)
            .filter(|block| !block.is_empty())
            .into_iter()
            .collect::<Vec<_>>();
        let thread_id = session.history_id();
        let rpc = session.rpc.lock().await;
        let mut turn_context = session.turn_context.lock().await;
        let injected = unless_cancelled(
            pending,
            turn_context.deliver(&rpc, &thread_id, &developer, || {
                // An injection persists native history, so the thread can no longer be
                // replaced as unused even if the turn never starts.
                session.history.lock_unpoisoned().establish();
            }),
        )
        .await?;
        drop(turn_context);
        drop(rpc);
        if !injected {
            // Without developer injection, the instruction block starts the user input instead.
            native_input.insert(
                0,
                super::attachments::Input::Text {
                    text: developer.concat(),
                },
            );
        }
        let params = requests::StartTurn::new(
            thread_id.as_str(),
            native_input,
            native_input_id(&request.submission_id, &request.attempt_id),
            &model,
            &session.system_instructions,
            security.turn(&session.workspace, session.isolated, session.background),
        );
        let native_confirmation = session
            .native_confirmation
            .lock()
            .await
            .as_ref()
            .filter(|confirmation| confirmation.model_id.as_str() == model.model)
            .cloned();
        let token = delivery_token(
            &session,
            &request.submission_id,
            &request.attempt_id,
            ProviderOperation::TurnStart,
        )?;
        if let Err(error) = request.receipt.clone().record_sending(Some(token)).await {
            return Err(record_receipt_failure(request.receipt.clone(), error).await);
        }
        if let Err(error) = pending.check_admission(ProviderOperation::TurnStart) {
            request
                .receipt
                .clone()
                .record_rejected(error.clone())
                .await?;
            return Err(error);
        }
        session.history.lock_unpoisoned().establish();
        admitting.native_may_exist.store(true, Ordering::Release);
        let pending_request = match session
            .rpc
            .lock()
            .await
            .send_request("turn/start", params)
            .await
        {
            Ok(pending_request) => pending_request,
            Err(error) => {
                if matches!(&error, ProviderError::Failure { failure, .. } if failure.phase() == forge_provider_api::ProviderPhase::Admission && failure.disposition() == forge_provider_api::FailureDisposition::Unchanged)
                {
                    admitting.native_may_exist.store(false, Ordering::Release);
                    request
                        .receipt
                        .clone()
                        .record_rejected(error.clone())
                        .await?;
                    return Err(ProviderError::PreparationFailed(Box::new(error)));
                }
                return Err(record_receipt_failure(request.receipt.clone(), error).await);
            }
        };
        request.dispatch.confirm();
        let request = Arc::new(request);
        let NativeAdmission {
            turn_id,
            initial_messages,
            model: admission_model,
            started_at_ms: native_started_at_ms,
        } = match await_admission(&session, &request, pending_request).await {
            Ok(admitted) => admitted,
            Err(error) => {
                if matches!(&error, ProviderError::Failure { failure, .. } if failure.kind() == ProviderFailureKind::Rejected && failure.disposition() == forge_provider_api::FailureDisposition::Unchanged)
                {
                    admitting.native_may_exist.store(false, Ordering::Release);
                    request
                        .receipt
                        .clone()
                        .record_rejected(error.clone())
                        .await?;
                    return Err(ProviderError::PreparationFailed(Box::new(error)));
                }
                return Err(record_receipt_failure(request.receipt.clone(), error).await);
            }
        };
        let accepted_token = match delivery_token(
            &session,
            &request.submission_id,
            &request.attempt_id,
            ProviderOperation::TurnStart,
        ) {
            Ok(token) => token,
            Err(error) => {
                return Err(fence_unobserved_acceptance(
                    &session,
                    &request,
                    Some(turn_id.as_str()),
                    error,
                )
                .await);
            }
        };
        if let Err(error) = request
            .receipt
            .clone()
            .record_accepted(Some(accepted_token))
            .await
        {
            let error = record_receipt_failure(request.receipt.clone(), error).await;
            return Err(fence_unobserved_acceptance(
                &session,
                &request,
                Some(turn_id.as_str()),
                error,
            )
            .await);
        }
        let native_address = NativeTurnAddress {
            thread_id: session.history_id().as_str().to_owned(),
            turn_id: NativeTurnId::new(turn_id.clone())?,
        };
        let address = match session.normalization.lock().await.admit_turn(
            &native_address.thread_id,
            native_address.turn_id.as_str(),
            &request.scope,
        ) {
            Ok(address) => address,
            Err(error) => {
                return Err(fence_unobserved_acceptance(
                    &session,
                    &request,
                    Some(turn_id.as_str()),
                    error,
                )
                .await);
            }
        };
        let (cancel, receiver) = mpsc::unbounded_channel();
        if admitting.cancel.load(Ordering::Acquire) || session.is_fenced() {
            let _ = cancel.send(());
        }
        let (turn_updates, _) = watch::channel(Some(turn_id.clone()));
        let submissions = Arc::new(Mutex::new(request.input_coverage()));
        let active_execution = ActiveExecution {
            scope: request.scope.clone(),
            native_turn_id: turn_id,
            turn_updates,
            submissions: submissions.clone(),
            request: request.clone(),
            cancel,
            task: None,
        };
        *active = Some(active_execution);
        let accepted_submission_id = request.submission_id.clone();
        let dispatched = request.dispatch.clone();
        let task = Arc::new(forge_provider_runtime::turn_runner::RetainedTurn::spawn(
            Arc::new(CodexTurnDriver {
                session: session.clone(),
                started_at_ms: native_started_at_ms,
                native_confirmation,
                admission_model,
                request,
                address: address.clone(),
                native_address,
                submissions,
                cancel: Mutex::new(Some(receiver)),
                initial_messages: Mutex::new(Some(initial_messages)),
                cleanup_errors: Arc::new(Mutex::new(Vec::new())),
            }),
            session.sink.clone(),
            address,
        )?);
        active.as_mut().expect("active execution was inserted").task = Some(task.clone());
        let collector_session = session.clone();
        let collector_scope = active
            .as_ref()
            .expect("active execution was inserted")
            .scope
            .clone();
        let started = task.clone();
        drop(active);
        let collector = tokio::spawn(async move {
            collect_invocation(collector_session, collector_scope, task).await
        });
        self.operations.lock().await.push((
            session.binding.id.clone(),
            Arc::new(forge_provider_runtime::retained_task::RetainedTask::new(
                ProviderOperation::TurnStart,
                collector,
            )),
        ));
        started.started().await?;
        dispatched.confirm();
        Ok(InputAcceptance {
            submission_id: accepted_submission_id,
        })
    }

    async fn configure_binding(
        &self,
        binding: &BindingId,
        configuration: forge_provider_api::SessionConfiguration,
    ) -> Result<forge_provider_api::ConfiguredSession, ProviderError> {
        let session = self.binding(binding).await?;
        let resources = configuration.resources.clone();
        validate_model_selection(&configuration.model)?;
        let security = CodexSecurity::new(&configuration.access)?;
        if session.isolated {
            return Err(failure(
                ProviderOperation::ThreadConfigure,
                ProviderFailureKind::Policy,
            ));
        }
        let _admission = session.admission.lock().await;
        super::operations::check()?;
        session.check_input_admission(ProviderOperation::ThreadConfigure)?;
        if session.active.lock().await.is_some() {
            return Err(failure(
                ProviderOperation::ThreadConfigure,
                ProviderFailureKind::ExecutionActive,
            ));
        }
        let history = session.history.lock_unpoisoned().clone();
        let mut next_profile =
            forge_provider_runtime::profile::ResourceProfile::create(&self.runtime_root, "codex")
                .map_err(|error| error.into_provider_error(ProviderOperation::ThreadConfigure))?;
        if let Err(error) = next_profile.bind_skills(&resources.skills, "skills") {
            let primary = error.into_provider_error(ProviderOperation::ThreadConfigure);
            return Err(match next_profile.close() {
                Ok(()) => primary,
                Err(error) => {
                    session.retired_profiles.lock().await.push(next_profile);
                    combine_primary(
                        primary,
                        error.into_provider_error(ProviderOperation::ThreadConfigure),
                    )
                }
            });
        }
        let next_resources =
            CodexResources::new(resources.clone(), next_profile.path().to_path_buf());
        // Validate read-only native defaults and surviving resources while the existing reader remains authoritative.
        let current_rpc = session.rpc.lock().await;
        let prepared = async {
            let thread = session.history_id();
            if session
                .normalization
                .lock()
                .await
                .has_pending_background_tools()
                || !terminal_inventory(&session, thread.as_str())
                    .await?
                    .is_empty()
            {
                return Err(failure(
                    ProviderOperation::ThreadConfigure,
                    ProviderFailureKind::ResourceConflict,
                ));
            }
            resolve_model(
                &current_rpc,
                &configuration.model,
                ProviderOperation::ThreadConfigure,
            )
            .await
        }
        .await;
        let model_parameters = match prepared {
            Ok(model) => model,
            Err(error) => {
                let primary = configuration_preflight_error(error);
                return Err(match next_profile.close() {
                    Ok(()) => primary,
                    Err(error) => {
                        session.retired_profiles.lock().await.push(next_profile);
                        combine_primary(
                            primary,
                            configuration_preflight_error(
                                error.into_provider_error(ProviderOperation::ThreadConfigure),
                            ),
                        )
                    }
                });
            }
        };
        session.retired_profiles.lock().await.push(next_profile);
        super::operations::mark_changed();
        super::operations::check()?;
        if let Err(error) = stop_background_reader(&session).await {
            return Err(invalidate_configuration(
                &session,
                error,
                forge_provider_api::ProviderPhase::Collection,
            ));
        }
        let retired_aliases = session
            .resources
            .lock()
            .await
            .mcp_aliases()
            .into_keys()
            .collect::<Vec<_>>();
        let next_runtime = session.runtime.lock().await.clone();
        let connection = match next_runtime.connect().await {
            Ok(connection) => connection,
            Err(error) => {
                return Err(invalidate_configuration(
                    &session,
                    connection_failure(ProviderOperation::ThreadConfigure, error),
                    forge_provider_api::ProviderPhase::Preparation,
                ));
            }
        };
        let next_rpc = Arc::new(NativeRpc::new(connection));
        session.retired_rpcs.lock().await.push(next_rpc.clone());
        let resumed = async {
            initialize_connection(&next_rpc, &self.command, ProviderOperation::ThreadConfigure)
                .await?;
            let config = next_resources
                .configure(&next_rpc, &session.workspace, &retired_aliases)
                .await?;
            let thread_id = session.history_id();
            let model = configuration.model.clone();
            let access = configuration.access.clone();
            let approval = configuration.approval;
            let resume =
                matches!(&history, NativeHistory::Established(_)).then_some(thread_id.as_str());
            let parameters = OpenThread::new(
                &session.workspace,
                History::open(resume, &session.native_tools, false),
                &session.system_instructions,
                &model_parameters,
                &security,
                Some(&config),
                false,
            );
            // Loaded native threads ignore resume overrides; virgin threads have no
            // rollout at all. Collect the old writer before applying complete settings.
            release_native_thread_writer(
                &current_rpc,
                &thread_id,
                ProviderOperation::ThreadConfigure,
            )
            .await?;
            let method = match &history {
                NativeHistory::Virgin(_) => "thread/start",
                NativeHistory::Established(_) => "thread/resume",
            };
            let applied = next_rpc
                .request(method, parameters, ProviderOperation::ThreadConfigure)
                .await?;
            let applied = ThreadReply::deserialize(&applied).map_err(|_| {
                failure(
                    ProviderOperation::ThreadConfigure,
                    ProviderFailureKind::Protocol,
                )
            })?;
            let next_id = applied
                .thread
                .as_ref()
                .and_then(|thread| thread.id)
                .ok_or_else(|| {
                    failure(
                        ProviderOperation::ThreadConfigure,
                        ProviderFailureKind::Protocol,
                    )
                })?;
            let next_id = forge_provider_api::ProviderSessionId::try_from(next_id.to_owned())
                .map_err(|_| {
                    failure(
                        ProviderOperation::ThreadConfigure,
                        ProviderFailureKind::Protocol,
                    )
                })?;
            if matches!(&history, NativeHistory::Established(_)) && next_id != thread_id {
                return Err(failure(
                    ProviderOperation::ThreadConfigure,
                    ProviderFailureKind::HistoryConflict,
                ));
            }
            let model_provider = applied.model_provider.map(str::to_owned);
            Ok::<_, ProviderError>((
                model,
                access,
                approval,
                next_id,
                native_model_confirmation(&applied)?,
                model_provider,
            ))
        }
        .await;
        let (model, access, approval, next_history, native_confirmation, model_provider) =
            match resumed {
                Ok(settings) => settings,
                Err(error) => {
                    let primary = invalidate_configuration(
                        &session,
                        error,
                        forge_provider_api::ProviderPhase::Preparation,
                    );
                    return Err(match next_rpc.close().await {
                        Ok(()) => primary,
                        Err(cleanup) => combine_primary(primary, cleanup),
                    });
                }
            };

        let old_rpc = session.rpc.replace_shared(next_rpc.clone()).await;
        session
            .retired_rpcs
            .lock()
            .await
            .retain(|rpc| !Arc::ptr_eq(rpc, &next_rpc));
        let next_profile = session
            .retired_profiles
            .lock()
            .await
            .pop()
            .expect("configuration retains its replacement profile");
        *session.runtime.lock().await = next_runtime.clone();
        {
            let mut context = session.mcp_context.lock().await;
            context.set_bindings(next_resources.mcp_aliases());
            context.clear_calls();
        }
        *session.resources.lock().await = next_resources;
        *session.model.lock().await = model;
        *session.native_confirmation.lock().await = native_confirmation;
        *session.native_model_provider.lock().await = model_provider;
        *session.access.lock().await = access;
        *session.approval.lock().await = approval;
        *session.configuration.lock().await = configuration.clone();
        if matches!(&history, NativeHistory::Virgin(_)) {
            *session.history.lock_unpoisoned() = NativeHistory::Virgin(next_history.clone());
        }
        if let Some(old_profile) = session.profile.lock().await.replace(next_profile) {
            session.retired_profiles.lock().await.push(old_profile);
        }
        session.retired_rpcs.lock().await.push(old_rpc);
        if let Err(error) = collect_retired(&session).await {
            return Err(invalidate_configuration(
                &session,
                error,
                forge_provider_api::ProviderPhase::Collection,
            ));
        }
        if &next_history != history.id()
            && let Err(error) = session
                .sink
                .activity_writer()
                .send_wait(AdapterActivity::Thread {
                    thread_id: session.owner.clone(),
                    event: forge_provider_api::ThreadEvent::IdentityResolved(next_history),
                })
                .await
        {
            return Err(invalidate_configuration(
                &session,
                error.into(),
                forge_provider_api::ProviderPhase::Observation,
            ));
        }
        match start_background_reader(&session).await {
            Ok(Some(start)) => {
                if start.send(()).is_err() {
                    return Err(invalidate_configuration(
                        &session,
                        failure(
                            ProviderOperation::ThreadConfigure,
                            ProviderFailureKind::Runtime,
                        ),
                        forge_provider_api::ProviderPhase::Collection,
                    ));
                }
            }
            Ok(None) => {}
            Err(error) => {
                return Err(invalidate_configuration(
                    &session,
                    error,
                    forge_provider_api::ProviderPhase::Collection,
                ));
            }
        }
        Ok(forge_provider_api::ConfiguredSession {
            configuration,
            capabilities: session.capabilities.clone(),
            watermark: session.sink.watermark(),
        })
    }

    /// Retract the exact output-free cancelled input only while its native turn remains the newest boundary.
    /// Revert native history to end at the requested turn checkpoint.
    ///
    /// Codex checkpoints name the completed turn itself, so the turn after the checkpoint is the
    /// first one `thread/revert` excludes. An absent successor means history already ends at the
    /// checkpoint, which keeps a repeated request a successful no-op.
    async fn rewind_binding(
        &self,
        binding: &BindingId,
        request: forge_provider_api::ThreadRewindRequest,
    ) -> Result<(), ProviderError> {
        const OPERATION: ProviderOperation = ProviderOperation::ThreadRewind;
        let session = self.binding(binding).await?;
        let _admission = session.admission.lock().await;
        session.check_input_admission(OPERATION)?;
        collect_settled_execution(&session).await?;
        if session.active.lock().await.is_some() {
            return Err(failure(OPERATION, ProviderFailureKind::ExecutionActive));
        }
        let thread_id = session.history_id().as_str().to_owned();
        let rpc = session.rpc.lock().await;
        let turn_ids = |history: &Value| {
            ThreadHistory::deserialize(history)
                .ok()
                .map(|read| read.thread.turns)
                .map(|turns| {
                    turns
                        .iter()
                        .filter_map(|turn| turn.id)
                        .map(str::to_owned)
                        .collect::<Vec<_>>()
                })
        };
        let history = rpc
            .request(
                "thread/read",
                requests::ReadThread {
                    thread_id: &thread_id,
                    include_turns: true,
                },
                OPERATION,
            )
            .await?;
        let Some(turns) = turn_ids(&history) else {
            return Err(failure(OPERATION, ProviderFailureKind::Protocol));
        };
        let retained = match &request.after {
            Some(checkpoint) => match turns.iter().position(|id| id == checkpoint.as_str()) {
                Some(index) => index + 1,
                None => return Err(failure(OPERATION, ProviderFailureKind::Rejected)),
            },
            None => 0,
        };
        let Some(first_removed) = turns.get(retained) else {
            return Ok(());
        };
        // `thread/revert` cuts history where the first removed turn starts, so items injected
        // before that turn's start, such as its developer context, stay in native history; the
        // rollback note appended after verification voids them.
        tracing::info!(target: "forge::provider", event_name = "provider.rewind.requested",
            provider = "codex", thread_id = %thread_id, before_turn_id = %first_removed,
            retained_turns = retained, removed_turns = turns.len() - retained);
        super::operations::mark_changed();
        super::operations::check()?;
        *session.rollback.lock().await = None;
        rpc.request(
            "thread/revert",
            requests::Revert {
                thread_id: &thread_id,
                before_turn_id: first_removed,
            },
            OPERATION,
        )
        .await?;
        let history = rpc
            .request(
                "thread/read",
                requests::ReadThread {
                    thread_id: &thread_id,
                    include_turns: true,
                },
                OPERATION,
            )
            .await?;
        if turn_ids(&history).as_deref() != Some(&turns[..retained]) {
            return Err(
                ProviderFailure::new(OPERATION, ProviderFailureKind::Protocol)
                    .at_phase(
                        forge_provider_api::ProviderPhase::Observation,
                        forge_provider_api::FailureDisposition::Uncertain,
                    )
                    .into(),
            );
        }
        // The rewind is complete. A runtime without injection keeps context inside each turn,
        // where the revert removed it, so only an injecting runtime needs the note; a failed
        // note leaves the rewind itself intact and is only traced.
        let note = [super::turn_context::ROLLBACK_NOTE.to_owned()];
        let delivered = session
            .turn_context
            .lock()
            .await
            .deliver(&rpc, &session.history_id(), &note, || {})
            .await;
        match delivered {
            Ok(true) => {}
            Ok(false) => {
                tracing::debug!(target: "forge::provider", event_name = "provider.rewind.note_skipped",
                    provider = "codex", thread_id = %thread_id);
            }
            Err(error) => {
                tracing::warn!(target: "forge::provider", event_name = "provider.rewind.note_failed",
                    provider = "codex", thread_id = %thread_id, error = %error);
            }
        }
        Ok(())
    }

    async fn retract_input(
        &self,
        binding: &BindingId,
        request: forge_provider_api::InputRetractRequest,
    ) -> Result<forge_provider_api::InputRetractOutcome, ProviderError> {
        use forge_provider_api::{
            InputRetractOutcome as Outcome, InputRetractUnavailable as Unavailable,
            RetractionAuthorization,
        };
        let session = self.binding(binding).await?;
        let _admission = session.admission.lock().await;
        match request.authorization {
            RetractionAuthorization::OutputFreeCancellation => {}
        }
        session.check_input_admission(ProviderOperation::InputRetract)?;
        if session.active.lock().await.is_some() {
            return Ok(Outcome::Unavailable(Unavailable::HistoryBoundaryChanged));
        }
        let rollback = session.rollback.lock().await;
        let Some(authorization) = rollback.as_ref() else {
            return Ok(Outcome::Unavailable(Unavailable::NotCancelled));
        };
        if authorization.scope != request.scope
            || authorization.submission_id != request.submission_id
            || authorization.attempt_id != request.attempt_id
        {
            return Ok(Outcome::Unavailable(Unavailable::WrongInvocation));
        }
        if authorization.turn_id.as_str() != request.boundary.as_str() {
            return Ok(Outcome::Unavailable(Unavailable::HistoryBoundaryChanged));
        }
        if session.normalization.lock().await.replay_sensitive {
            return Ok(Outcome::Unavailable(Unavailable::NotCancelled));
        }
        if !session.settlements.lock().await.get(&request.scope).is_some_and(|settlement| matches!(settlement, Ok(settlement) if matches!(settlement.completed.result().outcome(), forge_provider_api::turn::TurnOutcome::Interrupted))) {
            return Ok(Outcome::Unavailable(Unavailable::NotCancelled));
        }
        let rpc = session.rpc.lock().await;
        let history = rpc
            .request(
                "thread/read",
                requests::ReadThread {
                    thread_id: &authorization.thread_id,
                    include_turns: true,
                },
                ProviderOperation::InputRetract,
            )
            .await?;
        let Some(turns) = ThreadHistory::deserialize(&history)
            .ok()
            .map(|read| read.thread.turns)
        else {
            return Ok(Outcome::Unknown);
        };
        let Some(turn) = turns.last() else {
            return Ok(Outcome::Unavailable(Unavailable::HistoryBoundaryChanged));
        };
        if !retractable_turn(turn, &request) {
            return Ok(Outcome::Unavailable(Unavailable::HistoryBoundaryChanged));
        }
        let previous = turns
            .iter()
            .rev()
            .nth(1)
            .and_then(|turn| turn.id)
            .map(str::to_owned);
        // Record uncertainty before native mutation; a lost response never authorizes a second rollback.
        super::operations::mark_changed();
        super::operations::check()?;
        session.fenced.store(true, Ordering::Release);
        if let Err(error) = rpc
            .request(
                "thread/revert",
                requests::Revert {
                    thread_id: &authorization.thread_id,
                    before_turn_id: authorization.turn_id.as_str(),
                },
                ProviderOperation::InputRetract,
            )
            .await
        {
            // A runtime without `thread/revert` rejects it through the generic invalid-request
            // path before touching history. A positive rejection proves the cancelled turn
            // remains, so the binding stays live and the turn stays cancelled.
            if matches!(&error, ProviderError::Failure { failure, .. } if failure.disposition() == forge_provider_api::FailureDisposition::Unchanged)
            {
                if !session.closing.load(Ordering::Acquire)
                    && !session.invalidated.load(Ordering::Acquire)
                {
                    session.fenced.store(false, Ordering::Release);
                }
                return Ok(Outcome::Unavailable(Unavailable::Unsupported));
            }
            invalidate_retraction(&session, error).await;
            return Ok(Outcome::Unknown);
        }
        let history = match rpc
            .request(
                "thread/read",
                requests::ReadThread {
                    thread_id: &authorization.thread_id,
                    include_turns: true,
                },
                ProviderOperation::InputRetract,
            )
            .await
        {
            Ok(history) => history,
            Err(error) => {
                invalidate_retraction(&session, error).await;
                return Ok(Outcome::Unknown);
            }
        };
        let checked = ThreadHistory::deserialize(&history)
            .ok()
            .map(|read| read.thread.turns)
            .is_some_and(|turns| {
                !turns
                    .iter()
                    .any(|turn| turn.id == Some(request.boundary.as_str()))
                    && turns.last().and_then(|turn| turn.id) == previous.as_deref()
            });
        if !checked {
            invalidate_retraction(
                &session,
                failure(
                    ProviderOperation::InputRetract,
                    ProviderFailureKind::HistoryConflict,
                ),
            )
            .await;
            return Ok(Outcome::Unknown);
        }
        let outcome = Outcome::Retracted {
            boundary: request.boundary.clone(),
        };
        drop(rollback);
        session.rollback.lock().await.take();
        // Harness clears its delivery record on retraction, so the next turn re-sends any
        // context the revert removed.
        if !session.closing.load(Ordering::Acquire) && !session.invalidated.load(Ordering::Acquire)
        {
            session.fenced.store(false, Ordering::Release);
        }
        Ok(outcome)
    }

    async fn steer_input(
        &self,
        binding: &BindingId,
        request: SteeringRequest,
    ) -> Result<SteeringAcceptance, ProviderError> {
        let session = self.binding(binding).await?;
        session.check_input_admission(ProviderOperation::TurnSteer)?;
        if request.scope.thread_id != session.owner {
            return Err(failure(
                ProviderOperation::TurnSteer,
                ProviderFailureKind::WrongInvocation,
            ));
        }
        if session.stream.lock().await.is_some() {
            return Err(failure(
                ProviderOperation::TurnSteer,
                ProviderFailureKind::ResourceConflict,
            ));
        }
        let _admission = session.admission.lock().await;
        session.check_input_admission(ProviderOperation::TurnSteer)?;
        let (initial_turn, submissions, prompt_request) = {
            let active = session.active.lock().await;
            let Some(execution) = active.as_ref() else {
                return Err(failure(
                    ProviderOperation::TurnSteer,
                    ProviderFailureKind::WrongInvocation,
                ));
            };
            if execution.scope != request.scope
                || execution.turn_updates.borrow().is_none()
                || execution
                    .task
                    .as_ref()
                    .is_some_and(|task| task.is_finished())
            {
                return Err(failure(
                    ProviderOperation::TurnSteer,
                    ProviderFailureKind::WrongInvocation,
                ));
            }
            (
                execution.native_turn_id.clone(),
                execution.submissions.clone(),
                execution.request.clone(),
            )
        };
        let submission_id = request.delivery.submission_id().cloned();
        let receipt = request.delivery.receipt().cloned();
        let covered_input = receipt
            .as_ref()
            .map(|receipt| {
                receipt.attempt_id().map(|attempt| {
                    forge_provider_api::CoveredInput::new(receipt.id().clone(), attempt)
                })
            })
            .transpose()?;
        if let (Some(receipt), Some(submission_id)) = (&receipt, &submission_id) {
            let token = delivery_token(
                &session,
                submission_id,
                covered_input
                    .as_ref()
                    .expect("tracked steering retained its checked attempt")
                    .attempt_id(),
                ProviderOperation::TurnSteer,
            )?;
            if let Err(error) = receipt.clone().record_sending(Some(token)).await {
                return Err(record_receipt_failure(receipt.clone(), error).await);
            }
        }
        // A steered input carries its own elements, such as a question response, and no
        // standing context; they precede the user's words in the same user message.
        let prompt = joined([
            forge_provider_api::forge::input_block(&request.input),
            user_text(&request.input),
        ]);
        let expected_turn_id = session
            .active
            .lock()
            .await
            .as_ref()
            .map(|execution| execution.native_turn_id.clone())
            .unwrap_or_else(|| initial_turn.clone());
        let thread_id = session.history_id();
        let params = requests::Steer {
            thread_id: thread_id.as_str(),
            expected_turn_id: &expected_turn_id,
            input: super::attachments::input(prompt, request.attachments.iter()),
            client_user_message_id: submission_id.as_ref().map(|id| {
                native_input_id(
                    id,
                    covered_input
                        .as_ref()
                        .expect("tracked steering retained its checked attempt")
                        .attempt_id(),
                )
            }),
        };
        let result = session
            .rpc
            .lock()
            .await
            .request("turn/steer", params, ProviderOperation::TurnSteer)
            .await;
        if let Err(error) = result {
            if matches!(&error, ProviderError::Failure { failure, .. } if failure.disposition() == forge_provider_api::FailureDisposition::Unchanged && (failure.kind() == ProviderFailureKind::Rejected || failure.phase() == forge_provider_api::ProviderPhase::Admission))
            {
                if let Some(receipt) = receipt {
                    receipt.record_rejected(error.clone()).await?;
                }
                return Err(ProviderError::PreparationFailed(Box::new(error)));
            }
            let primary = if let Some(receipt) = receipt {
                record_receipt_failure(receipt, error).await
            } else {
                error
            };
            return Err(fence_unobserved_acceptance(
                &session,
                &prompt_request,
                Some(&expected_turn_id),
                primary,
            )
            .await);
        }
        if let (Some(receipt), Some(submission_id)) = (receipt, submission_id) {
            let accepted_token = match delivery_token(
                &session,
                &submission_id,
                covered_input
                    .as_ref()
                    .expect("tracked steering retained its checked attempt")
                    .attempt_id(),
                ProviderOperation::TurnSteer,
            ) {
                Ok(token) => token,
                Err(error) => {
                    return Err(fence_unobserved_acceptance(
                        &session,
                        &prompt_request,
                        Some(&expected_turn_id),
                        error,
                    )
                    .await);
                }
            };
            if let Err(error) = receipt.clone().record_accepted(Some(accepted_token)).await {
                let primary = record_receipt_failure(receipt, error).await;
                return Err(fence_unobserved_acceptance(
                    &session,
                    &prompt_request,
                    Some(expected_turn_id.as_str()),
                    primary,
                )
                .await);
            }
            let input = covered_input
                .expect("tracked steering retained its checked receipt identity before dispatch");
            submissions.lock().await.push(input);
            Ok(SteeringAcceptance::Tracked { submission_id })
        } else {
            Ok(SteeringAcceptance::Context)
        }
    }

    async fn compact_binding(
        &self,
        binding: &BindingId,
        request: forge_provider_api::CompactionRequest,
    ) -> Result<forge_provider_api::CompactionResult, ProviderError> {
        let operation =
            super::operations::current().expect("compaction retains its operation owner");
        request.validate_context(&operation.context)?;
        let session = self.binding(binding).await?;
        let observation = session.observations.read().await;
        let admission = session.admission.lock().await;
        session.check_input_admission(ProviderOperation::ThreadCompact)?;
        if *observation {
            return Err(failure(
                ProviderOperation::ThreadCompact,
                ProviderFailureKind::BindingClosed,
            ));
        }
        if request.scope.thread_id() != &session.owner {
            return Err(failure(
                ProviderOperation::ThreadCompact,
                ProviderFailureKind::WrongInvocation,
            ));
        }
        // A terminal event can arrive before its reader returns. Join only a
        // settled execution; compaction must never interrupt an active turn.
        collect_settled_execution(&session).await?;
        if session.active.lock().await.is_some() {
            return Err(failure(
                ProviderOperation::ThreadCompact,
                ProviderFailureKind::ExecutionActive,
            ));
        }
        // Transfer exclusive notification consumption from the idle reader.
        super::operations::check()?;
        stop_background_reader(&session).await?;
        let result = compact_session(&session, operation.context.id(), request).await;
        if matches!(&result, Err(ProviderError::Failure { failure, .. })
            if matches!(failure.kind(), ProviderFailureKind::Timeout | ProviderFailureKind::Transport | ProviderFailureKind::Protocol | ProviderFailureKind::Cancelled)
                && failure.disposition() != forge_provider_api::FailureDisposition::Unchanged)
        {
            // Unknown native completion cannot authorize another prompt on this binding.
            session.invalidated.store(true, Ordering::Release);
            session.fenced.store(true, Ordering::Release);
            if let Err(error) = &result {
                let mut cause = session.close_failure.lock().await;
                if cause.is_none() {
                    *cause = Some(error.clone());
                }
            }
            session.sink.fail(events::EventDeliveryError::Observation(
                forge_provider_api::lifecycle::ObservationFailure::LifecycleUnavailable,
            ));
            // The native reader can return interruption before the retained supervisor
            // selects its cleanup hook. Collect this binding's exclusive runtime here too.
            drop(admission);
            drop(observation);
            let cleanup = super::operations::cleanup(self.close_binding(binding)).await;
            return match (result, cleanup) {
                (Err(primary), Err(secondary)) => Err(combine_primary(primary, secondary)),
                (Err(error), Ok(())) | (Ok(_), Err(error)) => Err(error),
                (Ok(compaction), Ok(())) => Ok(forge_provider_api::CompactionResult {
                    compaction,
                    watermark: session.sink.watermark(),
                }),
            };
        }
        let restarted = start_background_reader(&session).await;
        match (result, restarted) {
            (result, Ok(start)) => {
                if let Some(start) = start {
                    let _ = start.send(());
                }
                result.map(|compaction| forge_provider_api::CompactionResult {
                    compaction,
                    watermark: session.sink.watermark(),
                })
            }
            (Ok(_), Err(error)) => Err(error),
            (Err(primary), Err(secondary)) => Err(ProviderError::Combined {
                primary: Box::new(primary),
                secondary: vec![secondary],
            }),
        }
    }

    async fn terminate_binding_terminal(
        &self,
        binding: &BindingId,
        terminal: &forge_provider_api::terminal::TerminalId,
    ) -> Result<(), ProviderError> {
        let identity: Option<[String; 2]> = serde_json::from_str(terminal.as_str()).ok();
        let Some([terminal_binding, terminal_id]) = identity else {
            return Err(failure(
                ProviderOperation::TerminalTerminate,
                ProviderFailureKind::Rejected,
            ));
        };
        if terminal_binding != binding.as_str() {
            return Err(failure(
                ProviderOperation::TerminalTerminate,
                ProviderFailureKind::Rejected,
            ));
        }
        let session = self.binding(binding).await?;
        let _admission = session.admission.lock().await;
        super::operations::check()?;
        if session.is_fenced() {
            return Err(failure(
                ProviderOperation::TerminalTerminate,
                ProviderFailureKind::BindingClosed,
            ));
        }
        let thread_id = session.history_id();
        let result = session
            .rpc
            .lock()
            .await
            .request(
                "thread/backgroundTerminals/terminate",
                requests::Terminate {
                    thread_id: thread_id.as_str(),
                    process_id: &terminal_id,
                },
                ProviderOperation::TerminalTerminate,
            )
            .await?;
        if !matches!(
            TerminalTermination::deserialize(&result),
            Ok(TerminalTermination { terminated: true })
        ) {
            return Err(failure(
                ProviderOperation::TerminalTerminate,
                ProviderFailureKind::Rejected,
            ));
        }
        Ok(())
    }

    /// Open native history under serialized ownership; the retained operation transfers its stream once.
    async fn open_session(
        &self,
        request: SessionRequest,
    ) -> Result<forge_provider_api::OpenedSession, ProviderError> {
        let _opening = self.opening.lock().await;
        let operation = super::operations::current()
            .expect("open retains its operation owner")
            .context
            .id()
            .clone();
        let binding = match self.initialize(request).await {
            Ok(binding) => binding,
            Err(primary) => {
                return Err(
                    match super::operations::cleanup(self.collect_open_operation(&operation)).await
                    {
                        Ok(()) => primary,
                        Err(secondary) => combine_primary(primary, secondary),
                    },
                );
            }
        };
        if let Err(primary) = super::operations::check() {
            return Err(
                match super::operations::cleanup(self.collect_open_operation(&operation)).await {
                    Ok(()) => primary,
                    Err(secondary) => combine_primary(primary, secondary),
                },
            );
        }
        let session = self.binding(&binding.id).await?;
        let events = session
            .stream
            .lock()
            .await
            .take()
            .expect("open operation owns its sole event stream");
        Ok(forge_provider_api::OpenedSession {
            binding,
            capabilities: session.capabilities.clone(),
            events,
        })
    }

    /// Complete pending-admission bookkeeping even if every observer has stopped awaiting input acceptance.
    async fn submit_input(
        &self,
        binding: &BindingId,
        request: PromptRequest,
        pending: forge_provider_runtime::pending_input::PendingInput,
    ) -> Result<InputAcceptance, ProviderError> {
        let scope = request.scope.clone();
        let operation_id = super::operations::current()
            .expect("input submission has an operation owner")
            .context
            .id()
            .as_str()
            .to_owned();
        let mut result = self
            .submit(binding, request, operation_id.clone(), &pending)
            .await;
        drop(pending);
        if let Ok(session) = self.binding(binding).await {
            let mut admitting = session.admitting.lock().await;
            if admitting
                .as_ref()
                .is_some_and(|admitting| admitting.operation_id == operation_id)
            {
                if let Err(error) = &result {
                    let native_may_exist = admitting.as_ref().is_some_and(|admitting| {
                        admitting.native_may_exist.load(Ordering::Acquire)
                    });
                    if native_may_exist {
                        session.fenced.store(true, Ordering::Release);
                        session
                            .settlements
                            .lock()
                            .await
                            .entry(scope.clone())
                            .or_insert_with(|| Err(error.clone()));
                    } else if !session.is_fenced() {
                        // No native invocation was installed. Restore observation of prior
                        // background work before publishing no-future-registration to cancel.
                        let restored = match start_background_reader(&session).await {
                            Ok(Some(start)) => start.send(()).map_err(|_| {
                                failure(ProviderOperation::TurnStart, ProviderFailureKind::Runtime)
                            }),
                            Ok(None) => Ok(()),
                            Err(error) => Err(error),
                        };
                        if let Err(restore_error) = restored {
                            let restore_error = invalidate_background_observer(
                                &session,
                                restore_error,
                                forge_provider_api::ObservationFailure::LifecycleUnavailable,
                            )
                            .await;
                            result = Err(combine_primary(error.clone(), restore_error));
                        }
                    }
                }
                if let Some(admitting) = admitting.take() {
                    admitting.done.send_replace(true);
                }
            }
        }
        // Native observation can notice interruption and finish before the retained
        // supervisor selects its interruption hook. This worker still owns collection
        // of a dispatched attempt whose native turn identity never became available.
        let interrupted = super::operations::current().is_some_and(|native| {
            native.changed()
                && native
                    .context
                    .check_admission(ProviderOperation::TurnStart)
                    .is_err()
        });
        if result.is_err() && interrupted {
            let cleanup =
                super::operations::cleanup(self.collect_interrupted_input(binding, &scope)).await;
            return match (result, cleanup) {
                (Err(primary), Err(secondary)) => Err(combine_primary(primary, secondary)),
                (result, Ok(())) => result,
                (Ok(_), Err(error)) => Err(error),
            };
        }
        result
    }

    /// Collect only the interrupted attempt's binding, without selecting a later pending or active successor.
    async fn collect_interrupted_input(
        &self,
        binding: &BindingId,
        scope: &forge_provider_api::InvocationScope,
    ) -> Result<(), ProviderError> {
        let session = match self.binding(binding).await {
            Ok(session) => session,
            Err(_) if self.closed_bindings.lock().await.contains(binding) => return Ok(()),
            Err(error) => return Err(error),
        };
        let admission = session.admission.lock().await;
        if session
            .admitting
            .lock()
            .await
            .as_ref()
            .is_some_and(|admitting| &admitting.scope != scope)
            || session
                .active
                .lock()
                .await
                .as_ref()
                .is_some_and(|execution| &execution.scope != scope)
            || session
                .settlements
                .lock()
                .await
                .get(scope)
                .is_some_and(Result::is_ok)
        {
            return Ok(());
        }
        session.fenced.store(true, Ordering::Release);
        drop(admission);
        self.close_binding(binding).await
    }

    /// Copy one stable native source and retain its target disposition in the typed operation store.
    async fn fork_history(
        &self,
        request: forge_provider_api::SessionForkRequest,
    ) -> Result<forge_provider_api::ProviderForkResult, ProviderError> {
        validate_model_selection(&request.target.configuration.model)?;
        let security = CodexSecurity::new(&request.target.configuration.access)?;
        let (thread_id, checkpoint, session) = match &request.source {
            forge_provider_api::ForkSource::Binding(id) => {
                let session = self.binding(id).await?;
                let thread = session.history_id();
                (thread, None, Some(session))
            }
            forge_provider_api::ForkSource::BindingCheckpoint {
                binding,
                provider_session_id,
                checkpoint,
            } => {
                let session = self.binding(binding).await?;
                (
                    provider_session_id.clone(),
                    Some(checkpoint.clone()),
                    Some(session),
                )
            }
            forge_provider_api::ForkSource::Checkpoint {
                provider_session_id,
                checkpoint,
            } => (provider_session_id.clone(), Some(checkpoint.clone()), None),
        };
        let admission = match session.as_ref() {
            Some(session) => Some(session.admission.lock().await),
            None => None,
        };
        if let Some(session) = &session {
            session.check_input_admission(ProviderOperation::ThreadFork)?;
            if session.history_id() != thread_id {
                return Err(failure(
                    ProviderOperation::ThreadFork,
                    ProviderFailureKind::HistoryConflict,
                ));
            }
            collect_settled_execution(session).await?;
            if session.active.lock().await.is_some() {
                return Err(failure(
                    ProviderOperation::ThreadFork,
                    ProviderFailureKind::ExecutionActive,
                ));
            }
            if let Some(checkpoint) = &checkpoint
                && !session
                    .contains_history_checkpoint(
                        &thread_id,
                        checkpoint,
                        ProviderOperation::ThreadFork,
                    )
                    .await?
            {
                return Err(failure(
                    ProviderOperation::ThreadFork,
                    ProviderFailureKind::Rejected,
                ));
            }
        }
        let rpc = match &session {
            Some(session) => session.rpc.lock().await.shared(),
            None => self.catalog_connection().await?,
        };
        let model = resolve_model(
            &rpc,
            &request.target.configuration.model,
            ProviderOperation::ThreadFork,
        )
        .await?;
        let parameters = OpenThread::new(
            &request.target.workspace,
            History::Existing {
                thread_id: thread_id.as_str(),
                exclude_turns: true,
                last_turn_id: checkpoint.as_ref().map(|id| id.as_str()),
            },
            &request.target.system_instructions,
            &model,
            &security,
            None,
            false,
        );
        let result = async {
            let value = rpc
                .request("thread/fork", parameters, ProviderOperation::ThreadFork)
                .await?;
            let id = ThreadReply::deserialize(&value)
                .ok()
                .and_then(|reply| reply.thread?.id)
                .ok_or_else(|| {
                    failure(ProviderOperation::ThreadFork, ProviderFailureKind::Protocol)
                })?;
            let id =
                forge_provider_api::ProviderSessionId::try_from(id.to_owned()).map_err(|_| {
                    failure(ProviderOperation::ThreadFork, ProviderFailureKind::Protocol)
                })?;
            let operation = super::operations::current()
                .expect("fork retains its operation owner")
                .context
                .id()
                .clone();
            let target = Arc::new(PendingFork {
                operation: operation.clone(),
                target: id.clone(),
                rpc: rpc.clone(),
                source_binding: session.as_ref().map(|session| session.binding.id.clone()),
                cleanup: Mutex::new(()),
            });
            self.fork_targets
                .lock()
                .await
                .insert(operation, target.clone());
            // Fork creates a loaded writer in the source process. Complete its exact
            // release even if the host observation expires before exposing durable history.
            super::operations::cleanup(self.collect_fork_target(&target)).await?;
            Ok(forge_provider_api::ProviderForkResult::unprofiled(id))
        }
        .await;
        drop(admission);
        result
    }

    /// Release the same fork writer across cleanup retries without creating another target or touching its source.
    async fn collect_fork_target(&self, target: &Arc<PendingFork>) -> Result<(), ProviderError> {
        let _cleanup = target.cleanup.lock().await;
        if !self
            .fork_targets
            .lock()
            .await
            .get(&target.operation)
            .is_some_and(|retained| Arc::ptr_eq(retained, target))
        {
            return Ok(());
        }
        release_native_thread_writer(&target.rpc, &target.target, ProviderOperation::ThreadFork)
            .await?;
        self.fork_targets.lock().await.remove(&target.operation);
        Ok(())
    }

    /// Collect all known fork targets while their source native owners are still available.
    async fn collect_fork_targets(&self) -> Result<(), ProviderError> {
        let targets = self
            .fork_targets
            .lock()
            .await
            .values()
            .cloned()
            .collect::<Vec<_>>();
        let mut errors = Vec::new();
        for target in targets {
            if let Err(error) = super::operations::cleanup(self.collect_fork_target(&target)).await
            {
                errors.push(error);
            }
        }
        combine_errors(errors)
    }

    /// Revoke all binding callback admission before collecting jobs, exclusive runtimes, and shared discovery.
    async fn shutdown_native(&self) -> Result<(), ProviderError> {
        self.closed.store(true, Ordering::Release);
        self.records.registry.close_admission();
        super::operations::mark_changed();
        let _shutdown = self.shutdown_lock.lock().await;
        let mut errors = Vec::new();
        if self.generation_only && self.runtime.shutdown().await.is_err() {
            errors.push(failure(
                ProviderOperation::Shutdown,
                ProviderFailureKind::Transport,
            ));
        }
        if let Err(error) = self.collect_fork_targets().await {
            errors.push(error);
        }
        let mut catalog = self.catalog.lock().await;
        let catalog_result = match catalog.as_mut() {
            Some(CatalogConnection::Starting(task)) => Some(task.await.unwrap_or_else(|_| {
                Err(failure(
                    ProviderOperation::Shutdown,
                    ProviderFailureKind::Runtime,
                ))
            })),
            Some(CatalogConnection::Ready(rpc)) => Some(Ok(rpc.clone())),
            None => None,
        };
        if let Some(Ok(rpc)) = &catalog_result {
            *catalog = Some(CatalogConnection::Ready(rpc.clone()));
        }
        drop(catalog);
        let bindings = self
            .bindings
            .lock_unpoisoned()
            .keys()
            .cloned()
            .collect::<Vec<_>>();
        if let Some(Err(error)) = catalog_result {
            errors.push(error);
        }
        for binding in bindings {
            if let Err(error) = self.close_binding(&binding).await {
                errors.push(error);
            }
        }
        let operations = self.operations.lock().await.clone();
        for (_, operation) in operations {
            if let Err(error) = operation.join().await {
                errors.push(error);
            }
        }
        // A pending open can complete after the first binding inventory.
        let bindings = self
            .bindings
            .lock_unpoisoned()
            .keys()
            .cloned()
            .collect::<Vec<_>>();
        for binding in bindings {
            if let Err(error) = self.close_binding(&binding).await {
                errors.push(error);
            }
        }
        if let Err(error) = self.collect_pending(None).await {
            errors.push(error);
        }
        let operation = super::operations::current()
            .expect("shutdown retains its context")
            .context
            .id()
            .clone();
        if let Err(error) = self.records.collect_except(&operation).await {
            errors.push(error);
        }
        if let Err(error) = self.collect_fork_targets().await {
            errors.push(error);
        }
        // Admitted opens may finish while the first inventories are being collected.
        let bindings = self
            .bindings
            .lock_unpoisoned()
            .keys()
            .cloned()
            .collect::<Vec<_>>();
        for binding in bindings {
            if let Err(error) = self.close_binding(&binding).await {
                errors.push(error);
            }
        }
        if let Err(error) = self.collect_pending(None).await {
            errors.push(error);
        }
        let mut discovery = self.discovery.lock().await;
        let mut retained = Vec::new();
        for rpc in discovery.drain(..) {
            if let Err(error) = rpc.close().await {
                errors.push(error);
                retained.push(rpc);
            }
        }
        *discovery = retained;
        if discovery.is_empty() {
            self.catalog.lock().await.take();
        }
        drop(discovery);
        if self.runtime.shutdown().await.is_err() {
            errors.push(failure(
                ProviderOperation::Shutdown,
                ProviderFailureKind::Transport,
            ));
        } else {
            self.fork_targets
                .lock()
                .await
                .retain(|_, target| target.source_binding.is_some());
        }
        if errors.is_empty() {
            return Ok(());
        }
        let error = combine_errors(errors).expect_err("nonempty shutdown failures were retained");
        let mut cause = self.shutdown_failure.lock().await;
        if cause.is_none() {
            *cause = Some(error);
        }
        Err(cause
            .clone()
            .expect("shutdown retains its first cleanup failure"))
    }

    /// Read quota against the native thread's current owner and reject a replacement during the read.
    async fn read_codex_usage(
        &self,
        binding: &BindingId,
    ) -> Result<Option<ProviderUsage>, ProviderError> {
        let operation = ProviderOperation::UsageRead;
        let session = self.binding(binding).await?;
        let (rpc, runtime, thread, model_provider) = {
            let _admission = session.admission.lock().await;
            super::operations::check()?;
            session.check_input_admission(operation)?;
            (
                session.rpc.lock().await.shared(),
                session.runtime.lock().await.clone(),
                session.history_id(),
                session.native_model_provider.lock().await.clone(),
            )
        };
        // A legacy parameter rejection may lack a request ID. Keep it away from turn waiters.
        let Some(connection) = runtime
            .connect_for_usage(&rpc)
            .await
            .map_err(|_| failure(operation, ProviderFailureKind::Transport))?
        else {
            return Ok(None);
        };
        let inspection = NativeRpc::new(connection);
        // Keep the optional estimate from consuming the budget for quota and socket collection.
        let estimate_budget = super::operations::current()
            .and_then(|native| native.context.remaining())
            .map(|remaining| remaining / 2);
        let usage = async {
            let native = initialize_connection(&inspection, &self.command, operation).await?;
            read_codex_quota(
                &inspection,
                thread.as_str(),
                model_provider.as_deref(),
                &session.workspace,
                native.version(),
            )
            .await
        };
        let estimate = async {
            let Some(connection) = runtime.connect_for_usage(&rpc).await.ok().flatten() else {
                return Vec::new();
            };
            let estimate_rpc = NativeRpc::new(connection);
            let read = async {
                initialize_connection(&estimate_rpc, &self.command, operation).await?;
                estimate_rpc
                    .method_request(
                        "account/usage/read",
                        requests::Thread {
                            thread_id: thread.as_str(),
                        },
                        operation,
                    )
                    .await
            };
            let reply = match estimate_budget {
                Some(budget) => tokio::time::timeout(budget, read)
                    .await
                    .ok()
                    .and_then(Result::ok),
                None => read.await.ok(),
            };
            let cleanup = estimate_rpc.close().await;
            match (reply, cleanup) {
                (Some(MethodReply::Answered(reply)), Ok(())) => {
                    #[derive(Deserialize)]
                    #[serde(rename_all = "camelCase")]
                    struct UsageReply {
                        thread_usage: CodexThreadUsage,
                    }
                    let usage = UsageReply::deserialize(&reply)
                        .ok()
                        .map(|reply| reply.thread_usage);
                    decode_codex_session_usage(usage.as_ref(), thread.as_str(), now_ms() / 1000)
                }
                _ => Vec::new(),
            }
        };
        // Legacy rejections can arrive without an ID, so quota and estimates use separate sockets.
        let (usage, amounts) = tokio::join!(usage, estimate);
        let cleanup = inspection.close().await;
        let mut reading = match (usage, cleanup) {
            (Ok(reading), Ok(())) => reading,
            (Err(error), Ok(())) | (Ok(_), Err(error)) => return Err(error),
            (Err(error), Err(cleanup)) => return Err(combine_primary(error, cleanup)),
        };
        let _admission = session.admission.lock().await;
        super::operations::check()?;
        session.check_input_admission(operation)?;
        if session.history_id() != thread || !Arc::ptr_eq(&rpc, &session.rpc.lock().await.shared())
        {
            return Ok(None);
        }
        if !runtime
            .owns_connection(&rpc)
            .await
            .map_err(|_| failure(operation, ProviderFailureKind::Transport))?
        {
            return Ok(None);
        }
        if !amounts.is_empty() {
            let observed_at = amounts.first().and_then(|amount| amount.observed_at);
            let reading = reading.get_or_insert_with(|| ProviderUsage {
                source: UsageSource::Queried,
                observed_at,
                ..ProviderUsage::default()
            });
            reading.observed_at = reading.observed_at.max(observed_at);
            reading.session_usage = amounts;
        }
        Ok(reading)
    }

    /// Read model catalog state without configuring or opening a binding.
    async fn read_models(
        &self,
        context: QueryContext,
    ) -> Result<Vec<ProviderModel>, ProviderError> {
        let started = std::time::Instant::now();
        let connection = self.query_connection(context).await;
        tracing::info!(target: "forge::provider", event_name = "provider.startup.phase",
            provider = "codex", phase = "catalog_connection", success = connection.is_ok(),
            elapsed_ms = started.elapsed().as_secs_f64() * 1000.0);
        let (rpc, _, _) = connection?;
        let started = std::time::Instant::now();
        tracing::info!(target: "forge::provider", event_name = "provider.startup.started",
            provider = "codex", phase = "model_list");
        let catalog = rpc.models(ProviderOperation::ModelList).await;
        tracing::info!(target: "forge::provider", event_name = "provider.startup.phase",
            provider = "codex", phase = "model_list", success = catalog.is_ok(),
            elapsed_ms = started.elapsed().as_secs_f64() * 1000.0);
        catalog
    }

    /// Read native skill definitions while preserving the existing reader and resource choices.
    async fn read_skills(
        &self,
        context: QueryContext,
    ) -> Result<Vec<forge_provider_api::catalog::SkillDefinition>, ProviderError> {
        let (rpc, workspace, _) = self.query_connection(context).await?;
        let catalog = rpc
            .request_typed(
                "skills/list",
                requests::ListSkills {
                    cwd: &workspace,
                    force_reload: false,
                },
                ProviderOperation::SkillList,
            )
            .await?;
        Ok(crate::catalog::parse_skill_catalog(catalog))
    }

    /// Read configured definitions or observe readiness without applying resource configuration.
    async fn read_mcp(
        &self,
        query: McpQuery,
    ) -> Result<Vec<forge_provider_api::catalog::McpDefinition>, ProviderError> {
        let (rpc, workspace, session) = self.query_connection(query.context().clone()).await?;
        if matches!(query, McpQuery::Observed(_))
            && let Some(session) = &session
        {
            let statuses = rpc.mcp_status(session.history_id().as_str()).await;
            return Ok(session.resources.lock().await.status_rows(&statuses));
        }
        let details = if let McpQuery::Details { name, .. } = &query {
            let Some(session) = &session else {
                return Err(failure(
                    ProviderOperation::McpList,
                    ProviderFailureKind::SessionMissing,
                ));
            };
            Some(
                session
                    .resources
                    .lock()
                    .await
                    .mcp_name(name)
                    .ok_or_else(|| {
                        failure(ProviderOperation::McpList, ProviderFailureKind::Rejected)
                    })?,
            )
        } else {
            None
        };
        let config = rpc
            .request_typed(
                "config/read",
                requests::ReadConfig {
                    cwd: &workspace,
                    include_layers: Some(false),
                },
                ProviderOperation::McpList,
            )
            .await?;
        let mut rows = Vec::new();
        let mut reconcile = None;
        if let (Some(native_name), Some(session)) = (details, &session) {
            let thread = session.history_id();
            let before = rpc.mcp_status(thread.as_str()).await;
            let mut cursor = None::<String>;
            let mut seen = std::collections::HashSet::new();
            loop {
                let params = requests::ServerStatus {
                    detail: "toolsAndAuthOnly",
                    cursor: cursor.as_deref(),
                    server_name: &native_name,
                    thread_id: thread.as_str(),
                };
                let page: crate::catalog::ServerPage = rpc
                    .request_typed("mcpServerStatus/list", params, ProviderOperation::McpList)
                    .await?;
                rows.extend(page.data);
                let Some(next) = page.next_cursor else {
                    break;
                };
                if !seen.insert(next.to_owned()) {
                    return Err(failure(
                        ProviderOperation::McpList,
                        ProviderFailureKind::Protocol,
                    ));
                }
                cursor = Some(next);
            }
            if rows.iter().any(|row| row.acknowledges(&native_name)) {
                reconcile = Some((thread, before, native_name));
            }
        }
        let parsed = crate::catalog::parse_mcp_catalog(rows, config);
        if let Some((thread, before, name)) = reconcile
            && let Some(row) = parsed.iter().find(|row| row.name == name)
        {
            rpc.reconcile_mcp(thread.as_str(), &before, row).await;
        }
        match session {
            Some(session) => {
                let mut rows = session.resources.lock().await.normalize_mcp(parsed);
                if let McpQuery::Details { name, .. } = query {
                    rows.retain(|row| row.name == name);
                }
                Ok(rows)
            }
            None => Ok(parsed),
        }
    }

    /// Observe the exact binding's shells under a retained read lease and bounded operation context.
    async fn read_terminals(
        &self,
        binding: &BindingId,
    ) -> Result<forge_provider_api::terminal::TerminalInventory, ProviderError> {
        let session = self.binding(binding).await?;
        read_binding_terminals(&session).await
    }

    /// Collect only an interrupted open's exclusive native resources and late installed binding.
    async fn collect_open_operation(
        &self,
        operation: &forge_provider_api::OperationId,
    ) -> Result<(), ProviderError> {
        let mut errors = Vec::new();
        if let Err(error) = self.collect_pending(Some(operation)).await {
            errors.push(error);
        }
        let bindings = self
            .bindings
            .lock_unpoisoned()
            .values()
            .filter(|binding| &binding.opened_by == operation)
            .map(|binding| binding.binding.id.clone())
            .collect::<Vec<_>>();
        for binding in bindings {
            if let Err(error) = self.close_binding(&binding).await {
                errors.push(error);
            }
        }
        combine_errors(errors)
    }

    /// Retain cleanup after interruption and classify the actual predispatch or changed native boundary.
    fn operation_interruption(
        self,
        native: Arc<super::operations::NativeContext>,
        target: CleanupTarget,
        reason: forge_provider_api::OperationInterruption,
    ) -> forge_provider_api::retained_operation::Interruption<
        impl std::future::Future<Output = Result<(), ProviderError>> + Send + 'static,
    > {
        let changed = native.changed();
        let (phase, disposition) = if !changed {
            (
                forge_provider_api::ProviderPhase::Admission,
                forge_provider_api::FailureDisposition::Unchanged,
            )
        } else {
            match native.operation {
                ProviderOperation::TurnStart
                | ProviderOperation::TurnSteer
                | ProviderOperation::ThreadFork
                | ProviderOperation::ThreadRewind
                | ProviderOperation::TerminalTerminate => (
                    forge_provider_api::ProviderPhase::Dispatch,
                    forge_provider_api::FailureDisposition::Uncertain,
                ),
                ProviderOperation::TurnInterrupt => (
                    forge_provider_api::ProviderPhase::Collection,
                    forge_provider_api::FailureDisposition::Uncertain,
                ),
                ProviderOperation::ThreadClose | ProviderOperation::Shutdown => (
                    forge_provider_api::ProviderPhase::Close,
                    forge_provider_api::FailureDisposition::Invalidated,
                ),
                ProviderOperation::ThreadOpen
                | ProviderOperation::ThreadConfigure
                | ProviderOperation::InputRetract => (
                    forge_provider_api::ProviderPhase::Collection,
                    forge_provider_api::FailureDisposition::Invalidated,
                ),
                ProviderOperation::ThreadCompact => (
                    forge_provider_api::ProviderPhase::Observation,
                    forge_provider_api::FailureDisposition::Uncertain,
                ),
                ProviderOperation::Inspect
                | ProviderOperation::UsageRead
                | ProviderOperation::ModelList
                | ProviderOperation::SkillList
                | ProviderOperation::McpList
                | ProviderOperation::GetTodos
                | ProviderOperation::TerminalList => (
                    forge_provider_api::ProviderPhase::Observation,
                    forge_provider_api::FailureDisposition::Unchanged,
                ),
            }
        };
        let observation = reason.failure(native.operation, phase, disposition);
        let provider = self;
        forge_provider_api::retained_operation::Interruption::new(observation, async move {
            super::operations::cleanup(async move {
                match target {
                    CleanupTarget::None => Ok(()),
                    CleanupTarget::Open(operation) => {
                        provider.collect_open_operation(&operation).await
                    }
                    CleanupTarget::Binding {
                        binding,
                        invocation,
                    } if changed => {
                        let session = match provider.binding(&binding).await {
                            Ok(session) => session,
                            Err(_) if provider.closed_bindings.lock().await.contains(&binding) => {
                                return Ok(());
                            }
                            Err(error) => return Err(error),
                        };
                        if let Some(scope) = invocation {
                            let successor = session
                                .active
                                .lock()
                                .await
                                .as_ref()
                                .is_some_and(|execution| execution.scope != scope);
                            if successor
                                || session
                                    .settlements
                                    .lock()
                                    .await
                                    .get(&scope)
                                    .is_some_and(Result::is_ok)
                            {
                                return Ok(());
                            }
                        }
                        session.fenced.store(true, Ordering::Release);
                        provider.close_binding(&binding).await
                    }
                    CleanupTarget::Binding { .. } => Ok(()),
                }
            })
            .await
        })
    }

    /// Interrupt only the named invocation, sharing retained completion with automatic collection.
    async fn cancel_invocation(
        &self,
        binding: &BindingId,
        scope: &forge_provider_api::InvocationScope,
    ) -> Result<CollectedInvocation, ProviderError> {
        self.pending_inputs.cancel(binding, scope).await;
        let session = self.binding(binding).await?;
        let admitting = session
            .admitting
            .lock()
            .await
            .as_ref()
            .filter(|admitting| &admitting.scope == scope)
            .cloned();
        if let Some(admitting) = admitting {
            admitting.cancel.store(true, Ordering::Release);
            let mut done = admitting.done.subscribe();
            while !*done.borrow() {
                done.changed().await.map_err(|_| {
                    failure(
                        ProviderOperation::TurnInterrupt,
                        ProviderFailureKind::Transport,
                    )
                })?;
            }
        }
        if let Some(settlement) = session.settlements.lock().await.get(scope).cloned() {
            return settlement;
        }
        let task = {
            let _admission = session.admission.lock().await;
            let active = session.active.lock().await;
            let Some(execution) = active
                .as_ref()
                .filter(|execution| &execution.scope == scope)
            else {
                drop(active);
                if let Some(settlement) = session.settlements.lock().await.get(scope).cloned() {
                    return settlement;
                }
                return Err(failure(
                    ProviderOperation::TurnInterrupt,
                    ProviderFailureKind::WrongInvocation,
                ));
            };
            let task = execution.task.clone().ok_or_else(|| {
                failure(
                    ProviderOperation::TurnInterrupt,
                    ProviderFailureKind::Protocol,
                )
            })?;
            if !task.is_finished() && execution.turn_updates.borrow().is_some() {
                execution.cancel.send(()).map_err(|_| {
                    failure(
                        ProviderOperation::TurnInterrupt,
                        ProviderFailureKind::Transport,
                    )
                })?;
            }
            task
        };
        collect_invocation(session.clone(), scope.clone(), task).await?;
        session
            .settlements
            .lock()
            .await
            .get(scope)
            .cloned()
            .ok_or_else(|| {
                failure(
                    ProviderOperation::TurnInterrupt,
                    ProviderFailureKind::Protocol,
                )
            })?
    }

    /// Revoke authority before collecting every retained native binding resource.
    async fn close_binding(&self, binding: &BindingId) -> Result<(), ProviderError> {
        if self.closed_bindings.lock().await.contains(binding) {
            return Ok(());
        }
        let session = self.binding(binding).await?;
        session.closing.store(true, Ordering::Release);
        session.fenced.store(true, Ordering::Release);
        self.pending_inputs.cancel_binding(binding).await;
        let _close = session.close_lock.lock().await;
        let mut errors = Vec::new();
        if let Some(observer) = session.terminal_observer.lock().await.take() {
            observer.abort();
            if let Err(error) = observer.await
                && !error.is_cancelled()
            {
                errors.push(failure(
                    ProviderOperation::ThreadClose,
                    ProviderFailureKind::Runtime,
                ));
            }
        }

        let pending_scope = session
            .admitting
            .lock()
            .await
            .as_ref()
            .map(|admitting| admitting.scope.clone());
        let scope = match pending_scope {
            Some(scope) => Some(scope),
            None => session
                .active
                .lock()
                .await
                .as_ref()
                .map(|execution| execution.scope.clone()),
        };
        if let Some(scope) = scope
            && let Err(error) = self.cancel_invocation(binding, &scope).await
            && !matches!(&error, ProviderError::Failure { failure, .. } if failure.kind() == ProviderFailureKind::WrongInvocation && failure.disposition() == forge_provider_api::FailureDisposition::Unchanged)
        {
            errors.push(error);
        }
        let _admission = session.admission.lock().await;
        if let Err(error) = stop_background_reader(&session).await {
            errors.push(error);
        }
        if let Err(error) = collect_retired(&session).await {
            errors.push(error);
        }
        if self.generation_only {
            let rpc = session.rpc.lock().await;
            if let Err(error) =
                release_temporary_thread(&self.runtime, &rpc, &session.history_id()).await
            {
                errors.push(error);
                return combine_errors(errors);
            }
        }
        if let Err(error) = session.rpc.lock().await.close().await {
            errors.push(error);
        }
        *session.observations.write().await = true;
        if !self.generation_only && session.runtime.lock().await.shutdown().await.is_err() {
            errors.push(failure(
                ProviderOperation::Shutdown,
                ProviderFailureKind::Transport,
            ));
        }
        let worker = session
            .active
            .lock()
            .await
            .as_ref()
            .and_then(|execution| execution.task.clone());
        if let Some(worker) = worker
            && let Err(error) = worker.join().await
        {
            errors.push(error);
        }
        {
            let mut profile = session.profile.lock().await;
            if let Some(profile) = profile.as_mut()
                && let Err(error) = profile.close()
            {
                errors.push(error.into_provider_error(ProviderOperation::ThreadClose));
            }
        }
        if let Err(error) = combine_errors(errors) {
            let mut cause = session.close_failure.lock().await;
            if cause.is_none() {
                *cause = Some(error.clone());
            }
            return Err(cause.clone().expect("failed close retains its first cause"));
        }
        session.sink.fail(events::EventDeliveryError::Closed);
        self.closed_bindings.lock().await.insert(binding.clone());
        self.bindings.lock_unpoisoned().remove(binding);
        self.fork_targets
            .lock()
            .await
            .retain(|_, target| target.source_binding.as_ref() != Some(binding));
        let mut owners = self.owners.lock().await;
        if owners.get(&session.owner) == Some(binding) {
            owners.remove(&session.owner);
        }
        Ok(())
    }

    /// Kill the binding's own app-server and forget the binding without native settlement.
    ///
    /// `thread_open` starts one app-server per binding, and that binding's subagent threads run
    /// inside it, so ending the process ends every native thread and tool the binding owns.
    async fn terminate_binding(&self, binding: &BindingId) -> Result<(), ProviderError> {
        if self.generation_only {
            return self.close_binding(binding).await;
        }
        let session = match self.bindings.lock_unpoisoned().get(binding).cloned() {
            Some(session) => session,
            None => return Ok(()),
        };
        session.closing.store(true, Ordering::Release);
        session.fenced.store(true, Ordering::Release);
        session.forced.store(true, Ordering::Release);
        let runtime = session.runtime.lock().await.clone();
        runtime
            .shutdown()
            .await
            .map_err(|_| failure(ProviderOperation::ThreadClose, ProviderFailureKind::Runtime))?;
        if let Some(profile) = session.profile.lock().await.as_mut()
            && let Err(error) = profile.close()
        {
            tracing::warn!(target: "forge::provider", event_name = "provider.terminate.profile_retained",
                provider = "codex", error = %error);
        }
        session.sink.fail(events::EventDeliveryError::Closed);
        self.closed_bindings.lock().await.insert(binding.clone());
        self.bindings.lock_unpoisoned().remove(binding);
        self.fork_targets
            .lock()
            .await
            .retain(|_, target| target.source_binding.as_ref() != Some(binding));
        let mut owners = self.owners.lock().await;
        if owners.get(&session.owner) == Some(binding) {
            owners.remove(&session.owner);
        }
        Ok(())
    }

    /// Select a read-only native connection without opening a live history binding.
    async fn query_connection(
        &self,
        context: QueryContext,
    ) -> Result<(Arc<NativeRpc>, String, Option<Arc<CodexBinding>>), ProviderError> {
        match context {
            QueryContext::Workspace(context) => {
                Ok((self.catalog_connection().await?, context.workspace, None))
            }
            QueryContext::Binding(id) => {
                let session = self.binding(&id).await?;
                if session.is_fenced() {
                    return Err(failure(
                        ProviderOperation::TurnStart,
                        ProviderFailureKind::SessionMissing,
                    ));
                }
                let rpc = session.rpc.lock().await.shared();
                Ok((rpc, session.workspace.clone(), Some(session)))
            }
        }
    }

    /// Collect native resources retained by an unsuccessful open before forgetting their identity.
    async fn collect_pending(
        &self,
        operation: Option<&forge_provider_api::OperationId>,
    ) -> Result<(), ProviderError> {
        let pending = self
            .pending
            .lock()
            .await
            .iter()
            .filter(|(_, pending)| {
                operation.is_none_or(|operation| &pending.operation_id == operation)
            })
            .map(|(id, pending)| (id.clone(), pending.clone()))
            .collect::<Vec<_>>();
        let mut errors = Vec::new();
        for (id, pending) in pending {
            let mut failed = false;
            if self.generation_only
                && let Some(history) = pending.history.lock().await.as_ref()
                && let Some(rpc) = pending.rpc.lock().await.as_ref()
                && let Err(error) = release_temporary_thread(&self.runtime, rpc, history).await
            {
                errors.push(error);
                continue;
            }
            if let Some(rpc) = pending.rpc.lock().await.as_ref()
                && let Err(error) = rpc.close().await
            {
                errors.push(error);
                failed = true;
            }
            if !self.generation_only && pending.runtime.shutdown().await.is_err() {
                errors.push(failure(
                    ProviderOperation::Shutdown,
                    ProviderFailureKind::Transport,
                ));
                failed = true;
            }
            let mut profile = pending.profile.lock().await;
            if let Some(profile) = profile.as_mut()
                && let Err(error) = profile.close()
            {
                errors.push(error.into_provider_error(ProviderOperation::ThreadClose));
                failed = true;
            }
            if !failed {
                self.pending.lock().await.remove(&id);
            }
        }
        let preparing = self
            .preparing
            .lock()
            .await
            .iter()
            .filter(|(id, _)| operation.is_none_or(|operation| operation == *id))
            .map(|(id, profile)| (id.clone(), profile.clone()))
            .collect::<Vec<_>>();
        for (id, prepared) in preparing {
            let mut profile = prepared.profile.lock().await;
            match profile
                .as_mut()
                .map(forge_provider_runtime::profile::ResourceProfile::close)
                .transpose()
            {
                Ok(_) => {
                    profile.take();
                    self.preparing.lock().await.remove(&id);
                }
                Err(error) => {
                    errors.push(error.into_provider_error(ProviderOperation::ThreadClose))
                }
            }
        }
        combine_errors(errors)
    }
}

#[async_trait]
impl Provider for CodexProvider {
    fn thread_rename(&self, binding: &BindingId, name: &str) {
        let session = self.bindings.lock_unpoisoned().get(binding).cloned();
        if let Some(session) = session
            && !session.closing.load(Ordering::Acquire)
        {
            let mut pending = session.pending_name.lock_unpoisoned();
            if let Some(title) = pending.as_mut() {
                name.clone_into(title);
            } else {
                session.rpc.rename(session.history_id().as_str(), name);
            }
        }
    }

    async fn thread_open(
        &self,
        context: OperationContext,
        request: SessionRequest,
    ) -> Result<forge_provider_api::OpenedSession, ProviderError> {
        request.validate_thread_owner()?;
        let native =
            super::operations::NativeContext::new(context.clone(), ProviderOperation::ThreadOpen);
        let payload = request.identity();
        let target = CleanupTarget::Open(context.id().clone());
        let provider = self.clone();
        let cleanup_provider = self.clone();
        let worker_native = native.clone();
        self.records
            .open
            .take(
                context,
                ProviderOperation::ThreadOpen,
                payload,
                async move {
                    super::operations::scope(worker_native, async move {
                        super::operations::check()?;
                        provider.open_session(request).await
                    })
                    .await
                },
                move |reason| cleanup_provider.operation_interruption(native, target, reason),
            )
            .await
    }

    async fn thread_configure(
        &self,
        context: OperationContext,
        binding: &BindingId,
        configuration: forge_provider_api::SessionConfiguration,
    ) -> Result<forge_provider_api::ConfiguredSession, ProviderError> {
        let native = super::operations::NativeContext::new(
            context.clone(),
            ProviderOperation::ThreadConfigure,
        );
        let payload = (binding.clone(), configuration.clone());
        let target = CleanupTarget::Binding {
            binding: binding.clone(),
            invocation: None,
        };
        let binding = binding.clone();
        let provider = self.clone();
        let cleanup_provider = self.clone();
        let worker_native = native.clone();
        self.records
            .configure
            .observe(
                context,
                ProviderOperation::ThreadConfigure,
                payload,
                async move {
                    super::operations::scope(worker_native, async move {
                        super::operations::check()?;
                        provider.configure_binding(&binding, configuration).await
                    })
                    .await
                },
                move |reason| cleanup_provider.operation_interruption(native, target, reason),
            )
            .await
    }

    async fn thread_fork(
        &self,
        context: OperationContext,
        request: forge_provider_api::SessionForkRequest,
    ) -> Result<forge_provider_api::ProviderForkResult, ProviderError> {
        let native =
            super::operations::NativeContext::new(context.clone(), ProviderOperation::ThreadFork);
        let payload = request.clone();
        let target = CleanupTarget::None;
        let provider = self.clone();
        let cleanup_provider = self.clone();
        let worker_native = native.clone();
        self.records
            .fork
            .observe(
                context,
                ProviderOperation::ThreadFork,
                payload,
                async move {
                    super::operations::scope(worker_native, async move {
                        super::operations::check()?;
                        provider.fork_history(request).await
                    })
                    .await
                },
                move |reason| cleanup_provider.operation_interruption(native, target, reason),
            )
            .await
    }

    async fn thread_contains_checkpoint(
        &self,
        context: OperationContext,
        binding: &BindingId,
        history: &forge_provider_api::ProviderSessionId,
        checkpoint: &forge_provider_api::CheckpointId,
    ) -> Result<bool, ProviderError> {
        const OPERATION: ProviderOperation = ProviderOperation::Inspect;
        context.check_admission(OPERATION)?;
        let native = super::operations::NativeContext::new(context, OPERATION);
        super::operations::scope(native, async {
            let source = self.binding(binding).await?;
            let _admission = source.admission.lock().await;
            source.check_input_admission(OPERATION)?;
            source
                .contains_history_checkpoint(history, checkpoint, OPERATION)
                .await
        })
        .await
    }

    async fn thread_compact(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: forge_provider_api::CompactionRequest,
    ) -> Result<forge_provider_api::CompactionResult, ProviderError> {
        let native = super::operations::NativeContext::new(
            context.clone(),
            ProviderOperation::ThreadCompact,
        );
        let payload = (binding.clone(), request.clone());
        let target = CleanupTarget::Binding {
            binding: binding.clone(),
            invocation: None,
        };
        let binding = binding.clone();
        let provider = self.clone();
        let cleanup_provider = self.clone();
        let worker_native = native.clone();
        self.records
            .compact
            .observe(
                context,
                ProviderOperation::ThreadCompact,
                payload,
                async move {
                    super::operations::scope(worker_native, async move {
                        super::operations::check()?;
                        provider.compact_binding(&binding, request).await
                    })
                    .await
                },
                move |reason| cleanup_provider.operation_interruption(native, target, reason),
            )
            .await
    }

    async fn thread_close(
        &self,
        context: OperationContext,
        binding: &BindingId,
    ) -> Result<(), ProviderError> {
        let native =
            super::operations::NativeContext::new(context.clone(), ProviderOperation::ThreadClose);
        let payload = binding.clone();
        let target = CleanupTarget::None;
        let binding = binding.clone();
        let provider = self.clone();
        let cleanup_provider = self.clone();
        let worker_native = native.clone();
        self.records
            .close
            .observe(
                context,
                ProviderOperation::ThreadClose,
                payload,
                async move {
                    super::operations::scope(worker_native, async move {
                        super::operations::mark_changed();
                        super::operations::check()?;
                        super::operations::cleanup(provider.close_binding(&binding)).await
                    })
                    .await
                },
                move |reason| cleanup_provider.operation_interruption(native, target, reason),
            )
            .await
    }

    async fn thread_terminate(
        &self,
        context: OperationContext,
        binding: &BindingId,
    ) -> Result<(), ProviderError> {
        context.check_admission(ProviderOperation::ThreadClose)?;
        self.terminate_binding(binding).await
    }

    async fn thread_terminate_opening(
        &self,
        context: OperationContext,
        _thread: &forge_provider_api::ThreadId,
        opening: &forge_provider_api::OperationId,
    ) -> Result<bool, ProviderError> {
        context.check_admission(ProviderOperation::ThreadClose)?;
        self.records.open.join_operation(opening).await?;
        self.collect_open_operation(opening).await?;
        Ok(true)
    }

    async fn turn_interrupt(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: forge_provider_api::CancelRequest,
    ) -> Result<forge_provider_api::TurnInterruptResult, ProviderError> {
        let native = super::operations::NativeContext::new(
            context.clone(),
            ProviderOperation::TurnInterrupt,
        );
        let payload = (binding.clone(), request.clone());
        let target = CleanupTarget::None;
        let binding = binding.clone();
        let provider = self.clone();
        let cleanup_provider = self.clone();
        let operation_id = context.id().clone();
        let worker_native = native.clone();
        self.records
            .cancel
            .observe(
                context,
                ProviderOperation::TurnInterrupt,
                payload,
                async move {
                    super::operations::scope(worker_native, async move {
                        super::operations::mark_changed();
                        super::operations::check()?;
                        super::operations::cleanup(
                            provider.cancel_invocation(&binding, &request.scope),
                        )
                        .await
                        .map(|collected| {
                            forge_provider_api::TurnInterruptResult {
                                withdrawn: None,
                                operation_id,
                                thread_id: collected.address.thread_id,
                                turn_id: collected.address.turn_id,
                                watermark: collected.watermark,
                            }
                        })
                    })
                    .await
                },
                move |reason| cleanup_provider.operation_interruption(native, target, reason),
            )
            .await
    }

    async fn turn_start(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: PromptRequest,
    ) -> Result<InputAcceptance, ProviderError> {
        request.validate_turn_identity()?;
        let pending = self
            .pending_inputs
            .register(binding, &request.scope, context.id());
        let native =
            super::operations::NativeContext::new(context.clone(), ProviderOperation::TurnStart);
        let payload = (binding.clone(), request.identity());
        let target = CleanupTarget::Binding {
            binding: binding.clone(),
            invocation: Some(request.scope.clone()),
        };
        let binding = binding.clone();
        let provider = self.clone();
        let cleanup_provider = self.clone();
        let worker_native = native.clone();
        self.records
            .submit
            .observe(
                context,
                ProviderOperation::TurnStart,
                payload,
                async move {
                    super::operations::scope(worker_native, async move {
                        super::operations::check()?;
                        provider.submit_input(&binding, request, pending).await
                    })
                    .await
                },
                move |reason| cleanup_provider.operation_interruption(native, target, reason),
            )
            .await
    }

    async fn turn_steer(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: SteeringRequest,
    ) -> Result<SteeringAcceptance, ProviderError> {
        let native =
            super::operations::NativeContext::new(context.clone(), ProviderOperation::TurnSteer);
        let payload = (binding.clone(), request.identity());
        let target = CleanupTarget::Binding {
            binding: binding.clone(),
            invocation: Some(request.scope.clone()),
        };
        let binding = binding.clone();
        let provider = self.clone();
        let cleanup_provider = self.clone();
        let worker_native = native.clone();
        self.records
            .steer
            .observe(
                context,
                ProviderOperation::TurnSteer,
                payload,
                async move {
                    super::operations::scope(worker_native, async move {
                        super::operations::check()?;
                        provider.steer_input(&binding, request).await
                    })
                    .await
                },
                move |reason| cleanup_provider.operation_interruption(native, target, reason),
            )
            .await
    }

    async fn thread_rewind(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: forge_provider_api::ThreadRewindRequest,
    ) -> Result<(), ProviderError> {
        let native =
            super::operations::NativeContext::new(context.clone(), ProviderOperation::ThreadRewind);
        let payload = (binding.clone(), request.clone());
        let target = CleanupTarget::Binding {
            binding: binding.clone(),
            invocation: None,
        };
        let binding = binding.clone();
        let provider = self.clone();
        let cleanup_provider = self.clone();
        let worker_native = native.clone();
        self.records
            .rewind
            .observe(
                context,
                ProviderOperation::ThreadRewind,
                payload,
                async move {
                    super::operations::scope(worker_native, async move {
                        super::operations::check()?;
                        provider.rewind_binding(&binding, request).await
                    })
                    .await
                },
                move |reason| cleanup_provider.operation_interruption(native, target, reason),
            )
            .await
    }

    async fn input_retract(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: forge_provider_api::InputRetractRequest,
    ) -> Result<forge_provider_api::InputRetractOutcome, ProviderError> {
        let native =
            super::operations::NativeContext::new(context.clone(), ProviderOperation::InputRetract);
        let payload = (binding.clone(), request.clone());
        let target = CleanupTarget::Binding {
            binding: binding.clone(),
            invocation: None,
        };
        let binding = binding.clone();
        let provider = self.clone();
        let cleanup_provider = self.clone();
        let worker_native = native.clone();
        self.records
            .retract
            .observe(
                context,
                ProviderOperation::InputRetract,
                payload,
                async move {
                    super::operations::scope(worker_native, async move {
                        super::operations::check()?;
                        provider.retract_input(&binding, request).await
                    })
                    .await
                },
                move |reason| cleanup_provider.operation_interruption(native, target, reason),
            )
            .await
    }

    async fn shutdown(&self, context: OperationContext) -> Result<(), ProviderError> {
        let native =
            super::operations::NativeContext::new(context.clone(), ProviderOperation::Shutdown);
        let payload = ();
        let target = CleanupTarget::None;
        let provider = self.clone();
        let cleanup_provider = self.clone();
        let worker_native = native.clone();
        self.records
            .shutdown
            .observe(
                context,
                ProviderOperation::Shutdown,
                payload,
                async move {
                    super::operations::scope(worker_native, async move {
                        super::operations::check()?;
                        provider.shutdown_native().await
                    })
                    .await
                },
                move |reason| cleanup_provider.operation_interruption(native, target, reason),
            )
            .await
    }

    async fn release_temporary_generation(
        &self,
        operations: forge_provider_api::provider::TemporaryGenerationOperations,
    ) -> Result<(), ProviderError> {
        let records = &self.records;
        operations
            .release(
                &records.open,
                &records.models,
                &records.submit,
                &records.close,
            )
            .await?;
        if let Some(binding) = operations.binding {
            let collector = {
                let mut tasks = self.operations.lock().await;
                tasks
                    .iter()
                    .position(|(id, _)| id == &binding)
                    .map(|index| tasks.swap_remove(index).1)
            };
            if let Some(collector) = collector {
                collector.join().await?;
            }
            self.closed_bindings.lock().await.remove(&binding);
        }
        Ok(())
    }

    async fn usage_read(
        &self,
        context: OperationContext,
        binding: &BindingId,
    ) -> Result<Option<ProviderUsage>, ProviderError> {
        let operation = ProviderOperation::UsageRead;
        let native = super::operations::NativeContext::new(context.clone(), operation);
        let binding = binding.clone();
        let provider = self.clone();
        let cleanup_provider = self.clone();
        let worker_native = native.clone();
        self.records
            .usage
            .observe(
                context,
                operation,
                binding.clone(),
                async move {
                    super::operations::scope(worker_native, async move {
                        super::operations::check()?;
                        provider.read_codex_usage(&binding).await
                    })
                    .await
                },
                move |reason| {
                    cleanup_provider.operation_interruption(native, CleanupTarget::None, reason)
                },
            )
            .await
    }

    async fn model_list(
        &self,
        context: OperationContext,
        query: QueryContext,
    ) -> Result<Vec<ProviderModel>, ProviderError> {
        let native =
            super::operations::NativeContext::new(context.clone(), ProviderOperation::ModelList);
        let payload = query.clone();
        let target = CleanupTarget::None;
        let provider = self.clone();
        let cleanup_provider = self.clone();
        let worker_native = native.clone();
        self.records
            .models
            .observe(
                context,
                ProviderOperation::ModelList,
                payload,
                async move {
                    super::operations::scope(worker_native, async move {
                        super::operations::check()?;
                        provider.read_models(query).await
                    })
                    .await
                },
                move |reason| cleanup_provider.operation_interruption(native, target, reason),
            )
            .await
    }

    async fn skill_list(
        &self,
        context: OperationContext,
        query: QueryContext,
    ) -> Result<Vec<forge_provider_api::catalog::SkillDefinition>, ProviderError> {
        let native =
            super::operations::NativeContext::new(context.clone(), ProviderOperation::SkillList);
        let payload = query.clone();
        let target = CleanupTarget::None;
        let provider = self.clone();
        let cleanup_provider = self.clone();
        let worker_native = native.clone();
        self.records
            .skills
            .observe(
                context,
                ProviderOperation::SkillList,
                payload,
                async move {
                    super::operations::scope(worker_native, async move {
                        super::operations::check()?;
                        provider.read_skills(query).await
                    })
                    .await
                },
                move |reason| cleanup_provider.operation_interruption(native, target, reason),
            )
            .await
    }

    async fn mcp_list(
        &self,
        context: OperationContext,
        query: McpQuery,
    ) -> Result<Vec<forge_provider_api::catalog::McpDefinition>, ProviderError> {
        let native =
            super::operations::NativeContext::new(context.clone(), ProviderOperation::McpList);
        let payload = query.clone();
        let target = CleanupTarget::None;
        let provider = self.clone();
        let cleanup_provider = self.clone();
        let worker_native = native.clone();
        self.records
            .mcp
            .observe(
                context,
                ProviderOperation::McpList,
                payload,
                async move {
                    super::operations::scope(worker_native, async move {
                        super::operations::check()?;
                        provider.read_mcp(query).await
                    })
                    .await
                },
                move |reason| cleanup_provider.operation_interruption(native, target, reason),
            )
            .await
    }

    async fn terminal_list(
        &self,
        context: OperationContext,
        binding: &BindingId,
    ) -> Result<forge_provider_api::terminal::TerminalInventory, ProviderError> {
        let native =
            super::operations::NativeContext::new(context.clone(), ProviderOperation::TerminalList);
        let payload = binding.clone();
        let target = CleanupTarget::None;
        let binding = binding.clone();
        let provider = self.clone();
        let cleanup_provider = self.clone();
        let worker_native = native.clone();
        self.records
            .terminals
            .observe(
                context,
                ProviderOperation::TerminalList,
                payload,
                async move {
                    super::operations::scope(worker_native, async move {
                        super::operations::check()?;
                        provider.read_terminals(&binding).await
                    })
                    .await
                },
                move |reason| cleanup_provider.operation_interruption(native, target, reason),
            )
            .await
    }

    async fn terminal_terminate(
        &self,
        context: OperationContext,
        binding: &BindingId,
        terminal: &forge_provider_api::terminal::TerminalId,
    ) -> Result<(), ProviderError> {
        let native = super::operations::NativeContext::new(
            context.clone(),
            ProviderOperation::TerminalTerminate,
        );
        let payload = (binding.clone(), terminal.clone());
        let target = CleanupTarget::None;
        let binding = binding.clone();
        let terminal = terminal.clone();
        let provider = self.clone();
        let cleanup_provider = self.clone();
        let worker_native = native.clone();
        self.records
            .terminate
            .observe(
                context,
                ProviderOperation::TerminalTerminate,
                payload,
                async move {
                    super::operations::scope(worker_native, async move {
                        super::operations::check()?;
                        provider
                            .terminate_binding_terminal(&binding, &terminal)
                            .await
                    })
                    .await
                },
                move |reason| cleanup_provider.operation_interruption(native, target, reason),
            )
            .await
    }
}

async fn read_codex_quota(
    rpc: &NativeRpc,
    thread: &str,
    model_provider: Option<&str>,
    workspace: &str,
    version: &semver::Version,
) -> Result<Option<ProviderUsage>, ProviderError> {
    let operation = ProviderOperation::UsageRead;
    let method = "account/rateLimits/read";
    let known_legacy = version <= &semver::Version::new(0, 174, 0);
    let account_scope =
        model_provider == Some("openai") && same_codex_account(rpc, workspace).await?;
    if known_legacy && !account_scope {
        return Ok(None);
    }
    if !known_legacy && !account_scope {
        // Old parsers can silently ignore threadId. Require proof that the selector is parsed
        // before trusting limits on a thread whose account differs from the server default.
        let probe = rpc
            .method_request(
                method,
                requests::Thread {
                    thread_id: "invalid",
                },
                operation,
            )
            .await?;
        if !matches!(probe, MethodReply::InvalidUsageThread) {
            return Ok(None);
        }
    }
    let params = (!known_legacy).then_some(requests::Thread { thread_id: thread });
    let mut reply = rpc.method_request(method, params, operation).await?;
    if !known_legacy && account_scope && matches!(reply, MethodReply::LegacyUsageParameters) {
        reply = rpc.method_request(method, (), operation).await?;
    }
    match reply {
        MethodReply::Answered(reply) => serde_json::from_value(reply)
            .map(decode_codex_usage)
            .map_err(|_| failure(ProviderOperation::UsageRead, ProviderFailureKind::Protocol)),
        MethodReply::UnknownMethod | MethodReply::UsageUnavailable => Ok(None),
        MethodReply::LegacyUsageParameters | MethodReply::InvalidUsageThread => {
            Err(failure(operation, ProviderFailureKind::Protocol))
        }
    }
}

async fn same_codex_account(rpc: &NativeRpc, workspace: &str) -> Result<bool, ProviderError> {
    let operation = ProviderOperation::UsageRead;
    let defaults = rpc
        .request("config/read", requests::Empty {}, operation)
        .await?;
    let project = rpc
        .request(
            "config/read",
            requests::ReadConfig {
                cwd: workspace,
                include_layers: None,
            },
            operation,
        )
        .await?;
    let (Ok(defaults), Ok(project)) = (
        AccountScope::deserialize(defaults),
        AccountScope::deserialize(project),
    ) else {
        return Ok(false);
    };
    Ok(codex_account_scope_matches(&defaults, &project))
}

#[derive(Deserialize)]
struct AccountScope {
    config: AccountConfig,
}

#[derive(Deserialize)]
struct AccountConfig {
    // Missing provider metadata cannot establish that Codex selected the default account.
    #[serde(deserialize_with = "Option::deserialize")]
    model_provider: Option<String>,
    openai_base_url: Option<serde::de::IgnoredAny>,
    chatgpt_base_url: Option<String>,
    model_providers: Option<ModelProviders>,
    #[serde(default)]
    forced_chatgpt_workspace_id: WorkspaceScope,
}

#[derive(Default, Deserialize, PartialEq)]
#[serde(untagged)]
enum WorkspaceScope {
    #[default]
    #[serde(skip)]
    Unspecified,
    Cleared(()),
    Selected(String),
}

#[derive(Deserialize)]
struct ModelProviders {
    openai: Option<serde::de::IgnoredAny>,
}

fn codex_account_scope_matches(defaults: &AccountScope, project: &AccountScope) -> bool {
    [&defaults.config, &project.config]
        .into_iter()
        .all(|config| {
            matches!(config.model_provider.as_deref(), None | Some("openai"))
                && config.openai_base_url.is_none()
                && matches!(
                    config.chatgpt_base_url.as_deref(),
                    None | Some(
                        "https://chatgpt.com/backend-api" | "https://chatgpt.com/backend-api/"
                    )
                )
                && config
                    .model_providers
                    .as_ref()
                    .is_none_or(|providers| providers.openai.is_none())
        })
        && defaults.config.forced_chatgpt_workspace_id == project.config.forced_chatgpt_workspace_id
}

#[derive(serde::Deserialize)]
#[serde(rename_all = "camelCase")]
struct CodexQuotaReply {
    ordinary_usage_allowed: Option<bool>,
    rate_limits: Option<CodexQuota>,
    rate_limits_by_limit_id: Option<std::collections::BTreeMap<String, CodexQuota>>,
    rate_limit_reset_credits: Option<CodexResetCredits>,
}

#[derive(serde::Deserialize)]
#[serde(rename_all = "camelCase")]
struct CodexQuota {
    limit_id: Option<String>,
    limit_name: Option<String>,
    primary: Option<CodexWindow>,
    secondary: Option<CodexWindow>,
    credits: Option<CodexCredits>,
    individual_limit: Option<CodexSpendCap>,
    spend_control_reached: Option<bool>,
    plan_type: Option<String>,
    rate_limit_reached_type: Option<CodexReachedLimit>,
}

#[derive(serde::Deserialize)]
#[serde(rename_all = "snake_case")]
enum CodexReachedLimit {
    RateLimitReached,
    WorkspaceOwnerCreditsDepleted,
    WorkspaceMemberCreditsDepleted,
    WorkspaceOwnerUsageLimitReached,
    WorkspaceMemberUsageLimitReached,
    #[serde(other)]
    Unknown,
}

#[derive(serde::Deserialize)]
#[serde(rename_all = "camelCase")]
struct CodexWindow {
    used_percent: Option<f64>,
    window_duration_mins: Option<u64>,
    resets_at: Option<i64>,
}

#[derive(serde::Deserialize)]
#[serde(rename_all = "camelCase")]
struct CodexCredits {
    has_credits: Option<bool>,
    unlimited: Option<bool>,
    balance: Option<String>,
}

#[derive(serde::Deserialize)]
#[serde(rename_all = "camelCase")]
struct CodexSpendCap {
    unit: Option<CodexSpendUnit>,
    limit: Option<String>,
    used: Option<String>,
    remaining_percent: Option<f64>,
    resets_at: Option<i64>,
}

#[derive(serde::Deserialize)]
#[serde(rename_all = "snake_case")]
enum CodexSpendUnit {
    Credit,
    Usd,
    #[serde(other)]
    Unknown,
}

#[derive(serde::Deserialize)]
#[serde(rename_all = "camelCase")]
struct CodexResetCredits {
    available_count: u64,
    credits: Option<Vec<CodexResetCredit>>,
}

#[derive(serde::Deserialize)]
#[serde(rename_all = "camelCase")]
struct CodexResetCredit {
    status: Option<CodexResetStatus>,
    expires_at: Option<i64>,
}

#[derive(serde::Deserialize)]
#[serde(rename_all = "camelCase")]
enum CodexResetStatus {
    Available,
    #[serde(other)]
    Other,
}

fn decode_codex_usage(reply: CodexQuotaReply) -> Option<ProviderUsage> {
    let observed_at = now_ms() / 1000;
    let primary_id = reply
        .rate_limits
        .as_ref()
        .and_then(|row| row.limit_id.as_deref());
    let mut buckets = reply.rate_limits_by_limit_id.unwrap_or_default();
    let mut plan = reply
        .rate_limits
        .as_ref()
        .and_then(|row| row.plan_type.clone());
    let primary_id = primary_id.unwrap_or("codex").to_owned();
    if buckets.is_empty()
        && let Some(legacy) = reply.rate_limits
    {
        buckets.insert(primary_id.clone(), legacy);
    }
    let mut groups = Vec::new();
    if let Some(primary) = buckets.remove(&primary_id) {
        plan = primary.plan_type.clone().or(plan);
        if let Some(group) = codex_quota_group(primary, reply.ordinary_usage_allowed, observed_at) {
            groups.push(group);
        }
    }
    for (id, mut bucket) in buckets {
        if bucket.limit_name.is_none() {
            bucket.limit_name = Some(id);
        }
        if plan.is_none() {
            plan.clone_from(&bucket.plan_type);
        }
        if let Some(group) = codex_quota_group(bucket, None, observed_at) {
            groups.push(group);
        }
    }
    let earned_resets = reply.rate_limit_reset_credits.map(|summary| EarnedResets {
        available_count: summary.available_count,
        expiries: summary.credits.map(|credits| {
            credits
                .into_iter()
                .filter(|credit| matches!(credit.status, Some(CodexResetStatus::Available)))
                .map(|credit| credit.expires_at.filter(|expiry| *expiry > 0))
                .collect()
        }),
    });
    if groups.is_empty() && earned_resets.is_none() && plan.is_none() {
        return None;
    }
    Some(ProviderUsage {
        plan: plan
            .as_deref()
            .filter(|plan| !plan.is_empty())
            .map(codex_plan_name),
        session_usage: Vec::new(),
        source: UsageSource::Queried,
        observed_at: Some(observed_at),
        groups,
        earned_resets,
    })
}

fn codex_plan_name(plan: &str) -> String {
    let title = plan
        .split('_')
        .map(|word| {
            let mut characters = word.chars();
            let mut title = characters
                .next()
                .unwrap_or_default()
                .to_uppercase()
                .to_string();
            title.push_str(characters.as_str());
            title
        })
        .collect::<Vec<_>>()
        .join(" ");
    format!("ChatGPT {title}")
}

fn codex_quota_group(
    quota: CodexQuota,
    ordinary_usage_allowed: Option<bool>,
    observed_at: i64,
) -> Option<UsageGroup> {
    let mut windows = Vec::new();
    for (id, window) in [("primary", quota.primary), ("secondary", quota.secondary)] {
        if let Some(window) = window {
            let remaining_fraction = codex_percentage(window.used_percent).map(|used| 1.0 - used);
            let status = match (ordinary_usage_allowed, remaining_fraction) {
                (Some(true), Some(remaining)) if remaining > 0.0 => Some(UsageStatus::Available),
                (Some(false), Some(remaining))
                    if remaining == 0.0
                        && matches!(
                            quota.rate_limit_reached_type,
                            Some(CodexReachedLimit::RateLimitReached)
                        ) =>
                {
                    Some(UsageStatus::Exhausted)
                }
                _ => None,
            };
            let duration = window.window_duration_mins.filter(|minutes| *minutes > 0);
            let label = match duration {
                Some(10_080) => "Weekly".to_owned(),
                Some(1_440) => "Daily".to_owned(),
                Some(minutes) if minutes % 60 == 0 => format!("{}h", minutes / 60),
                Some(minutes) => format!("{minutes}m"),
                None if id == "primary" => "Primary".to_owned(),
                None => "Secondary".to_owned(),
            };
            windows.push(UsageWindow {
                id: id.to_owned(),
                label,
                duration_minutes: duration,
                remaining_fraction,
                balance: None,
                status,
                resets_at: window.resets_at.filter(|reset| *reset > 0),
                reset_estimated: false,
                observed_at: Some(observed_at),
                additional_usage: None,
            });
        }
    }
    if let Some(credits) = quota.credits {
        let status = match (
            credits.unlimited,
            credits.has_credits,
            &quota.rate_limit_reached_type,
        ) {
            (Some(true), _, _) => Some(UsageStatus::Unlimited),
            (_, Some(true), _) => Some(UsageStatus::Available),
            (
                _,
                _,
                Some(
                    CodexReachedLimit::WorkspaceOwnerCreditsDepleted
                    | CodexReachedLimit::WorkspaceMemberCreditsDepleted,
                ),
            ) => Some(UsageStatus::Exhausted),
            (_, Some(false), _) => Some(UsageStatus::Exhausted),
            _ => None,
        };
        windows.push(UsageWindow {
            id: "credits".to_owned(),
            label: "Credits".to_owned(),
            duration_minutes: None,
            remaining_fraction: None,
            balance: Some(UsageBalance {
                remaining: credits.balance,
                allowance: None,
                used: None,
                unit: "credits".to_owned(),
            }),
            status,
            resets_at: None,
            reset_estimated: false,
            observed_at: Some(observed_at),
            additional_usage: None,
        });
    }
    if let Some(cap) = quota.individual_limit {
        let unlimited = cap.limit.as_deref() == Some("unlimited");
        let status = if unlimited {
            Some(UsageStatus::Unlimited)
        } else if matches!(
            quota.rate_limit_reached_type,
            Some(
                CodexReachedLimit::WorkspaceOwnerUsageLimitReached
                    | CodexReachedLimit::WorkspaceMemberUsageLimitReached
            )
        ) {
            Some(UsageStatus::Exhausted)
        } else {
            quota.spend_control_reached.map(|reached| {
                if reached {
                    UsageStatus::Exhausted
                } else {
                    UsageStatus::Available
                }
            })
        };
        let unit = match cap.unit {
            Some(CodexSpendUnit::Usd) => Some("USD"),
            Some(CodexSpendUnit::Credit) | None => Some("credits"),
            Some(CodexSpendUnit::Unknown) => None,
        };
        windows.push(UsageWindow {
            id: "spend_cap".to_owned(),
            label: "Spend cap".to_owned(),
            duration_minutes: None,
            remaining_fraction: if unlimited {
                None
            } else {
                codex_percentage(cap.remaining_percent)
            },
            balance: unit.map(|unit| UsageBalance {
                remaining: None,
                allowance: cap.limit.filter(|_| !unlimited),
                used: cap.used,
                unit: unit.to_owned(),
            }),
            status,
            resets_at: cap.resets_at.filter(|reset| *reset > 0),
            reset_estimated: false,
            observed_at: Some(observed_at),
            additional_usage: None,
        });
    }
    (!windows.is_empty()).then_some(UsageGroup {
        label: quota.limit_name,
        active: false,
        windows,
    })
}

fn codex_percentage(percent: Option<f64>) -> Option<f64> {
    percent
        .filter(|percent| (0.0..=100.0).contains(percent))
        .map(|percent| percent / 100.0)
}

#[derive(serde::Deserialize)]
#[serde(rename_all = "camelCase")]
struct CodexThreadUsage {
    thread_id: String,
    estimated_usage_credits_micros: Option<u64>,
    estimated_usage_usd_micros: Option<u64>,
    native_usage_usd_micros: Option<u64>,
}

fn decode_codex_session_usage(
    reply: Option<&CodexThreadUsage>,
    thread_id: &str,
    observed_at: i64,
) -> Vec<SessionUsageAmount> {
    let Some(usage) = reply.filter(|usage| usage.thread_id == thread_id) else {
        return Vec::new();
    };
    [
        (
            usage.estimated_usage_credits_micros,
            SessionUsageUnit::Credits,
            true,
        ),
        (
            usage.estimated_usage_usd_micros,
            SessionUsageUnit::Usd,
            true,
        ),
        (usage.native_usage_usd_micros, SessionUsageUnit::Usd, false),
    ]
    .into_iter()
    .filter_map(|(micros, unit, estimated)| {
        let micros = micros?;
        let whole = micros / 1_000_000;
        let fractional = micros % 1_000_000;
        let amount = format!("{whole}.{fractional:06}")
            .trim_end_matches('0')
            .trim_end_matches('.')
            .to_owned();
        Some(SessionUsageAmount {
            amount,
            unit,
            estimated,
            observed_at: Some(observed_at),
        })
    })
    .collect()
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct ThreadReply<'a> {
    #[serde(borrow)]
    thread: Option<NativeIdentity<'a>>,
    thread_id: Option<&'a str>,
    #[serde(rename = "thread_id")]
    legacy_id: Option<&'a str>,
    model_provider: Option<&'a str>,
    #[serde(default, deserialize_with = "reported_model")]
    model: Option<Option<&'a str>>,
    #[serde(borrow)]
    instruction_sources: Option<Vec<&'a str>>,
}

#[derive(Deserialize)]
struct NativeIdentity<'a> {
    id: Option<&'a str>,
    #[serde(default, deserialize_with = "reported_model")]
    model: Option<Option<&'a str>>,
}

// An explicit null overrides any model reported at the other level.
fn reported_model<'de, D: serde::Deserializer<'de>>(
    input: D,
) -> Result<Option<Option<&'de str>>, D::Error> {
    Option::<&str>::deserialize(input).map(Some)
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct TurnReply<'a> {
    turn_id: Option<&'a str>,
    #[serde(borrow)]
    turn: Option<NativeIdentity<'a>>,
    #[serde(default, deserialize_with = "reported_model")]
    model: Option<Option<&'a str>>,
}

fn native_model_confirmation(
    snapshot: &ThreadReply<'_>,
) -> Result<Option<forge_provider_api::ResolvedModel>, ProviderError> {
    resolve_native_model(
        snapshot
            .model
            .or_else(|| snapshot.thread.as_ref()?.model)
            .flatten(),
        ProviderOperation::ThreadOpen,
    )
}

fn resolve_native_model(
    model: Option<&str>,
    operation: ProviderOperation,
) -> Result<Option<forge_provider_api::ResolvedModel>, ProviderError> {
    model
        .map(|model| {
            Ok(forge_provider_api::ResolvedModel {
                model_id: forge_provider_api::ModelId::new(model)
                    .map_err(|_| failure(operation, ProviderFailureKind::Protocol))?,
                observed_at_ms: now_ms(),
            })
        })
        .transpose()
}

/// Keep a validated native turn identifier private to the Codex transport boundary.
#[derive(Clone, Debug, Eq, PartialEq)]
struct NativeTurnId(String);

impl NativeTurnId {
    /// Create a native identity without allowing an empty protocol correlation target.
    fn new(value: impl Into<String>) -> Result<Self, ProviderError> {
        let value = value.into();
        if value.trim().is_empty() {
            return Err(failure(
                ProviderOperation::TurnStart,
                ProviderFailureKind::Protocol,
            ));
        }
        Ok(Self(value))
    }
    /// Get the native spelling only when addressing its owning protocol transport.
    fn as_str(&self) -> &str {
        &self.0
    }
}

/// Retain native protocol correlation independently of published host identities.
struct NativeTurnAddress {
    thread_id: String,
    turn_id: NativeTurnId,
}

/// Preserve collected canonical evidence for repeated exact-scope interruption.
#[derive(Clone)]
struct CollectedInvocation {
    address: forge_provider_api::TurnAddress,
    completed: forge_provider_api::CompletedTurn,
    watermark: forge_provider_api::EventSequence,
}

/// Keep one native response and its cleanup behind the common retained turn runner.
struct CodexTurnDriver {
    session: Arc<CodexBinding>,
    started_at_ms: i64,
    native_confirmation: Option<forge_provider_api::ResolvedModel>,
    admission_model: Option<forge_provider_api::ResolvedModel>,
    request: Arc<PromptRequest>,
    address: forge_provider_api::TurnAddress,
    native_address: NativeTurnAddress,
    submissions: Arc<Mutex<Vec<forge_provider_api::CoveredInput>>>,
    cancel: Mutex<Option<mpsc::UnboundedReceiver<()>>>,
    initial_messages: Mutex<Option<Vec<Value>>>,
    cleanup_errors: Arc<Mutex<Vec<ProviderError>>>,
}

#[async_trait]
impl forge_provider_runtime::turn_runner::NativeTurnDriver for CodexTurnDriver {
    /// Observe the acknowledged native turn and retain its unique terminal outcome.
    async fn run(
        &self,
        start: forge_provider_api::NativeTurnStart,
    ) -> Result<forge_provider_api::TurnResult, ProviderError> {
        start
            .observed_with_native_id(
                self.started_at_ms,
                forge_provider_api::TurnId::new(self.native_address.turn_id.as_str())?,
            )
            .await?;
        let instructions = self
            .session
            .normalization
            .lock()
            .await
            .instructions
            .initial(&self.address, &self.session.workspace);
        for instruction in instructions {
            publish_event(&self.session, instruction).await?;
        }
        if let Some(model) = &self.native_confirmation {
            let event = self
                .session
                .normalization
                .lock()
                .await
                .resolve_model(&self.address, model.clone());
            if let Some(event) = event {
                publish_event(&self.session, event).await?;
            }
        }
        if let Some(model) = &self.admission_model {
            let event = self
                .session
                .normalization
                .lock()
                .await
                .resolve_model(&self.address, model.clone());
            if let Some(event) = event {
                publish_event(&self.session, event).await?;
            }
        }
        let cancel =
            self.cancel.lock().await.take().ok_or_else(|| {
                failure(ProviderOperation::TurnStart, ProviderFailureKind::Protocol)
            })?;
        let initial =
            self.initial_messages.lock().await.take().ok_or_else(|| {
                failure(ProviderOperation::TurnStart, ProviderFailureKind::Protocol)
            })?;
        observe_execution(NativeTurnObservation {
            session: self.session.clone(),
            request: self.request.clone(),
            address: self.address.clone(),
            native_address: NativeTurnAddress {
                thread_id: self.native_address.thread_id.clone(),
                turn_id: self.native_address.turn_id.clone(),
            },
            submissions: self.submissions.clone(),
            cancel,
            initial_messages: initial,
            retained_cleanup: self.cleanup_errors.clone(),
        })
        .await
    }
    /// Signal the original invocation without touching a successor's native resources.
    async fn interrupt(&self) -> Result<(), ProviderError> {
        let active = self.session.active.lock().await;
        if let Some(active) = active
            .as_ref()
            .filter(|active| active.scope == self.address.scope)
            && active.turn_updates.borrow().is_some()
        {
            active.cancel.send(()).map_err(|_| {
                failure(
                    ProviderOperation::TurnInterrupt,
                    ProviderFailureKind::Transport,
                )
            })?;
        }
        Ok(())
    }
    /// Transfer certified background observation after foreground callbacks have joined.
    async fn collect(&self) -> Result<(), ProviderError> {
        if self.session.forced.load(Ordering::Acquire) {
            return combine_errors(std::mem::take(&mut *self.cleanup_errors.lock().await));
        }
        if self
            .session
            .normalization
            .lock()
            .await
            .has_unresolved_sessions(&self.address)
        {
            self.session.fenced.store(true, Ordering::Release);
            let error = ProviderError::from(
                ProviderFailure::new(
                    ProviderOperation::TurnInterrupt,
                    ProviderFailureKind::Runtime,
                )
                .at_phase(
                    forge_provider_api::ProviderPhase::Collection,
                    forge_provider_api::FailureDisposition::Invalidated,
                ),
            );
            let mut retained = self.session.close_failure.lock().await;
            if retained.is_none() {
                *retained = Some(error.clone());
            }
            return Err(error);
        }
        combine_errors(std::mem::take(&mut *self.cleanup_errors.lock().await))?;
        if let Some(start) = start_background_reader(&self.session).await? {
            let _ = start.send(());
        }
        Ok(())
    }
}

struct ActiveExecution {
    scope: forge_provider_api::InvocationScope,
    native_turn_id: String,
    turn_updates: watch::Sender<Option<String>>,
    submissions: Arc<Mutex<Vec<forge_provider_api::CoveredInput>>>,
    request: Arc<PromptRequest>,
    cancel: mpsc::UnboundedSender<()>,
    task: Option<Arc<forge_provider_runtime::turn_runner::RetainedTurn>>,
}

struct AdmittingInput {
    scope: forge_provider_api::InvocationScope,
    operation_id: String,
    native_may_exist: AtomicBool,
    cancel: AtomicBool,
    done: watch::Sender<bool>,
}

struct RollbackAuthorization {
    thread_id: String,
    scope: forge_provider_api::InvocationScope,
    turn_id: NativeTurnId,
    submission_id: forge_provider_api::SubmissionId,
    attempt_id: forge_provider_api::DeliveryAttemptId,
}

struct BackgroundReader {
    cancel: mpsc::UnboundedSender<()>,
    task: forge_provider_runtime::retained_task::RetainedTask,
}

struct CodexBinding {
    binding: SessionBinding,
    history: std::sync::Mutex<NativeHistory>,
    native_tools: Vec<forge_provider_api::control::ControlToolDefinition>,
    opened_by: forge_provider_api::OperationId,
    owner: forge_provider_api::ThreadId,
    workspace: String,
    model: Mutex<ModelSelection>,
    native_confirmation: Mutex<Option<forge_provider_api::ResolvedModel>>,
    native_model_provider: Mutex<Option<String>>,
    runtime: Mutex<Arc<CodexRuntime>>,
    rpc: RpcHandle,
    sink: ProviderEventSink,
    stream: Mutex<Option<ProviderEventStream>>,
    normalization: Mutex<CodexNormalization>,
    pending_messages: Mutex<std::collections::VecDeque<Value>>,
    mcp_context: Mutex<super::protocol::McpContext>,
    resources: Mutex<CodexResources>,
    profile: Mutex<Option<forge_provider_runtime::profile::ResourceProfile>>,
    _lease: Option<Arc<dyn forge_provider_api::session::ResourceLease>>,
    system_instructions: String,
    access: Mutex<forge_provider_api::access::AccessPolicy>,
    approval: Mutex<forge_provider_api::approval::ApprovalMode>,
    approval_context: super::approval::ApprovalContext,
    active: Mutex<Option<ActiveExecution>>,
    admitting: Mutex<Option<Arc<AdmittingInput>>>,
    background_reader: Mutex<Option<BackgroundReader>>,
    terminal_observer: Mutex<Option<tokio::task::JoinHandle<()>>>,
    /// A fresh thread holds its latest title until the first turn ends.
    pending_name: std::sync::Mutex<Option<String>>,
    rollback: Mutex<Option<RollbackAuthorization>>,
    turn_context: Mutex<super::turn_context::TurnContextDelivery>,
    admission: Mutex<()>,
    observations: Arc<tokio::sync::RwLock<bool>>,
    fenced: AtomicBool,
    invalidated: AtomicBool,
    closing: AtomicBool,
    forced: AtomicBool,
    provider_closed: Arc<AtomicBool>,
    isolated: bool,
    /// Retained Background generation, which must run no native tool that changes anything.
    background: bool,
    configuration: Mutex<forge_provider_api::SessionConfiguration>,
    capabilities: forge_provider_api::capability::CapabilityManifest,
    settlements: Mutex<
        HashMap<forge_provider_api::InvocationScope, Result<CollectedInvocation, ProviderError>>,
    >,
    native_results:
        Mutex<HashMap<forge_provider_api::InvocationScope, forge_provider_api::TurnResult>>,
    close_failure: Mutex<Option<ProviderError>>,
    close_lock: Mutex<()>,
    settlement_lock: Mutex<()>,
    retired_rpcs: Mutex<Vec<Arc<NativeRpc>>>,
    retired_profiles: Mutex<Vec<forge_provider_runtime::profile::ResourceProfile>>,
}

impl CodexBinding {
    /// Flush the latest title before admitting direct renames on this thread.
    fn finish_first_turn(&self) {
        let mut pending = self.pending_name.lock_unpoisoned();
        if let Some(name) = pending.take() {
            self.rpc.rename(self.history_id().as_str(), &name);
        }
    }

    /// Read current native history independently of the stable public binding generation.
    fn history_id(&self) -> forge_provider_api::ProviderSessionId {
        self.history.lock_unpoisoned().id().clone()
    }

    /// Verify membership without substituting a different native history or changing its contents.
    async fn contains_history_checkpoint(
        &self,
        history: &forge_provider_api::ProviderSessionId,
        checkpoint: &forge_provider_api::CheckpointId,
        operation: ProviderOperation,
    ) -> Result<bool, ProviderError> {
        if &self.history_id() != history {
            return Ok(false);
        }
        let reply = self
            .rpc
            .lock()
            .await
            .request(
                "thread/read",
                requests::ReadThread {
                    thread_id: history.as_str(),
                    include_turns: true,
                },
                operation,
            )
            .await?;
        Ok(ThreadHistory::deserialize(&reply).is_ok_and(|read| {
            read.thread.id == Some(history.as_str())
                && read
                    .thread
                    .turns
                    .iter()
                    .any(|turn| turn.id == Some(checkpoint.as_str()))
        }))
    }

    /// Preserve the exact reason new input cannot use a revoked generation.
    fn check_input_admission(&self, operation: ProviderOperation) -> Result<(), ProviderError> {
        let kind = if self.provider_closed.load(Ordering::Acquire)
            || self.closing.load(Ordering::Acquire)
        {
            Some(ProviderFailureKind::BindingClosed)
        } else if self.invalidated.load(Ordering::Acquire) || self.fenced.load(Ordering::Acquire) {
            Some(ProviderFailureKind::BindingInvalidated)
        } else {
            None
        };
        match kind {
            Some(kind) => Err(ProviderFailure::new(operation, kind)
                .at_phase(
                    forge_provider_api::ProviderPhase::Admission,
                    forge_provider_api::FailureDisposition::Invalidated,
                )
                .into()),
            None => Ok(()),
        }
    }
    /// Reject admission after permanent close revocation or unresolved native mutation.
    fn is_fenced(&self) -> bool {
        self.provider_closed.load(Ordering::Acquire)
            || self.closing.load(Ordering::Acquire)
            || self.invalidated.load(Ordering::Acquire)
            || self.fenced.load(Ordering::Acquire)
    }
}

/// Tell a resume that failed because Codex holds nothing for the thread from every other failure.
///
/// Only this failure is answered by starting a new thread: Codex has no conversation to lose.
pub(super) fn lacks_saved_conversation(error: &ProviderError) -> bool {
    matches!(error, ProviderError::Failure { failure, .. }
        if failure.kind() == ProviderFailureKind::SessionMissing)
}

/// Only a new thread with no possibly dispatched input may replace its unpersisted native identity.
#[derive(Clone)]
enum NativeHistory {
    /// No input write may have occurred and this binding did not resume existing history.
    Virgin(forge_provider_api::ProviderSessionId),
    /// Existing history was resumed or input may have been attempted; acknowledgement or persistence is not implied.
    Established(forge_provider_api::ProviderSessionId),
}

impl NativeHistory {
    /// Get the exact native identity without inferring whether history was saved.
    fn id(&self) -> &forge_provider_api::ProviderSessionId {
        match self {
            Self::Virgin(id) | Self::Established(id) => id,
        }
    }
    /// Irreversibly forbid virgin replacement once an input write may have been attempted, even without acknowledgement.
    fn establish(&mut self) {
        if let Self::Virgin(id) = self {
            *self = Self::Established(id.clone());
        }
    }
}

enum CleanupTarget {
    None,
    Open(forge_provider_api::OperationId),
    Binding {
        binding: BindingId,
        invocation: Option<forge_provider_api::InvocationScope>,
    },
}

struct PendingOpen {
    operation_id: forge_provider_api::OperationId,
    history: Mutex<Option<forge_provider_api::ProviderSessionId>>,
    runtime: Arc<CodexRuntime>,
    rpc: Mutex<Option<Arc<NativeRpc>>>,
    profile: Mutex<Option<forge_provider_runtime::profile::ResourceProfile>>,
}

/// Retain private profile cleanup before runtime selection or fallible native discovery begins.
struct PreparedProfile {
    profile: Mutex<Option<forge_provider_runtime::profile::ResourceProfile>>,
}

/// Retain the exact native fork writer until positive collection or its source runtime's successful close.
struct PendingFork {
    operation: forge_provider_api::OperationId,
    target: forge_provider_api::ProviderSessionId,
    rpc: Arc<NativeRpc>,
    source_binding: Option<BindingId>,
    cleanup: Mutex<()>,
}

enum CatalogConnection {
    Starting(tokio::task::JoinHandle<Result<Arc<NativeRpc>, ProviderError>>),
    Ready(Arc<NativeRpc>),
}

/// Retain the first typed destructive-mutation failure and revoke every new binding admission.
async fn invalidate_retraction(session: &CodexBinding, error: ProviderError) {
    session.invalidated.store(true, Ordering::Release);
    session.fenced.store(true, Ordering::Release);
    session.sink.fail(events::EventDeliveryError::Observation(
        forge_provider_api::ObservationFailure::LifecycleUnavailable,
    ));
    let mut retained = session.close_failure.lock().await;
    if retained.is_none() {
        *retained = Some(error.for_operation(ProviderOperation::InputRetract));
    }
}

/// Preserve the live observer and unchanged binding disposition after read-only configuration preflight fails.
fn configuration_preflight_error(error: ProviderError) -> ProviderError {
    match error {
        ProviderError::Failure { failure, message } => ProviderError::from_failure(
            failure
                .for_operation(ProviderOperation::ThreadConfigure)
                .at_phase(
                    forge_provider_api::error::ProviderPhase::Admission,
                    forge_provider_api::error::FailureDisposition::Unchanged,
                ),
            message,
        ),
        ProviderError::Combined { primary, secondary } => ProviderError::Combined {
            primary: Box::new(configuration_preflight_error(*primary)),
            secondary: secondary
                .into_iter()
                .map(configuration_preflight_error)
                .collect(),
        },
        other => other,
    }
}

/// Revoke authority after replacement or collection fails beyond the observer handoff boundary.
fn invalidate_configuration(
    session: &CodexBinding,
    error: ProviderError,
    fallback_phase: forge_provider_api::ProviderPhase,
) -> ProviderError {
    session.invalidated.store(true, Ordering::Release);
    session.fenced.store(true, Ordering::Release);
    // Replacement failure revokes lifecycle observation, even when the native transport
    // remains connected and the cause is rejection, authentication, or version validation.
    session.sink.fail(events::EventDeliveryError::Observation(
        forge_provider_api::ObservationFailure::LifecycleUnavailable,
    ));
    match error {
        ProviderError::Failure { failure, message } => {
            let phase = match failure.phase() {
                forge_provider_api::ProviderPhase::Admission => fallback_phase,
                phase => phase,
            };
            ProviderError::from_failure(
                failure
                    .for_operation(ProviderOperation::ThreadConfigure)
                    .at_phase(phase, forge_provider_api::FailureDisposition::Invalidated),
                message,
            )
        }
        ProviderError::Combined { primary, secondary } => ProviderError::Combined {
            primary: Box::new(invalidate_configuration(session, *primary, fallback_phase)),
            secondary,
        },
        specialized => ProviderError::Combined {
            primary: Box::new(configuration_failure(&specialized, fallback_phase).into()),
            secondary: vec![specialized],
        },
    }
}

/// Preserve launch and cancellation evidence; log other native connection causes before normalization.
fn connection_failure(operation: ProviderOperation, error: anyhow::Error) -> ProviderError {
    match error.downcast::<ProviderError>() {
        Ok(error) => error.for_operation(operation),
        Err(error) => {
            tracing::error!(target: "forge::provider", event_name = "provider.startup.failed",
                provider = "codex", error = %format_args!("{error:#}"));
            failure(operation, ProviderFailureKind::Transport)
        }
    }
}

/// Normalize specialized safe evidence without losing its separately retained typed detail.
fn configuration_failure(
    error: &ProviderError,
    fallback_phase: forge_provider_api::ProviderPhase,
) -> ProviderFailure {
    use forge_provider_api::version::{RuntimeProbeFailure, RuntimeVersionError};
    use forge_provider_api::{ObservationFailure as Observation, ProviderPhase as Phase};
    let (kind, phase) = match error {
        ProviderError::Failure { failure: cause, .. } => (
            cause.kind(),
            match cause.phase() {
                Phase::Admission => fallback_phase,
                phase => phase,
            },
        ),
        ProviderError::Combined { primary, .. } | ProviderError::PreparationFailed(primary) => {
            return configuration_failure(primary, fallback_phase);
        }
        ProviderError::PreparationCleanup { cause, .. } => {
            return configuration_failure(cause, fallback_phase);
        }
        ProviderError::Cleanup(report) => {
            return match report.origin() {
                Some(origin) => configuration_failure(origin, fallback_phase),
                None => ProviderFailure::new(
                    ProviderOperation::ThreadConfigure,
                    ProviderFailureKind::Runtime,
                )
                .at_phase(
                    Phase::Collection,
                    forge_provider_api::FailureDisposition::Invalidated,
                ),
            };
        }
        ProviderError::RuntimeVersion(version) => (
            match version {
                RuntimeVersionError::Missing { .. } | RuntimeVersionError::Unsupported { .. } => {
                    ProviderFailureKind::Initialization
                }
                RuntimeVersionError::Malformed { .. } => ProviderFailureKind::Protocol,
                RuntimeVersionError::Probe { failure, .. } => match failure {
                    RuntimeProbeFailure::PermissionDenied => ProviderFailureKind::Authorization,
                    RuntimeProbeFailure::Unavailable => ProviderFailureKind::Transport,
                    RuntimeProbeFailure::TimedOut { .. } => ProviderFailureKind::Timeout,
                },
            },
            Phase::Preparation,
        ),
        ProviderError::RuntimeLaunch { .. } => {
            (ProviderFailureKind::Initialization, Phase::Preparation)
        }
        ProviderError::Observation(observation) => (
            match observation {
                Observation::LifecycleUnavailable => ProviderFailureKind::Runtime,
                Observation::Overflow | Observation::Disconnected => ProviderFailureKind::Transport,
                Observation::Protocol => ProviderFailureKind::Protocol,
                Observation::OwnershipConflict => ProviderFailureKind::ResourceConflict,
                Observation::UnexpectedExecution => ProviderFailureKind::WrongInvocation,
            },
            Phase::Observation,
        ),
        ProviderError::Delivery(delivery) => (
            match delivery {
                events::EventDeliveryError::Observation(observation) => {
                    return configuration_failure(
                        &ProviderError::Observation(observation.clone()),
                        Phase::Observation,
                    );
                }
                events::EventDeliveryError::Closed => ProviderFailureKind::Transport,
                events::EventDeliveryError::OwnershipMismatch { .. } => {
                    ProviderFailureKind::WrongInvocation
                }
                events::EventDeliveryError::InvalidTransportData
                | events::EventDeliveryError::IncompleteTransfer { .. } => {
                    ProviderFailureKind::Protocol
                }
                events::EventDeliveryError::Empty => ProviderFailureKind::Runtime,
            },
            Phase::Observation,
        ),
        ProviderError::Contract(_) => (ProviderFailureKind::Protocol, fallback_phase),
        ProviderError::Unsupported(_) => (ProviderFailureKind::Policy, fallback_phase),
        ProviderError::NotConsumed => (ProviderFailureKind::Rejected, fallback_phase),
        ProviderError::MutationUnconfirmed => (ProviderFailureKind::Unknown, Phase::Dispatch),
        ProviderError::Cancelled | ProviderError::Interrupted => {
            (ProviderFailureKind::Cancelled, fallback_phase)
        }
        ProviderError::Retryable(_) => (ProviderFailureKind::Runtime, fallback_phase),
    };
    ProviderFailure::new(ProviderOperation::ThreadConfigure, kind)
        .at_phase(phase, forge_provider_api::FailureDisposition::Invalidated)
}

/// Revoke local authority before publishing fatal idle-observer loss and retain its first native cause.
async fn invalidate_background_observer(
    session: &CodexBinding,
    error: ProviderError,
    observation: forge_provider_api::ObservationFailure,
) -> ProviderError {
    session.invalidated.store(true, Ordering::Release);
    session.fenced.store(true, Ordering::Release);
    let mut cause = session.close_failure.lock().await;
    if cause.is_none() {
        *cause = Some(error.clone());
    }
    drop(cause);
    let failure = match &error {
        ProviderError::Failure { failure, .. } => *failure,
        _ => ProviderFailure::new(
            ProviderOperation::TurnStart,
            match observation {
                forge_provider_api::ObservationFailure::Protocol => ProviderFailureKind::Protocol,
                forge_provider_api::ObservationFailure::OwnershipConflict => {
                    ProviderFailureKind::ResourceConflict
                }
                forge_provider_api::ObservationFailure::UnexpectedExecution => {
                    ProviderFailureKind::WrongInvocation
                }
                forge_provider_api::ObservationFailure::Overflow
                | forge_provider_api::ObservationFailure::Disconnected => {
                    ProviderFailureKind::Transport
                }
                forge_provider_api::ObservationFailure::LifecycleUnavailable => {
                    ProviderFailureKind::Runtime
                }
            },
        )
        .at_phase(
            forge_provider_api::ProviderPhase::Observation,
            forge_provider_api::FailureDisposition::Invalidated,
        ),
    };
    session.sink.unavailable_because(failure, observation).await;
    error
}

/// Join the exact native worker and publish collection evidence once after its terminal observations.
async fn collect_invocation(
    session: Arc<CodexBinding>,
    scope: forge_provider_api::InvocationScope,
    task: Arc<forge_provider_runtime::turn_runner::RetainedTurn>,
) -> Result<(), ProviderError> {
    let result = task.join().await;
    if let Some(Ok(native)) = task.native_result().await {
        session
            .native_results
            .lock()
            .await
            .entry(scope.clone())
            .or_insert(native);
    }
    let _settlement = session.settlement_lock.lock().await;
    if let Some(retained) = session.settlements.lock().await.get(&scope) {
        return collection_result(
            &session,
            retained.as_ref().map(|_| ()).map_err(Clone::clone),
        );
    }
    let result = result.map(|completed| CollectedInvocation {
        address: forge_provider_api::TurnAddress {
            scope: scope.clone(),
            thread_id: scope.thread_id.clone(),
            turn_id: scope
                .turn_id()
                .expect("admitted invocation has checked turn identity"),
        },
        completed,
        watermark: session.sink.watermark(),
    });
    if result.is_err() {
        session.fenced.store(true, Ordering::Release);
    }
    session
        .settlements
        .lock()
        .await
        .insert(scope.clone(), result.clone());
    let mut active = session.active.lock().await;
    if active
        .as_ref()
        .is_some_and(|execution| execution.scope == scope)
    {
        active.take();
    }
    collection_result(&session, result.map(|_| ()))
}

fn collection_result(
    session: &CodexBinding,
    result: Result<(), ProviderError>,
) -> Result<(), ProviderError> {
    if session.forced.load(Ordering::Acquire)
        && result
            .as_ref()
            .is_err_and(|error| error.is_clean_cancellation())
    {
        return Ok(());
    }
    result
}

/// Collect replaced transports and profiles without dropping resources whose cleanup failed.
async fn collect_retired(session: &CodexBinding) -> Result<(), ProviderError> {
    let mut errors = Vec::new();
    let mut rpcs = session.retired_rpcs.lock().await;
    let mut retained_rpcs = Vec::new();
    for rpc in rpcs.drain(..) {
        if let Err(error) = rpc.close().await {
            errors.push(error);
            retained_rpcs.push(rpc);
        }
    }
    *rpcs = retained_rpcs;
    drop(rpcs);
    let mut profiles = session.retired_profiles.lock().await;
    let mut retained_profiles = Vec::new();
    for mut profile in profiles.drain(..) {
        if let Err(error) = profile.close() {
            errors.push(error.into_provider_error(ProviderOperation::ThreadConfigure));
            retained_profiles.push(profile);
        }
    }
    *profiles = retained_profiles;
    combine_errors(errors)
}

/// Report whether Codex registered the root turn named by one `turn/interrupt` request.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum NativeInterrupt {
    /// Codex accepted the interrupt, or no root turn was named.
    Delivered,
    /// Codex positively rejected the interrupt because it had no matching active turn.
    NotActive,
}

/// Interrupt the native foreground and descendants while retaining independent terminal identities.
async fn interrupt_native(
    session: &CodexBinding,
    thread_id: &str,
    turn_id: Option<&NativeTurnId>,
    descendants: &super::descendants::DescendantTracker,
) -> Result<NativeInterrupt, ProviderError> {
    let mut errors = Vec::new();
    let mut root = NativeInterrupt::Delivered;
    if let Some(turn_id) = turn_id
        && let Err(error) = session
            .rpc
            .lock()
            .await
            .request(
                "turn/interrupt",
                requests::Interrupt {
                    thread_id,
                    turn_id: turn_id.as_str(),
                },
                ProviderOperation::TurnInterrupt,
            )
            .await
    {
        if interrupt_found_no_active_turn(&error) {
            root = NativeInterrupt::NotActive;
        } else {
            errors.push(error);
        }
    }
    for (thread_id, turn_id) in descendants.active_turns() {
        if let Some(turn_id) = turn_id
            && let Err(error) = session
                .rpc
                .lock()
                .await
                .request(
                    "turn/interrupt",
                    requests::Interrupt {
                        thread_id: &thread_id,
                        turn_id: &turn_id,
                    },
                    ProviderOperation::TurnInterrupt,
                )
                .await
            && !interrupt_found_no_active_turn(&error)
        {
            errors.push(error);
        }
    }
    combine_errors(errors).map(|()| root)
}

/// Get whether Codex positively rejected `turn/interrupt` because it had no matching active turn.
///
/// Codex answers an interrupt with an invalid-request error, leaving the thread unchanged, in
/// two windows: after acknowledging `turn/start` but before registering the turn, and after the
/// turn finished natively. Neither window leaves native work for the interrupt to stop.
fn interrupt_found_no_active_turn(error: &ProviderError) -> bool {
    matches!(error, ProviderError::Failure { failure, .. } if failure.kind() == ProviderFailureKind::Rejected && failure.disposition() == forge_provider_api::FailureDisposition::Unchanged)
}

/// Record one root interrupt attempt for the turn driver.
///
/// Codex rejects an interrupt while the turn is not yet interruptible: before `turn/started`,
/// and briefly after it. The driver therefore retries on each later root notification. If the
/// turn instead ended natively, its own `turn/completed` notification ends the retries.
fn record_interrupt_attempt(
    attempt: Result<NativeInterrupt, ProviderError>,
    retry_pending: &mut bool,
    errors: &mut Vec<ProviderError>,
) {
    match attempt {
        Ok(NativeInterrupt::Delivered) => {}
        Ok(NativeInterrupt::NotActive) => *retry_pending = true,
        Err(error) => errors.push(error),
    }
}

/// Initialize and validate every native connection before exposing it to callers.
async fn initialize_connection(
    rpc: &NativeRpc,
    command: &[String],
    operation: ProviderOperation,
) -> Result<forge_provider_api::version::ValidatedRuntime, ProviderError> {
    let started = std::time::Instant::now();
    tracing::info!(target: "forge::provider", event_name = "provider.startup.started",
        provider = "codex", phase = "initialize");
    let result = async {
        let initialized = rpc
            .request("initialize", requests::Initialize::FORGE, operation)
            .await?;
        #[derive(Deserialize)]
        #[serde(rename_all = "camelCase")]
        struct Initialization<'a> {
            user_agent: &'a str,
        }
        let reported = Initialization::deserialize(&initialized)
            .ok()
            .map(|reply| reply.user_agent)
            .and_then(|agent| agent.split_whitespace().next())
            .and_then(|product| product.split_once('/').map(|(_, version)| version));
        let requirement = forge_provider_api::version::RuntimeRequirement::new(
            crate::REGISTRATION.identity(),
            command
                .first()
                .map(PathBuf::from)
                .unwrap_or_else(|| "app-server".into()),
            semver::Version::new(0, 164, 0),
        );
        let validated = requirement.validate(reported)?;
        rpc.notify("initialized", ()).await?;
        Ok(validated)
    }
    .await;
    tracing::info!(target: "forge::provider", event_name = "provider.startup.phase",
        provider = "codex", phase = "initialize", success = result.is_ok(),
        elapsed_ms = started.elapsed().as_secs_f64() * 1000.0);
    result
}

/// Get the adapter's capabilities independently of the installed CLI version.
fn codex_capabilities() -> forge_provider_api::capability::CapabilityManifest {
    forge_provider_api::capability::CapabilityManifest::from_descriptor(
        super::REGISTRATION.registration().descriptor(),
    )
}

/// Attach the validated runtime version without withdrawing adapter capabilities.
fn negotiated_capabilities(
    runtime: &forge_provider_api::version::ValidatedRuntime,
) -> forge_provider_api::capability::CapabilityManifest {
    let mut capabilities = codex_capabilities();
    capabilities.provider_version = Some(runtime.version().to_string());
    capabilities
}

#[derive(Deserialize, Default)]
struct NativeNotice<'a> {
    method: Option<&'a str>,
    #[serde(default, deserialize_with = "callback_id")]
    id: Option<Value>,
    #[serde(borrow)]
    params: Option<NoticeParameters<'a>>,
}

fn callback_id<'de, D: serde::Deserializer<'de>>(input: D) -> Result<Option<Value>, D::Error> {
    Value::deserialize(input).map(Some)
}

#[derive(Deserialize, Default)]
#[serde(rename_all = "camelCase")]
struct NoticeParameters<'a> {
    thread_id: Option<&'a str>,
    turn_id: Option<&'a str>,
    item_id: Option<&'a str>,
    #[serde(borrow)]
    turn: Option<NoticeTurn<'a>>,
}

#[derive(Deserialize)]
struct NoticeTurn<'a> {
    id: Option<&'a str>,
}

impl<'a> NoticeParameters<'a> {
    fn turn_id(&self) -> Option<&'a str> {
        self.turn.as_ref().and_then(|turn| turn.id).or(self.turn_id)
    }
}

#[derive(Deserialize)]
struct CompletionNotice<'a> {
    #[serde(borrow)]
    params: CompletionParameters<'a>,
}

#[derive(Deserialize)]
struct CompletionParameters<'a> {
    #[serde(borrow)]
    turn: Option<TurnCompletion<'a>>,
    #[serde(borrow)]
    error: Option<crate::retry::Failure<'a>>,
}

#[derive(Deserialize)]
struct TurnCompletion<'a> {
    #[serde(borrow)]
    error: Option<crate::retry::Failure<'a>>,
}

#[derive(Default)]
struct Completion {
    message: Option<String>,
    category: Option<forge_provider_api::retry::RetryCategory>,
}

impl CompletionNotice<'_> {
    fn into_completion(self) -> Completion {
        let error = self
            .params
            .turn
            .map_or(self.params.error, |turn| turn.error);
        Completion {
            message: error
                .as_ref()
                .and_then(|error| error.message)
                .map(str::to_owned),
            category: error.as_ref().and_then(crate::retry::transient_category),
        }
    }
}

#[derive(Deserialize)]
struct ThreadHistory<'a> {
    #[serde(borrow)]
    thread: LoggedThread<'a>,
}

#[derive(Deserialize)]
struct LoggedThread<'a> {
    id: Option<&'a str>,
    #[serde(borrow)]
    turns: Vec<LoggedTurn<'a>>,
}

#[derive(Deserialize)]
struct LoggedTurn<'a> {
    id: Option<&'a str>,
    status: Option<&'a str>,
    #[serde(borrow)]
    items: Option<Vec<LoggedItem<'a>>>,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct LoggedItem<'a> {
    r#type: Option<&'a str>,
    client_id: Option<&'a str>,
}

/// Check that a whole-turn rollback removes exactly one identified cancelled host input.
fn retractable_turn(
    turn: &LoggedTurn<'_>,
    request: &forge_provider_api::InputRetractRequest,
) -> bool {
    if turn.id != Some(request.boundary.as_str())
        || !matches!(turn.status, Some("interrupted" | "cancelled"))
    {
        return false;
    }
    let Some(items) = &turn.items else {
        return false;
    };
    let inputs = items
        .iter()
        .filter(|item| item.r#type == Some("userMessage"))
        .collect::<Vec<_>>();
    // Codex records the user message only once the turn begins sampling, so an interrupt
    // before then leaves the turn without one. The rollback authorization already proved that
    // this submission was the turn's only input, and Harness requests retraction only while
    // the turn showed no model work, so such a turn holds nothing the revert could lose.
    match inputs.as_slice() {
        [] => true,
        [input] => {
            input.client_id
                == Some(native_input_id(&request.submission_id, &request.attempt_id).as_str())
        }
        _ => false,
    }
}

/// Collect terminal publication without cancelling a native turn that is still running.
async fn collect_settled_execution(session: &Arc<CodexBinding>) -> Result<(), ProviderError> {
    let retained = {
        let active = session.active.lock().await;
        active.as_ref().and_then(|execution| {
            execution
                .task
                .as_ref()
                .filter(|task| task.is_finished() || execution.turn_updates.borrow().is_none())
                .map(|task| (execution.scope.clone(), task.clone()))
        })
    };
    if let Some((scope, task)) = retained {
        collect_invocation(session.clone(), scope, task).await?;
    }
    Ok(())
}

#[derive(Deserialize)]
struct TerminalTermination {
    terminated: bool,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct TerminalPage {
    data: Vec<TerminalEntry>,
    #[serde(default, deserialize_with = "terminal_field")]
    next_cursor: Option<String>,
}

// A malformed entry still occupies its place in the inventory. Display reports its
// missing identity, while cleanup only acts on rows with a known tool item.
#[derive(Deserialize)]
#[serde(transparent)]
struct TerminalEntry(#[serde(deserialize_with = "terminal_field")] Option<CodexTerminal>);

#[derive(Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
struct CodexTerminal {
    #[serde(deserialize_with = "terminal_field")]
    item_id: Option<String>,
    #[serde(deserialize_with = "terminal_field")]
    process_id: Option<String>,
    #[serde(deserialize_with = "terminal_field")]
    command: Option<String>,
}

// The RPC response is an in-memory value, so one invalid field cannot consume a sibling.
fn terminal_field<'de, D: serde::Deserializer<'de>, T: Deserialize<'de>>(
    input: D,
) -> Result<Option<T>, D::Error> {
    Ok(T::deserialize(input).ok())
}

impl TerminalPage {
    fn rows(self) -> impl Iterator<Item = CodexTerminal> {
        self.data
            .into_iter()
            .map(|entry| entry.0.unwrap_or_default())
    }
}

/// Read one binding inventory under the same admission guard used by configuration changes.
async fn read_binding_terminals(
    session: &Arc<CodexBinding>,
) -> Result<forge_provider_api::terminal::TerminalInventory, ProviderError> {
    // Rollback fences are provisional while the lifecycle owner holds admission.
    // Observe the resulting binding, never that intermediate fenced state.
    let _admission = session.admission.lock().await;
    super::operations::check()?;
    if session.is_fenced() {
        return Err(failure(
            ProviderOperation::TerminalList,
            ProviderFailureKind::BindingClosed,
        ));
    }
    let observation = session.observations.clone().read_owned().await;
    if *observation {
        return Err(failure(
            ProviderOperation::TerminalList,
            ProviderFailureKind::SessionMissing,
        ));
    }
    let waited = session
        .normalization
        .lock()
        .await
        .thread_foreground_command_items(session.history_id().as_str());
    async {
        let _observation = observation;
        let thread_id = session.history_id();
        let mut cursor = None::<String>;
        let mut seen = std::collections::HashSet::new();
        let mut terminal = Vec::new();
        loop {
            let page = session
                .rpc
                .lock()
                .await
                .request(
                    "thread/backgroundTerminals/list",
                    requests::Terminals {
                        thread_id: thread_id.as_str(),
                        limit: 100,
                        cursor: cursor.as_deref(),
                    },
                    ProviderOperation::TerminalList,
                )
                .await?;
            let page = TerminalPage::deserialize(&page).map_err(|_| {
                forge_provider_api::ProviderFailure::terminal_inventory(
                    ProviderOperation::TerminalList,
                    forge_provider_api::terminal::TerminalInventoryError::MissingInventory,
                )
            })?;
            let rows = page.data.iter().filter_map(|entry| {
                let row = entry.0.as_ref();
                if row
                    .and_then(|row| row.item_id.as_ref())
                    .is_some_and(|item| waited.contains(item))
                {
                    return None;
                }
                Some(forge_provider_runtime::terminal::TerminalRow {
                    id: row.and_then(|row| row.process_id.as_deref()),
                    command: row.and_then(|row| row.command.as_deref()),
                })
            });
            let parsed =
                forge_provider_runtime::terminal::parse_snapshot(rows).map_err(|error| {
                    forge_provider_api::ProviderFailure::terminal_inventory(
                        ProviderOperation::TerminalList,
                        error,
                    )
                })?;
            for mut row in parsed.terminal {
                row.id = forge_provider_api::terminal::TerminalId::new(
                    serde_json::to_string(&[session.binding.id.as_str(), row.id.as_str()])
                        .map_err(|_| {
                            failure(
                                ProviderOperation::TerminalList,
                                ProviderFailureKind::Protocol,
                            )
                        })?,
                )?;
                terminal.push(row);
            }
            let Some(next) = page.next_cursor.as_deref() else {
                break;
            };
            if !seen.insert(next.to_owned()) {
                return Err(failure(
                    ProviderOperation::TerminalList,
                    ProviderFailureKind::Protocol,
                ));
            }
            cursor = Some(next.to_owned());
        }
        Ok(forge_provider_api::terminal::TerminalInventory::observed(
            terminal,
        ))
    }
    .await
}

/// Retain event-driven terminal observation independently of foreground consumption.
fn start_terminal_observer(session: &Arc<CodexBinding>) -> tokio::task::JoinHandle<()> {
    let weak = Arc::downgrade(session);
    let rpc = session.rpc.clone();
    tokio::spawn(async move {
        let mut replacements = rpc.replacements();
        let mut changes = rpc.lock().await.terminal_changes();
        let mut previous = None;
        loop {
            changes.borrow_and_update();
            let Some(session) = weak.upgrade() else {
                return;
            };
            if session.closing.load(Ordering::Acquire) {
                return;
            }
            match read_binding_terminals(&session).await {
                Ok(snapshot) => {
                    if previous.as_ref() != Some(&snapshot) {
                        if session
                            .sink
                            .activity_writer()
                            .send_wait(AdapterActivity::Thread {
                                thread_id: session.owner.clone(),
                                event: forge_provider_api::ThreadEvent::TerminalsUpdated(Ok(
                                    snapshot.clone(),
                                )),
                            })
                            .await
                            .is_err()
                        {
                            return;
                        }
                        previous = Some(snapshot);
                    }
                }
                Err(error) => {
                    if session.closing.load(Ordering::Acquire) {
                        return;
                    }
                    previous = None;
                    let failure = match error {
                        ProviderError::Failure { failure, .. } => failure,
                        _ => ProviderFailure::new(
                            ProviderOperation::TerminalList,
                            ProviderFailureKind::Runtime,
                        )
                        .at_phase(
                            forge_provider_api::ProviderPhase::Observation,
                            forge_provider_api::FailureDisposition::Unchanged,
                        ),
                    };
                    if session
                        .sink
                        .activity_writer()
                        .send_wait(AdapterActivity::Thread {
                            thread_id: session.owner.clone(),
                            event: forge_provider_api::ThreadEvent::TerminalsUpdated(Err(failure)),
                        })
                        .await
                        .is_err()
                    {
                        return;
                    }
                }
            }
            drop(session);
            tokio::select! {
                result = changes.changed() => if result.is_err() { return; },
                result = replacements.changed() => {
                    if result.is_err() { return; }
                    changes = rpc.lock().await.terminal_changes();
                }
            }
        }
    })
}

/// Unsubscribe the exact native writer and prove it finished before another runtime resumes its history.
/// The source's ordered notification reader remains untouched throughout this read-only verification.
async fn release_temporary_thread(
    runtime: &CodexRuntime,
    rpc: &NativeRpc,
    thread: &forge_provider_api::ProviderSessionId,
) -> Result<(), ProviderError> {
    if runtime.owns_connection(rpc).await.map_err(|_| {
        failure(
            ProviderOperation::ThreadClose,
            ProviderFailureKind::Transport,
        )
    })? {
        release_native_thread_writer(rpc, thread, ProviderOperation::ThreadClose).await?;
    }
    Ok(())
}

async fn release_native_thread_writer(
    rpc: &NativeRpc,
    target: &forge_provider_api::ProviderSessionId,
    operation: ProviderOperation,
) -> Result<(), ProviderError> {
    let uncertain = |kind| {
        ProviderError::from(ProviderFailure::new(operation, kind).at_phase(
            forge_provider_api::ProviderPhase::Collection,
            forge_provider_api::FailureDisposition::Uncertain,
        ))
    };
    let release = async {
        let mut closed = rpc.closed_threads();
        let prior_close = closed.borrow_and_update().get(target).copied();
        let response = rpc
            .request(
                "thread/unsubscribe",
                requests::Thread {
                    thread_id: target.as_str(),
                },
                operation,
            )
            .await?;
        #[derive(Deserialize)]
        struct UnsubscribeReply<'a> {
            status: &'a str,
        }
        if !matches!(
            UnsubscribeReply::deserialize(&response)
                .ok()
                .map(|reply| reply.status),
            Some("unsubscribed" | "notSubscribed" | "notLoaded")
        ) {
            return Err(uncertain(ProviderFailureKind::Protocol));
        }
        let mut cursor = None::<String>;
        let mut seen = std::collections::HashSet::new();
        let loaded = loop {
            let page = rpc
                .request(
                    "thread/loaded/list",
                    requests::Page {
                        limit: 100,
                        cursor: cursor.as_deref(),
                    },
                    operation,
                )
                .await?;
            #[derive(Deserialize)]
            #[serde(rename_all = "camelCase")]
            struct LoadedThreads<'a> {
                #[serde(borrow)]
                data: Vec<&'a str>,
                next_cursor: Option<&'a str>,
            }
            let page = LoadedThreads::deserialize(&page)
                .map_err(|_| uncertain(ProviderFailureKind::Protocol))?;
            if page.data.contains(&target.as_str()) {
                break true;
            }
            let Some(next) = page.next_cursor else {
                break false;
            };
            if next.is_empty() || !seen.insert(next.to_owned()) {
                return Err(uncertain(ProviderFailureKind::Protocol));
            }
            cursor = Some(next.to_owned());
        };
        if !loaded {
            return Ok(());
        }
        loop {
            if closed.borrow_and_update().get(target).copied() != prior_close {
                return Ok(());
            }
            closed
                .changed()
                .await
                .map_err(|_| uncertain(ProviderFailureKind::Transport))?;
        }
    };
    match super::operations::current() {
        Some(context) => tokio::select! {
            result = release => result,
            reason = context.context.interrupted() => Err(reason.failure(
                operation,
                forge_provider_api::ProviderPhase::Collection,
                forge_provider_api::FailureDisposition::Uncertain,
            )),
        },
        None => release.await,
    }
}

/// Run native compaction while admission and notification consumption are exclusively owned.
async fn compact_session(
    session: &Arc<CodexBinding>,
    operation_id: &forge_provider_api::OperationId,
    request: forge_provider_api::CompactionRequest,
) -> Result<forge_provider_api::Compaction, ProviderError> {
    session
        .normalization
        .lock()
        .await
        .bind(Some(request.scope.clone()));
    let result = observe_compaction(session, operation_id).await;
    // Release the operation scope so later provider-initiated compaction keeps its native
    // identity and automatic provenance instead of inheriting this host attempt.
    session
        .normalization
        .lock()
        .await
        .bind(None::<forge_provider_api::EventScope>);
    result
}

/// Dispatch native compaction and read its notifications until the thread reports a terminal state.
async fn observe_compaction(
    session: &Arc<CodexBinding>,
    operation_id: &forge_provider_api::OperationId,
) -> Result<forge_provider_api::Compaction, ProviderError> {
    let thread_id = session.history_id();
    session
        .rpc
        .lock()
        .await
        .request(
            "thread/compact/start",
            requests::Thread {
                thread_id: thread_id.as_str(),
            },
            ProviderOperation::ThreadCompact,
        )
        .await?;
    loop {
        let mut message = session.rpc.lock().await.receive().await?;
        session.mcp_context.lock().await.normalize(&mut message);
        let mut output = super::normalization::CodexOutput::default();
        session
            .normalization
            .lock()
            .await
            .normalize(&message, &mut output, None, &session.workspace)
            .await
            .map_err(|_| {
                failure(
                    ProviderOperation::ThreadCompact,
                    ProviderFailureKind::Protocol,
                )
            })?;
        let mut completed = None;
        for event in output.event {
            match &event {
                AdapterActivity::Thread {
                    event:
                        forge_provider_api::ThreadEvent::CompactionUpdated {
                            compaction: update, ..
                        },
                    ..
                } if update.thread_id == session.owner.clone().as_str()
                    && update.state != forge_provider_api::compaction::CompactionState::Running =>
                {
                    completed = Some(update.as_ref().clone());
                }
                // Codex reports a failed compaction turn as an error on that turn, which
                // the normalizer lifts to the thread because the operation owns no turn.
                AdapterActivity::Thread {
                    thread_id,
                    event: forge_provider_api::ThreadEvent::Error { error, .. },
                } if thread_id == &session.owner.clone() => {
                    completed = Some(failed_compaction(session, operation_id, error));
                }
                _ => {}
            }
            publish_event(session, event).await?;
        }
        if let Some(compaction) = completed {
            return Ok(compaction);
        }
    }
}

/// Create the terminal failure record for a host compaction attempt from a native thread error.
fn failed_compaction(
    session: &CodexBinding,
    operation_id: &forge_provider_api::OperationId,
    error: &ProviderFailure,
) -> forge_provider_api::Compaction {
    forge_provider_api::Compaction {
        id: operation_id.as_str().to_owned(),
        thread_id: session.owner.clone().as_str().to_owned(),
        state: forge_provider_api::compaction::CompactionState::Failed,
        manual: true,
        started_at_ms: None,
        completed_at_ms: None,
        result: forge_provider_api::compaction::CompactionResult {
            error: Some(ProviderFailure::new(
                ProviderOperation::ThreadCompact,
                error.kind(),
            )),
            ..Default::default()
        },
    }
}

async fn collect_finished_execution(session: &Arc<CodexBinding>) -> Result<(), ProviderError> {
    let retained = {
        let active = session.active.lock().await;
        active.as_ref().and_then(|execution| {
            execution
                .task
                .as_ref()
                .filter(|task| task.is_finished())
                .map(|task| (execution.scope.clone(), task.clone()))
        })
    };
    if let Some((scope, task)) = retained {
        collect_invocation(session.clone(), scope, task).await?;
    }
    Ok(())
}

async fn record_receipt_failure(
    receipt: Arc<dyn forge_provider_api::submission::InputReceipt>,
    primary: ProviderError,
) -> ProviderError {
    match receipt.record_failure(primary.clone()).await {
        Ok(()) => primary,
        Err(cleanup) => ProviderError::Combined {
            primary: Box::new(primary),
            secondary: vec![cleanup],
        },
    }
}

async fn fence_unobserved_acceptance(
    session: &CodexBinding,
    _request: &PromptRequest,
    turn_id: Option<&str>,
    primary: ProviderError,
) -> ProviderError {
    let mut errors = vec![primary];
    if let Some(turn_id) = turn_id {
        let thread_id = session.history_id();
        if let Err(error) = session
            .rpc
            .lock()
            .await
            .request(
                "turn/interrupt",
                requests::Interrupt {
                    thread_id: thread_id.as_str(),
                    turn_id,
                },
                ProviderOperation::TurnInterrupt,
            )
            .await
        {
            errors.push(error);
        }
    }
    session.fenced.store(true, Ordering::Release);
    if let Some(execution) = session.active.lock().await.as_mut() {
        execution.turn_updates.send_replace(None);
    }
    session.sink.fail(events::EventDeliveryError::Observation(
        forge_provider_api::lifecycle::ObservationFailure::Disconnected,
    ));
    let mut errors = errors.into_iter();
    let primary = errors
        .next()
        .unwrap_or_else(|| failure(ProviderOperation::TurnStart, ProviderFailureKind::Unknown));
    let secondary = errors.collect::<Vec<_>>();
    if secondary.is_empty() {
        primary
    } else {
        ProviderError::Combined {
            primary: Box::new(primary),
            secondary,
        }
    }
}

/// Own the native reader, cancellation input, and retained collection proof for one turn.
struct NativeTurnObservation {
    session: Arc<CodexBinding>,
    request: Arc<PromptRequest>,
    address: forge_provider_api::TurnAddress,
    native_address: NativeTurnAddress,
    submissions: Arc<Mutex<Vec<forge_provider_api::CoveredInput>>>,
    cancel: mpsc::UnboundedReceiver<()>,
    initial_messages: Vec<Value>,
    retained_cleanup: Arc<Mutex<Vec<ProviderError>>>,
}

/// Observe the exact native turn through its retained terminal and collection boundaries.
async fn observe_execution(
    observation: NativeTurnObservation,
) -> Result<forge_provider_api::TurnResult, ProviderError> {
    let NativeTurnObservation {
        session,
        request,
        address,
        native_address,
        submissions,
        mut cancel,
        initial_messages,
        retained_cleanup,
    } = observation;
    let mut cancelled = false;
    // Codex acknowledges `turn/start` before its thread state registers the active turn and
    // rejects an interrupt in that window with "no active turn to interrupt". The driver
    // retries such a rejected interrupt once the root `turn/started` notification arrives.
    let mut parent_started = false;
    let mut retry_interrupt_on_start = false;
    let mut native_cleanup_failed = false;
    let mut cleanup_errors = Vec::new();
    let mut descendants = super::descendants::DescendantTracker::default();
    let mut parent_terminal = None::<Completion>;
    let mut root_completion = None;
    let mut active_parent_turn = Some(native_address.turn_id.clone());
    let mut queued = std::mem::take(&mut *session.pending_messages.lock().await);
    queued.extend(initial_messages);
    let mut initial_messages = queued.into_iter();
    let result = loop {
        let native = if let Some(message) = initial_messages.next() {
            Ok(message)
        } else {
            tokio::select! {
                signal = cancel.recv(), if !cancelled => {
                    if signal.is_some() {
                        cancelled = true;
                        let mut errors = Vec::new();
                        record_interrupt_attempt(interrupt_native(&session, &native_address.thread_id, active_parent_turn.as_ref(), &descendants).await, &mut retry_interrupt_on_start, &mut errors);
                        if !errors.is_empty() { native_cleanup_failed = true; cleanup_errors.extend(errors); }
                    }
                    continue;
                }
                message = async { session.rpc.lock().await.receive().await } => message,
            }
        };
        let mut message = match native {
            Ok(message) => message,
            Err(error) => {
                return Err(lose_observation(
                    &session,
                    &request,
                    &native_address,
                    &descendants,
                    error,
                    forge_provider_api::lifecycle::ObservationFailure::Disconnected,
                )
                .await);
            }
        };
        session.mcp_context.lock().await.normalize(&mut message);
        let NativeNotice { method, id, params } =
            NativeNotice::deserialize(&message).unwrap_or_default();
        let params = params.unwrap_or_default();
        if method.is_some_and(|method| method.eq_ignore_ascii_case("error")) {
            let result = async {
                let events = session
                    .normalization
                    .lock()
                    .await
                    .normalize_retained(&message, &session.workspace)
                    .await
                    .map_err(|_| {
                        failure(ProviderOperation::TurnStart, ProviderFailureKind::Protocol)
                    })?
                    .unwrap_or_default();
                for event in events {
                    publish_event(&session, event).await?;
                }
                Ok::<(), ProviderError>(())
            }
            .await;
            if let Err(error) = result {
                return Err(lose_observation(
                    &session,
                    &request,
                    &native_address,
                    &descendants,
                    error,
                    forge_provider_api::ObservationFailure::Protocol,
                )
                .await);
            }
            continue;
        }
        descendants.observe(&message, &native_address.thread_id);
        session.approval_context.observe(&message);
        if method.is_some()
            && let Some(callback_id) = id
        {
            if cancelled || session.is_fenced() {
                session
                    .rpc
                    .lock()
                    .await
                    .reject_request(&callback_id)
                    .await?;
                continue;
            }
            let request_thread = params.thread_id;
            if request_thread.is_some_and(|thread| thread != native_address.thread_id) {
                session
                    .rpc
                    .lock()
                    .await
                    .reject_request(&callback_id)
                    .await?;
                continue;
            }

            let handled = tokio::select! {
                biased;
                signal = cancel.recv(), if !cancelled => {
                    if signal.is_some() {
                        cancelled = true;
                        let mut errors = Vec::new();
                        if let Err(error) = session.rpc.lock().await.reject_request(&callback_id).await { errors.push(error); }
                        record_interrupt_attempt(interrupt_native(&session, &native_address.thread_id, active_parent_turn.as_ref(), &descendants).await, &mut retry_interrupt_on_start, &mut errors);
                        if !errors.is_empty() { native_cleanup_failed = true; cleanup_errors.extend(errors); }
                    }
                    Ok(())
                }
                handled = handle_native_request(&session, &request, message) => handled,
            };
            if let Err(error) = handled {
                return Err(lose_observation(
                    &session,
                    &request,
                    &native_address,
                    &descendants,
                    error,
                    forge_provider_api::lifecycle::ObservationFailure::Protocol,
                )
                .await);
            }
            continue;
        }
        let terminal = if params.thread_id == Some(native_address.thread_id.as_str())
            && method == Some("turn/completed")
            && params.turn_id().map(NativeTurnId::new).transpose()? == active_parent_turn
        {
            Some(
                CompletionNotice::deserialize(&message)
                    .map(CompletionNotice::into_completion)
                    .unwrap_or_default(),
            )
        } else {
            None
        };
        let Some(thread_id) = params.thread_id else {
            continue;
        };
        if thread_id != native_address.thread_id {
            continue;
        }
        match method {
            Some("turn/started") => {
                if let Some(turn_id) = params.turn_id() {
                    if turn_id != native_address.turn_id.as_str() {
                        return Err(lose_observation(
                            &session,
                            &request,
                            &native_address,
                            &descendants,
                            failure(ProviderOperation::TurnStart, ProviderFailureKind::Protocol),
                            forge_provider_api::lifecycle::ObservationFailure::UnexpectedExecution,
                        )
                        .await);
                    }
                    active_parent_turn = Some(NativeTurnId::new(turn_id)?);
                    if let Some(execution) = session.active.lock().await.as_mut() {
                        execution.native_turn_id = turn_id.to_owned();
                        execution
                            .turn_updates
                            .send_replace(Some(turn_id.to_owned()));
                    }
                    parent_started = true;
                }
            }
            Some("turn/completed") => {
                let completed_id = params.turn_id().map(NativeTurnId::new).transpose()?;
                if active_parent_turn.is_some() && active_parent_turn == completed_id {
                    active_parent_turn = None;
                }
            }
            _ => {}
        }
        // Codex announces `turn/started` slightly before the turn accepts interrupts, so a
        // rejected interrupt is retried on each later root notification until it is delivered
        // or the turn completes on its own.
        if parent_started
            && active_parent_turn.is_some()
            && std::mem::take(&mut retry_interrupt_on_start)
        {
            let mut errors = Vec::new();
            record_interrupt_attempt(
                interrupt_native(
                    &session,
                    &native_address.thread_id,
                    active_parent_turn.as_ref(),
                    &descendants,
                )
                .await,
                &mut retry_interrupt_on_start,
                &mut errors,
            );
            if !errors.is_empty() {
                native_cleanup_failed = true;
                cleanup_errors.extend(errors);
            }
        }
        let mut output = super::normalization::CodexOutput::default();
        let mut normalization = session.normalization.lock().await;
        if let Err(_error) = normalization
            .normalize(&message, &mut output, None, &session.workspace)
            .await
        {
            drop(normalization);
            return Err(lose_observation(
                &session,
                &request,
                &native_address,
                &descendants,
                failure(ProviderOperation::TurnStart, ProviderFailureKind::Protocol),
                forge_provider_api::lifecycle::ObservationFailure::Protocol,
            )
            .await);
        }
        if let Some(observed) = normalization.terminal_evidence(&address) {
            root_completion = Some(observed);
        }
        drop(normalization);
        for event in output.event {
            if let Err(error) = publish_event(&session, event).await {
                return Err(lose_observation(
                    &session,
                    &request,
                    &native_address,
                    &descendants,
                    error,
                    forge_provider_api::lifecycle::ObservationFailure::Disconnected,
                )
                .await);
            }
        }
        if let Some(terminal) = terminal {
            parent_terminal.get_or_insert(terminal);
        }
        if active_parent_turn.is_none()
            && let Some(terminal) = parent_terminal.take()
        {
            break terminal;
        }
    };

    session.finish_first_turn();
    session
        .pending_messages
        .lock()
        .await
        .extend(initial_messages);
    if let Some(execution) = session.active.lock().await.as_mut() {
        execution.turn_updates.send_replace(None);
    }

    let covered_inputs = submissions.lock().await.clone();
    let (native_outcome, completed_at_ms) = match root_completion {
        Some(outcome) => outcome,
        None => {
            return Err(lose_observation(
                &session,
                &request,
                &native_address,
                &descendants,
                failure(ProviderOperation::TurnStart, ProviderFailureKind::Protocol),
                forge_provider_api::lifecycle::ObservationFailure::Protocol,
            )
            .await);
        }
    };
    let native_outcome = match native_outcome {
        forge_provider_api::turn::TurnOutcome::Failed { error, retry: _ } => {
            let category = result.category;
            let replay_sensitive = session.normalization.lock().await.replay_sensitive;
            let permitted = category.filter(|_| !replay_sensitive);
            let retry = match permitted {
                Some(_) => forge_provider_api::turn::RetryDecision::Allowed { retry_after: None },
                None => forge_provider_api::turn::RetryDecision::NotAllowed,
            };
            forge_provider_api::turn::TurnOutcome::Failed { error, retry }
        }
        outcome @ (forge_provider_api::turn::TurnOutcome::Completed { .. }
        | forge_provider_api::turn::TurnOutcome::Interrupted) => outcome,
    };
    if cancelled
        && matches!(
            native_outcome,
            forge_provider_api::turn::TurnOutcome::Interrupted
        )
        && covered_inputs.as_slice()
            == [forge_provider_api::CoveredInput::new(
                request.submission_id.clone(),
                request.attempt_id.clone(),
            )]
        && !native_cleanup_failed
    {
        *session.rollback.lock().await = Some(RollbackAuthorization {
            thread_id: native_address.thread_id.clone(),
            scope: request.scope.clone(),
            turn_id: native_address.turn_id.clone(),
            submission_id: request.submission_id.clone(),
            attempt_id: request.attempt_id.clone(),
        });
    }
    if native_cleanup_failed {
        retained_cleanup.lock().await.extend(cleanup_errors);
    }
    forge_provider_api::TurnResult::new(
        native_outcome,
        completed_at_ms,
        None,
        covered_inputs,
        session.normalization.lock().await.final_usage(&address),
        Some(
            forge_provider_api::CheckpointId::new(native_address.turn_id.as_str()).map_err(
                |_| failure(ProviderOperation::TurnStart, ProviderFailureKind::Protocol),
            )?,
        ),
    )
    .map(|turn| turn.with_failure_message(result.message))
    .map_err(|_| failure(ProviderOperation::TurnStart, ProviderFailureKind::Protocol))
}

async fn lose_observation(
    session: &CodexBinding,
    _request: &PromptRequest,
    native_address: &NativeTurnAddress,
    descendants: &super::descendants::DescendantTracker,
    primary: ProviderError,
    failure_kind: forge_provider_api::lifecycle::ObservationFailure,
) -> ProviderError {
    if session.forced.load(Ordering::Acquire)
        && matches!(
            &primary,
            ProviderError::Failure { failure, .. }
                if matches!(failure.kind(), ProviderFailureKind::Transport | ProviderFailureKind::BindingClosed)
        )
    {
        return ProviderError::Cancelled;
    }
    let failure_kind = if let ProviderError::Observation(observed) = &primary {
        observed.clone()
    } else {
        failure_kind
    };
    let mut errors = vec![primary];
    let mut active_turns = descendants.active_turns();
    active_turns.push((
        native_address.thread_id.clone(),
        Some(native_address.turn_id.as_str().to_owned()),
    ));
    for (thread_id, turn_id) in active_turns {
        if let Some(turn_id) = turn_id
            && let Err(error) = session
                .rpc
                .lock()
                .await
                .request(
                    "turn/interrupt",
                    requests::Interrupt {
                        thread_id: &thread_id,
                        turn_id: &turn_id,
                    },
                    ProviderOperation::TurnInterrupt,
                )
                .await
        {
            errors.push(error);
        }
    }
    if let Err(error) = stop_background_commands(session).await {
        errors.push(error);
    }

    session.fenced.store(true, Ordering::Release);
    if let Some(execution) = session.active.lock().await.as_mut() {
        execution.turn_updates.send_replace(None);
    }
    session
        .sink
        .fail(events::EventDeliveryError::Observation(failure_kind));
    combine_errors(errors).expect_err("observation loss always preserves a primary failure")
}

fn combine_errors(mut errors: Vec<ProviderError>) -> Result<(), ProviderError> {
    if errors.is_empty() {
        return Ok(());
    }
    let primary = errors.remove(0);
    if errors.is_empty() {
        Err(primary)
    } else {
        Err(ProviderError::Combined {
            primary: Box::new(primary),
            secondary: errors,
        })
    }
}

fn combine_primary(primary: ProviderError, secondary: ProviderError) -> ProviderError {
    ProviderError::Combined {
        primary: Box::new(primary),
        secondary: vec![secondary],
    }
}

/// Observe delayed accounting, thread errors, and identified background work while the binding is idle.
async fn start_background_reader(
    session: &Arc<CodexBinding>,
) -> Result<Option<tokio::sync::oneshot::Sender<()>>, ProviderError> {
    let mut slot = session.background_reader.lock().await;
    if let Some(reader) = slot.as_ref()
        && !reader.task.is_finished()
    {
        return Ok(None);
    }
    if let Some(reader) = slot.as_ref() {
        let result = reader.task.join().await;
        slot.take();
        result?;
    }
    let (cancel, mut cancelled) = mpsc::unbounded_channel();
    let (start, started) = tokio::sync::oneshot::channel();
    let retained = session.clone();
    let task = tokio::spawn(async move {
        tokio::select! {
            result = started => if result.is_err() { return Ok(()); },
            signal = cancelled.recv() => if signal.is_some() { return Ok(()); },
        }
        loop {
            let pending = retained.pending_messages.lock().await.pop_front();
            let received = match pending {
                Some(message) => Ok(message),
                None => tokio::select! {
                    signal = cancelled.recv() => if signal.is_some() { break; } else { continue; },
                    received = async { retained.rpc.lock().await.receive().await } => received,
                },
            };
            let mut message = match received {
                Ok(message) => message,
                Err(error) => {
                    let observation = match &error {
                        ProviderError::Observation(observation)
                        | ProviderError::Delivery(events::EventDeliveryError::Observation(
                            observation,
                        )) => observation.clone(),
                        ProviderError::Failure { failure: cause, .. }
                            if cause.kind() == ProviderFailureKind::Transport =>
                        {
                            forge_provider_api::ObservationFailure::Disconnected
                        }
                        ProviderError::Failure { failure: cause, .. }
                            if cause.kind() == ProviderFailureKind::Protocol =>
                        {
                            forge_provider_api::ObservationFailure::Protocol
                        }
                        _ => forge_provider_api::ObservationFailure::LifecycleUnavailable,
                    };
                    return Err(
                        invalidate_background_observer(&retained, error, observation).await,
                    );
                }
            };
            retained.mcp_context.lock().await.normalize(&mut message);
            if let Ok(NativeNotice {
                method: Some(_),
                id: Some(id),
                ..
            }) = NativeNotice::deserialize(&message)
            {
                retained.rpc.lock().await.reject_request(&id).await?;
                continue;
            }
            let normalized = {
                let mut normalization = retained.normalization.lock().await;
                match normalization
                    .normalize_background(&message, &retained.workspace)
                    .await
                {
                    Ok(Some(events)) => Ok(Some(events)),
                    Ok(None) => {
                        normalization
                            .normalize_retained(&message, &retained.workspace)
                            .await
                    }
                    Err(error) => Err(error),
                }
            };
            match normalized {
                Ok(Some(events)) => {
                    for event in events {
                        if let Err(error) = publish_event(&retained, event).await {
                            return Err(invalidate_background_observer(
                                &retained,
                                error,
                                forge_provider_api::ObservationFailure::LifecycleUnavailable,
                            )
                            .await);
                        }
                    }
                }
                Ok(None) => {}
                Err(_error) => {
                    return Err(invalidate_background_observer(
                        &retained,
                        failure(ProviderOperation::TurnStart, ProviderFailureKind::Protocol),
                        forge_provider_api::ObservationFailure::Protocol,
                    )
                    .await);
                }
            }
        }
        Ok(())
    });
    *slot = Some(BackgroundReader {
        cancel,
        task: forge_provider_runtime::retained_task::RetainedTask::new(
            ProviderOperation::TurnStart,
            task,
        ),
    });
    Ok(Some(start))
}

/// Return the socket reader to the retained session before another operation takes it.
async fn stop_background_reader(session: &CodexBinding) -> Result<(), ProviderError> {
    let mut slot = session.background_reader.lock().await;
    if let Some(reader) = slot.as_ref() {
        let _ = reader.cancel.send(());
        let result = reader.task.join().await;
        slot.take();
        result?;
    }
    Ok(())
}

/// Terminate only the exact Codex background commands admitted by this session.
async fn stop_background_commands(session: &CodexBinding) -> Result<(), ProviderError> {
    let addresses = session
        .normalization
        .lock()
        .await
        .pending_background_addresses();
    let mut owned = HashMap::<String, std::collections::HashSet<String>>::new();
    for address in &addresses {
        let (thread, item) = session
            .normalization
            .lock()
            .await
            .native_tool(address)
            .ok_or_else(|| {
                failure(
                    ProviderOperation::ThreadClose,
                    ProviderFailureKind::WrongInvocation,
                )
            })?;
        owned.entry(thread).or_default().insert(item);
    }
    for (thread_id, item_ids) in &owned {
        let rows = terminal_inventory(session, thread_id).await?;
        for row in rows.into_iter().filter(|row| {
            row.item_id
                .as_deref()
                .is_some_and(|id| item_ids.contains(id))
        }) {
            let process_id = row.process_id.as_deref().ok_or_else(|| {
                failure(
                    ProviderOperation::ThreadClose,
                    ProviderFailureKind::Protocol,
                )
            })?;
            let result = session
                .rpc
                .lock()
                .await
                .request(
                    "thread/backgroundTerminals/terminate",
                    requests::Terminate {
                        thread_id,
                        process_id,
                    },
                    ProviderOperation::ThreadClose,
                )
                .await?;
            if TerminalTermination::deserialize(&result).is_err() {
                return Err(failure(
                    ProviderOperation::ThreadClose,
                    ProviderFailureKind::Protocol,
                ));
            }
        }
        let remaining = terminal_inventory(session, thread_id).await?;
        if remaining.iter().any(|row| {
            row.item_id
                .as_deref()
                .is_some_and(|id| item_ids.contains(id))
        }) {
            return Err(failure(
                ProviderOperation::ThreadClose,
                ProviderFailureKind::Runtime,
            ));
        }
    }
    for address in addresses {
        if let Some(event) = session
            .normalization
            .lock()
            .await
            .interrupt_background(&address)
        {
            publish_event(session, event).await?;
        }
    }
    Ok(())
}

async fn terminal_inventory(
    session: &CodexBinding,
    thread_id: &str,
) -> Result<Vec<CodexTerminal>, ProviderError> {
    let mut cursor = None::<String>;
    let mut seen = std::collections::HashSet::new();
    let mut rows = Vec::new();
    loop {
        let page = session
            .rpc
            .lock()
            .await
            .request(
                "thread/backgroundTerminals/list",
                requests::Terminals {
                    thread_id,
                    limit: 100,
                    cursor: cursor.as_deref(),
                },
                ProviderOperation::ThreadClose,
            )
            .await?;
        let mut page = TerminalPage::deserialize(&page).map_err(|_| {
            failure(
                ProviderOperation::ThreadClose,
                ProviderFailureKind::Protocol,
            )
        })?;
        let next = page.next_cursor.take();
        rows.extend(page.rows());
        let Some(next) = next else {
            break;
        };
        if !seen.insert(next.to_owned()) {
            return Err(failure(
                ProviderOperation::ThreadClose,
                ProviderFailureKind::Protocol,
            ));
        }
        cursor = Some(next);
    }
    Ok(rows)
}

/// Name the host tool item a native callback gates.
async fn callback_subject(
    session: &CodexBinding,
    request: &PromptRequest,
    native_item_id: Option<&str>,
) -> PermissionSubject {
    let Some(native_item_id) = native_item_id else {
        return PermissionSubject::Unattached;
    };
    let Some(turn_id) = request.scope.turn_id().ok() else {
        return PermissionSubject::Unattached;
    };
    session
        .normalization
        .lock()
        .await
        .tool_item_id(&turn_id, native_item_id)
        .map_or(PermissionSubject::Unattached, PermissionSubject::Tool)
}

async fn handle_native_request(
    session: &CodexBinding,
    request: &Arc<PromptRequest>,
    message: Value,
) -> Result<(), ProviderError> {
    #[derive(Deserialize)]
    struct NativeCallback<'a> {
        id: Value,
        method: &'a str,
        #[serde(default)]
        params: Value,
    }
    let NativeCallback { id, method, params } = NativeCallback::deserialize(&message)
        .map_err(|_| failure(ProviderOperation::TurnStart, ProviderFailureKind::Protocol))?;
    if session.is_fenced() || session.isolated {
        return session.rpc.lock().await.reject_request(&id).await;
    }
    if session
        .normalization
        .lock()
        .await
        .validate_callback(&params, &request.scope)
        .is_err()
    {
        return session.rpc.lock().await.reject_request(&id).await;
    }
    let response = match method {
        "item/tool/call" => {
            let mut call = super::decode::dynamic_tool_call(params).map_err(|_| {
                failure(ProviderOperation::TurnStart, ProviderFailureKind::Protocol)
            })?;
            let name = call.name.as_str();
            if !request.tools.iter().any(|tool| tool.name == name) {
                // Codex registers its catalog once per thread, so the model can see tools this
                // invocation rejects; the host explains which toolset or task enables them.
                super::decode::dynamic_tool_response(
                    request.provider_tools.unavailable_reason(name),
                    false,
                )
            } else {
                let admission = request.permissions.before_tool(&request.scope).await;
                // A stop revokes the host callback before the native turn can report its terminal.
                if matches!(&admission, Err(ProviderError::Cancelled)) {
                    return session.rpc.lock().await.reject_request(&id).await;
                }
                admission?;
                let permission = PermissionRequest {
                    id: uuid::Uuid::new_v4().to_string(),
                    provider: crate::REGISTRATION.identity(),
                    subject: callback_subject(session, request, Some(call.id.as_str())).await,
                    reason: None,
                    target_list: vec![PermissionTarget::HostTool {
                        name: name.to_owned(),
                    }],
                };
                if let PermissionSubject::Tool(item) = &permission.subject {
                    call.item_id = Some(item.clone());
                }
                let authorization = request
                    .permissions
                    .authorize(&request.scope, permission)
                    .await;
                match authorization {
                    PermissionResponse::Allow => {
                        if session.is_fenced() {
                            return session.rpc.lock().await.reject_request(&id).await;
                        }
                        session.normalization.lock().await.replay_sensitive = true;
                        let result = request
                            .provider_tools
                            .call_reply(&request.scope, call)
                            .await;
                        match result {
                            // A refused host call reports `success: false` with its reason, so
                            // Codex and the timeline show a failed call rather than a success.
                            Ok(reply) => {
                                let success = !reply.is_failure();
                                super::decode::dynamic_tool_response(reply.text, success)
                            }
                            Err(_) => super::decode::dynamic_tool_response(
                                "The requested tool could not be completed.".into(),
                                false,
                            ),
                        }
                    }
                    PermissionResponse::Deny { reason } => super::decode::dynamic_tool_response(
                        reason.unwrap_or_else(|| "The requested tool was denied.".into()),
                        false,
                    ),
                    PermissionResponse::Cancelled => super::decode::dynamic_tool_response(
                        "The requested tool was cancelled.".into(),
                        false,
                    ),
                }
            }
        }
        "item/commandExecution/requestApproval"
        | "item/fileChange/requestApproval"
        | "item/permissions/requestApproval"
        | "mcpServer/elicitation/request" => {
            let params = NoticeParameters::deserialize(&params).map_err(|_| {
                failure(ProviderOperation::TurnStart, ProviderFailureKind::Protocol)
            })?;
            let subject = callback_subject(session, request, params.item_id).await;
            let prepared = session
                .approval_context
                .prepare(&message, subject)
                .map_err(|_| {
                    failure(ProviderOperation::TurnStart, ProviderFailureKind::Protocol)
                })?;
            let decision = request
                .permissions
                .authorize(&request.scope, prepared.request.clone())
                .await;
            if session.is_fenced() {
                return session.rpc.lock().await.reject_request(&id).await;
            }
            // Codex reports the item declined after both `decline` and `cancel`, and its decline
            // reply carries no reason, so the declined item would otherwise report a generic
            // denial to the user, also for an approval that a stop of the turn cancelled.
            let refusal = match &decision {
                PermissionResponse::Deny {
                    reason: Some(reason),
                } => forge_provider_api::SanitizedMessage::new(reason.as_str())
                    .ok()
                    .map(|reason| super::normalization::ApprovalRefusal::Denied { reason }),
                PermissionResponse::Cancelled => {
                    Some(super::normalization::ApprovalRefusal::Cancelled)
                }
                PermissionResponse::Allow | PermissionResponse::Deny { reason: None } => None,
            };
            if let Some(refusal) = refusal
                && let Some(native_item_id) = params.item_id
                && let Some(turn_id) = request.scope.turn_id().ok()
            {
                session.normalization.lock().await.approval_refusal_record(
                    &turn_id,
                    native_item_id,
                    refusal,
                );
            }
            prepared.validate().map_err(|_| {
                ProviderError::from(
                    ProviderFailure::new(
                        ProviderOperation::TurnStart,
                        ProviderFailureKind::ResourceConflict,
                    )
                    .at_phase(
                        forge_provider_api::ProviderPhase::Observation,
                        forge_provider_api::FailureDisposition::Uncertain,
                    ),
                )
            })?;
            // Codex turns a decline into "rejected by user" for the model, so a Harness policy
            // refusal would read as the user's and its permitted route would never reach the
            // model. A developer message queued into the running turn carries the real answer.
            if let PermissionResponse::Deny {
                reason: Some(reason),
            } = &decision
                && let Some(thread) = params
                    .thread_id
                    .and_then(|thread| forge_provider_api::ProviderSessionId::try_from(thread).ok())
            {
                let rpc = session.rpc.lock().await;
                // Best effort: the declined item still shows the reason to the user, and a
                // runtime that refuses the message must not turn the decline into a failure.
                let _ = session
                    .turn_context
                    .lock()
                    .await
                    .deliver(&rpc, &thread, &[declined_call_note(reason)], || {})
                    .await;
            }
            super::approval::codex_response(&message, &decision)
        }
        _ => {
            return Err(failure(
                ProviderOperation::TurnStart,
                ProviderFailureKind::Protocol,
            ));
        }
    };
    if session.is_fenced() {
        return session.rpc.lock().await.reject_request(&id).await;
    }
    session.rpc.lock().await.respond(&id, response).await
}

/// Explain a declined approval to the model, which Codex tells only that the user rejected it.
fn declined_call_note(reason: &str) -> String {
    format!(
        "Codex reports the tool call it just declined as \"rejected by user\". Harness answered that approval request, and this is its answer: {reason}"
    )
}

fn input_text(input: &PromptInput) -> String {
    match input {
        PromptInput::Text(text) => text.clone(),
        PromptInput::Skill { name, arguments } => {
            format!("Use skill {name} with arguments: {arguments}")
        }
    }
}

/// Render the user's own words of one turn input, or nothing for a Harness-started turn.
fn user_text(input: &forge_provider_api::forge::TurnInput) -> String {
    input.user_input().map(input_text).unwrap_or_default()
}

/// Join non-empty prompt parts with one line break, keeping a block directly before its text.
fn joined(parts: impl IntoIterator<Item = String>) -> String {
    parts
        .into_iter()
        .filter(|part| !part.is_empty())
        .collect::<Vec<_>>()
        .join("\n")
}

/// Reject model controls absent from the native protocol before acquiring resources.
fn validate_model_selection(selection: &ModelSelection) -> Result<(), ProviderError> {
    if selection.context_window.is_some() {
        return Err(forge_provider_api::capability::UnsupportedCapability(
            forge_provider_api::capability::ProviderFeature::ContextWindowSelection,
        )
        .into());
    }
    Ok(())
}

/// Await one turn-start preparation request unless the input's cancellation arrives first.
///
/// Before `turn/start`, preparation asks the runtime for its model list, resolves skill paths,
/// and injects the turn's context items. A loaded runtime can take many seconds to answer, and
/// `cancel_invocation` waits for the preparing input to finish, so an unraced request held a
/// cancelled turn's stop until the runtime answered. No `turn/start` has been written while these
/// run, so abandoning the reply leaves no native turn; the runtime's late answer finds no waiter.
/// An injection that may still land has already marked the thread's history as established.
async fn unless_cancelled<Output>(
    pending: &forge_provider_runtime::pending_input::PendingInput,
    request: impl std::future::Future<Output = Result<Output, ProviderError>>,
) -> Result<Output, ProviderError> {
    tokio::select! {
        biased;
        () = pending.cancelled() => Err(pending
            .check_admission(ProviderOperation::TurnStart)
            .expect_err("preparation cancellation is sticky")),
        result = request => result,
    }
}

/// Resolve native catalog defaults before encoding the thread or turn.
async fn resolve_model(
    rpc: &NativeRpc,
    selection: &ModelSelection,
    operation: ProviderOperation,
) -> Result<Model, ProviderError> {
    validate_model_selection(selection)?;
    let models = rpc.models(operation).await?;
    let selected = match selection.model.as_deref() {
        Some(id) => models.iter().find(|model| model.id == id),
        None => models.iter().find(|model| model.is_default),
    }
    .ok_or_else(|| failure(operation, ProviderFailureKind::Rejected))?;
    selection
        .service_tier
        .validate_model(selected)
        .map_err(|_| failure(operation, ProviderFailureKind::Policy))?;
    let reasoning = match &selection.reasoning {
        ReasoningSelection::Default => selected.default_reasoning.clone(),
        ReasoningSelection::Level(level) => {
            if !selected.reasoning.contains(level) {
                return Err(failure(operation, ProviderFailureKind::Policy));
            }
            Some(level.clone())
        }
        ReasoningSelection::Lowest => selected.reasoning.first().cloned(),
    };
    Ok(Model {
        model: selected.id.clone(),
        service_tier: selection.service_tier,
        reasoning,
    })
}

/// Deliver restricted activity through the writer retained for the exact original object owner.
async fn publish_event(
    session: &CodexBinding,
    event: AdapterActivity,
) -> Result<(), ProviderError> {
    let writer = session.sink.activity_writer();
    let address = session.normalization.lock().await.activity_address(&event);
    let writer = match address {
        Some(address) => writer.register_observed_turn(address)?,
        None => writer,
    };
    writer.send_wait(event).await.map_err(ProviderError::from)
}

/// Preserve positively observed start identity and model metadata independently of receipt persistence.
struct NativeAdmission {
    turn_id: String,
    initial_messages: Vec<Value>,
    model: Option<forge_provider_api::ResolvedModel>,
    started_at_ms: i64,
}

/// Observe exact native admission without making cancellation depend on its RPC acknowledgement.
async fn await_admission(
    session: &CodexBinding,
    request: &Arc<PromptRequest>,
    pending: PendingRequest,
) -> Result<NativeAdmission, ProviderError> {
    let rpc = session.rpc.lock().await.shared();
    let request_id = pending.id;
    let response = rpc.wait_response(pending, ProviderOperation::TurnStart);
    tokio::pin!(response);
    let thread_id = session.history_id();
    let mut initial_messages = Vec::new();
    loop {
        tokio::select! {
            result = &mut response => {
                let result = result?;
                let result = TurnReply::deserialize(&result).map_err(|_|failure(ProviderOperation::TurnStart, ProviderFailureKind::Protocol))?;
                let turn_id = result.turn_id.or_else(||result.turn.as_ref()?.id).filter(|id| !id.is_empty()).ok_or_else(|| failure(ProviderOperation::TurnStart, ProviderFailureKind::Protocol))?.to_owned();
                let model = resolve_native_model(result.turn.and_then(|turn|turn.model).or(result.model).flatten(),ProviderOperation::TurnStart)?;
                return Ok(NativeAdmission { turn_id, initial_messages, model, started_at_ms: now_ms() });
            }
            message = rpc.receive() => {
                let message = message?;
                let NativeNotice{method,id,params}=NativeNotice::deserialize(&message).unwrap_or_default();
                if method == Some("account/chatgptAuthTokens/refresh") && id.is_some() {
                    handle_native_request(session, request, message).await?;
                    continue;
                }
                let params = params.unwrap_or_default();
                let turn_id = if method == Some("turn/started")
                    && params.thread_id == Some(thread_id.as_str()) {
                    params.turn_id().filter(|id| !id.is_empty()).map(str::to_owned)
                } else { None };
                initial_messages.push(message);
                if let Some(turn_id) = turn_id {
                    // Admission owns a previously settled slot and its sole ordered reader. The preceding
                    // invocation's start precedes its consumed terminal; no successor or goal scheduler
                    // can create another start while this exact attempt owns the admission mutex.
                    rpc.abandon_response(request_id).await;
                    return Ok(NativeAdmission { turn_id, initial_messages, model: None, started_at_ms: now_ms() });
                }
            }
        }
    }
}

/// Encode the exact attempt identity for native message correlation.
fn native_input_id(
    submission: &forge_provider_api::SubmissionId,
    attempt: &forge_provider_api::DeliveryAttemptId,
) -> String {
    serde_json::to_string(&["forge-input-v2", submission.as_str(), attempt.as_str()])
        .expect("string identity arrays always serialize")
}

/// Recover the Forge submission that a native `userMessage.clientId` echoes.
///
/// Returns `None` for client IDs that `native_input_id` did not produce, such as input another
/// client added to the shared thread.
pub(super) fn submission_from_client_id(
    client_id: &str,
) -> Option<forge_provider_api::SubmissionId> {
    let [scheme, submission, _attempt]: [String; 3] = serde_json::from_str(client_id).ok()?;
    (scheme == "forge-input-v2")
        .then(|| forge_provider_api::SubmissionId::try_from(submission).ok())
        .flatten()
}

/// Name the native history and exact input attempt for the live callback.
fn delivery_token(
    session: &CodexBinding,
    submission: &forge_provider_api::SubmissionId,
    attempt: &forge_provider_api::DeliveryAttemptId,
    operation: ProviderOperation,
) -> Result<forge_provider_api::RecoveryToken, ProviderError> {
    let thread = session.history_id();
    let bytes = serde_json::to_vec(&[
        "codex-input-v2",
        thread.as_str(),
        submission.as_str(),
        attempt.as_str(),
    ])
    .map_err(|_| failure(operation, ProviderFailureKind::Protocol))?;
    forge_provider_api::RecoveryToken::new(bytes)
        .map_err(|_| failure(operation, ProviderFailureKind::Protocol))
}

/// Classify a local failure using the operation’s established effects.
fn failure(operation: ProviderOperation, kind: ProviderFailureKind) -> ProviderError {
    use forge_provider_api::error::{FailureDisposition as Disposition, ProviderPhase as Phase};
    let (phase, disposition) = match (operation, kind) {
        (
            _,
            ProviderFailureKind::Rejected
            | ProviderFailureKind::ExecutionActive
            | ProviderFailureKind::WrongInvocation
            | ProviderFailureKind::SessionMissing
            | ProviderFailureKind::Policy
            | ProviderFailureKind::HistoryConflict
            | ProviderFailureKind::ResourceConflict,
        ) => (Phase::Admission, Disposition::Unchanged),
        (_, ProviderFailureKind::BindingClosed) => (Phase::Admission, Disposition::Closed),
        (ProviderOperation::ThreadClose | ProviderOperation::Shutdown, _) => {
            (Phase::Close, Disposition::Invalidated)
        }
        (ProviderOperation::TurnInterrupt, _) => (Phase::Interruption, Disposition::Uncertain),
        (ProviderOperation::ThreadConfigure, _) => (Phase::Preparation, Disposition::Invalidated),
        (ProviderOperation::ThreadCompact, _) => (Phase::Observation, Disposition::Invalidated),
        (ProviderOperation::UsageRead, _) => (Phase::Observation, Disposition::Unchanged),
        (
            ProviderOperation::InputRetract
            | ProviderOperation::ThreadFork
            | ProviderOperation::ThreadRewind,
            _,
        ) => (Phase::Observation, Disposition::Uncertain),
        (
            ProviderOperation::ThreadOpen
            | ProviderOperation::Inspect
            | ProviderOperation::ModelList
            | ProviderOperation::SkillList
            | ProviderOperation::McpList
            | ProviderOperation::GetTodos
            | ProviderOperation::TerminalList
            | ProviderOperation::TerminalTerminate
            | ProviderOperation::TurnStart
            | ProviderOperation::TurnSteer,
            _,
        ) => (Phase::Observation, Disposition::Uncertain),
    };
    ProviderFailure::new(operation, kind)
        .at_phase(phase, disposition)
        .into()
}

#[cfg(test)]
mod quota_tests {
    use super::*;

    #[test]
    fn usage_accepts_codex_default_chatgpt_endpoint_for_account_scope() {
        let account = |model_provider: Option<&str>,
                       chatgpt_base_url: Option<&str>,
                       workspace: Option<&str>| AccountScope {
            config: AccountConfig {
                model_provider: model_provider.map(str::to_owned),
                chatgpt_base_url: chatgpt_base_url.map(str::to_owned),
                forced_chatgpt_workspace_id: workspace
                    .map(|id| WorkspaceScope::Selected(id.to_owned()))
                    .unwrap_or_default(),
                openai_base_url: None,
                model_providers: None,
            },
        };
        let defaults = account(None, None, None);
        let project = account(
            Some("openai"),
            Some("https://chatgpt.com/backend-api/"),
            None,
        );
        let proxy = account(
            Some("openai"),
            Some("https://proxy.example/backend-api/"),
            None,
        );
        let foreign = account(
            Some("openai"),
            Some("https://chatgpt.com/backend-api"),
            Some("different"),
        );
        assert!(codex_account_scope_matches(&defaults, &project));
        assert!(!codex_account_scope_matches(&defaults, &proxy));
        assert!(!codex_account_scope_matches(&defaults, &foreign));
    }

    fn limits() -> CodexQuota {
        CodexQuota {
            limit_id: Some("codex".into()),
            limit_name: None,
            primary: Some(CodexWindow {
                used_percent: Some(20.0),
                window_duration_mins: Some(300),
                resets_at: Some(1_800_000_000),
            }),
            secondary: Some(CodexWindow {
                used_percent: Some(35.0),
                window_duration_mins: Some(10080),
                resets_at: None,
            }),
            credits: Some(CodexCredits {
                has_credits: Some(true),
                unlimited: Some(false),
                balance: Some("8.25".into()),
            }),
            individual_limit: None,
            spend_control_reached: None,
            plan_type: Some("pro".into()),
            rate_limit_reached_type: None,
        }
    }

    fn legacy() -> CodexQuotaReply {
        CodexQuotaReply {
            ordinary_usage_allowed: None,
            rate_limits: Some(limits()),
            rate_limits_by_limit_id: None,
            rate_limit_reset_credits: None,
        }
    }

    #[test]
    fn usage_groups_codex_resets_without_counting_legacy_buckets() {
        let gateway = CodexQuota {
            limit_id: None,
            limit_name: Some("Gateway".into()),
            primary: None,
            secondary: None,
            credits: None,
            individual_limit: Some(CodexSpendCap {
                unit: Some(CodexSpendUnit::Usd),
                limit: Some("20".into()),
                used: Some("4.25".into()),
                remaining_percent: Some(79.0),
                resets_at: None,
            }),
            spend_control_reached: Some(false),
            plan_type: None,
            rate_limit_reached_type: None,
        };
        let mut reply = legacy();
        reply.ordinary_usage_allowed = Some(true);
        reply.rate_limits_by_limit_id = Some(std::collections::BTreeMap::from([
            ("codex".into(), limits()),
            ("gateway".into(), gateway),
        ]));
        let usage = decode_codex_usage(reply).unwrap();
        assert_eq!(usage.plan.as_deref(), Some("ChatGPT Pro"));
        assert_eq!(usage.source, UsageSource::Queried);
        assert_eq!(usage.groups.len(), 2);
        let [primary, secondary, credits] = usage.groups[0].windows.as_slice() else {
            panic!("expected two rolling windows and a credit balance");
        };
        assert_eq!(primary.label, "5h");
        assert_eq!(primary.duration_minutes, Some(300));
        assert_eq!(primary.remaining_fraction, Some(0.8));
        assert_eq!(primary.status, Some(UsageStatus::Available));
        assert_eq!(primary.resets_at, Some(1_800_000_000));
        assert_eq!(secondary.duration_minutes, Some(10_080));
        assert_eq!(secondary.label, "Weekly");
        assert_eq!(
            credits.balance.as_ref().unwrap().remaining.as_deref(),
            Some("8.25")
        );
        let cap = &usage.groups[1].windows[0];
        assert_eq!(cap.balance.as_ref().unwrap().unit, "USD");
        assert_eq!(cap.balance.as_ref().unwrap().used.as_deref(), Some("4.25"));
    }

    #[test]
    fn reset_expiries_include_only_available_credits() {
        let mut reply = legacy();
        let credit = |status, expires_at| CodexResetCredit {
            status: Some(status),
            expires_at,
        };
        reply.rate_limit_reset_credits = Some(CodexResetCredits {
            available_count: 4,
            credits: Some(vec![
                credit(CodexResetStatus::Available, Some(1_800_100_000)),
                credit(CodexResetStatus::Available, None),
                credit(CodexResetStatus::Other, Some(1_800_200_000)),
                credit(CodexResetStatus::Other, Some(1_800_300_000)),
            ]),
        });
        let usage = decode_codex_usage(reply).unwrap();
        assert_eq!(
            usage.earned_resets,
            Some(EarnedResets {
                available_count: 4,
                expiries: Some(vec![Some(1_800_100_000), None]),
            })
        );
    }

    #[test]
    fn legacy_usage_keeps_rolling_windows_and_balance() {
        let legacy = decode_codex_usage(legacy()).unwrap();
        assert_eq!(legacy.groups.len(), 1);
        assert_eq!(legacy.groups[0].windows.len(), 3);
    }

    #[test]
    fn usage_accepts_only_exact_codex_thread_estimates() {
        let reply = CodexThreadUsage {
            thread_id: "active".into(),
            estimated_usage_credits_micros: Some(1_234_567),
            estimated_usage_usd_micros: Some(42),
            native_usage_usd_micros: Some(0),
        };
        let amounts = decode_codex_session_usage(Some(&reply), "active", 5);
        assert_eq!(
            amounts,
            vec![
                SessionUsageAmount {
                    amount: "1.234567".to_owned(),
                    unit: SessionUsageUnit::Credits,
                    estimated: true,
                    observed_at: Some(5),
                },
                SessionUsageAmount {
                    amount: "0.000042".to_owned(),
                    unit: SessionUsageUnit::Usd,
                    estimated: true,
                    observed_at: Some(5),
                },
                SessionUsageAmount {
                    amount: "0".to_owned(),
                    unit: SessionUsageUnit::Usd,
                    estimated: false,
                    observed_at: Some(5),
                },
            ]
        );
        assert!(decode_codex_session_usage(Some(&reply), "foreign", 5).is_empty());
        assert!(decode_codex_session_usage(None, "active", 5).is_empty());
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Keep a non-launch I/O failure distinct from an executable lookup failure.
    #[test]
    fn non_launch_not_found_stays_transport_failure() {
        let error = connection_failure(
            ProviderOperation::ModelList,
            std::io::Error::from(std::io::ErrorKind::NotFound).into(),
        );
        assert!(matches!(
            error,
            ProviderError::Failure { failure, .. }
                if failure.kind() == ProviderFailureKind::Transport
        ));
    }

    /// Retraction requires exact attempt identity and cannot discard a second input in the same turn.
    #[test]
    fn retraction_boundary_rejects_substituted_attempt_and_steered_input() {
        let request = forge_provider_api::InputRetractRequest {
            scope: forge_provider_api::InvocationScope::new(
                forge_provider_api::testing::root_thread("continuation-test"),
                "invocation",
            ),
            submission_id: "submission".try_into().unwrap(),
            attempt_id: forge_provider_api::DeliveryAttemptId::new("attempt").unwrap(),
            boundary: forge_provider_api::CheckpointId::new("cancelled").unwrap(),
            authorization: forge_provider_api::RetractionAuthorization::OutputFreeCancellation,
        };
        let client_id = native_input_id(&request.submission_id, &request.attempt_id);
        let other_id = native_input_id(
            &request.submission_id,
            &forge_provider_api::DeliveryAttemptId::new("different").unwrap(),
        );
        let message = |id| LoggedItem {
            r#type: Some("userMessage"),
            client_id: Some(id),
        };
        let mut turn = LoggedTurn {
            id: Some("cancelled"),
            status: Some("interrupted"),
            items: Some(vec![message(&client_id)]),
        };
        let allowed = |turn: &LoggedTurn<'_>| retractable_turn(turn, &request);
        assert!(allowed(&turn));
        turn.id = Some("successor");
        assert!(!allowed(&turn));
        turn.id = Some("cancelled");
        turn.items.as_mut().unwrap().push(message(&client_id));
        assert!(!allowed(&turn));
        turn.items = Some(vec![message(&other_id)]);
        assert!(!allowed(&turn));
        // An interrupt before Codex recorded the prompt leaves the turn empty.
        turn.items.as_mut().unwrap().clear();
        assert!(allowed(&turn));
        turn.status = Some("completed");
        assert!(!allowed(&turn));
    }
}
