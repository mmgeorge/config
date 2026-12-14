//! Admit session creation or resume, negotiate capabilities, and collect failed opens.

use super::CodexProvider;
use super::background::start_background_reader;
use super::close::release_temporary_thread;
use super::configure::{resolve_model, validate_model_selection};
use super::history::{NativeHistory, lacks_saved_conversation};
use super::session::{CodexBinding, ThreadReply, native_model_confirmation};
use super::terminal::start_terminal_observer;
use crate::error::{combine_errors, combine_primary, connection_failure, failure};
use crate::events::normalization::CodexNormalization;
use crate::resources::CodexResources;
use crate::runtime::CodexRuntime;
use crate::security::CodexSecurity;
use crate::transport::requests::{self, History, OpenThread};
use crate::transport::rpc::{NativeRpc, RpcHandle};
use forge_provider_api::ProviderError;
use forge_provider_api::error::{ProviderFailureKind, ProviderOperation};
use forge_provider_api::events;
use forge_provider_api::session::{BindingId, SessionBinding, SessionRequest};
use forge_provider_runtime::error::LockUnpoisoned;
use serde::Deserialize;
use std::collections::HashMap;
use std::path::PathBuf;
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};
use tokio::sync::Mutex;

impl CodexProvider {
    async fn initialize(&self, request: SessionRequest) -> Result<SessionBinding, ProviderError> {
        crate::operation::check()?;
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
            .map_err(|source| {
                failure(ProviderOperation::ThreadOpen, ProviderFailureKind::Unknown)
                    .with_source(source)
            })?;
        let session_scope = forge_provider_api::EventScope::Binding {
            thread_id: request.thread_id.clone(),
        };
        let (sink, stream) = events::channel(binding_id.clone(), session_scope);

        let operation_id = crate::operation::current()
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
        crate::operation::mark_changed();
        crate::operation::check()?;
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
                .request::<ThreadReply>(method, parameters, ProviderOperation::ThreadOpen)
                .await
            {
                Err(error) if resume.is_some() && lacks_saved_conversation(&error) => {
                    resume = None;
                }
                result => break result?,
            }
        };
        let mut result = result
            .map_err(|source| {
                failure(ProviderOperation::ThreadOpen, ProviderFailureKind::Protocol)
                    .with_source(source)
            })?;
        let thread_id = result
            .thread
            .as_ref()
            .and_then(|thread| thread.id.as_deref())
            .or(result.thread_id.as_deref())
            .or(result.legacy_id.as_deref())
            .map(str::to_owned)
            .or_else(|| resume.as_ref().map(|id| id.as_str().to_owned()))
            .ok_or_else(|| failure(ProviderOperation::ThreadOpen, ProviderFailureKind::Protocol))?;
        let session_id = forge_provider_api::ProviderSessionId::try_from(thread_id)
            .map_err(|source| {
                failure(ProviderOperation::ThreadOpen, ProviderFailureKind::Protocol)
                    .with_source(source)
            })?;
        *pending.history.lock().await = Some(session_id.clone());
        let binding = SessionBinding {
            thread_id: request.thread_id.clone(),
            id: binding_id.clone(),
            provider_session_id: Some(session_id.clone()),
        };
        let mut mcp_context = crate::transport::protocol::McpContext::default();
        mcp_context.set_bindings(resources.mcp_aliases());
        let capabilities = negotiated_capabilities(&validated);
        let mut normalization = CodexNormalization::default();
        normalization.instructions.initialize(
            result.instruction_sources.take().unwrap_or_default(),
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
            opened_by: crate::operation::current()
                .expect("session open runs under a retained operation")
                .context
                .id()
                .clone(),
            owner: request.thread_id.clone(),
            workspace: request.workspace,
            model: Mutex::new(request.configuration.model.clone()),
            native_confirmation: Mutex::new(native_model_confirmation(&result)?),
            native_model_provider: Mutex::new(result.model_provider),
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
            approval_context: crate::tools::approval::ApprovalContext::default(),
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

    /// Open native history under serialized ownership; the retained operation transfers its stream once.
    pub(super) async fn open_session(
        &self,
        request: SessionRequest,
    ) -> Result<forge_provider_api::OpenedSession, ProviderError> {
        let _opening = self.opening.lock().await;
        let operation = crate::operation::current()
            .expect("open retains its operation owner")
            .context
            .id()
            .clone();
        let binding = match self.initialize(request).await {
            Ok(binding) => binding,
            Err(primary) => {
                return Err(
                    match crate::operation::cleanup(self.collect_open_operation(&operation)).await
                    {
                        Ok(()) => primary,
                        Err(secondary) => combine_primary(primary, secondary),
                    },
                );
            }
        };
        if let Err(primary) = crate::operation::check() {
            return Err(
                match crate::operation::cleanup(self.collect_open_operation(&operation)).await {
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

    /// Collect only an interrupted open's exclusive native resources and late installed binding.
    pub(super) async fn collect_open_operation(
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

    /// Collect native resources retained by an unsuccessful open before forgetting their identity.
    pub(super) async fn collect_pending(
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

pub(super) struct PendingOpen {
    pub(super) operation_id: forge_provider_api::OperationId,
    pub(super) history: Mutex<Option<forge_provider_api::ProviderSessionId>>,
    pub(super) runtime: Arc<CodexRuntime>,
    pub(super) rpc: Mutex<Option<Arc<NativeRpc>>>,
    pub(super) profile: Mutex<Option<forge_provider_runtime::profile::ResourceProfile>>,
}

/// Retain private profile cleanup before runtime selection or fallible native discovery begins.
pub(super) struct PreparedProfile {
    pub(super) profile: Mutex<Option<forge_provider_runtime::profile::ResourceProfile>>,
}

/// Initialize and validate every native connection before exposing it to callers.
pub(super) async fn initialize_connection(
    rpc: &NativeRpc,
    command: &[String],
    operation: ProviderOperation,
) -> Result<forge_provider_api::version::ValidatedRuntime, ProviderError> {
    
    async {
        let initialized = rpc
            .request::<Initialization>("initialize", requests::Initialize::FORGE, operation)
            .await?;
        #[derive(Deserialize)]
        #[serde(rename_all = "camelCase")]
        struct Initialization {
            user_agent: String,
        }
        let reported = initialized
            .as_ref()
            .ok()
            .map(|reply| reply.user_agent.as_str())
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
    .await
}

/// Get the adapter's capabilities independently of the installed CLI version.
fn codex_capabilities() -> forge_provider_api::capability::CapabilityManifest {
    forge_provider_api::capability::CapabilityManifest::from_descriptor(
        crate::REGISTRATION.registration().descriptor(),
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
