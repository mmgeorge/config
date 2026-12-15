//! Open and publish a binding after native session preparation.

use super::callbacks::{CallbackRouter, NativeCallbackRouter};
use super::configure::resolve_model_selection;
use super::profile::make_profile;
use super::{BindingState, CopilotProvider, InterruptedResource};
use crate::sessions::{PreparedSession, SessionReuse, SessionSelection};
use forge_provider_api::control::ProviderTools;
use forge_provider_api::events;
use forge_provider_api::permissions::ProviderPermissions;
use forge_provider_api::session::{BindingId, SessionBinding, SessionRequest};
use forge_provider_api::{
    OpenedSession, OperationContext, ProviderError, ProviderFailure, ProviderFailureKind,
    ProviderOperation, SessionHistory,
};
use forge_provider_runtime::error::failure;
use std::collections::{HashMap, HashSet};
use std::path::PathBuf;
use std::sync::Arc;
use std::sync::atomic::Ordering;
use tokio::sync::{Mutex, RwLock};

impl CopilotProvider {
    pub(super) async fn open_thread(
        &self,
        context: OperationContext,
        request: SessionRequest,
    ) -> Result<OpenedSession, ProviderError> {
        request.validate_thread_owner()?;
        let admission =
            crate::operation::Admission::new(context.clone(), ProviderOperation::ThreadOpen);
        let resource = InterruptedResource::Opening {
            owner: request.thread_id.clone(),
            operation: context.id().clone(),
        };
        let provider = self.clone();
        let cleanup = self.clone();
        let boundary = admission.clone();
        let payload = request.identity();
        let (finished, mut completed) = tokio::sync::watch::channel(false);
        let work = async move {
            let result = admission
                .scope(async move {
                    let owner = request.thread_id.clone();
                    match provider.open_binding(request).await {
                        Ok(opened) => Ok(opened),
                        Err(error) => match provider.retire_unbound_runtime(&owner).await {
                            Ok(()) => Err(match error {
                                ProviderError::Failure {
                                    failure,
                                    message,
                                    source,
                                } => ProviderError::Failure {
                                    failure: failure.at_phase(
                                        forge_provider_api::ProviderPhase::Collection,
                                        forge_provider_api::FailureDisposition::Closed,
                                    ),
                                    message,
                                    source,
                                },
                                error => error,
                            }),
                            Err(cleanup) => Err(ProviderError::Combined {
                                primary: Box::new(error),
                                secondary: vec![cleanup],
                            }),
                        },
                    }
                })
                .await;
            finished.send_replace(true);
            result
        };
        self.operations
            .open
            .take(
                context,
                ProviderOperation::ThreadOpen,
                payload,
                work,
                move |reason| {
                    let dispatched = boundary.dispatched();
                    let observation = reason.failure(
                        ProviderOperation::ThreadOpen,
                        if dispatched {
                            forge_provider_api::ProviderPhase::Observation
                        } else {
                            forge_provider_api::ProviderPhase::Admission
                        },
                        if dispatched {
                            forge_provider_api::FailureDisposition::Uncertain
                        } else {
                            forge_provider_api::FailureDisposition::Unchanged
                        },
                    );
                    forge_provider_api::retained_operation::Interruption::new(
                        observation,
                        async move {
                            if !dispatched {
                                return Ok(());
                            }
                            loop {
                                let done = *completed.borrow_and_update();
                                if done {
                                    break;
                                }
                                if completed.changed().await.is_err() {
                                    break;
                                }
                            }
                            cleanup.cleanup_interrupted(resource).await
                        },
                    )
                },
            )
            .await
    }

    pub(super) async fn open_binding(
        &self,
        request: SessionRequest,
    ) -> Result<OpenedSession, ProviderError> {
        crate::operation::check()?;
        let _initialization = self.initialization_lock.lock().await;
        if self.closed.load(Ordering::Acquire) {
            return Err(failure(
                ProviderOperation::ThreadOpen,
                ProviderFailureKind::BindingClosed,
            ));
        }
        if matches!(request.history, SessionHistory::Temporary)
            && (!request.tools.is_empty()
                || request.tool_endpoint.is_some()
                || !request.configuration.resources.skills.is_empty()
                || !request.configuration.resources.mcp.is_empty())
        {
            return Err(failure(
                ProviderOperation::ThreadOpen,
                ProviderFailureKind::Rejected,
            ));
        }
        if request.thread_id.as_str().trim().is_empty() || request.workspace.trim().is_empty() {
            return Err(failure(
                ProviderOperation::ThreadOpen,
                ProviderFailureKind::Rejected,
            ));
        }
        self.descriptor()
            .capability
            .validate_access(&request.configuration.access)
            .map_err(|_| failure(ProviderOperation::ThreadOpen, ProviderFailureKind::Rejected))?;
        if self.generation_only && !matches!(request.history, SessionHistory::Temporary) {
            return Err(failure(
                ProviderOperation::ThreadOpen,
                ProviderFailureKind::Policy,
            ));
        }
        let runtime = self.binding_runtime(&request.thread_id).await;
        self.collect_failed_runtime(&runtime).await?;
        if self.owners.lock().await.contains_key(&request.thread_id) {
            return Err(failure(
                ProviderOperation::ThreadOpen,
                ProviderFailureKind::ResourceConflict,
            ));
        }
        if let Some(resume) = request.history.resume_id() {
            let bindings = self
                .bindings
                .lock()
                .await
                .values()
                .cloned()
                .collect::<Vec<_>>();
            for state in bindings {
                if state.session.read().await.id() == resume.as_str() {
                    return Err(failure(
                        ProviderOperation::ThreadOpen,
                        ProviderFailureKind::ResourceConflict,
                    ));
                }
            }
        }
        let runtime_key = request.thread_id.clone();
        let binding_id = BindingId::new(uuid::Uuid::new_v4().to_string())
            .map_err(|_| failure(ProviderOperation::ThreadOpen, ProviderFailureKind::Unknown))?;
        let session_scope = forge_provider_api::EventScope::Binding {
            thread_id: request.thread_id.clone(),
        };
        let (sink, stream) = events::channel(binding_id.clone(), session_scope);
        self.sessions
            .subscribe(runtime_key.clone(), sink.clone())
            .await;
        let callbacks = Arc::new(CallbackRouter::new(self.closed.clone()));
        if !matches!(request.history, SessionHistory::Temporary) {
            let router: Arc<dyn NativeCallbackRouter> = callbacks.clone();
            let shell = Arc::new(crate::tools::shell_session::ShellSession::new(
                Arc::downgrade(&router),
                request.thread_id.clone(),
                sink.clone(),
            ));
            shell.set_cleanup_runtime(self.runtime.cleanup_runtime());
            let _ = callbacks.shell.set(shell);
        }
        let client_runtime = runtime.clone();
        let workspace = request.workspace.clone();
        let process_owner = request
            .resource_lease
            .as_ref()
            .and_then(|lease| lease.process_owner());
        let model_selection = request.configuration.model.clone();
        let capability = self.descriptor().capability;
        let client = async move {
            let client = client_runtime
                .client_with_process_owner(&workspace, process_owner.as_deref())
                .await?;
            let models = client.models().await?;
            let (_, reasoning) = resolve_model_selection(&model_selection, &models, &capability)?;
            Ok((client, reasoning))
        };
        let profile = Arc::new(Mutex::new(Some(make_profile(
            &self.profiles,
            &self.runtime_root,
            &request,
        )?)));
        let worker_profile = profile.clone();
        let skills = request.configuration.resources.skills.clone();
        let mcp = request.configuration.resources.mcp.clone();
        let profile_path = profile
            .lock()
            .await
            .as_ref()
            .expect("profile initialized")
            .path()
            .to_owned();
        let selected_mcp = request
            .configuration
            .resources
            .mcp
            .iter()
            .map(|resource| resource.name.clone())
            .collect::<Vec<_>>();
        let tools = request.tools.clone();
        let options = crate::session::SessionOptions {
            isolated_text: matches!(request.history, SessionHistory::Temporary),
            session_id: request
                .history
                .resume_id()
                .as_ref()
                .map(|id| id.as_str().to_owned()),
            model: request.configuration.model.model.clone(),
            reasoning_effort: None,
            context_tier: request.configuration.model.context_window.clone(),
            workspace: PathBuf::from(&request.workspace),
            system_message: request.system_instructions.clone(),
            resources: crate::session::SessionResources {
                skill_directories: vec![profile_path.join("skills")],
                selected_mcp,
                excluded_instructions: request
                    .configuration
                    .resources
                    .copilot_instruction_exclusions
                    .clone(),
            },
            tools: tools.clone(),
            native_callbacks: Some(callbacks.clone()),
        };
        let permissions: Arc<dyn ProviderPermissions> = callbacks.clone();
        let provider_tools: Arc<dyn ProviderTools> = callbacks.clone();
        let selection = SessionSelection {
            execution_owner: request.thread_id.clone(),
            correlation_id: request.thread_id.to_string(),
            session_id: request
                .history
                .resume_id()
                .as_ref()
                .map(|id| id.as_str().to_owned()),
            model: request.configuration.model.model.clone(),
            context_tier: request.configuration.model.context_window.clone(),
            tools: Some(tools),
            reuse: SessionReuse::Compatible,
        };
        let session = self
            .sessions
            .acquire(
                client,
                selection,
                permissions,
                provider_tools,
                move || async move {
                    let retained = worker_profile
                        .lock()
                        .await
                        .take()
                        .expect("resource profile prepared once");
                    Ok(PreparedSession {
                        options,
                        skills: Some(
                            skills
                                .iter()
                                .map(|skill| crate::handle::SkillSelection {
                                    name: skill.name.clone(),
                                    enabled: skill.enabled,
                                })
                                .collect(),
                        ),
                        mcp: Some(mcp),
                        profile: Some(retained),
                    })
                },
                |_| Ok(()),
            )
            .await
            .map_err(|error| {
                error.into_provider().unwrap_or_else(|error| {
                    crate::error::contextual_failure(
                        ProviderOperation::ThreadOpen,
                        ProviderFailureKind::Initialization,
                        error,
                    )
                })
            })?;
        callbacks
            .register_mcp_tools(&session, &request.configuration.resources)
            .await;
        let turn = self.sessions.turn(&runtime_key).await;
        let provider_session_id = session
            .id()
            .try_into()
            .map_err(|_| failure(ProviderOperation::ThreadOpen, ProviderFailureKind::Protocol))?;
        let binding = SessionBinding {
            thread_id: request.thread_id.clone(),
            id: binding_id.clone(),
            provider_session_id: (!matches!(request.history, SessionHistory::Temporary))
                .then_some(provider_session_id),
        };
        let state = Arc::new(BindingState {
            binding: binding.clone(),
            name: forge_provider_runtime::thread_name::ThreadName::new(),
            open_operation: crate::operation::id()?,
            owner: request.thread_id.clone(),
            runtime,
            session: RwLock::new(session),
            request: Mutex::new(request),
            reported_event_types: Default::default(),
            sink,
            stream: Mutex::new(Some(stream)),
            turn,
            callbacks,
            admission: Mutex::new(()),
            active: Mutex::new(None),
            closing: std::sync::atomic::AtomicBool::new(false),
            unsafe_history: std::sync::atomic::AtomicBool::new(false),
            settlements: Mutex::new(HashMap::new()),
            cancellations: Mutex::new(HashMap::new()),
            retained_resources: Mutex::new(self.sessions.resources(&runtime_key).await),
            retired_resources: Mutex::new(Vec::new()),
            settled: tokio::sync::Notify::new(),
            retractions: Mutex::new(HashMap::new()),
            retracted_inputs: Mutex::new(HashMap::new()),
            inputs: Mutex::new(HashMap::new()),
            unconsumed: Mutex::new(HashSet::new()),
            close_failure: Mutex::new(None),
            compactions: Mutex::new(HashMap::new()),
            terminals: Arc::new(Mutex::new(crate::terminal::TerminalRegistry::default())),
            terminals_collected: std::sync::atomic::AtomicBool::new(false),
            native_retired: std::sync::atomic::AtomicBool::new(false),
            history_deleted: std::sync::atomic::AtomicBool::new(false),
        });
        self.bindings
            .lock()
            .await
            .insert(binding_id.clone(), state.clone());
        self.sessions
            .observe_terminals(crate::terminal::TerminalPublication {
                owner: state.owner.clone(),
                sink: state.sink.clone(),
                registry: state.terminals.clone(),
                publisher: state.callbacks.shell().map(|shell| shell.publisher()),
            })
            .await
            .map_err(|_| failure(ProviderOperation::ThreadOpen, ProviderFailureKind::Runtime))?;
        self.owners
            .lock()
            .await
            .insert(state.owner.clone(), binding_id);
        if self.closed.load(Ordering::Acquire) {
            self.close_binding(&binding.id).await?;
            return Err(ProviderError::from(
                ProviderFailure::new(
                    ProviderOperation::ThreadOpen,
                    ProviderFailureKind::BindingClosed,
                )
                .at_phase(
                    forge_provider_api::ProviderPhase::Close,
                    forge_provider_api::FailureDisposition::Closed,
                ),
            ));
        }
        if let Some(admission) = crate::operation::current()
            && admission
                .context
                .check_admission(ProviderOperation::ThreadOpen)
                .is_err()
        {
            let reason = admission.context.interrupted().await;
            self.close_binding(&binding.id).await?;
            return Err(reason.failure(
                ProviderOperation::ThreadOpen,
                forge_provider_api::ProviderPhase::Close,
                forge_provider_api::FailureDisposition::Closed,
            ));
        }
        let events = state
            .stream
            .lock()
            .await
            .take()
            .expect("new binding owns its sole stream");
        Ok(OpenedSession {
            binding,
            capabilities: forge_provider_api::capability::CapabilityManifest::from_descriptor(
                self.descriptor(),
            ),
            events,
        })
    }
}
