//! Validate the Claude runtime and open a retained binding.

use super::configure::{effort_level, mcp_servers, validate_configuration};
use super::history::reconcile_or_release_stopped_input;
use super::{ClaudeBinding, ClaudeProvider, HistoryReservation};
use crate::process::SessionStart;
use crate::session::ClaudeSessionState;
use crate::transport::conversation::{ClaudeConversation, ConversationOptions};
use forge_provider_api::retained_operation::Interruption;
use forge_provider_api::session::{BindingId, SessionBinding, SessionRequest};
use forge_provider_api::{
    FailureDisposition, OperationContext, ProviderError, ProviderFailureKind, ProviderOperation,
    ProviderPhase, events,
};
use forge_provider_runtime::error::{LockUnpoisoned, failure, with_cleanup};
use forge_provider_runtime::resource_cleanup::ResourceCleanup;
use std::collections::HashMap;
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};
use tokio::sync::{Mutex, RwLock};

impl ClaudeProvider {
    pub(super) async fn open_thread(
        &self,
        context: OperationContext,
        request: SessionRequest,
    ) -> Result<forge_provider_api::OpenedSession, ProviderError> {
        request.validate_thread_owner()?;
        let provider = self.clone();
        let worker_context = context.clone();
        let payload = request.identity();
        let cleanup = self.cleanup.scope();
        let interrupt_cleanup = cleanup.clone();
        self.operations
            .open
            .take(
                context,
                ProviderOperation::ThreadOpen,
                payload,
                async move {
                    provider
                        .open_session(worker_context, request, cleanup)
                        .await
                },
                move |interruption| {
                    interrupt_cleanup.close_admission();
                    Interruption::new(
                        interruption.failure(
                            ProviderOperation::ThreadOpen,
                            ProviderPhase::Preparation,
                            FailureDisposition::Uncertain,
                        ),
                        async move { interrupt_cleanup.shutdown().await },
                    )
                },
            )
            .await
    }

    /// Validate the selected CLI before each catalog probe or replacement process.
    pub(super) async fn validate_runtime(
        &self,
        context: &OperationContext,
    ) -> Result<(), ProviderError> {
        let requirement = crate::process::runtime_requirement(self.launcher.executable());
        if !self.launcher.available() {
            return Err(requirement
                .probe_failed(forge_provider_api::version::RuntimeProbeFailure::Unavailable)
                .into());
        }
        let cleanup = self.cleanup.scope();
        let version = self.launcher.version(context, &cleanup).await;
        let version = match version {
            Ok(version) => version,
            Err(error) => {
                let primary =
                    ProviderError::from(requirement.probe_failed(
                        forge_provider_api::version::RuntimeProbeFailure::Unavailable,
                    ))
                    .with_source(error);
                return match cleanup.shutdown().await {
                    Ok(()) => Err(primary),
                    Err(error) => Err(with_cleanup(primary, vec![error])),
                };
            }
        };
        requirement.validate(Some(&version))?;
        Ok(())
    }

    /// Open native history under retained admission and publish one owned reader.
    async fn open_session(
        &self,
        context: OperationContext,
        mut request: SessionRequest,
        cleanup: ResourceCleanup,
    ) -> Result<forge_provider_api::OpenedSession, ProviderError> {
        context.check_admission(ProviderOperation::ThreadOpen)?;
        if !self.admission.load(Ordering::Acquire) {
            return Err(failure(
                ProviderOperation::ThreadOpen,
                ProviderFailureKind::BindingClosed,
            ));
        }
        let isolated = matches!(
            request.history,
            forge_provider_api::SessionHistory::Temporary
        );
        if isolated
            && (!request.tools.is_empty()
                || request.tool_endpoint.is_some()
                || request.configuration.resources != Default::default())
        {
            return Err(failure(
                ProviderOperation::ThreadOpen,
                ProviderFailureKind::Policy,
            ));
        }
        validate_configuration(&request.configuration.model, &request.configuration.access)?;
        let mcp_servers = mcp_servers(
            ProviderOperation::ThreadOpen,
            &request.configuration.resources.mcp,
        )?;
        self.validate_runtime(&context).await?;
        context.check_admission(ProviderOperation::ThreadOpen)?;
        let _history_admission = self.history_admission.lock().await;
        context.check_admission(ProviderOperation::ThreadOpen)?;
        if !self.admission.load(Ordering::Acquire) {
            return Err(failure(
                ProviderOperation::ThreadOpen,
                ProviderFailureKind::BindingClosed,
            ));
        }
        if let Some(resume) = request.history.resume_id() {
            let reservations = self
                .history_reservations
                .lock()
                .await
                .get(resume)
                .cloned()
                .unwrap_or_default();
            if reservations.iter().any(|reservation| {
                reservation.owner != request.thread_id && !reservation.cleanup.is_collected()
            }) {
                return Err(failure(
                    ProviderOperation::ThreadOpen,
                    ProviderFailureKind::HistoryConflict,
                ));
            }
            let bindings = self.bindings.lock_unpoisoned();
            if bindings.values().any(|binding| {
                binding.owner != request.thread_id
                    && binding.binding.provider_session_id.as_ref() == Some(resume)
                    && !binding.history_released.load(Ordering::Acquire)
            }) {
                return Err(failure(
                    ProviderOperation::ThreadOpen,
                    ProviderFailureKind::HistoryConflict,
                ));
            }
        }
        let preparation = self
            .preparation
            .lock()
            .await
            .entry(request.thread_id.clone())
            .or_insert_with(|| Arc::new(Mutex::new(())))
            .clone();
        let _preparation = preparation.lock().await;
        let existing = self.owners.lock().await.get(&request.thread_id).cloned();
        if let Some(existing) = existing {
            self.close_session(&existing).await?;
        }
        let (session_id, start) = match request.history.resume_id() {
            Some(resume) => (
                resume.as_str().to_owned(),
                SessionStart::Resume {
                    session_id: resume.as_str().to_owned(),
                    resume_at: None,
                    drops_turn: None,
                },
            ),
            None if isolated => (uuid::Uuid::new_v4().to_string(), SessionStart::Ephemeral),
            None => {
                let session_id = uuid::Uuid::new_v4().to_string();
                self.unstarted_sessions.mint(&session_id);
                (session_id.clone(), SessionStart::Fresh { session_id })
            }
        };
        let provider_session_id: forge_provider_api::ProviderSessionId =
            session_id.clone().try_into().map_err(|error| {
                failure(ProviderOperation::ThreadOpen, ProviderFailureKind::Protocol)
                    .with_source(error)
            })?;
        {
            let mut reservations = self.history_reservations.lock().await;
            let entries = reservations.entry(provider_session_id.clone()).or_default();
            for reservation in entries.iter() {
                if !reservation.cleanup.is_collected() {
                    reservation.cleanup.shutdown().await?;
                }
            }
            entries.push(HistoryReservation {
                owner: request.thread_id.clone(),
                cleanup: cleanup.clone(),
            });
        }
        context.check_admission(ProviderOperation::ThreadOpen)?;
        let binding_id = BindingId::new(uuid::Uuid::new_v4().to_string()).map_err(|error| {
            failure(ProviderOperation::ThreadOpen, ProviderFailureKind::Unknown).with_source(error)
        })?;
        let scope = forge_provider_api::EventScope::Binding {
            thread_id: request.thread_id.clone(),
        };
        let (sink, stream) = events::channel(binding_id.clone(), scope);
        let profile = crate::profile::create(
            &self.runtime_root,
            &cleanup,
            &request.configuration.resources,
            ProviderOperation::ThreadOpen,
        )?;
        let process_owner = request
            .resource_lease
            .as_ref()
            .and_then(|lease| lease.process_owner());
        cleanup.retain_lease(request.resource_lease.take());
        let interactive = request.mode == forge_provider_api::SessionMode::Interactive && !isolated;
        let mut selection = request.configuration.resources.clone();
        selection.native_agents &= interactive;
        let state = Arc::new(ClaudeSessionState::new(self.admission.clone()));
        state.replace_host_tools(request.tools.clone());
        let requested_model = request.configuration.model.clone();
        let options = ConversationOptions {
            process_owner,
            workspace: request.workspace.clone(),
            system_instructions: request.system_instructions.clone(),
            mcp_servers,
            mcp_directory: profile.as_ref().map(|profile| profile.path().to_owned()),
            resources: crate::process::ResourceSettings::new(&selection),
            model: requested_model.model.clone(),
            effort: effort_level(&requested_model.reasoning),
            planning: false,
        };
        let conversation = match ClaudeConversation::open(
            self.launcher.clone(),
            state.clone(),
            session_id,
            start,
            options,
            self.unstarted_sessions.clone(),
            &cleanup,
        )
        .await
        {
            Ok(conversation) => conversation,
            Err(error) => {
                state.invalidate_binding(error.clone()).await;
                return Err(match cleanup.shutdown().await {
                    Ok(()) => error,
                    Err(collection) => ProviderError::PreparationCleanup {
                        cause: Box::new(error),
                        cleanup: Box::new(collection),
                    },
                });
            }
        };
        let models = conversation.workspace_models().await;
        if !models.is_empty() {
            self.model_catalog.seed(models);
        }
        let binding = SessionBinding {
            thread_id: request.thread_id.clone(),
            id: binding_id.clone(),
            provider_session_id: (!isolated).then_some(provider_session_id),
        };
        let retained = Arc::new(ClaudeBinding {
            interactive,
            binding: binding.clone(),
            name: forge_provider_runtime::thread_name::ThreadName::new(),
            owner: request.thread_id.clone(),
            repair: (!isolated)
                .then(|| self.repair_journal(conversation.id()))
                .flatten(),
            conversation: Arc::new(conversation),
            state,
            sink,
            cleanup: cleanup.clone(),
            profile: Mutex::new(profile),
            selection: Mutex::new(selection),
            native_model: Mutex::new(requested_model.clone()),
            operation: Mutex::new(()),
            steering: RwLock::new(()),
            covered_inputs: std::sync::Mutex::new(HashMap::new()),
            active: std::sync::Mutex::new(None),
            settlements: std::sync::Mutex::new(HashMap::new()),
            collection_watermarks: Default::default(),
            close_task: Mutex::new(None),
            history_released: AtomicBool::new(false),
            rejected_inputs: Mutex::new(Vec::new()),
            ledger: Mutex::new(Vec::new()),
            fork_point: std::sync::Mutex::new(None),
        });
        if let Some(journal) = retained.repair.as_ref()
            && let Err(error) = reconcile_or_release_stopped_input(
                &retained.conversation,
                journal,
                ProviderOperation::ThreadOpen,
            )
            .await
        {
            return Err(match cleanup.shutdown().await {
                Ok(()) => error,
                Err(collection) => with_cleanup(error, vec![collection]),
            });
        }
        self.bindings
            .lock_unpoisoned()
            .insert(binding_id.clone(), retained.clone());
        self.owners
            .lock()
            .await
            .insert(request.thread_id.clone(), binding_id.clone());
        let capabilities = retained.capabilities().await;
        retained
            .state
            .install_capabilities(retained.sink.clone(), capabilities.clone())
            .await;
        if let Err(cause) = retained.ensure_current_result(&context, ProviderOperation::ThreadOpen)
        {
            retained.state.retain_failure(cause.clone()).await;
            let cleanup = self.close_session(&binding_id).await;
            return Err(match cleanup {
                Ok(()) => cause,
                Err(cleanup) => with_cleanup(cause, vec![cleanup]),
            });
        }
        Ok(forge_provider_api::OpenedSession {
            binding,
            capabilities,
            events: stream,
        })
    }
}
