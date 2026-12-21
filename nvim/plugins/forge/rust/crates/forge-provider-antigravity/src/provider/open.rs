//! Reserve native history and launch a binding with its own ACP streams.

use super::configure::{configure_model, validate_configuration};
use super::{AcpBinding, AcpProvider, HistoryReservation, runtime_unavailable};
use crate::AcpKind;
use crate::conversation::{AcpConversation, ConversationOptions};
use crate::session::AcpSessionState;
use forge_provider_api::events;
use forge_provider_api::retained_operation::Interruption;
use forge_provider_api::session::{BindingId, SessionBinding, SessionRequest};
use forge_provider_api::{
    FailureDisposition, OperationContext, ProviderError, ProviderFailureKind, ProviderOperation,
    ProviderPhase,
};
use forge_provider_runtime::error::{LockUnpoisoned, failure, operation_failure, with_cleanup};
use std::collections::HashMap;
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};
use tokio::sync::{Mutex, RwLock};

impl AcpProvider {
    /// Open native history under retained admission and publish one owned reader.
    async fn open_session(
        &self,
        context: OperationContext,
        mut request: SessionRequest,
        cleanup: forge_provider_runtime::resource_cleanup::ResourceCleanup,
    ) -> Result<forge_provider_api::OpenedSession, ProviderError> {
        context.check_admission(ProviderOperation::ThreadOpen)?;
        if !self.admission.load(Ordering::Acquire) {
            return Err(failure(
                ProviderOperation::ThreadOpen,
                ProviderFailureKind::BindingClosed,
            ));
        }
        validate_configuration(&request.configuration.model, &request.configuration.access)?;
        request.configuration.resources.native_agents &=
            request.mode == forge_provider_api::SessionMode::Interactive
                && matches!(request.history, forge_provider_api::SessionHistory::Durable { .. });
        let selection = &request.configuration.resources;
        let mcp_servers = crate::resources::mcp_launches(ProviderOperation::ThreadOpen, selection)?;
        let runtime = self
            .runtime
            .resolve()
            .map_err(|error| runtime_unavailable(ProviderOperation::ThreadOpen, error))?;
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
            let previous = self.binding(&existing, ProviderOperation::ThreadOpen)?;
            if let Err(error) = self.close_session(&existing).await {
                // Only release of this exact binding permits the replacement to write history.
                if !previous.history_released.load(Ordering::Acquire) {
                    return Err(error);
                }
            }
        }
        if let Some(resume) = request.history.resume_id() {
            let reservations = self
                .history_reservations
                .lock()
                .await
                .get(resume)
                .cloned()
                .unwrap_or_default();
            for reservation in reservations {
                if !reservation.cleanup.is_collected() {
                    reservation.cleanup.shutdown().await?;
                }
            }
            self.history_reservations
                .lock()
                .await
                .entry(resume.clone())
                .or_default()
                .push(HistoryReservation {
                    operation_id: context.id().clone(),
                    owner: request.thread_id.clone(),
                    cleanup: cleanup.clone(),
                });
        }
        context.check_admission(ProviderOperation::ThreadOpen)?;
        let binding_id = BindingId::new(uuid::Uuid::new_v4().to_string()).map_err(|source| {
            failure(ProviderOperation::ThreadOpen, ProviderFailureKind::Unknown).with_source(source)
        })?;
        let scope = forge_provider_api::EventScope::Binding {
            thread_id: request.thread_id.clone(),
        };
        let (sink, stream) = events::channel(binding_id.clone(), scope);
        let (profile, native_servers) = crate::profile::create(&self.runtime_root, &request)?;
        let profile = cleanup.retain_profile(profile);
        let process_owner = request
            .resource_lease
            .as_ref()
            .and_then(|lease| lease.process_owner());
        cleanup.retain_lease(request.resource_lease.take());
        let selection = request.configuration.resources.clone();
        let state = Arc::new(AcpSessionState::new_binding(
            self.kind,
            self.admission.clone(),
            request.workspace.clone(),
        ));
        let conversation = match AcpConversation::open(
            crate::AcpLaunch {
                connector: self.connector.as_deref(),
                process_owner,
                command: &runtime.command,
                environment: &runtime.environment,
                workspace: &request.workspace,
                profile: (self.kind == AcpKind::Antigravity).then_some(profile.path()),
            },
            state.clone(),
            ConversationOptions {
                kind: self.kind,
                workspace: request.workspace.clone(),
                session_id: request.history.resume_id().map(ToString::to_string),
                control_endpoint: request.tool_endpoint.clone(),
                mcp_servers,
                native_servers,
                system_instructions: request.system_instructions.clone(),
            },
            &cleanup,
        )
        .await
        {
            Ok(conversation) => conversation,
            Err(cause) => {
                // A failed open has no public binding whose close can release its profile and lease.
                return Err(match cleanup.shutdown().await {
                    Ok(()) => cause,
                    Err(cleanup) => ProviderError::PreparationCleanup {
                        cause: Box::new(cause),
                        cleanup: Box::new(cleanup),
                    },
                });
            }
        };
        let session_id: forge_provider_api::ProviderSessionId =
            conversation.id().to_owned().try_into().map_err(|source| {
                failure(ProviderOperation::ThreadOpen, ProviderFailureKind::Protocol)
                    .with_source(source)
            })?;
        let conflict = {
            let mut reservations = self.history_reservations.lock().await;
            let entries = reservations.entry(session_id.clone()).or_default();
            let conflict = entries.iter().any(|reservation| {
                reservation.operation_id != *context.id()
                    && reservation.owner != request.thread_id
                    && !reservation.cleanup.is_collected()
            });
            if !entries
                .iter()
                .any(|reservation| reservation.operation_id == *context.id())
            {
                entries.push(HistoryReservation {
                    operation_id: context.id().clone(),
                    owner: request.thread_id.clone(),
                    cleanup: cleanup.clone(),
                });
            }
            conflict
        };
        if conflict {
            let cause = failure(
                ProviderOperation::ThreadOpen,
                ProviderFailureKind::HistoryConflict,
            );
            state.invalidate_binding(cause.clone()).await;
            let collected = cleanup.shutdown().await;
            return Err(match collected {
                Ok(()) => cause,
                Err(cleanup) => with_cleanup(cause, vec![cleanup]),
            });
        }
        if request.history.resume_id().is_none() {
            let models = conversation.workspace_models().await;
            if !models.is_empty() {
                self.model_catalog.seed(models);
            }
        }
        let binding = SessionBinding {
            thread_id: request.thread_id.clone(),
            id: binding_id.clone(),
            provider_session_id: Some(session_id),
        };
        if selection.native_agents && conversation.reports_children() {
            state.enable_child_observation(profile.path());
        }
        let requested_model = request.configuration.model.clone();
        let retained = Arc::new(AcpBinding {
            binding: binding.clone(),
            name: forge_provider_runtime::thread_name::ThreadName::new(),
            owner: request.thread_id.clone(),
            conversation: Arc::new(conversation),
            state,
            sink,
            cleanup: cleanup.clone(),
            selection,
            native_model: Mutex::new(forge_provider_api::ModelSelection::default()),
            operation: Mutex::new(()),
            steering: RwLock::new(()),
            covered_inputs: std::sync::Mutex::new(HashMap::new()),
            active: std::sync::Mutex::new(None),
            settlements: std::sync::Mutex::new(HashMap::new()),
            collection_watermarks: Default::default(),
            close_task: Mutex::new(None),
            history_released: AtomicBool::new(false),
            rejected_inputs: Mutex::new(Vec::new()),
        });
        self.bindings
            .lock_unpoisoned()
            .insert(binding_id.clone(), retained.clone());
        self.owners
            .lock()
            .await
            .insert(request.thread_id.clone(), binding_id.clone());
        let configured = match context.check_admission(ProviderOperation::ThreadOpen) {
            Ok(()) => {
                configure_model(
                    &retained,
                    &requested_model,
                    &forge_provider_api::ModelSelection::default(),
                    forge_provider_api::ExecutionMode::Default,
                    None,
                )
                .await
            }
            Err(error) => Err(error),
        };
        if let Err(error) = configured {
            let error = error.for_operation(ProviderOperation::ThreadOpen);
            retained.state.retain_failure(error.clone()).await;
            let cleanup = self.close_session(&binding_id).await;
            return Err(match cleanup {
                Ok(()) => error,
                Err(cleanup) => with_cleanup(error, vec![cleanup]),
            });
        }
        if let Err(error) = context.check_admission(ProviderOperation::ThreadOpen) {
            let error = operation_failure(
                ProviderOperation::ThreadOpen,
                &error,
                ProviderPhase::Observation,
                FailureDisposition::Invalidated,
            );
            retained.state.retain_failure(error.clone()).await;
            let cleanup = self.close_session(&binding_id).await;
            return Err(match cleanup {
                Ok(()) => error,
                Err(cleanup) => with_cleanup(error, vec![cleanup]),
            });
        }
        *retained.native_model.lock().await = requested_model;
        let capabilities = retained.capabilities().await;
        retained
            .state
            .install_capabilities(
                retained.conversation.id(),
                retained.sink.clone(),
                capabilities.clone(),
            )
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

pub(super) async fn thread_open(
    adapter: &AcpProvider,
    context: OperationContext,
    request: SessionRequest,
) -> Result<forge_provider_api::OpenedSession, ProviderError> {
    request.validate_thread_owner()?;
    let provider = adapter.clone();
    let worker_context = context.clone();
    let payload = request.identity();
    let cleanup = adapter
        .opening_cleanup
        .lock()
        .await
        .entry(context.id().clone())
        .or_insert_with(|| adapter.cleanup.scope())
        .clone();
    let interrupt_cleanup = cleanup.clone();
    adapter
        .operations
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
