//! Open a native session and register its binding.

use super::binding::CopilotBinding;
use super::callbacks::CallbackRouter;
use super::configure::resolve_model_selection;
use super::{CopilotProvider, capabilities};
use crate::client::CopilotClient;
use forge_provider_api::events::{self, ProviderEventStream};
use forge_provider_api::session::{BindingId, ModelSelection, SessionBinding, SessionRequest};
use forge_provider_api::{
    EventScope, FailureDisposition, OpenedSession, OperationContext, ProviderError,
    ProviderErrorKind, ProviderEventSink, ProviderOperation, ProviderOperationError, ProviderPhase,
    SessionHistory,
};
use forge_provider_runtime::error::{LockUnpoisoned, failure};
use forge_provider_runtime::running_operation::{self, RunningOperation};
use std::sync::Arc;
use std::sync::atomic::Ordering;

const OPERATION: ProviderOperation = ProviderOperation::ThreadOpen;

impl CopilotProvider {
    pub(super) async fn open_thread(
        &self,
        context: OperationContext,
        request: SessionRequest,
    ) -> Result<OpenedSession, ProviderError> {
        request.validate_thread_owner()?;
        let id = BindingId::new(uuid::Uuid::new_v4().to_string())
            .map_err(|_| failure(OPERATION, ProviderErrorKind::Unknown))?;
        let running = RunningOperation::new(context.clone(), OPERATION);
        let worker = running.clone();
        let provider = self.clone();
        let interrupted = id.clone();
        let on_interrupt = running.clone().on_interrupt(async move {
            worker.finished().await;
            provider.close_binding(&interrupted).await
        });
        let provider = self.clone();
        let work = running.run(async move { provider.open_binding(id, request).await });
        self.operations.open(context, work, on_interrupt).await
    }

    /// Register the binding, start its native session, and close both if any step fails.
    ///
    /// A failed close leaves the binding registered, which keeps its thread and history reserved
    /// until shutdown collects the client.
    async fn open_binding(
        &self,
        id: BindingId,
        request: SessionRequest,
    ) -> Result<OpenedSession, ProviderError> {
        self.validate_open(&request)?;
        let (binding, events) = self.register_binding(id, request)?;
        let cause = match self.start_binding(&binding).await {
            Ok(opened) => {
                return Ok(OpenedSession {
                    binding: opened,
                    capabilities: capabilities(),
                    events,
                });
            }
            Err(cause) => cause,
        };
        // The close must finish even if the open was cancelled or timed out.
        let closed = running_operation::scope(None, self.close_binding(&binding.id)).await;
        Err(match closed {
            Ok(()) => cause,
            Err(cleanup) => cause.with_secondary(cleanup),
        })
    }

    fn validate_open(&self, request: &SessionRequest) -> Result<(), ProviderError> {
        let resources = &request.configuration.resources;
        let temporary_with_resources = matches!(request.history, SessionHistory::Temporary)
            && (!request.tools.is_empty()
                || request.tool_endpoint.is_some()
                || !resources.skill_overrides.is_empty()
                || !resources.mcp_overrides.is_empty());
        if temporary_with_resources
            || request.thread_id.as_str().trim().is_empty()
            || request.workspace.trim().is_empty()
        {
            return Err(failure(OPERATION, ProviderErrorKind::Rejected));
        }
        self.descriptor()
            .capability
            .validate_access(&request.configuration.access)
            .map_err(|_| failure(OPERATION, ProviderErrorKind::Rejected))
    }

    /// Register the only binding of this thread and native history before any native call.
    fn register_binding(
        &self,
        id: BindingId,
        request: SessionRequest,
    ) -> Result<(Arc<CopilotBinding>, ProviderEventStream), ProviderError> {
        let scope = EventScope::Binding {
            thread_id: request.thread_id.clone(),
        };
        let (sink, stream) = events::channel(id.clone(), scope);
        let callbacks = self.callback_router(&request, &sink);
        let mut bindings = self.bindings.lock_unpoisoned();
        // Shutdown sets `closed` and then fences the registered bindings under this lock.
        if self.closed.load(Ordering::Acquire) {
            return Err(failure(OPERATION, ProviderErrorKind::BindingClosed));
        }
        let history = request.history.resume_id();
        if bindings.values().any(|binding| {
            binding.owner == request.thread_id
                || history.is_some_and(|history| binding.uses_history(history))
        }) {
            return Err(failure(OPERATION, ProviderErrorKind::ResourceConflict));
        }
        let binding = CopilotBinding::new(id.clone(), request, sink, callbacks);
        bindings.insert(id, binding.clone());
        Ok((binding, stream))
    }

    /// Give every durable binding a private shell helper.
    fn callback_router(
        &self,
        request: &SessionRequest,
        sink: &ProviderEventSink,
    ) -> Arc<CallbackRouter> {
        let callbacks = Arc::new(CallbackRouter::new(self.closed.clone()));
        if !matches!(request.history, SessionHistory::Temporary) {
            let shell = Arc::new(crate::tools::shell_session::ShellSession::new(
                Arc::downgrade(&callbacks),
                request.thread_id.clone(),
                sink.clone(),
            ));
            shell.set_cleanup_runtime(self.runtime.cleanup_runtime());
            let _ = callbacks.shell.set(shell);
        }
        callbacks
    }

    async fn start_binding(
        &self,
        binding: &CopilotBinding,
    ) -> Result<SessionBinding, ProviderError> {
        let _admission = binding.admission.lock().await;
        let request = binding.request.lock_unpoisoned().clone();
        let (client, (_, reasoning)) = self
            .resolve_model(&request.workspace, &request.configuration.model)
            .await?;
        let resume = request.history.resume_id().map(|id| id.as_str().to_owned());
        binding.attach(&client, &request, reasoning, resume).await?;
        let provider_session_id = binding.provider_session_id(OPERATION)?;
        // Shutdown closes opened bindings itself. A binding it fenced while opening closes here.
        binding.opened.store(true, Ordering::Release);
        if binding.require_open(OPERATION).is_err() {
            return Err(
                ProviderOperationError::new(OPERATION, ProviderErrorKind::BindingClosed)
                    .at_phase(ProviderPhase::Close, FailureDisposition::Closed)
                    .into(),
            );
        }
        if let Some(running) = running_operation::current()
            && running.context.check_admission(OPERATION).is_err()
        {
            let reason = running.context.interrupted().await;
            return Err(reason.failure(
                OPERATION,
                ProviderPhase::Close,
                FailureDisposition::Closed,
            ));
        }
        Ok(SessionBinding {
            thread_id: binding.owner.clone(),
            id: binding.id.clone(),
            provider_session_id,
        })
    }

    /// Get the shared client with the native model and reasoning level a selection names.
    pub(super) async fn resolve_model(
        &self,
        workspace: &str,
        selection: &ModelSelection,
    ) -> Result<(CopilotClient, (Option<String>, Option<String>)), ProviderError> {
        let client = self.runtime.client(workspace).await?;
        let models = self.model_catalog.get_or_load(client.models()).await?;
        let selected = resolve_model_selection(selection, &models, &self.descriptor().capability)?;
        Ok((client, selected))
    }
}
