//! Reserve native history and launch a binding with its own ACP streams.

use super::configure::{capabilities, configure_model};
use super::{AntigravityProvider, runtime_unavailable};
use crate::callbacks::AcpCallbacks;
use crate::thread::{AcpThread, ThreadOptions};
use forge_provider_api::events;
use forge_provider_api::session::{BindingId, SessionBinding, SessionRequest};
use forge_provider_api::{
    FailureDisposition, OperationContext, ProviderError, ProviderErrorKind, ProviderOperation,
    ProviderPhase,
};
use forge_provider_runtime::dedicated::{
    DedicatedBinding, HistoryReservation, validate_configuration,
};
use forge_provider_runtime::error::failure;
use forge_provider_runtime::operations::collect_processes;
use forge_provider_runtime::resource_cleanup::ResourceCleanup;
use std::sync::Arc;

pub(super) async fn open_thread(
    adapter: &AntigravityProvider,
    context: OperationContext,
    request: SessionRequest,
) -> Result<forge_provider_api::OpenedSession, ProviderError> {
    request.validate_thread_owner()?;
    let provider = adapter.clone();
    let worker_context = context.clone();
    let cleanup = adapter.bindings.cleanup.scope();
    let on_interrupt = collect_processes(
        cleanup.clone(),
        ProviderOperation::ThreadOpen,
        ProviderPhase::TransportSetup,
        FailureDisposition::Uncertain,
    );
    adapter.bindings
        .operations
        .open(
            context,
            async move {
                open_native_thread(&provider, worker_context, request, cleanup)
                    .await
            },
            on_interrupt,
        )
        .await
}

/// Open native history under retained admission and publish one owned reader.
async fn open_native_thread(
    adapter: &AntigravityProvider,
    context: OperationContext,
    mut request: SessionRequest,
    cleanup: ResourceCleanup,
) -> Result<forge_provider_api::OpenedSession, ProviderError> {
    adapter.bindings
        .check_admission(&context, ProviderOperation::ThreadOpen)?;
    validate_configuration(&request.configuration.model, &request.configuration.access)?;
    request.configuration.resources.native_agents &= request.mode
        == forge_provider_api::SessionMode::Interactive
        && matches!(
            request.history,
            forge_provider_api::SessionHistory::Durable { .. }
        );
    let command = crate::runtime::resolve(&adapter.command)
        .map_err(|error| runtime_unavailable(ProviderOperation::ThreadOpen, error))?;
    context.check_admission(ProviderOperation::ThreadOpen)?;
    let _history = adapter
        .bindings
        .lock_history(&context, ProviderOperation::ThreadOpen)
        .await?;
    adapter.bindings
        .replace_binding(&request.thread_id, request.history.resume_id())
        .await?;
    let reservation = HistoryReservation {
        operation_id: context.id().clone(),
        owner: request.thread_id.clone(),
        cleanup: cleanup.clone(),
    };
    if let Some(resume) = request.history.resume_id() {
        adapter.bindings
            .reserve_history(resume.clone(), reservation.clone())
            .await?;
    }
    context.check_admission(ProviderOperation::ThreadOpen)?;
    let binding_id = BindingId::new(uuid::Uuid::new_v4().to_string()).map_err(|source| {
        failure(ProviderOperation::ThreadOpen, ProviderErrorKind::Unknown).with_source(source)
    })?;
    let scope = forge_provider_api::EventScope::Binding {
        thread_id: request.thread_id.clone(),
    };
    let (sink, stream) = events::channel(binding_id.clone(), scope);
    let (profile, native_servers) = crate::profile::create(&adapter.runtime_root, &request)?;
    let profile = cleanup.retain_profile(profile);
    let process_owner = request
        .resource_lease
        .as_ref()
        .and_then(|lease| lease.process_owner());
    cleanup.retain_lease(request.resource_lease.take());
    let state = Arc::new(AcpCallbacks::new(
        adapter.bindings.admission.clone(),
        request.workspace.clone(),
    ));
    let native = match AcpThread::open(
        crate::AcpLaunch {
            connector: adapter.connector.as_deref(),
            process_owner,
            command: &command,
            workspace: &request.workspace,
            profile: Some(profile.path()),
        },
        state.clone(),
        ThreadOptions {
            resume_session: request.history.resume_id().cloned(),
            tool_endpoint: request.tool_endpoint.clone(),
            native_servers,
            system_instructions: request.system_instructions.clone(),
            selection: request.configuration.resources.clone(),
        },
        &cleanup,
    )
    .await
    {
        Ok(native) => native,
        Err(cause) => {
            // A failed open has no public binding whose close can release its profile and lease.
            return Err(match cleanup.shutdown().await {
                Ok(()) => cause,
                Err(cleanup) => cause.with_secondary(cleanup),
            });
        }
    };
    let session_id = native.session_id().clone();
    // A new session can alias history that another thread's open is still writing.
    if let Err(cause) = adapter
        .bindings
        .claim_opened_history(session_id.clone(), reservation)
        .await
    {
        state.gate.invalidate(cause.clone()).await;
        return Err(match cleanup.shutdown().await {
            Ok(()) => cause,
            Err(cleanup) => cause.with_secondary(cleanup),
        });
    }
    if request.history.resume_id().is_none() {
        let models = native.workspace_models().await;
        if !models.is_empty() {
            adapter.model_catalog.seed(models);
        }
    }
    let binding = SessionBinding {
        thread_id: request.thread_id.clone(),
        id: binding_id,
        provider_session_id: Some(session_id),
    };
    if native.selection.native_agents && native.reports_children() {
        state.enable_child_events(profile.path());
    }
    let requested_model = request.configuration.model.clone();
    let retained = DedicatedBinding::new(binding.clone(), native, sink, cleanup);
    adapter.bindings.insert(retained.clone()).await;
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
        return Err(adapter.bindings.abandon(&retained, error).await);
    }
    *retained.native.model.lock().await = requested_model;
    let capabilities = capabilities(&retained.native).await;
    retained
        .native
        .callbacks()
        .install_capabilities(
            retained.native.session_id().as_str(),
            retained.sink.clone(),
            capabilities.clone(),
        )
        .await;
    if let Err(cause) = retained.check_current(&context, ProviderOperation::ThreadOpen) {
        return Err(adapter.bindings.abandon(&retained, cause).await);
    }
    Ok(forge_provider_api::OpenedSession {
        binding,
        capabilities,
        events: stream,
    })
}
