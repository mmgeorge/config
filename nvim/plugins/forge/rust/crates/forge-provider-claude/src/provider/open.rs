//! Validate the Claude runtime and open a retained binding.

use super::ClaudeProvider;
use super::configure::effort_level;
use super::history::reconcile_or_release_stopped_input;
use super::session::ClaudeSession;
use crate::process::ThreadLaunch;
use crate::thread_events::ThreadEvents;
use crate::transport::thread::{ClaudeThread, ThreadOptions};
use forge_provider_api::session::{BindingId, SessionBinding, SessionRequest};
use forge_provider_api::{
    FailureDisposition, OperationContext, ProviderError, ProviderErrorKind, ProviderOperation,
    ProviderPhase, events,
};
use forge_provider_runtime::dedicated::{
    DedicatedBinding, HistoryReservation, validate_configuration,
};
use forge_provider_runtime::error::failure;
use forge_provider_runtime::operations::collect_processes;
use forge_provider_runtime::resource_cleanup::ResourceCleanup;
use std::sync::Arc;
use tokio::sync::Mutex;

pub(super) async fn open_thread(
    adapter: &ClaudeProvider,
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

/// Validate the selected CLI before each catalog probe or replacement process.
pub(super) async fn validate_runtime(
    adapter: &ClaudeProvider,
    context: &OperationContext,
) -> Result<(), ProviderError> {
    let requirement = crate::process::runtime_requirement(adapter.launcher.executable());
    if !adapter.launcher.available() {
        return Err(requirement.probe_failed().into());
    }
    let cleanup = adapter.bindings.cleanup.scope();
    let version = adapter.launcher.version(context, &cleanup).await;
    let version = match version {
        Ok(version) => version,
        Err(error) => {
            let primary = ProviderError::from(requirement.probe_failed()).with_source(error);
            return match cleanup.shutdown().await {
                Ok(()) => Err(primary),
                Err(error) => Err(primary.with_secondary(error)),
            };
        }
    };
    requirement.validate(Some(&version))?;
    Ok(())
}

/// Open native history under retained admission and publish one owned reader.
async fn open_native_thread(
    adapter: &ClaudeProvider,
    context: OperationContext,
    mut request: SessionRequest,
    cleanup: ResourceCleanup,
) -> Result<forge_provider_api::OpenedSession, ProviderError> {
    adapter.bindings
        .check_admission(&context, ProviderOperation::ThreadOpen)?;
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
            ProviderErrorKind::Policy,
        ));
    }
    validate_configuration(&request.configuration.model, &request.configuration.access)?;
    validate_runtime(adapter, &context).await?;
    context.check_admission(ProviderOperation::ThreadOpen)?;
    let _history = adapter
        .bindings
        .lock_history(&context, ProviderOperation::ThreadOpen)
        .await?;
    adapter.bindings
        .replace_binding(&request.thread_id, request.history.resume_id())
        .await?;
    let (session_id, start) = match request.history.resume_id() {
        Some(resume) => (
            resume.as_str().to_owned(),
            ThreadLaunch::resume(resume.as_str().to_owned()),
        ),
        None if isolated => (uuid::Uuid::new_v4().to_string(), ThreadLaunch::Ephemeral),
        None => {
            let session_id = uuid::Uuid::new_v4().to_string();
            adapter.unstarted_threads.mint(&session_id);
            (session_id.clone(), ThreadLaunch::Fresh { session_id })
        }
    };
    let provider_session_id: forge_provider_api::ProviderSessionId =
        session_id.clone().try_into().map_err(|error| {
            failure(ProviderOperation::ThreadOpen, ProviderErrorKind::Protocol)
                .with_source(error)
        })?;
    adapter.bindings
        .reserve_history(
            provider_session_id.clone(),
            HistoryReservation {
                operation_id: context.id().clone(),
                owner: request.thread_id.clone(),
                cleanup: cleanup.clone(),
            },
        )
        .await?;
    context.check_admission(ProviderOperation::ThreadOpen)?;
    let binding_id = BindingId::new(uuid::Uuid::new_v4().to_string()).map_err(|error| {
        failure(ProviderOperation::ThreadOpen, ProviderErrorKind::Unknown).with_source(error)
    })?;
    let scope = forge_provider_api::EventScope::Binding {
        thread_id: request.thread_id.clone(),
    };
    let (sink, stream) = events::channel(binding_id.clone(), scope);
    let process_owner = request
        .resource_lease
        .as_ref()
        .and_then(|lease| lease.process_owner());
    cleanup.retain_lease(request.resource_lease.take());
    let interactive = request.mode == forge_provider_api::SessionMode::Interactive && !isolated;
    let mut selection = request.configuration.resources.clone();
    selection.native_agents &= interactive;
    let events = Arc::new(ThreadEvents::new(adapter.bindings.admission.clone()));
    events.replace_host_tools(request.tools.clone());
    let requested_model = &request.configuration.model;
    let options = ThreadOptions {
        process_owner,
        workspace: request.workspace.clone(),
        system_instructions: request.system_instructions.clone(),
        resources: crate::process::ResourceSettings::new(&selection),
        model: requested_model.model.clone(),
        effort: effort_level(&requested_model.reasoning),
        planning: false,
    };
    let thread = match ClaudeThread::open(
        adapter.launcher.clone(),
        events.clone(),
        session_id,
        start,
        options,
        adapter.unstarted_threads.clone(),
        &cleanup,
    )
    .await
    {
        Ok(thread) => thread,
        Err(error) => {
            events.invalidate_binding(error.clone()).await;
            return Err(match cleanup.shutdown().await {
                Ok(()) => error,
                Err(collection) => error.with_secondary(collection),
            });
        }
    };
    let models = thread.workspace_models().await;
    if !models.is_empty() {
        adapter.model_catalog.seed(models);
    }
    let binding = SessionBinding {
        thread_id: request.thread_id.clone(),
        id: binding_id,
        provider_session_id: (!isolated).then_some(provider_session_id),
    };
    let session = ClaudeSession {
        interactive,
        repair: (!isolated)
            .then(|| adapter.stopped_input_repair(thread.id()))
            .flatten(),
        thread,
        events,
        selection: Mutex::new(selection),
        ledger: Mutex::new(Vec::new()),
        fork_point: std::sync::Mutex::new(None),
    };
    let retained = DedicatedBinding::new(binding.clone(), session, sink, cleanup.clone());
    if let Some(journal) = retained.native.repair.as_ref()
        && let Err(error) = reconcile_or_release_stopped_input(
            &retained.native.thread,
            journal,
            ProviderOperation::ThreadOpen,
        )
        .await
    {
        return Err(match cleanup.shutdown().await {
            Ok(()) => error,
            Err(collection) => error.with_secondary(collection),
        });
    }
    adapter.bindings.insert(retained.clone()).await;
    let capabilities = retained.native.capabilities().await;
    retained
        .native
        .events
        .install_capabilities(retained.sink.clone(), capabilities.clone())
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
