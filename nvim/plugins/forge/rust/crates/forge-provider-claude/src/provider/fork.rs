//! Copy native history from a live thread or an owned checkpoint.

use super::ClaudeProvider;
use super::configure::effort_level;
use super::history::reconcile_stopped_input;
use super::interrupt::withdraw_unanswered_request;
use super::session::HistoryTip;
use crate::process::ThreadLaunch;
use crate::stopped_input::StoppedInputRepair;
use crate::thread_events::ThreadEvents;
use crate::transport::thread::{ClaudeThread, ThreadOptions};
use forge_provider_api::{
    FailureDisposition, OperationContext, ProviderError, ProviderErrorKind, ProviderOperation,
    ProviderPhase,
};
use forge_provider_runtime::dedicated::validate_configuration;
use forge_provider_runtime::error::{LockUnpoisoned, failure, operation_failure};
use forge_provider_runtime::operations::without_cleanup;
use std::sync::Arc;

pub(super) async fn fork_thread(
    adapter: &ClaudeProvider,
    context: OperationContext,
    request: forge_provider_api::SessionForkRequest,
) -> Result<forge_provider_api::ProviderSessionId, ProviderError> {
    let provider = adapter.clone();
    let worker_context = context.clone();
    adapter.bindings
        .operations
        .fork(
            context,
            async move { copy_thread_history(&provider, worker_context, request).await },
            without_cleanup(
                ProviderOperation::ThreadFork,
                ProviderPhase::ReadingResult,
                FailureDisposition::Uncertain,
            ),
        )
        .await
}

/// Reconcile a checkpoint fork's source before the fork helper can read its history.
async fn repair_fork_source(
    adapter: &ClaudeProvider,
    source: &str,
    journal: &StoppedInputRepair,
    options: &ThreadOptions,
) -> Result<(), ProviderError> {
    const OPERATION: ProviderOperation = ProviderOperation::ThreadFork;
    let live = adapter
        .bindings
        .find(|binding| binding.native.thread.id() == source);
    if let Some(live) = live {
        let _operation = live.operation.lock().await;
        live.require_idle(OPERATION).await?;
        return reconcile_stopped_input(&live.native.thread, journal, OPERATION).await;
    }
    let cleanup = adapter.bindings.cleanup.scope();
    let result = async {
        let thread = ClaudeThread::open(
            adapter.launcher.clone(),
            Arc::new(ThreadEvents::new(adapter.bindings.admission.clone())),
            source.to_owned(),
            ThreadLaunch::resume(source.to_owned()),
            options.clone(),
            adapter.unstarted_threads.clone(),
            &cleanup,
        )
        .await?;
        reconcile_stopped_input(&thread, journal, OPERATION).await
    }
    .await;
    match (result, cleanup.shutdown().await) {
        (Ok(()), result) | (result, Ok(())) => result,
        (Err(error), Err(cleanup)) => Err(error.with_secondary(cleanup)),
    }
}

/// Copy native history into a separately owned native thread.
async fn copy_thread_history(
    adapter: &ClaudeProvider,
    context: OperationContext,
    request: forge_provider_api::session::SessionForkRequest,
) -> Result<forge_provider_api::ProviderSessionId, ProviderError> {
    context.check_admission(ProviderOperation::ThreadFork)?;
    validate_configuration(
        &request.target.configuration.model,
        &request.target.configuration.access,
    )?;
    let cleanup = adapter.bindings.cleanup.scope();
    let options = ThreadOptions {
        process_owner: None,
        workspace: request.target.workspace.clone(),
        system_instructions: request.target.system_instructions.clone(),
        resources: crate::process::ResourceSettings::new(
            &request.target.configuration.resources,
        ),
        model: request.target.configuration.model.model.clone(),
        effort: effort_level(&request.target.configuration.model.reasoning),
        planning: false,
    };
    let target_id = uuid::Uuid::new_v4().to_string();
    let result = match &request.source {
        forge_provider_api::ForkSource::Binding(binding) => {
            let bound = adapter.bindings.get(binding, ProviderOperation::ThreadFork)?;
            bound
                .gate()
                .ensure_admission(ProviderOperation::ThreadFork)?;
            if request.target.thread_id == bound.binding.thread_id {
                return Err(failure(
                    ProviderOperation::ThreadFork,
                    ProviderErrorKind::WrongInvocation,
                ));
            }
            let _operation = bound.operation.lock().await;
            bound.sink.check()?;
            context.check_admission(ProviderOperation::ThreadFork)?;
            bound
                .gate()
                .ensure_admission(ProviderOperation::ThreadFork)?;
            if bound
                .require_idle(ProviderOperation::ThreadFork)
                .await
                .is_ok()
            {
                withdraw_unanswered_request(&bound, ProviderOperation::ThreadFork).await?;
            }
            let fork_point = match bound.native.fork_point.lock_unpoisoned().as_ref() {
                Some(HistoryTip::Rewound(checkpoint)) => Some(checkpoint.clone()),
                Some(HistoryTip::Latest) | None => None,
            };
            bound
                .native
                .thread
                .fork(&target_id, fork_point, options, &cleanup)
                .await
        }
        forge_provider_api::ForkSource::Checkpoint {
            provider_session_id,
            checkpoint,
        } => {
            if let Some(journal) = adapter.stopped_input_repair(provider_session_id.as_str())
                && journal
                    .load()
                    .map_err(|error| {
                        crate::stopped_input::failure(ProviderOperation::ThreadFork, error)
                    })?
                    .is_some()
            {
                let _history = adapter
                    .bindings
                    .lock_history(&context, ProviderOperation::ThreadFork)
                    .await?;
                repair_fork_source(adapter, provider_session_id.as_str(), &journal, &options)
                    .await?;
            }
            crate::transport::thread::copy_history(
                &*adapter.launcher,
                &adapter.unstarted_threads,
                provider_session_id.as_str(),
                &target_id,
                Some(checkpoint.as_str().to_owned()),
                options,
                &cleanup,
            )
            .await
        }
    };
    let collected = cleanup.shutdown().await;
    let result = match (result, collected) {
        (Ok(()), Ok(())) => Ok(()),
        (Err(error), Ok(())) => Err(error),
        (Ok(()), Err(collection)) => Err(collection),
        (Err(error), Err(collection)) => Err(error.with_secondary(collection)),
    };
    result.map_err(|error| {
        operation_failure(
            ProviderOperation::ThreadFork,
            &error,
            ProviderPhase::ReadingResult,
            FailureDisposition::Uncertain,
        )
    })?;
    let id = target_id.try_into().map_err(|error| {
        failure(ProviderOperation::ThreadFork, ProviderErrorKind::Protocol).with_source(error)
    })?;
    Ok(id)
}
