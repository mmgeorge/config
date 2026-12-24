//! Admit and settle the initial ACP prompt across any steering handoffs.

use super::configure::{configure_model, validate_configuration};
use super::steer::join_steer_tasks;
use super::turn::{AcpTurnDriver, ActiveInvocation, collect_invocation};
use super::usage::turn_usage;
use super::{AcpBinding, AcpProvider, wrong_invocation};
use crate::input::prompt_content;
use agent_client_protocol::v1::schema as acp;
use forge_provider_api::retained_operation::Interruption;
use forge_provider_api::session::{BindingId, InputAcceptance, PromptRequest};
use forge_provider_api::{
    FailureDisposition, OperationContext, ProviderError, ProviderErrorKind, ProviderOperation,
    ProviderPhase,
};
use forge_provider_runtime::error::{
    LockUnpoisoned, failure, reject_before_send, with_cleanup,
};
use forge_provider_runtime::{pending_input::PendingInput, prompt::PromptAdmission};
use std::sync::Arc;
use tokio::sync::Mutex;

impl AcpProvider {
    /// Install exact invocation collection ownership before submitting native input.
    async fn submit(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: PromptRequest,
        pending: PendingInput,
    ) -> Result<InputAcceptance, ProviderError> {
        context.check_admission(ProviderOperation::TurnStart)?;
        let thread = self.binding(binding, ProviderOperation::TurnStart)?;
        thread
            .native
            .callbacks()
            .ensure_admission(ProviderOperation::TurnStart)?;
        pending.check_admission(ProviderOperation::TurnStart)?;
        if thread.has_active_prompt() {
            return Err(failure(
                ProviderOperation::TurnStart,
                ProviderErrorKind::ExecutionActive,
            ));
        }
        let operation = pending.lock_prompt(&thread.operation).await?;
        thread.sink.check()?;
        pending.check_admission(ProviderOperation::TurnStart)?;
        context.check_admission(ProviderOperation::TurnStart)?;
        thread
            .native
            .callbacks()
            .ensure_admission(ProviderOperation::TurnStart)?;
        forge_provider_runtime::prompt::validate_binding(&request, binding, &thread.binding.thread_id)?;
        validate_configuration(&request.configuration.model, &request.configuration.access)?;
        let (admission, scope, task) = {
            let mut active = thread.active.lock_unpoisoned();
            pending.check_admission(ProviderOperation::TurnStart)?;
            context.check_admission(ProviderOperation::TurnStart)?;
            thread
                .native
                .callbacks()
                .ensure_admission(ProviderOperation::TurnStart)?;
            if active.is_some() {
                return Err(failure(
                    ProviderOperation::TurnStart,
                    ProviderErrorKind::ExecutionActive,
                ));
            }
            thread
                .settlements
                .reserve(&request.scope, request.input_coverage())?;
            *active = Some(ActiveInvocation::new(request.scope.clone(), Arc::default()));
            let scope = request.scope.clone();
            let address = forge_provider_api::TurnAddress {
                scope: scope.clone(),
                thread_id: request.thread_id.clone(),
                turn_id: request.turn_id.clone(),
            };
            let (admission, invocation) = PromptAdmission::new(request);
            let driver = Arc::new(AcpTurnDriver {
                thread: thread.clone(),
                scope: scope.clone(),
                invocation: Mutex::new(Some(invocation)),
            });
            let task = Arc::new(forge_provider_runtime::turn_runner::RetainedTurn::spawn(
                driver,
                thread.sink.invocation_sink(&scope)?,
                address,
            )?);
            active.as_mut().expect("active execution inserted").task = Some(task.clone());
            (admission, scope, task)
        };
        let collected_thread = thread.clone();
        let started_turn = task.clone();
        tokio::spawn(async move {
            collect_invocation(collected_thread, scope, task).await;
        });
        admission.accept(&pending, &started_turn, operation).await
    }
}

/// A native prompt, its cancellation signal, and the transcript position before sending.
struct NativePrompt {
    cancellation: Arc<crate::transport::PromptCancellation>,
    prompt: Vec<acp::ContentBlock>,
    transcript: Option<crate::events::transcript::TranscriptCursor>,
}

/// Send one admitted root prompt and settle the turn it starts.
///
/// The prompt's reply ends the turn unless a steer took it over. Antigravity then answers the
/// prompt at once and the last steer's reply ends the turn, so settlement waits for every reply.
pub(super) async fn run_prompt(
    thread: Arc<AcpBinding>,
    request: PromptRequest,
    accepted: tokio::sync::oneshot::Sender<Result<InputAcceptance, ProviderError>>,
    start: forge_provider_api::NativeTurnStart,
) -> Result<forge_provider_api::TurnResult, ProviderError> {
    let mut accepted = Some(accepted);
    let result = async {
        let cancellation = thread
            .active_cancellation(&request.scope)
            .ok_or_else(wrong_invocation)?;
        admit_prompt(&thread, &request, &cancellation).await?;
        // Configuration and close wait for this whole turn, including its steers' replies.
        let _operation = thread.operation.lock().await;
        let native_prompt = begin_prompt(&thread, &request, start).await?;
        let native_end = send_prompt(&thread, &request, &native_prompt).await?;
        if let Some(sender) = accepted.take() {
            let _ = sender.send(Ok(InputAcceptance {
                submission_id: request.submission_id.clone(),
            }));
        }
        settle_prompt(&thread, &request, native_prompt, native_end).await
    }
    .await;
    match result {
        Ok(result) => Ok(result),
        Err(error) => Err(fail_prompt(&thread, error, accepted.take()).await),
    }
}

/// Wait for the host's admission checks, rejecting a prompt that a stop prevented.
async fn admit_prompt(
    thread: &AcpBinding,
    request: &PromptRequest,
    cancellation: &crate::transport::PromptCancellation,
) -> Result<(), ProviderError> {
    let admitted = tokio::select! {
        biased;
        _ = cancellation.token.cancelled() => Err(ProviderError::Cancelled),
        result = request.turn_control.before_send(&request.scope) => result,
    };
    if let Err(error) = admitted {
        return Err(thread.settlements.reject_unsent(request, error).await);
    }
    if !thread.native.callbacks().is_admitting() || cancellation.token.is_cancelled() {
        return Err(thread
            .settlements
            .reject_unsent(request, ProviderError::Cancelled)
            .await);
    }
    Ok(())
}

/// Start native observation, encode the prompt, and apply its model before anything is sent.
///
/// The caller holds the binding's operation lock.
async fn begin_prompt(
    thread: &AcpBinding,
    request: &PromptRequest,
    start: forge_provider_api::NativeTurnStart,
) -> Result<NativePrompt, ProviderError> {
    let cancellation = thread
        .active_cancellation(&request.scope)
        .ok_or_else(wrong_invocation)?;
    // A stop prevents the send; any other failure is the prompt's own.
    let reject = |error: ProviderError| async move {
        if error.is_clean_cancellation() {
            thread.settlements.reject_unsent(request, error).await
        } else {
            reject_before_send(&request.receipt, error).await
        }
    };
    thread.sink.check()?;
    let event_sink = thread.sink.invocation_sink(&request.scope)?;
    if let Err(error) = thread
        .native
        .callbacks()
        .begin_native(
            thread.native.session_id().as_str(),
            event_sink,
            request.permissions.clone(),
        )
        .await
    {
        let error = if cancellation.token.is_cancelled() {
            ProviderError::Cancelled
        } else {
            error
        };
        return Err(reject(error).await);
    }
    thread.native.callbacks().install_native_start(start).await;
    thread
        .native
        .callbacks()
        .address(thread.native.session_id().as_str())
        .await
        .ok_or_else(|| failure(ProviderOperation::TurnStart, ProviderErrorKind::Protocol))?;
    let current_model = thread.native_model.lock().await.clone();
    let prelude = thread.native.prompt_instructions();
    let prompt = match prompt_content(request, thread.native.supports_images(), prelude) {
        Ok(prompt) => prompt,
        Err(error) => return Err(reject_before_send(&request.receipt, error).await),
    };
    if let Err(error) = configure_model(
        thread,
        &request.configuration.model,
        &current_model,
        request.execution,
        Some(&cancellation),
    )
    .await
    {
        let error = error.for_operation(ProviderOperation::TurnStart);
        if matches!(&error, ProviderError::Failure { failure, .. }
            if failure.disposition() == FailureDisposition::Invalidated)
        {
            thread.invalidate(error.clone()).await;
        }
        return Err(reject(error).await);
    }
    *thread.native_model.lock().await = request.configuration.model.clone();
    let transcript = thread.native.transcript_cursor().await;
    let cancellation = thread
        .active_cancellation(&request.scope)
        .ok_or_else(wrong_invocation)?;
    if cancellation.token.is_cancelled() || !thread.native.callbacks().is_admitting() {
        return Err(thread
            .settlements
            .reject_unsent(request, ProviderError::Cancelled)
            .await);
    }
    thread.sink.check()?;
    Ok(NativePrompt {
        cancellation,
        prompt,
        transcript,
    })
}

/// Send the prompt and wait for its own reply.
///
/// With no steer that reply ends the turn. A steer makes Antigravity answer it at once, and the
/// turn then continues under the steer's request.
async fn send_prompt(
    thread: &AcpBinding,
    request: &PromptRequest,
    native_prompt: &NativePrompt,
) -> Result<crate::transport::response::NativePromptEnd, ProviderError> {
    let cancellation = &native_prompt.cancellation;
    let response = thread
        .native
        .submit(
            crate::input::AcpSubmission::Prompt,
            acp::PromptRequest::new(
                acp::SessionId::new(thread.native.session_id().as_str()),
                native_prompt.prompt.clone(),
            ),
            Some(request.receipt.clone()),
            Some(&request.send),
            Some(cancellation),
            None,
        )
        .await;
    match response {
        Ok(_) => {}
        Err(error)
            if error.is_clean_cancellation()
                || matches!(&error, ProviderError::OperationAndCleanupFailed { cause, .. }
                    if cause.is_clean_cancellation()) =>
        {
            // The submission already settled the receipt; keep the input for the stop to return.
            thread.settlements.reject(request);
            return Err(error);
        }
        Err(error) => {
            cancellation.seal();
            cancellation.wait_for_replies().await;
            let _steering = thread.steering.write().await;
            let started = thread.native.callbacks().execution_started().await;
            let proven_unconsumed = match &error {
                ProviderError::InputNotConsumed(None) => true,
                ProviderError::Failure {
                    failure: native, ..
                } => {
                    native.kind() == ProviderErrorKind::Rejected
                        && native.disposition() == FailureDisposition::Unchanged
                }
                _ => false,
            };
            if !proven_unconsumed {
                thread.invalidate(error.clone()).await;
            } else if !started {
                thread.native.callbacks().revoke_callbacks().await;
            }
            let cleanup = thread
                .native
                .callbacks()
                .finish(forge_provider_api::turn::TurnOutcome::uncertain_failure())
                .await
                .err();
            return Err(with_cleanup(error, cleanup.into_iter().collect()));
        }
    }
    thread
        .native
        .prompt_end(&forge_provider_api::CoveredInput::new(
            request.submission_id.clone(),
            request.attempt_id.clone(),
        ))
        .ok_or_else(|| failure(ProviderOperation::TurnStart, ProviderErrorKind::Protocol))
}

/// Wait for every steer's reply, then finish the turn with the last reply's outcome and usage.
async fn settle_prompt(
    thread: &AcpBinding,
    request: &PromptRequest,
    native_prompt: NativePrompt,
    native_end: crate::transport::response::NativePromptEnd,
) -> Result<forge_provider_api::TurnResult, ProviderError> {
    native_prompt.cancellation.wait_for_replies().await;
    join_steer_tasks(thread, &request.scope).await;
    let _steering_boundary = thread.steering.write().await;
    join_steer_tasks(thread, &request.scope).await;
    if let Some(error) = thread.native.callbacks().binding_failure().await {
        thread.invalidate(error.clone()).await;
        return Err(error);
    }
    let steering_end = thread
        .with_active(&request.scope, |active| active.steering_end)
        .ok_or_else(wrong_invocation)?;
    // Handoff replies end only the request a steer interrupted; the latest reply ends the turn.
    let native_end = steering_end.map_or(native_end, |end| native_end.latest(end));
    let completed_at_ms = native_end.completed_at_ms();
    let outcome = match native_end.outcome() {
        crate::PromptOutcome::Completed(reason) => {
            forge_provider_api::turn::TurnOutcome::Completed {
                stop_reason: reason,
            }
        }
        crate::PromptOutcome::Cancelled => forge_provider_api::turn::TurnOutcome::Interrupted,
        crate::PromptOutcome::Unknown => forge_provider_api::turn::TurnOutcome::Unknown,
    };
    if outcome == forge_provider_api::turn::TurnOutcome::Interrupted
        && !thread.native.callbacks().execution_started().await
    {
        thread.native.callbacks().finish(outcome).await?;
        return Err(ProviderError::Cancelled);
    }
    thread.native.callbacks().observe_native_start(completed_at_ms).await?;
    let transcript = native_prompt.transcript.filter(|_| steering_end.is_some());
    thread.native.callbacks().finish_with_transcript(outcome, transcript).await?;
    let usage = match turn_usage(request, &native_end, completed_at_ms) {
        Ok(usage) => usage,
        Err(error) => {
            tracing::warn!(%error, "Could not record Antigravity turn usage");
            None
        }
    };
    forge_provider_api::TurnResult::new(
        outcome,
        completed_at_ms,
        None,
        thread.settlements.coverage(&request.scope)?,
        usage.into_iter().collect(),
        None,
    )
    .map_err(|source| {
        failure(ProviderOperation::TurnStart, ProviderErrorKind::Protocol).with_source(source)
    })
}

/// End a prompt that failed after admission, closing any native work it started.
async fn fail_prompt(
    thread: &AcpBinding,
    mut error: ProviderError,
    accepted: Option<tokio::sync::oneshot::Sender<Result<InputAcceptance, ProviderError>>>,
) -> ProviderError {
    if thread.native.callbacks().has_active_turn().await {
        thread.native.callbacks().revoke_callbacks().await;
        if let Err(cleanup) = thread
            .native
            .callbacks()
            .finish(forge_provider_api::turn::TurnOutcome::uncertain_failure())
            .await
        {
            error = with_cleanup(error, vec![cleanup]);
        }
    }
    if let Some(sender) = accepted {
        let _ = sender.send(Err(error.clone()));
    }
    error
}

pub(super) async fn turn_start(
    adapter: &AcpProvider,
    context: OperationContext,
    binding: &BindingId,
    request: PromptRequest,
) -> Result<InputAcceptance, ProviderError> {
    let pending = adapter
        .pending_inputs
        .register_prompt(binding, &context, &request)?;
    let provider = adapter.clone();
    let cleanup_provider = adapter.clone();
    let binding = binding.clone();
    let cleanup_binding = binding.clone();
    let scope = request.scope.clone();
    let payload = (binding.clone(), request.identity());
    let worker_context = context.clone();
    adapter
        .operations
        .submit
        .observe(
            context,
            ProviderOperation::TurnStart,
            payload,
            async move {
                provider
                    .submit(worker_context, &binding, request, pending)
                    .await
            },
            move |interruption| {
                Interruption::new(
                    interruption.failure(
                        ProviderOperation::TurnStart,
                        ProviderPhase::Dispatch,
                        FailureDisposition::Uncertain,
                    ),
                    async move {
                        cleanup_provider
                            .collect_interrupted_input(&cleanup_binding, scope)
                            .await
                    },
                )
            },
        )
        .await
}
