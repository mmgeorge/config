//! Admit and settle the initial ACP prompt across any steering handoffs.

use super::configure::{configure_model, validate_configuration};
use super::operation::OperationRecord;
use super::steer::join_steer_completions;
use super::turn::{
    AcpTurnDriver, ActiveExecution, PromptInvocation, collect_invocation, covered_inputs,
};
use super::usage::turn_usage;
use super::{AcpBinding, AcpProvider, wrong_invocation};
use crate::input::prompt_content;
use agent_client_protocol::v1::schema as acp;
use forge_provider_api::retained_operation::Interruption;
use forge_provider_api::session::{BindingId, InputAcceptance, PromptRequest};
use forge_provider_api::{
    FailureDisposition, OperationContext, ProviderError, ProviderFailureKind, ProviderOperation,
    ProviderPhase,
};
use forge_provider_runtime::error::{
    LockUnpoisoned, failure, reject_before_dispatch, with_cleanup,
};
use forge_provider_runtime::pending_input::PendingInput;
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
        let session = self.binding(binding, ProviderOperation::TurnStart)?;
        session
            .state
            .ensure_admission(ProviderOperation::TurnStart)?;
        pending.check_admission(ProviderOperation::TurnStart)?;
        if session.has_active_prompt() {
            return Err(failure(
                ProviderOperation::TurnStart,
                ProviderFailureKind::ExecutionActive,
            ));
        }
        let admission = tokio::select! {
            biased;
            _ = pending.cancelled() => return Err(pending.check_admission(ProviderOperation::TurnStart).expect_err("sticky pending prevention rejects admission")),
            admission = session.operation.lock() => admission,
        };
        session.sink.check()?;
        pending.check_admission(ProviderOperation::TurnStart)?;
        context.check_admission(ProviderOperation::TurnStart)?;
        session
            .state
            .ensure_admission(ProviderOperation::TurnStart)?;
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
        validate_configuration(&request.configuration.model, &request.configuration.access)?;
        let (acceptance, scope, task, started) = {
            let mut active = session.active.lock_unpoisoned();
            pending.check_admission(ProviderOperation::TurnStart)?;
            context.check_admission(ProviderOperation::TurnStart)?;
            session
                .state
                .ensure_admission(ProviderOperation::TurnStart)?;
            if active.is_some() {
                return Err(failure(
                    ProviderOperation::TurnStart,
                    ProviderFailureKind::ExecutionActive,
                ));
            }
            {
                let mut settlements = session.settlements.lock_unpoisoned();
                if settlements.contains_key(&request.scope) {
                    return Err(failure(
                        ProviderOperation::TurnStart,
                        ProviderFailureKind::WrongInvocation,
                    ));
                }
                settlements.insert(request.scope.clone(), Arc::new(OperationRecord::new()));
            }
            session
                .covered_inputs
                .lock_unpoisoned()
                .insert(request.scope.clone(), request.input_coverage());
            *active = Some(ActiveExecution::new(request.scope.clone(), Arc::default()));
            let (started, start) = tokio::sync::oneshot::channel();
            let (accepted, acceptance) = tokio::sync::oneshot::channel();
            let scope = request.scope.clone();
            let address = forge_provider_api::TurnAddress {
                scope: scope.clone(),
                thread_id: request.thread_id.clone(),
                turn_id: request.turn_id.clone(),
            };
            let driver = Arc::new(AcpTurnDriver {
                session: session.clone(),
                scope: scope.clone(),
                invocation: Mutex::new(Some(PromptInvocation {
                    request,
                    accepted,
                    admission: start,
                })),
            });
            let task = Arc::new(forge_provider_runtime::turn_runner::RetainedTurn::spawn(
                driver,
                session.sink.invocation_sink(&scope)?,
                address,
            )?);
            active.as_mut().expect("active execution inserted").task = Some(task.clone());
            (acceptance, scope, task, started)
        };
        let collected_session = session.clone();
        let started_turn = task.clone();
        tokio::spawn(async move {
            collect_invocation(collected_session, scope, task).await;
        });
        pending.registered();
        let _ = started.send(());
        drop(admission);
        let accepted = match acceptance.await {
            Ok(result) => result?,
            Err(source) => {
                started_turn.started().await?;
                return Err(
                    failure(ProviderOperation::TurnStart, ProviderFailureKind::Transport)
                        .with_source(source),
                );
            }
        };
        started_turn.started().await?;
        Ok(accepted)
    }
}

/// The prompt content and transcript position a prepared root prompt is dispatched with.
struct PreparedPrompt {
    cancellation: Arc<crate::transport::PromptCancellation>,
    prompt: Vec<acp::ContentBlock>,
    transcript: Option<crate::events::transcript::TranscriptCursor>,
}

/// Run one admitted root prompt: prepare it, dispatch it, then settle the turn it starts.
///
/// The prompt's reply ends the turn unless a steer took it over. Antigravity then answers the
/// prompt at once and the last steer's reply ends the turn, so settlement waits for every reply.
pub(super) async fn run_prompt(
    session: Arc<AcpBinding>,
    request: PromptRequest,
    accepted: tokio::sync::oneshot::Sender<Result<InputAcceptance, ProviderError>>,
    start: forge_provider_api::NativeTurnStart,
) -> Result<forge_provider_api::TurnResult, ProviderError> {
    let mut accepted = Some(accepted);
    let result = async {
        let cancellation = session
            .active_cancellation(&request.scope)
            .ok_or_else(wrong_invocation)?;
        admit_prompt(&session, &request, &cancellation).await?;
        // Configuration and close wait for this whole turn, including its steers' replies.
        let _operation = session.operation.lock().await;
        let prepared = prepare_prompt(&session, &request, start).await?;
        let native_end = dispatch_prompt(&session, &request, &prepared).await?;
        if let Some(sender) = accepted.take() {
            let _ = sender.send(Ok(InputAcceptance {
                submission_id: request.submission_id.clone(),
            }));
        }
        settle_prompt(&session, &request, prepared, native_end).await
    }
    .await;
    match result {
        Ok(result) => Ok(result),
        Err(error) => Err(fail_prompt(&session, error, accepted.take()).await),
    }
}

/// Wait for the host's admission checks, rejecting a prompt that a stop prevented.
async fn admit_prompt(
    session: &AcpBinding,
    request: &PromptRequest,
    cancellation: &crate::transport::PromptCancellation,
) -> Result<(), ProviderError> {
    let preparation = tokio::select! {
        biased;
        _ = cancellation.token.cancelled() => Err(ProviderError::Cancelled),
        result = request.turn_control.before_send(&request.scope) => result,
    };
    if let Err(error) = preparation {
        return Err(session.reject_unsent(request, error).await);
    }
    if !session.state.is_admitting() || cancellation.token.is_cancelled() {
        return Err(session
            .reject_unsent(request, ProviderError::Cancelled)
            .await);
    }
    Ok(())
}

/// Start native observation, encode the prompt, and apply its model before anything is sent.
///
/// The caller holds the binding's operation lock.
async fn prepare_prompt(
    session: &AcpBinding,
    request: &PromptRequest,
    start: forge_provider_api::NativeTurnStart,
) -> Result<PreparedPrompt, ProviderError> {
    let cancellation = session
        .active_cancellation(&request.scope)
        .ok_or_else(wrong_invocation)?;
    // A stop prevents the send; any other failure is the prompt's own.
    let reject = |error: ProviderError| async move {
        if error.is_clean_cancellation() {
            session.reject_unsent(request, error).await
        } else {
            reject_before_dispatch(&request.receipt, error).await
        }
    };
    session.sink.check()?;
    let event_sink = session.sink.invocation_sink(&request.scope)?;
    if let Err(error) = session
        .state
        .begin_native(
            session.conversation.id(),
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
    session.state.install_native_start(start).await;
    session
        .state
        .address(session.conversation.id())
        .await
        .ok_or_else(|| failure(ProviderOperation::TurnStart, ProviderFailureKind::Protocol))?;
    let current_model = session.native_model.lock().await.clone();
    let prelude = session.conversation.prompt_instructions();
    let prompt = match prompt_content(request, session.conversation.supports_images(), prelude) {
        Ok(prompt) => prompt,
        Err(error) => return Err(reject_before_dispatch(&request.receipt, error).await),
    };
    if let Err(error) = configure_model(
        session,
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
            session.invalidate(error.clone()).await;
        }
        return Err(reject(error).await);
    }
    *session.native_model.lock().await = request.configuration.model.clone();
    let transcript = session.conversation.transcript_cursor().await;
    let cancellation = session
        .active_cancellation(&request.scope)
        .ok_or_else(wrong_invocation)?;
    if cancellation.token.is_cancelled() || !session.state.is_admitting() {
        return Err(session
            .reject_unsent(request, ProviderError::Cancelled)
            .await);
    }
    session.sink.check()?;
    Ok(PreparedPrompt {
        cancellation,
        prompt,
        transcript,
    })
}

/// Send the prompt and wait for its own reply.
///
/// With no steer that reply ends the turn. A steer makes Antigravity answer it at once, and the
/// turn then continues under the steer's request.
async fn dispatch_prompt(
    session: &AcpBinding,
    request: &PromptRequest,
    prepared: &PreparedPrompt,
) -> Result<crate::transport::response::NativePromptEnd, ProviderError> {
    let cancellation = &prepared.cancellation;
    let response = session
        .conversation
        .submit(
            crate::input::AcpSubmission::Prompt,
            acp::PromptRequest::new(
                acp::SessionId::new(session.conversation.id()),
                prepared.prompt.clone(),
            ),
            Some(request.receipt.clone()),
            Some(&request.dispatch),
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
            session.note_unsent(request).await;
            return Err(error);
        }
        Err(error) => {
            cancellation.seal();
            cancellation.wait_for_replies().await;
            let _steering = session.steering.write().await;
            let started = session.state.execution_started().await;
            let proven_unconsumed = match &error {
                ProviderError::InputNotConsumed(None) => true,
                ProviderError::Failure {
                    failure: native, ..
                } => {
                    native.kind() == ProviderFailureKind::Rejected
                        && native.disposition() == FailureDisposition::Unchanged
                }
                _ => false,
            };
            let uncertain_delivery = !proven_unconsumed;
            if uncertain_delivery {
                session.invalidate(error.clone()).await;
            } else if !started {
                session.state.revoke_callbacks().await;
            }
            let cleanup = session
                .state
                .finish(forge_provider_api::turn::TurnOutcome::uncertain_failure())
                .await
                .err();
            return Err(with_cleanup(error, cleanup.into_iter().collect()));
        }
    }
    session
        .conversation
        .prompt_end(&forge_provider_api::CoveredInput::new(
            request.submission_id.clone(),
            request.attempt_id.clone(),
        ))
        .ok_or_else(|| failure(ProviderOperation::TurnStart, ProviderFailureKind::Protocol))
}

/// Wait for every steer's reply, then finish the turn with the last reply's outcome and usage.
async fn settle_prompt(
    session: &AcpBinding,
    request: &PromptRequest,
    prepared: PreparedPrompt,
    native_end: crate::transport::response::NativePromptEnd,
) -> Result<forge_provider_api::TurnResult, ProviderError> {
    prepared.cancellation.wait_for_replies().await;
    join_steer_completions(session, &request.scope).await;
    let _steering_boundary = session.steering.write().await;
    join_steer_completions(session, &request.scope).await;
    if let Some(error) = session.state.binding_failure().await {
        session.invalidate(error.clone()).await;
        return Err(error);
    }
    let steering_end = session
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
        && !session.state.execution_started().await
    {
        session.state.finish(outcome).await?;
        return Err(ProviderError::Cancelled);
    }
    session.state.observe_native_start(completed_at_ms).await?;
    let transcript = prepared.transcript.filter(|_| steering_end.is_some());
    let finished = session
        .state
        .finish_with_transcript(outcome, transcript)
        .await;
    let completion = session.state.take_completion().await;
    let checkpoint = completion
        .provider_checkpoint_id
        .clone()
        .map(forge_provider_api::CheckpointId::new)
        .transpose()
        .map_err(|source| {
            failure(ProviderOperation::TurnStart, ProviderFailureKind::Protocol).with_source(source)
        })?;
    finished?;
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
        covered_inputs(session, &request.scope)?,
        usage.into_iter().collect(),
        checkpoint,
    )
    .map_err(|source| {
        failure(ProviderOperation::TurnStart, ProviderFailureKind::Protocol).with_source(source)
    })
}

/// End a prompt that failed after admission, closing any native work it started.
async fn fail_prompt(
    session: &AcpBinding,
    mut error: ProviderError,
    accepted: Option<tokio::sync::oneshot::Sender<Result<InputAcceptance, ProviderError>>>,
) -> ProviderError {
    if session.state.has_active_work().await {
        session.state.revoke_callbacks().await;
        if let Err(cleanup) = session
            .state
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
    request.validate_turn_identity()?;
    let provider = adapter.clone();
    let cleanup_provider = adapter.clone();
    let binding = binding.clone();
    let cleanup_binding = binding.clone();
    let scope = request.scope.clone();
    let payload = (binding.clone(), request.identity());
    let worker_context = context.clone();
    let pending = adapter
        .pending_inputs
        .register(&binding, &scope, context.id());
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
