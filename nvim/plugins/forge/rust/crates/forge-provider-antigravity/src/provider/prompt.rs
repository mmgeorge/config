//! Admit and settle the initial ACP prompt across any steering handoffs.

use super::AcpBinding;
use super::configure::configure_model;
use super::steer::SteeredPrompt;
use super::usage::turn_usage;
use crate::input::prompt_content;
use crate::transport::PromptCancellation;
use crate::transport::response::NativePromptEnd;
use agent_client_protocol::v1::schema as acp;
use forge_provider_api::session::PromptRequest;
use forge_provider_api::{FailureDisposition, ProviderError, ProviderErrorKind, ProviderOperation};
use forge_provider_runtime::error::{failure, reject_before_send};
use forge_provider_runtime::prompt::PromptAcceptance;

/// A native prompt and the transcript position before sending.
struct NativePrompt {
    prompt: Vec<acp::ContentBlock>,
    transcript: Option<crate::events::transcript::TranscriptCursor>,
}

/// Send one admitted root prompt and settle the turn it starts.
///
/// The prompt's reply ends the turn unless a steer took it over. Antigravity then answers the
/// prompt at once and the last steer's reply ends the turn, so settlement waits for every reply.
pub(super) async fn run_prompt(
    thread: &AcpBinding,
    prompt: &SteeredPrompt,
    request: PromptRequest,
    acceptance: &mut PromptAcceptance,
    start: forge_provider_api::NativeTurnStart,
) -> Result<forge_provider_api::TurnResult, ProviderError> {
    let result = async {
        let cancellation = &prompt.cancellation;
        thread.admit_prompt(&request, &cancellation.token).await?;
        // Configuration and close wait for this whole turn, including its steers' replies.
        let _operation = thread.operation.lock().await;
        let native_prompt = begin_prompt(thread, &request, cancellation, start).await?;
        let native_end = send_prompt(thread, &request, cancellation, &native_prompt).await?;
        acceptance.accept();
        settle_prompt(thread, prompt, &request, native_prompt, native_end).await
    }
    .await;
    match result {
        Ok(result) => Ok(result),
        Err(error) => Err(fail_prompt(thread, error).await),
    }
}

/// Install native callbacks, encode the prompt, and apply its model before anything is sent.
///
/// The caller holds the binding's operation lock.
async fn begin_prompt(
    thread: &AcpBinding,
    request: &PromptRequest,
    cancellation: &PromptCancellation,
    start: forge_provider_api::NativeTurnStart,
) -> Result<NativePrompt, ProviderError> {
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
        return Err(reject_before_send(&request.receipt, error).await);
    }
    thread.native.callbacks().install_native_start(start).await;
    thread
        .native
        .callbacks()
        .address(thread.native.session_id().as_str())
        .await
        .ok_or_else(|| failure(ProviderOperation::TurnStart, ProviderErrorKind::Protocol))?;
    let current_model = thread.native.model.lock().await.clone();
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
        Some(cancellation),
    )
    .await
    {
        let error = error.for_operation(ProviderOperation::TurnStart);
        if matches!(&error, ProviderError::Failure { failure, .. }
            if failure.disposition() == FailureDisposition::Invalidated)
        {
            thread.invalidate(error.clone()).await;
        }
        return Err(reject_before_send(&request.receipt, error).await);
    }
    *thread.native.model.lock().await = request.configuration.model.clone();
    let transcript = thread.native.transcript_cursor().await;
    if cancellation.token.is_cancelled() || !thread.gate().is_admitting() {
        return Err(reject_before_send(&request.receipt, ProviderError::Cancelled).await);
    }
    thread.sink.check()?;
    Ok(NativePrompt { prompt, transcript })
}

/// Send the prompt and wait for its own reply.
///
/// With no steer that reply ends the turn. A steer makes Antigravity answer it at once, and the
/// turn then continues under the steer's request.
async fn send_prompt(
    thread: &AcpBinding,
    request: &PromptRequest,
    cancellation: &PromptCancellation,
    native_prompt: &NativePrompt,
) -> Result<NativePromptEnd, ProviderError> {
    let response = thread
        .native
        .submit(
            crate::input::AcpSubmission::Prompt,
            acp::PromptRequest::new(
                acp::SessionId::new(thread.native.session_id().as_str()),
                native_prompt.prompt.clone(),
            ),
            request.receipt.clone(),
            Some(&request.send),
            Some(cancellation),
            None,
        )
        .await;
    match response {
        Ok(_) => {}
        Err(error)
            if error.is_clean_cancellation()
                || matches!(&error, ProviderError::UnsentAndUnrecorded { cause, .. }
                    if cause.is_clean_cancellation()) =>
        {
            // The submission already settled the receipt; keep the input for the stop to return.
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
                thread.gate().revoke_callbacks().await;
            }
            let cleanup = thread
                .native
                .callbacks()
                .finish(forge_provider_api::turn::TurnOutcome::uncertain_failure())
                .await
                .err();
            return Err(cleanup
                .into_iter()
                .fold(error, ProviderError::with_secondary));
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
    prompt: &SteeredPrompt,
    request: &PromptRequest,
    native_prompt: NativePrompt,
    native_end: NativePromptEnd,
) -> Result<forge_provider_api::TurnResult, ProviderError> {
    prompt.cancellation.wait_for_replies().await;
    prompt.join_steers().await;
    let _steering_boundary = thread.steering.write().await;
    prompt.join_steers().await;
    if let Some(error) = thread.gate().binding_failure().await {
        thread.invalidate(error.clone()).await;
        return Err(error);
    }
    let steering_end = prompt.steering_end();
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
    thread
        .native
        .callbacks()
        .record_native_start(completed_at_ms)
        .await?;
    let transcript = native_prompt.transcript.filter(|_| steering_end.is_some());
    thread
        .native
        .callbacks()
        .finish_with_transcript(outcome, transcript)
        .await?;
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
async fn fail_prompt(thread: &AcpBinding, mut error: ProviderError) -> ProviderError {
    if thread.gate().has_active_turn().await {
        thread.gate().revoke_callbacks().await;
        if let Err(cleanup) = thread
            .native
            .callbacks()
            .finish(forge_provider_api::turn::TurnOutcome::uncertain_failure())
            .await
        {
            error = error.with_secondary(cleanup);
        }
    }
    error
}
