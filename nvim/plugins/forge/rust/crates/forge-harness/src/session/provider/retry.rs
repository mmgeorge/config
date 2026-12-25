pub use forge_exchange::ProviderRetry;
use std::time::Duration;

use super::{
    HarnessEventSink, HostEvent, TurnReport, ProviderPrompt, RetryEvent, TurnAddress,
};
use crate::error::Result;

const RETRY_DELAY_SECONDS: [u64; 5] = [1, 5, 30, 60, 300];

pub(crate) enum ProviderAttempt {
    Ready(Box<Result<TurnReport, super::ProviderError>>),
    /// The previous turn changed before this prompt could be sent.
    Stale {
        prompt: Box<ProviderPrompt>,
        command: Option<super::SteerCommand>,
        retry: RetryState,
    },
}

#[derive(Default)]
pub(crate) struct RetryState {
    attempt: usize,
    denial_sent: bool,
    address: Option<TurnAddress>,
}

/// A stale attempt has not crossed the native admission boundary.
pub(crate) async fn execute_until_ready(
    engine: &super::threads::ThreadHandle,
    mut prompt: ProviderPrompt,
    event_sink: HarnessEventSink,
    submission_store: &std::sync::Arc<super::submission::SubmissionStore>,
    settlement: std::sync::Arc<super::threads::SettlementCell>,
    mut state: RetryState,
) -> Result<ProviderAttempt> {
    let mut retained = settlement.checkout()?;
    loop {
        let ready = match retained.ticket() {
            Some(ticket) => {
                match engine
                    .run_follow_up(
                        ticket,
                        prompt.clone(),
                        event_sink.clone(),
                        submission_store,
                    )
                    .await?
                {
                    super::threads::PromptResult::Finished(ready) => ready,
                    super::threads::PromptResult::Stale(prompt) => {
                        return Ok(ProviderAttempt::Stale {
                            prompt,
                            command: None,
                            retry: state,
                        });
                    }
                }
            }
            None => {
                engine
                    .run_until_ready(prompt.clone(), event_sink.clone(), submission_store)
                    .await?
            }
        };
        let super::threads::NativeReady {
            unanswered_denial,
            outcome,
            ticket,
            batches,
        } = ready;
        settlement.set_batches(batches)?;
        retained.replace(ticket);
        // Antigravity can end a healthy prompt at reject_once. Give the model the host's
        // decision once under a new receipt, without replaying any accepted prompt.
        if !state.denial_sent
            && let Some(reason) = unanswered_denial
            && engine.provider_id().as_str() == "antigravity"
            && let Ok(output) = &outcome
            && output.plan_submit.is_none()
            && output.goal_request.is_none()
            && output.lsp_edit_error.is_none()
        {
            use forge_provider_api::forge::{Notice, TaskStep, TurnInput, TurnKind};
            let mut input = TurnInput::new(TurnKind::TaskStep {
                step: TaskStep::ContinueRequest,
            });
            input.push_notice(Notice::PermissionDenied {
                reason: reason.as_str().to_owned(),
            });
            replace_input(&mut prompt, super::ProviderInput::new(input));
            prompt.request.submission =
                Some(submission_store.prepare_recovery_input(&prompt.request, engine.provider_id())?);
            state.denial_sent = true;
            continue;
        }
        let failure = match &outcome {
            Err(super::ProviderError::Retryable(failure)) => failure,
            _ => {
                if state.attempt > 0 {
                    send_retry_update(&event_sink, state.address.as_ref(), None)?;
                }
                return Ok(ProviderAttempt::Ready(Box::new(outcome)));
            }
        };
        let Some(delay) = retry_delay(state.attempt, failure.retry_after()) else {
            send_retry_update(&event_sink, state.address.as_ref(), None)?;
            return Ok(ProviderAttempt::Ready(Box::new(outcome)));
        };
        state.address = Some(failure.address().clone());
        set_retry_input(&mut prompt);
        prompt.request.submission =
            Some(submission_store.prepare_recovery_input(&prompt.request, engine.provider_id())?);
        state.attempt += 1;
        let retry_at_ms =
            crate::clock::now_ms().saturating_add(i64::try_from(delay.as_millis()).unwrap_or(i64::MAX));
        send_retry_update(
            &event_sink,
            state.address.as_ref(),
            Some(ProviderRetry {
                attempt: state.attempt,
                max_attempts: RETRY_DELAY_SECONDS.len(),
                retry_at_ms: Some(retry_at_ms),
            }),
        )?;
        tokio::time::sleep(delay).await;
        send_retry_update(
            &event_sink,
            state.address.as_ref(),
            Some(ProviderRetry {
                attempt: state.attempt,
                max_attempts: RETRY_DELAY_SECONDS.len(),
                retry_at_ms: None,
            }),
        )?;
    }
}

/// Honor provider-required waits without shortening the host's retry schedule.
fn retry_delay(attempt: usize, required: Option<Duration>) -> Option<Duration> {
    RETRY_DELAY_SECONDS
        .get(attempt)
        .map(|seconds| Duration::from_secs(*seconds).max(required.unwrap_or_default()))
}

/// Retry with the same thread configuration and task permit.
fn set_retry_input(prompt: &mut ProviderPrompt) {
    let input = super::ProviderInput::kind(forge_provider_api::forge::TurnKind::TaskStep {
        step: forge_provider_api::forge::TaskStep::RetryContinue,
    });
    replace_input(prompt, input);
}

/// Reset send tracking before submitting the next prompt.
fn replace_input(prompt: &mut ProviderPrompt, input: super::ProviderInput) {
    let request = &mut prompt.request;
    request.input = input;
    request.submission = None;
    request.send_tracker = super::SendTracker::default();
    request.pending_inputs = Default::default();
    request.pending_message_ids = Default::default();
}

/// Send the retry deadline for the turn that failed.
fn send_retry_update(
    sink: &HarnessEventSink,
    address: Option<&TurnAddress>,
    retry: Option<ProviderRetry>,
) -> Result<()> {
    let Some(address) = address else {
        return Ok(());
    };
    sink.send_host(HostEvent::RetryUpdated {
        thread_id: address.thread_id.clone(),
        turn_id: address.turn_id.clone(),
        event: match retry {
            Some(retry) => RetryEvent::Scheduled(retry),
            None => RetryEvent::Cleared,
        },
    })?;
    Ok(())
}
