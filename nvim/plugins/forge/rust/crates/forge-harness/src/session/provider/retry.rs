pub use forge_exchange::ProviderRetry;
use std::time::Duration;

use super::{
    HarnessEventSink, HostEvent, TurnReport, ProviderRequest, RetryEvent, TurnAddress,
};
use crate::error::Result;

const RETRY_DELAY_SECONDS: [u64; 5] = [1, 5, 30, 60, 300];

pub(crate) enum ProviderAttempt {
    Ready(Box<Result<TurnReport, super::ProviderError>>),
    Stale(Box<PendingContinuation>),
}

pub(crate) struct PendingContinuation {
    pub(crate) request: ProviderRequest,
    pub(crate) command: Option<super::SteerCommand>,
    pub(crate) retry: RetryState,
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
    mut request: ProviderRequest,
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
                    .continue_attempt(
                        ticket,
                        request.clone(),
                        event_sink.clone(),
                        submission_store,
                    )
                    .await?
                {
                    super::threads::ContinuationAttempt::Ready(ready) => *ready,
                    super::threads::ContinuationAttempt::Stale(request) => {
                        return Ok(ProviderAttempt::Stale(Box::new(PendingContinuation {
                            request: *request,
                            command: None,
                            retry: state,
                        })));
                    }
                }
            }
            None => {
                engine
                    .run_until_ready(request.clone(), event_sink.clone(), submission_store)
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
            && output.goal_control.is_none()
            && output.control_error.is_none()
        {
            use forge_provider_api::forge::{Notice, TaskStep, TurnInput, TurnKind};
            let mut input = TurnInput::new(TurnKind::TaskStep {
                step: TaskStep::ContinueRequest,
            });
            input.push_notice(Notice::PermissionDenied {
                reason: reason.as_str().to_owned(),
            });
            replace_input(&mut request, super::ProviderInput::new(input));
            request.submission =
                Some(submission_store.prepare_continuation(&request, engine.provider_id())?);
            state.denial_sent = true;
            continue;
        }
        let failure = match &outcome {
            Err(super::ProviderError::Retryable(failure)) => failure,
            _ => {
                if state.attempt > 0 {
                    publish_retry(&event_sink, state.address.as_ref(), None)?;
                }
                return Ok(ProviderAttempt::Ready(Box::new(outcome)));
            }
        };
        let Some(delay) = retry_delay(state.attempt, failure.retry_after()) else {
            publish_retry(&event_sink, state.address.as_ref(), None)?;
            return Ok(ProviderAttempt::Ready(Box::new(outcome)));
        };
        state.address = Some(failure.address().clone());
        author_continuation(&mut request);
        request.submission =
            Some(submission_store.prepare_continuation(&request, engine.provider_id())?);
        state.attempt += 1;
        let retry_at_ms =
            now_ms().saturating_add(i64::try_from(delay.as_millis()).unwrap_or(i64::MAX));
        publish_retry(
            &event_sink,
            state.address.as_ref(),
            Some(ProviderRetry {
                attempt: state.attempt,
                max_attempts: RETRY_DELAY_SECONDS.len(),
                retry_at_ms: Some(retry_at_ms),
            }),
        )?;
        tokio::time::sleep(delay).await;
        publish_retry(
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

/// Author a new logical input while preserving effective configuration and existing task authority.
fn author_continuation(request: &mut ProviderRequest) {
    let input = super::ProviderInput::kind(forge_provider_api::forge::TurnKind::TaskStep {
        step: forge_provider_api::forge::TaskStep::RetryContinue,
    });
    replace_input(request, input);
}

/// Clear send state before substituting a continuation input.
fn replace_input(request: &mut ProviderRequest, input: super::ProviderInput) {
    request.input = input;
    request.submission = None;
    request.send_tracker = super::SendTracker::default();
    request.pending_inputs = Default::default();
    request.pending_message_ids.clear();
    if let Some(context) = request.control_context.as_mut() {
        context.task_start = None;
    }
}

/// Publish retry presentation only for the failed turn that owns the retained schedule.
fn publish_retry(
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

pub(crate) fn now_ms() -> i64 {
    std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .unwrap_or_default()
        .as_millis()
        .try_into()
        .unwrap_or(i64::MAX)
}
