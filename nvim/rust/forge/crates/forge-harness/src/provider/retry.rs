pub use forge_exchange::ProviderRetry;
use std::time::Duration;

use super::{
    HarnessEventSink, HostEvent, ProviderCompletion, ProviderRequest, RetryEvent, TurnAddress,
};
use crate::error::Result;

const RETRY_DELAY_SECONDS: [u64; 5] = [1, 5, 30, 60, 300];

/// Rejects replay after tools, control results, or model output have been observed.
pub(crate) fn replay_safe(output: &super::ProviderCompletion) -> bool {
    !output.descendant_work_admitted
        && output.host_file_changes.is_empty()
        && !output.evidence.tool_called
        && !output.evidence.workspace_changed
        && output.plan_edit.is_empty()
        && output.design_patch.is_empty()
        && output.plan_submit.is_none()
        && output.plan_question.is_none()
        && output.plan_read.is_none()
        && output.question_answer.is_none()
        && output.question_withdrawal.is_none()
        && output.control_error.is_none()
        && !output.structured_plan
        && !output.evidence.structured_complete
        && !output.evidence.structured_blocked
}

/// Retry safe native failures while retaining one host invocation and its effects.
pub(crate) enum RetryAttempt {
    Ready(Box<Result<ProviderCompletion, super::ProviderError>>),
    Stale(Box<ProviderRequest>, RetryState),
}

#[derive(Default)]
pub(crate) struct RetryState {
    attempt: usize,
    denial_delivered: bool,
    pending: bool,
    address: Option<TurnAddress>,
}

/// A stale attempt has not crossed the native admission boundary.
pub(crate) async fn execute_until_ready(
    engine: &super::session_execution::SessionExecution,
    mut request: ProviderRequest,
    event_sink: HarnessEventSink,
    submission_store: &std::sync::Arc<super::submission::SubmissionStore>,
    settlement: std::sync::Arc<super::session_execution::SettlementCell>,
    state: RetryState,
) -> Result<RetryAttempt> {
    let mut retained = settlement.checkout()?;
    let mut progress = RetryProgress {
        attempt: state.attempt,
        pending: state.pending,
    };
    let mut address = state.address;
    let mut denial_delivered = state.denial_delivered;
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
                    super::session_execution::ContinuationAttempt::Ready(ready) => *ready,
                    super::session_execution::ContinuationAttempt::Stale(request) => {
                        let state = RetryState {
                            attempt: progress.attempt,
                            denial_delivered,
                            pending: progress.pending,
                            address,
                        };
                        return Ok(RetryAttempt::Stale(request, state));
                    }
                }
            }
            None => {
                engine
                    .run_until_ready(request.clone(), event_sink.clone(), submission_store)
                    .await?
            }
        };
        let super::session_execution::NativeReady {
            unanswered_denial,
            outcome,
            ticket,
            batches,
        } = ready;
        settlement.set_batches(batches)?;
        retained.replace(ticket);
        // Antigravity can end a healthy prompt at reject_once. Give the model the host's
        // decision once under a new receipt, without replaying any accepted prompt.
        if !denial_delivered
            && let Some(reason) = unanswered_denial
            && engine.provider_id().as_str() == "antigravity"
            && let Ok(output) = &outcome
            && output.plan_submit.is_none()
            && output.plan_question.is_none()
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
            denial_delivered = true;
            continue;
        }
        let failure = match &outcome {
            Err(super::ProviderError::Retryable(failure)) => failure,
            _ => {
                if progress.attempt > 0 {
                    publish(&event_sink, address, None).await?;
                }
                return Ok(RetryAttempt::Ready(Box::new(outcome)));
            }
        };
        let Some(delay) = retry_delay(progress.attempt, failure.retry_after()) else {
            publish(&event_sink, address, None).await?;
            return Ok(RetryAttempt::Ready(Box::new(outcome)));
        };
        address = Some(failure.address().clone());
        author_continuation(&mut request);
        request.submission =
            Some(submission_store.prepare_continuation(&request, engine.provider_id())?);
        progress.attempt += 1;
        progress.pending = true;
        let retry_at_ms =
            now_ms().saturating_add(i64::try_from(delay.as_millis()).unwrap_or(i64::MAX));
        publish(
            &event_sink,
            address.clone(),
            Some(ProviderRetry {
                attempt: progress.attempt,
                max_attempts: RETRY_DELAY_SECONDS.len(),
                retry_at_ms: Some(retry_at_ms),
            }),
        )
        .await?;
        tokio::time::sleep(delay).await;
        publish(
            &event_sink,
            address.clone(),
            Some(ProviderRetry {
                attempt: progress.attempt,
                max_attempts: RETRY_DELAY_SECONDS.len(),
                retry_at_ms: None,
            }),
        )
        .await?;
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

/// Remove all delivery state belonging to the preceding submission.
fn replace_input(request: &mut ProviderRequest, input: super::ProviderInput) {
    request.input = input;
    request.submission = None;
    request.dispatch = super::DispatchTracker::default();
    request.recovered_input = Default::default();
    request.pending_inputs = Default::default();
    request.pending_message_ids.clear();
    if let Some(context) = request.control_context.as_mut() {
        context.task_start = None;
    }
}

struct RetryProgress {
    attempt: usize,
    pending: bool,
}

/// Publish retry presentation only for the failed turn that owns the retained schedule.
async fn publish(
    sink: &HarnessEventSink,
    address: Option<TurnAddress>,
    retry: Option<ProviderRetry>,
) -> Result<()> {
    let Some(address) = address else {
        return Ok(());
    };
    sink.send_host(HostEvent::RetryUpdated {
        thread_id: address.thread_id,
        turn_id: address.turn_id,
        event: match retry {
            Some(retry) => RetryEvent::Scheduled(retry),
            None => RetryEvent::Cleared,
        },
    })
    .await?;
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
