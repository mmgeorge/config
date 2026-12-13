pub use forge_exchange::ProviderRetry;
use std::time::Duration;

use anyhow::Result;
#[derive(serde::Serialize)]
struct RetryTrace<'a> {
    agent_id: &'a str,
    retry_attempt: usize,
    max_retries: usize,
    #[serde(flatten)]
    event: RetryEventTrace,
}

#[derive(serde::Serialize)]
#[serde(tag = "status", content = "detail", rename_all = "snake_case")]
enum RetryEventTrace {
    Failed {
        category: forge_provider_api::retry::RetryCategory,
    },
    Exhausted {
        category: forge_provider_api::retry::RetryCategory,
    },
    Scheduled {
        delay_ms: u64,
        retry_at_ms: i64,
    },
    Started(()),
    Recovered(()),
    Stopped(()),
    Cancelled(()),
}

use super::{
    HarnessEventSink, HostEvent, ProviderCompletion, ProviderRequest, RetryEvent, TurnAddress,
};
use forge_trace::TraceStore;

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

/// Close future retry admission independently of an already-owned native attempt.
#[derive(Clone)]
pub(crate) struct RetryAdmission {
    source: tokio::sync::watch::Receiver<bool>,
    closed: std::sync::Arc<std::sync::atomic::AtomicBool>,
    changed: std::sync::Arc<tokio::sync::Notify>,
    scope: std::sync::Arc<std::sync::Mutex<Option<super::InvocationScope>>>,
}

impl RetryAdmission {
    /// Create retry admission tied to the child cancellation owner.
    pub(crate) fn new(source: tokio::sync::watch::Receiver<bool>) -> Self {
        Self {
            source,
            closed: Default::default(),
            changed: Default::default(),
            scope: Default::default(),
        }
    }

    /// Prevent future attempts without discarding the currently admitted attempt's settlement waiter.
    pub(crate) fn close(&self) {
        self.closed
            .store(true, std::sync::atomic::Ordering::Release);
        self.changed.notify_waiters();
    }

    /// Get exact cancellation scope even while its transport handoff is still preparing.
    pub(crate) fn current_scope(&self) -> Option<super::InvocationScope> {
        self.scope
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .clone()
    }

    fn begin_attempt(&self, sink: &HarnessEventSink) -> Result<()> {
        let mut scope = self
            .scope
            .lock()
            .map_err(|_| anyhow::anyhow!("retry admission poisoned"))?;
        if self.is_closed() {
            return Err(crate::broker::TurnCancelled.into());
        }
        *scope = Some(sink.invocation_scope()?.clone());
        Ok(())
    }

    fn finish_attempt(&self) {
        self.scope
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .take();
    }

    fn is_closed(&self) -> bool {
        self.closed.load(std::sync::atomic::Ordering::Acquire) || *self.source.borrow()
    }

    async fn wait_closed(&mut self) {
        loop {
            let changed = self.changed.notified();
            tokio::pin!(changed);
            changed.as_mut().enable();
            if self.is_closed() {
                return;
            }
            tokio::select! {
                () = changed => {},
                result = self.source.changed() => { if result.is_err() { return; } }
            }
        }
    }
}

/// Run child retry policy with closed admission observed before each attempt and during delays.
pub(crate) async fn execute_cancellable(
    engine: &super::session_execution::SessionExecution,
    request: ProviderRequest,
    event_sink: HarnessEventSink,
    trace: &TraceStore,
    submission_store: &std::sync::Arc<super::submission::SubmissionStore>,
    admission: RetryAdmission,
) -> Result<ProviderCompletion> {
    run_policy_guarded(
        request,
        event_sink,
        trace,
        engine.provider_id(),
        Some(admission),
        |mut request, sink, initial| async move {
            if !initial {
                request.submission = Some(
                    submission_store
                        .prepare_continuation(&request, engine.provider_id())
                        .map_err(super::submission::journal_failure)?,
                );
            }
            engine.run_once(request, sink, submission_store).await
        },
    )
    .await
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
    trace: &TraceStore,
    submission_store: &std::sync::Arc<super::submission::SubmissionStore>,
    settlement: std::sync::Arc<super::session_execution::SettlementCell>,
    state: RetryState,
) -> Result<RetryAttempt> {
    let mut retained = settlement.checkout()?;
    let mut progress = RetryProgress {
        trace,
        session_id: request.harness_session_id.clone(),
        agent_id: request.owner()?.agent_id().to_string(),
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
                        progress.pending = false;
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
                    progress.record(if outcome.is_ok() {
                        RetryEventTrace::Recovered(())
                    } else {
                        RetryEventTrace::Stopped(())
                    });
                    publish(&event_sink, address, None).await?;
                }
                progress.pending = false;
                return Ok(RetryAttempt::Ready(Box::new(outcome)));
            }
        };
        progress.record(RetryEventTrace::Failed {
            category: failure.category(),
        });
        let Some(delay) = retry_delay(progress.attempt, failure.retry_after()) else {
            progress.record(RetryEventTrace::Exhausted {
                category: failure.category(),
            });
            publish(&event_sink, address, None).await?;
            progress.pending = false;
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
        progress.record(RetryEventTrace::Scheduled {
            delay_ms: u64::try_from(delay.as_millis()).unwrap_or(u64::MAX),
            retry_at_ms,
        });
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
        progress.record(RetryEventTrace::Started(()));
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

async fn run_policy_guarded<F, Fut>(
    mut request: ProviderRequest,
    mut event_sink: HarnessEventSink,
    trace: &TraceStore,
    provider: forge_provider_api::ProviderId,
    mut admission: Option<RetryAdmission>,
    mut attempt: F,
) -> Result<ProviderCompletion>
where
    F: FnMut(ProviderRequest, HarnessEventSink, bool) -> Fut,
    Fut: std::future::Future<Output = Result<ProviderCompletion, super::ProviderError>>,
{
    let mut progress = RetryProgress {
        trace,
        session_id: request.harness_session_id.clone(),
        agent_id: request.owner()?.agent_id().to_string(),
        attempt: 0,
        pending: false,
    };
    let mut address = None;
    loop {
        if admission.as_ref().is_some_and(RetryAdmission::is_closed) {
            return Err(crate::broker::TurnCancelled.into());
        }
        if let Some(admission) = &admission {
            admission.begin_attempt(&event_sink)?;
        }
        let result = attempt(request.clone(), event_sink.clone(), progress.attempt == 0).await;
        if let Some(admission) = &admission {
            admission.finish_attempt();
        }
        let error = match result {
            Ok(output) => {
                if progress.attempt > 0 {
                    progress.record(RetryEventTrace::Recovered(()));
                    publish(&event_sink, address.clone(), None).await?;
                }
                progress.pending = false;
                return Ok(output);
            }
            Err(error) => error,
        };
        let super::ProviderError::Retryable(failure) = &error else {
            if progress.attempt > 0 {
                progress.record(RetryEventTrace::Stopped(()));
                publish(&event_sink, address.clone(), None).await?;
            }
            progress.pending = false;
            if matches!(error, super::ProviderError::Cancelled) {
                return Err(crate::broker::TurnCancelled.into());
            }
            return Err(error.into());
        };
        progress.record(RetryEventTrace::Failed {
            category: failure.category(),
        });
        let Some(delay) = retry_delay(progress.attempt, failure.retry_after()) else {
            progress.record(RetryEventTrace::Exhausted {
                category: failure.category(),
            });
            publish(&event_sink, address.clone(), None).await?;
            progress.pending = false;
            return Err(error.into());
        };
        address = Some(failure.address().clone());
        author_continuation(&mut request);
        progress.attempt += 1;
        progress.pending = true;
        let retry_at_ms =
            now_ms().saturating_add(i64::try_from(delay.as_millis()).unwrap_or(i64::MAX));
        progress.record(RetryEventTrace::Scheduled {
            delay_ms: u64::try_from(delay.as_millis()).unwrap_or(u64::MAX),
            retry_at_ms,
        });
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
        if let Some(admission) = admission.as_mut() {
            tokio::select! {
                biased;
                () = admission.wait_closed() => return Err(crate::broker::TurnCancelled.into()),
                () = tokio::time::sleep(delay) => {}
            }
        } else {
            tokio::time::sleep(delay).await;
        }
        if admission.as_ref().is_some_and(RetryAdmission::is_closed) {
            return Err(crate::broker::TurnCancelled.into());
        }
        let previous = event_sink.invocation_scope()?;
        let scope = crate::storage::SqliteStore::admit_provider_successor(
            trace.root(),
            request.clone(),
            provider.as_str().to_owned(),
            previous.exchange_id.clone(),
            now_ms(),
        )?;
        let successor_sink = event_sink.successor_invocation_sink(&scope)?;
        progress.record(RetryEventTrace::Started(()));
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
        event_sink = successor_sink;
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
        if request.child_agent.is_some() {
            context.handoff = None;
        }
    }
}

struct RetryProgress<'trace> {
    trace: &'trace TraceStore,
    session_id: String,
    agent_id: String,
    attempt: usize,
    pending: bool,
}

impl RetryProgress<'_> {
    /// Keep retry diagnostics tied to the retained attempt.
    fn record(&self, event: RetryEventTrace) {
        self.trace.record(
            &self.session_id,
            "provider.retry",
            RetryTrace {
                agent_id: &self.agent_id,
                retry_attempt: self.attempt,
                max_retries: RETRY_DELAY_SECONDS.len(),
                event,
            },
        );
    }
}

impl Drop for RetryProgress<'_> {
    fn drop(&mut self) {
        if self.pending {
            self.record(RetryEventTrace::Cancelled(()));
        }
    }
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
