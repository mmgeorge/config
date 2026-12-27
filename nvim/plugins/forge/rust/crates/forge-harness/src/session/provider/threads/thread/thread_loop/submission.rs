//! Send prompts and steering. Resolve ambiguous start acknowledgements before replying.

use super::*;

use forge_history::exchange::start::TurnInput;

use crate::session::provider::submission::{
    SendAttempt, Submission, SubmissionStatus, submission_error,
};

/// The provider result and the input record needed to reconcile it.
pub(super) struct SubmissionOutcome {
    /// Original invocation.
    scope: InvocationScope,
    /// The admitted send for the prompt or steer.
    attempt: SendAttempt,
    /// Original error of a collected start that did not create a native turn.
    not_started: Option<ProviderError>,
    /// Steering caller waiting for the send result.
    steering_reply: Option<oneshot::Sender<Result<(), ProviderError>>>,
    /// Native operation result.
    result: Result<(), ProviderError>,
}

/// Admit the prompt under its original scope and begin its native send.
pub(super) fn start_turn(
    thread_loop: &mut ThreadLoop,
    mut prompt: Box<ProviderPrompt>,
    scope: InvocationScope,
    sink: HarnessEventSink,
    prior_revision: Option<SettlementRevision>,
    abandoned: Arc<AtomicBool>,
    reply: TurnReply,
) {
    if thread_loop.provider.session_lost() {
        let _ = reply.send(Err(ProviderError::InputNotConsumed(None)));
        return;
    }
    if thread_loop.cleanup.failed() {
        let _ = reply.send(Err(turn_protocol_error()));
        return;
    }
    if !thread_loop.healthy.load(Ordering::Acquire) {
        let _ = reply.send(Err(ProviderError::Cancelled));
        return;
    }
    let request = &prompt.request;
    let Some(receipt) = request.submission.as_ref() else {
        let _ = reply.send(Err(turn_protocol_error()));
        return;
    };
    let record = match receipt.record() {
        Ok(record) => record,
        Err(error) => {
            let _ = reply.send(Err(submission_error(error)));
            return;
        }
    };
    let (scope, sink, previous_updates) = if let Some(revision) = prior_revision.as_ref() {
        let previous_scope = &revision.scope;
        let Some(predecessor) = thread_loop
            .invocation
            .as_ref()
            .filter(|invocation| invocation.scope() == previous_scope)
        else {
            let _ = reply.send(Err(turn_protocol_error()));
            return;
        };
        if scope.thread_id() != previous_scope.thread_id()
            || scope.exchange_id != previous_scope.exchange_id
            || predecessor.reply.is_some()
            || !predecessor.settlement_ready(revision)
            || !matches!(
                predecessor.updates.revision(),
                Ok(current) if current == revision.updates_revision
            )
        {
            let _ = reply.send(Ok(PromptReply::Stale(prompt)));
            return;
        }
        if thread_loop.admission.is_fenced(&scope.exchange_id) {
            let _ = reply.send(Err(ProviderError::Cancelled));
            return;
        }
        let thread_id = match request.thread() {
            Ok(thread) => thread.thread_id(),
            Err(_) => {
                let _ = reply.send(Err(turn_protocol_error()));
                return;
            }
        };
        let input = TurnInput {
            prompt_id: request.input.prompt_id(),
            input_id: record.input_message_id.clone(),
            requested_service_tier: Some(request.service_tier),
        };
        let turn_id = match crate::history::turn_start::record_provider_follow_up(
            thread_loop.trace.root(),
            &scope.exchange_id,
            &thread_loop.provider.descriptor().kind.to_string(),
            (!request.effort.is_empty()).then_some(request.effort.as_str()),
            crate::clock::now_ms(),
            &input,
        ) {
            Ok(turn_id) => turn_id,
            Err(_) => {
                let _ = reply.send(Err(turn_protocol_error()));
                return;
            }
        };
        let next = InvocationScope {
            thread_id,
            exchange_id: scope.exchange_id,
            turn_id,
        };
        match sink.successor_invocation_sink(&next) {
            Ok(sink) => (next, sink, Some(predecessor.updates.clone())),
            Err(error) => {
                let _ = reply.send(Err(error.into()));
                return;
            }
        }
    } else {
        // A new request may follow a finished Stop, such as an answer continuing its exchange.
        if !thread_loop.admission.is_stopped(&scope)
            && thread_loop
                .invocation
                .as_ref()
                .is_none_or(|turn| turn.scope().exchange_id != scope.exchange_id)
        {
            thread_loop.admission.clear_fence(&scope.exchange_id);
        }
        (scope, sink, None)
    };
    let attempt = match thread_loop.admission.claim(
        &thread_loop.thread,
        &scope,
        receipt,
        &record,
        &request.pending_message_ids,
    ) {
        Ok(attempt) => attempt,
        Err(error) => {
            let _ = reply.send(Err(error));
            return;
        }
    };
    if previous_updates.is_none() && thread_loop.is_processing_prompt() {
        let _ = reply.send(Err(turn_protocol_error()));
        return;
    }
    if thread_loop.retired.contains_key(&scope.turn_id)
        || thread_loop.invocation.as_ref().is_some_and(|turn| turn.scope().turn_id == scope.turn_id)
    {
        let _ = reply.send(Err(turn_protocol_error()));
        return;
    }
    let updates = if let Some(updates) = previous_updates {
        prompt.tools.turn_updates = Arc::clone(&updates);
        if let Err(error) = updates.begin_attempt() {
            let _ = reply.send(Err(error));
            thread_loop.fail_invariant("previous call updates could not be retained");
            return;
        }
        let previous = thread_loop.invocation.take().expect("validated preceding call");
        thread_loop.retire(previous, None);
        updates
    } else {
        Arc::clone(&prompt.tools.turn_updates)
    };
    let send_confirmation = request.send_tracker.subscribe();
    let task = thread_loop.submissions.spawn(start(
        thread_loop.provider.clone(),
        *prompt,
        scope.clone(),
        attempt.clone(),
        prior_revision.is_some(),
    ));
    let (joined, finished) = tokio::sync::watch::channel(false);
    thread_loop.pending_start = Some((task.id(), joined));
    thread_loop.invocation = Some(Invocation {
        native: NativeInvocation::new(
            scope,
            attempt.submission.receipt_id().clone(),
            attempt.attempt_id.clone(),
        ),
        start: StartAttempt {
            input: attempt,
            send_confirmation,
            task,
            finished,
        },
        output: Arc::new(sink),
        reply: Some(reply),
        updates,
        failure: None,
        evidence: TurnEvidence::default(),
        callbacks: CallbackCollection::Pending,
        revision: 0,
        ticket_nonce: None,
        abandoned,
    });
}

/// Submit steering only to the invocation that admitted it.
pub(super) fn send_steering(
    thread_loop: &mut ThreadLoop,
    scope: InvocationScope,
    submission: Arc<Submission>,
    send_tracker: SendTracker,
    reply: oneshot::Sender<Result<(), ProviderError>>,
) {
    if thread_loop.cleanup.failed()
        || thread_loop
            .invocation
            .as_ref()
            .is_none_or(|turn| turn.scope() != &scope || !turn.native.active() || turn.native.completion().is_some())
    {
        let _ = reply.send(Err(crate::session::provider::steering::not_admitted()));
        return;
    }
    let attempt = match admit_steering(thread_loop, submission) {
        Ok(attempt) => attempt,
        Err(error) => {
            let _ = reply.send(Err(ProviderError::InputNotConsumed(Some(Box::new(error)))));
            return;
        }
    };
    thread_loop.submissions.spawn(steer(
        thread_loop.provider.clone(),
        scope,
        attempt,
        send_tracker,
        reply,
    ));
}

fn admit_steering(
    thread_loop: &mut ThreadLoop,
    submission: Arc<Submission>,
) -> Result<SendAttempt, ProviderError> {
    let invocation = thread_loop
        .invocation
        .as_mut()
        .expect("steering requires an active turn");
    let revision = invocation
        .revision
        .checked_add(1)
        .ok_or_else(|| turn_protocol_error())?;
    let attempt_id = submission
        .record()
        .map_err(submission_error)?
        .attempt_id
        .clone();
    invocation.native.admit(
        submission.receipt_id().clone(),
        attempt_id.clone(),
    )?;
    invocation.revision = revision;
    Ok(SendAttempt {
        submission,
        attempt_id,
    })
}

/// Reconcile a joined send with its exact submission and native attempt.
pub(super) fn apply_submission(
    thread_loop: &mut ThreadLoop,
    result: Result<(tokio::task::Id, SubmissionOutcome), tokio::task::JoinError>,
) {
    match result {
        Ok((id, outcome)) => {
            start_joined(thread_loop, id);
            record_send(thread_loop, outcome);
        }
        Err(error) => {
            start_joined(thread_loop, error.id());
            if !error.is_cancelled() {
                thread_loop.fail_operation(
                    ExecutionError::new(
                        forge_provider_api::ExecutionErrorKind::ExecutionTaskLost,
                    ),
                    forge_provider_api::ProviderOperation::TurnStart,
                    Arc::new(error),
                );
            }
        }
    }
}

/// Release the matching startup task after its result has been collected.
pub(super) fn start_joined(thread_loop: &mut ThreadLoop, id: tokio::task::Id) {
    if let Some((start, joined)) = &thread_loop.pending_start
        && *start == id
    {
        joined.send_replace(true);
        thread_loop.pending_start = None;
    }
}

/// Record the send without replacing a turn result that arrived independently.
fn record_send(thread_loop: &mut ThreadLoop, outcome: SubmissionOutcome) {
    let SubmissionOutcome {
        scope,
        attempt,
        not_started,
        steering_reply,
        mut result,
    } = outcome;
    let record = match attempt.submission.record() {
        Ok(state) => state,
        Err(error) => {
            thread_loop.fail_execution_with_origin(
                ExecutionError::ResultUnconfirmed,
                Some(submission_error(error)),
            );
            return;
        }
    };
    let receipt_state = &record.send_state;
    let accepted = matches!(receipt_state, SubmissionStatus::Accepted);
    let send_result = match &result {
        Ok(()) => SendResult::Accepted,
        Err(_) if accepted => SendResult::Accepted,
        Err(ProviderError::InputNotConsumed(_)) => SendResult::NotConsumed,
        Err(ProviderError::Cancelled)
            if matches!(
                receipt_state,
                SubmissionStatus::Prepared | SubmissionStatus::Cancelled
            ) =>
        {
            SendResult::NotConsumed
        }
        Err(_) => SendResult::Failed,
    };
    let collected_without_start = not_started.is_some();
    let Some(invocation) = thread_loop.invocation.as_mut().filter(|turn| turn.scope() == &scope) else {
        if steering_reply.is_some() && thread_loop.retired(&scope).is_some() {
            thread_loop.fail_invariant("steering reply arrived after settlement");
            return;
        }
        let validation = thread_loop.retired(&scope)
            .ok_or(forge_provider_api::lifecycle::LifecycleError::OwnershipMismatch)
            .and_then(|turn| turn.receipt.validate_send(
                attempt.submission.receipt_id(), &attempt.attempt_id, send_result,
            ));
        if let Err(error) = validation {
            thread_loop.fail_with_source("provider turn validation failed", error);
        }
        if let Some(reply) = steering_reply {
            let _ = reply.send(Err(turn_protocol_error()));
        }
        return;
    };
    if let Some(error) = not_started {
        if steering_reply.is_some() || !invocation.native.cancel_unstarted() {
            thread_loop.fail_execution(ExecutionError::ownership_conflict());
            return;
        }
        result = Err(error);
    }
    if let Err(error) = invocation.native.record_send(
        attempt.submission.receipt_id(),
        &attempt.attempt_id,
        send_result,
    ) {
        if let Some(reply) = steering_reply {
            let _ = reply.send(Err(turn_protocol_error()));
        }
        thread_loop.fail_with_source("provider turn validation failed", error);
        return;
    }
    if let Some(reply) = steering_reply {
        if send_result == SendResult::Failed {
            invocation.failure = result.as_ref().err().cloned();
        }
        let _ = reply.send(result);
    } else if let Err(error) = result
        && (!accepted || collected_without_start)
    {
        invocation.failure = Some(error);
    }
    // Recheck every output and collection barrier before releasing the host waiter.
    if collected_without_start {
        settlement::begin_host_collection(thread_loop, &scope);
    }
    settlement::settle(thread_loop, &scope.turn_id);
}

/// Start a turn and preserve the original failure until the provider confirms its status.
async fn start(
    provider: Arc<Provider>,
    prompt: ProviderPrompt,
    scope: InvocationScope,
    attempt: SendAttempt,
    follow_up: bool,
) -> SubmissionOutcome {
    let result = send_start(&provider, &scope, prompt, &attempt, follow_up).await;
    let (result, not_started) = match result {
        Err(error) if accepted(&attempt.submission) => {
            reconcile_start(&provider, &scope, error).await
        }
        result => (result, None),
    };
    SubmissionOutcome {
        scope,
        attempt,
        not_started,
        steering_reply: None,
        result,
    }
}

/// Send steering and keep its reply channel until the thread records the result.
async fn steer(
    provider: Arc<Provider>,
    scope: InvocationScope,
    attempt: SendAttempt,
    send_tracker: SendTracker,
    reply: oneshot::Sender<Result<(), ProviderError>>,
) -> SubmissionOutcome {
    let result = async {
        attempt
            .submission
            .bind_steering_scope(attempt.attempt_id.clone(), scope.clone())
            .map_err(submission_error)
            .map_err(|error| ProviderError::InputNotConsumed(Some(Box::new(error))))?;
        provider
            .turn_steer(
                &scope.thread(),
                scope.clone(),
                &attempt.submission,
                &send_tracker,
            )
            .await
    }
    .await;
    SubmissionOutcome {
        scope,
        attempt,
        not_started: None,
        steering_reply: Some(reply),
        result,
    }
}

async fn send_start(
    provider: &Provider,
    scope: &InvocationScope,
    prompt: ProviderPrompt,
    attempt: &SendAttempt,
    follow_up: bool,
) -> Result<(), ProviderError> {
    let receipt = &attempt.submission;
    if follow_up
        && (*receipt.steering_queued().borrow()
            || receipt
                .record()
                .map_err(submission_error)?
                .has_steering_history())
    {
        receipt
            .bind_steering_fallback(attempt.attempt_id.clone(), scope.clone())
            .map_err(submission_error)
            .map_err(|error| ProviderError::InputNotConsumed(Some(Box::new(error))))?;
    }
    provider.turn_start(prompt, scope.clone()).await
}

fn accepted(receipt: &Submission) -> bool {
    receipt
        .record()
        .is_ok_and(|record| matches!(record.send_state, SubmissionStatus::Accepted))
}

async fn reconcile_start(
    provider: &Provider,
    scope: &InvocationScope,
    primary: ProviderError,
) -> (Result<(), ProviderError>, Option<ProviderError>) {
    let Err(start_error) = provider.wait_start_result(scope).await else {
        return (Ok(()), None);
    };
    let secondary = match provider.not_started_error(scope).await {
        Ok(Some(error)) => return (Err(primary), Some(error)),
        Ok(None) => vec![start_error],
        Err(error) => vec![start_error, error],
    };
    (
        Err(ProviderError::Combined {
            primary: Box::new(primary),
            secondary,
        }),
        None,
    )
}
