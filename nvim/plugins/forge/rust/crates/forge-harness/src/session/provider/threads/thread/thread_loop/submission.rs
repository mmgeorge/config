//! Send prompts and steering. Resolve ambiguous start acknowledgements before replying.

use super::*;

use tokio::sync::Notify;

use crate::session::provider::submission::{SendAttempt, Submission, SubmissionStatus, submission_error};
use crate::session::provider::SteeringInput;

/// The provider result and the input record needed to reconcile it.
pub(super) struct SubmissionOutcome {
    /// Original invocation.
    scope: InvocationScope,
    /// The admitted send, absent for steering without a queued input.
    attempt: Option<SendAttempt>,
    /// Original error of a collected start that did not create a native turn.
    not_started: Option<ProviderError>,
    /// Steering caller waiting for the send result.
    control_reply: Option<oneshot::Sender<Result<(), ProviderError>>>,
    /// Native operation result.
    result: Result<(), ProviderError>,
}

impl ThreadLoop {
    pub(super) fn start_turn(
        &mut self,
        mut request: ProviderRequest,
        scope: InvocationScope,
        sink: HarnessEventSink,
        continuation: Option<(InvocationScope, u64, u64, u64)>,
        stale: Option<oneshot::Sender<ProviderRequest>>,
        abandoned: Arc<AtomicBool>,
        reply: oneshot::Sender<Result<NativeReady, ProviderError>>,
    ) {
        if self.provider.session_lost() {
            let _ = reply.send(Err(ProviderError::InputNotConsumed(None)));
            return;
        }
        if self.cleanup.failed() {
            let _ = reply.send(Err(protocol("provider thread is unavailable")));
            return;
        }
        if !self.healthy.load(Ordering::Acquire) {
            let _ = reply.send(Err(ProviderError::Cancelled));
            return;
        }
        let Some(receipt) = request.submission.as_ref() else {
            let _ = reply.send(Err(protocol("turn start requires a prepared submission")));
            return;
        };
        let record = match receipt.record() {
            Ok(record) => record,
            Err(error) => {
                let _ = reply.send(Err(submission_error(error)));
                return;
            }
        };
        let (scope, sink, previous_updates) =
            if let Some((previous_scope, revision, updates_revision, nonce)) =
                continuation.as_ref()
            {
                let Some(predecessor) = self.invocation.as_ref()
                    .filter(|turn| &turn.scope == previous_scope)
                else {
                    let _ = reply.send(Err(protocol(
                        "continuation invocation is no longer retained",
                    )));
                    return;
                };
                let updates_current = predecessor
                    .updates
                    .revision()
                    .map(|current| current == *updates_revision);
                if scope.thread_id() != previous_scope.thread_id()
                    || scope.exchange_id != previous_scope.exchange_id
                    || predecessor.revision != *revision
                    || predecessor.ticket_nonce != Some(*nonce)
                    || predecessor.pending_controls != 0
                    || predecessor.reply.is_some()
                    || !matches!(
                        self.ledger.settlement_status(previous_scope),
                        Ok(SettlementStatus::Ready)
                    )
                    || !matches!(updates_current, Ok(true))
                {
                    if let Some(stale) = stale {
                        let _ = stale.send(request);
                    }
                    let _ = reply
                        .send(Err(protocol("continuation settlement ticket is stale")));
                    return;
                }
                if self.admission.is_fenced(&scope.exchange_id) {
                    let _ = reply.send(Err(ProviderError::Cancelled));
                    return;
                }
                let next = match crate::history::HistoryStore::record_provider_continuation(
                    self.trace.root(),
                    &request,
                    self.provider.descriptor().kind.to_string(),
                    scope.exchange_id.clone(),
                    record.input_message_id.clone(),
                    crate::session::provider::retry::now_ms(),
                ) {
                    Ok(scope) => scope,
                    Err(error) => {
                        let _ = reply.send(Err(protocol(&error.to_string())));
                        return;
                    }
                };
                match sink.successor_invocation_sink(&next) {
                    Ok(sink) => (next, sink, Some(predecessor.updates.clone())),
                    Err(error) => {
                        let _ = reply.send(Err(error.into()));
                        return;
                    }
                }
            } else {
                (scope, sink, None)
            };
        let attempt_id = match self.admission.claim(
            &self.thread, &scope, receipt, &record, &request.pending_message_ids,
        ) {
            Ok(attempt) => attempt,
            Err(error) => {
                let _ = reply.send(Err(error));
                return;
            }
        };
        if previous_updates.is_none() && self.has_active_turn() {
            let _ = reply.send(Err(protocol("the thread already has an active turn")));
            return;
        }
        if let Err(error) = self.ledger.admit(
            scope.clone(),
            receipt.receipt_id().clone(),
            attempt_id.clone(),
        ) {
            let _ = reply.send(Err(protocol(&error.to_string())));
            return;
        }
        let updates = if let Some(updates) = previous_updates {
            let Some(context) = request.control_context.as_mut() else {
                let _ = reply.send(Err(protocol("continuation has no control context")));
                self.fail_invariant("continuation has no control context");
                return;
            };
            context.turn_updates = Arc::clone(&updates);
            if let Err(error) = updates.begin_attempt() {
                let _ = reply.send(Err(error));
                self.fail_invariant("continuation host updates failed");
                return;
            }
            let previous = self.invocation.take().expect("validated continuation");
            self.settled_turns.insert(previous.scope, None);
            updates
        } else {
            Arc::clone(
                &request
                    .control_context
                    .as_ref()
                    .expect("turn has a control context")
                    .turn_updates,
            )
        };
        let attempt = SendAttempt { submission: Arc::clone(receipt), attempt_id };
        let send_observer = request.send_tracker.observer();
        let task = self.submissions.spawn(start(
            self.provider.clone(),
            request,
            scope.clone(),
            attempt.clone(),
            continuation.is_some(),
        ));
        let (joined, finished) = tokio::sync::watch::channel(false);
        self.pending_start = Some((task.id(), joined));
        self.invocation = Some(Invocation {
            scope,
            start: StartAttempt { input: attempt, send_observer, task, finished },
            output: Arc::new(sink),
            reply: Some(reply),
            updates,
            terminal: None,
            evidence: TurnEvidence::default(),
            callbacks: CallbackCollection::Pending,
            pending_controls: 0,
            revision: 0,
            ticket_nonce: None,
            abandoned,
        });
    }

    pub(super) fn steer(
        &mut self,
        scope: InvocationScope,
        input: SteeringInput,
        publication: Option<Arc<Notify>>,
        reply: oneshot::Sender<Result<(), ProviderError>>,
    ) {
        if self.cleanup.failed()
            || !self.ledger.is_active(&scope)
            || self.invocation.as_ref()
                .is_none_or(|turn| turn.scope != scope || matches!(turn.terminal, Some(Ok(_))))
        {
            let _ = reply.send(Err(not_admitted()));
            return;
        }
        let attempt = match self.admit_steering(&scope, input.submission()) {
            Ok(attempt) => attempt,
            Err(error) => {
                let _ = reply.send(Err(ProviderError::InputNotConsumed(Some(Box::new(error)))));
                return;
            }
        };
        self.submissions.spawn(steer(
            self.provider.clone(),
            scope,
            input,
            attempt,
            publication,
            reply,
        ));
    }

    fn admit_steering(
        &mut self,
        scope: &InvocationScope,
        receipt: Option<Arc<Submission>>,
    ) -> Result<Option<SendAttempt>, ProviderError> {
        let invocation = self.invocation.as_mut()
            .expect("steering requires an active turn");
        let revision = invocation.revision.checked_add(1)
            .ok_or_else(|| protocol("settlement revision exhausted"))?;
        let pending = invocation.pending_controls.checked_add(1)
            .ok_or_else(|| protocol("pending control count exhausted"))?;
        let attempt = if let Some(receipt) = receipt {
            let attempt_id = receipt.record().map_err(submission_error)?.attempt_id.clone();
            self.ledger.admit(scope.clone(), receipt.receipt_id().clone(), attempt_id.clone())?;
            Some(SendAttempt { submission: receipt, attempt_id })
        } else {
            None
        };
        invocation.revision = revision;
        invocation.pending_controls = pending;
        Ok(attempt)
    }

    pub(super) fn apply_submission(
        &mut self,
        result: Result<(tokio::task::Id, SubmissionOutcome), tokio::task::JoinError>,
    ) {
        match result {
            Ok((id, outcome)) => {
                self.start_joined(id);
                self.record_send(outcome);
            }
            Err(error) => {
                self.start_joined(error.id());
                if !error.is_cancelled() {
                    self.fail_operation(
                        ExecutionError::new(forge_provider_api::ExecutionErrorKind::ExecutionTaskLost),
                        forge_provider_api::ProviderOperation::TurnStart,
                        Arc::new(error),
                    );
                }
            }
        }
    }

    pub(super) fn start_joined(&mut self, id: tokio::task::Id) {
        if let Some((start, joined)) = &self.pending_start && *start == id {
            joined.send_replace(true);
            self.pending_start = None;
        }
    }

    /// Record the send without replacing a turn result that arrived independently.
    fn record_send(&mut self, outcome: SubmissionOutcome) {
        let SubmissionOutcome {
            scope,
            attempt,
            not_started,
            control_reply,
            mut result,
        } = outcome;
        let record = match attempt.as_ref().map(|send| send.submission.record()).transpose() {
            Ok(state) => state,
            Err(error) => {
                self.fail_execution_with_origin(
                    ExecutionError::ResultUnconfirmed,
                    Some(submission_error(error)),
                );
                return;
            }
        };
        let receipt_state = record.as_ref().map(|record| &record.send_state);
        let accepted = matches!(
            receipt_state,
            Some(SubmissionStatus::Accepted { .. })
        );
        let send_state = match &result {
            Ok(()) => SendState::Accepted,
            Err(_) if accepted => SendState::Accepted,
            Err(ProviderError::InputNotConsumed(_)) => SendState::NotConsumed,
            Err(ProviderError::Cancelled)
                if matches!(
                    receipt_state,
                    Some(
                        SubmissionStatus::Prepared
                            | SubmissionStatus::Cancelled
                    )
                ) =>
            {
                SendState::NotConsumed
            }
            Err(_) => SendState::Failed,
        };
        let collected_without_start = not_started.is_some();
        if let Some(error) = not_started {
            if control_reply.is_some() || !matches!(self.ledger.cancel_unstarted(&scope), Ok(true)) {
                self.fail_execution(ExecutionError::ownership_conflict());
                return;
            }
            result = Err(error);
        }
        let turn = self.invocation.as_mut().filter(|turn| turn.scope == scope);
        if turn.is_none() && control_reply.is_some() && self.settled_turns.contains_key(&scope) {
            self.fail_invariant("steering reply arrived after settlement");
            return;
        }
        if let Some(send) = &attempt
            && let Err(error) = self.ledger.record_send(
                &scope,
                send.submission.receipt_id(),
                &send.attempt_id,
                send_state,
            )
        {
            if let Some(reply) = control_reply {
                let _ = reply.send(Err(protocol(&error.to_string())));
            }
            self.fail_with_source("provider turn validation failed", error);
            return;
        }
        let Some(invocation) = turn else {
            if send_state == SendState::Failed {
                self.fail_execution(ExecutionError::EventStreamClosed);
            }
            if let Some(reply) = control_reply {
                let _ = reply.send(result);
            }
            return;
        };
        if control_reply.is_some() {
            invocation.pending_controls -= 1;
        }
        if let Some(reply) = control_reply {
            if send_state == SendState::Failed {
                invocation.terminal = result.as_ref().err().cloned().map(Err);
            }
            let _ = reply.send(result);
        } else if let Err(error) = result
            && (!accepted || collected_without_start)
        {
            invocation.terminal = Some(Err(error));
        }
        // Recheck every output and collection barrier before releasing the host waiter.
        if collected_without_start {
            self.begin_host_collection(&scope);
        }
        self.settle(&scope.turn_id);
    }
}

/// Start a turn and preserve the original failure until the provider confirms its status.
async fn start(
    provider: Arc<Provider>,
    request: ProviderRequest,
    scope: InvocationScope,
    attempt: SendAttempt,
    continuation: bool,
) -> SubmissionOutcome {
    let result = send_start(&provider, &scope, request, &attempt, continuation).await;
    let (result, not_started) = match result {
        Err(error) if accepted(&attempt.submission) => {
            reconcile_start(&provider, &scope, error).await
        }
        result => (result, None),
    };
    SubmissionOutcome {
        scope,
        attempt: Some(attempt),
        not_started,
        control_reply: None,
        result,
    }
}

/// Send steering and keep its reply channel until the thread records the result.
async fn steer(
    provider: Arc<Provider>,
    scope: InvocationScope,
    input: SteeringInput,
    attempt: Option<SendAttempt>,
    publication: Option<Arc<Notify>>,
    reply: oneshot::Sender<Result<(), ProviderError>>,
) -> SubmissionOutcome {
    let result = async {
        if let Some(send) = &attempt {
            send.submission
                .bind_steering_scope(send.attempt_id.clone(), scope.clone())
                .map_err(submission_error)
                .map_err(|error| ProviderError::InputNotConsumed(Some(Box::new(error))))?;
        }
        provider
            .turn_steer(&scope.thread(), scope.clone(), input, publication)
            .await
    }
    .await;
    SubmissionOutcome {
        scope,
        attempt,
        not_started: None,
        control_reply: Some(reply),
        result,
    }
}

async fn send_start(
    provider: &Provider,
    scope: &InvocationScope,
    request: ProviderRequest,
    attempt: &SendAttempt,
    continuation: bool,
) -> Result<(), ProviderError> {
    let receipt = &attempt.submission;
    if continuation
        && (*receipt.steering_queued().borrow()
            || receipt.record().map_err(submission_error)?.has_steering_history())
    {
        receipt
            .bind_steering_fallback(attempt.attempt_id.clone(), scope.clone())
            .map_err(submission_error)
            .map_err(|error| ProviderError::InputNotConsumed(Some(Box::new(error))))?;
    }
    provider.turn_start(request, scope.clone()).await
}

fn accepted(receipt: &Submission) -> bool {
    receipt.record().is_ok_and(|record| {
        matches!(record.send_state, SubmissionStatus::Accepted { .. })
    })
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
