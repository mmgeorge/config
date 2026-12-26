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

impl ThreadLoop {
    pub(super) fn start_turn(
        &mut self,
        mut prompt: Box<ProviderPrompt>,
        scope: InvocationScope,
        sink: HarnessEventSink,
        prior_revision: Option<SettlementRevision>,
        abandoned: Arc<AtomicBool>,
        reply: TurnReply,
    ) {
        if self.provider.session_lost() {
            let _ = reply.send(Err(ProviderError::InputNotConsumed(None)));
            return;
        }
        if self.cleanup.failed() {
            let _ = reply.send(Err(turn_protocol_error()));
            return;
        }
        if !self.healthy.load(Ordering::Acquire) {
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
            let Some(predecessor) = self
                .invocation
                .as_ref()
                .filter(|invocation| &invocation.scope == previous_scope)
            else {
                let _ = reply.send(Err(turn_protocol_error()));
                return;
            };
            if scope.thread_id() != previous_scope.thread_id()
                || scope.exchange_id != previous_scope.exchange_id
                || predecessor.reply.is_some()
                || !predecessor.settlement_ready(revision, &self.ledger)
                || !matches!(
                    predecessor.updates.revision(),
                    Ok(current) if current == revision.updates_revision
                )
            {
                let _ = reply.send(Ok(PromptReply::Stale(prompt)));
                return;
            }
            if self.admission.is_fenced(&scope.exchange_id) {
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
            let turn_id = match crate::history::HistoryStore::record_provider_follow_up(
                self.trace.root(),
                &scope.exchange_id,
                &self.provider.descriptor().kind.to_string(),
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
            if !self.admission.is_stopped(&scope)
                && self
                    .invocation
                    .as_ref()
                    .is_none_or(|turn| turn.scope.exchange_id != scope.exchange_id)
            {
                self.admission.clear_fence(&scope.exchange_id);
            }
            (scope, sink, None)
        };
        let attempt = match self.admission.claim(
            &self.thread,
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
        if previous_updates.is_none() && self.is_processing_prompt() {
            let _ = reply.send(Err(turn_protocol_error()));
            return;
        }
        if self
            .ledger
            .admit(
                scope.clone(),
                receipt.receipt_id().clone(),
                attempt.attempt_id.clone(),
            )
            .is_err()
        {
            let _ = reply.send(Err(turn_protocol_error()));
            return;
        }
        let updates = if let Some(updates) = previous_updates {
            prompt.tools.turn_updates = Arc::clone(&updates);
            if let Err(error) = updates.begin_attempt() {
                let _ = reply.send(Err(error));
                self.fail_invariant("previous call updates could not be retained");
                return;
            }
            let previous = self.invocation.take().expect("validated preceding call");
            self.settled_turns.insert(previous.scope, None);
            updates
        } else {
            Arc::clone(&prompt.tools.turn_updates)
        };
        let send_confirmation = request.send_tracker.subscribe();
        let task = self.submissions.spawn(start(
            self.provider.clone(),
            *prompt,
            scope.clone(),
            attempt.clone(),
            prior_revision.is_some(),
        ));
        let (joined, finished) = tokio::sync::watch::channel(false);
        self.pending_start = Some((task.id(), joined));
        self.invocation = Some(Invocation {
            scope,
            start: StartAttempt {
                input: attempt,
                send_confirmation,
                task,
                finished,
            },
            output: Arc::new(sink),
            reply: Some(reply),
            updates,
            terminal: None,
            evidence: TurnEvidence::default(),
            callbacks: CallbackCollection::Pending,
            pending_steers: 0,
            revision: 0,
            ticket_nonce: None,
            abandoned,
        });
    }

    pub(super) fn steer(
        &mut self,
        scope: InvocationScope,
        submission: Arc<Submission>,
        send_tracker: SendTracker,
        reply: oneshot::Sender<Result<(), ProviderError>>,
    ) {
        if self.cleanup.failed()
            || !self.ledger.is_active(&scope)
            || self
                .invocation
                .as_ref()
                .is_none_or(|turn| turn.scope != scope || matches!(turn.terminal, Some(Ok(_))))
        {
            let _ = reply.send(Err(crate::session::provider::steering::not_admitted()));
            return;
        }
        let attempt = match self.admit_steering(&scope, submission) {
            Ok(attempt) => attempt,
            Err(error) => {
                let _ = reply.send(Err(ProviderError::InputNotConsumed(Some(Box::new(error)))));
                return;
            }
        };
        self.submissions.spawn(steer(
            self.provider.clone(),
            scope,
            attempt,
            send_tracker,
            reply,
        ));
    }

    fn admit_steering(
        &mut self,
        scope: &InvocationScope,
        submission: Arc<Submission>,
    ) -> Result<SendAttempt, ProviderError> {
        let invocation = self
            .invocation
            .as_mut()
            .expect("steering requires an active turn");
        let revision = invocation
            .revision
            .checked_add(1)
            .ok_or_else(|| turn_protocol_error())?;
        let pending = invocation
            .pending_steers
            .checked_add(1)
            .ok_or_else(|| turn_protocol_error())?;
        let attempt_id = submission
            .record()
            .map_err(submission_error)?
            .attempt_id
            .clone();
        self.ledger.admit(
            scope.clone(),
            submission.receipt_id().clone(),
            attempt_id.clone(),
        )?;
        invocation.revision = revision;
        invocation.pending_steers = pending;
        Ok(SendAttempt {
            submission,
            attempt_id,
        })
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

    pub(super) fn start_joined(&mut self, id: tokio::task::Id) {
        if let Some((start, joined)) = &self.pending_start
            && *start == id
        {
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
            steering_reply,
            mut result,
        } = outcome;
        let record = match attempt.submission.record() {
            Ok(state) => state,
            Err(error) => {
                self.fail_execution_with_origin(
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
        if let Some(error) = not_started {
            if steering_reply.is_some() || !matches!(self.ledger.cancel_unstarted(&scope), Ok(true))
            {
                self.fail_execution(ExecutionError::ownership_conflict());
                return;
            }
            result = Err(error);
        }
        let turn = self.invocation.as_mut().filter(|turn| turn.scope == scope);
        if turn.is_none() && steering_reply.is_some() && self.settled_turns.contains_key(&scope) {
            self.fail_invariant("steering reply arrived after settlement");
            return;
        }
        if let Err(error) = self.ledger.record_send(
            &scope,
            attempt.submission.receipt_id(),
            &attempt.attempt_id,
            send_result,
        ) {
            if let Some(reply) = steering_reply {
                let _ = reply.send(Err(turn_protocol_error()));
            }
            self.fail_with_source("provider turn validation failed", error);
            return;
        }
        let Some(invocation) = turn else {
            if send_result == SendResult::Failed {
                self.fail_execution(ExecutionError::EventStreamClosed);
            }
            if let Some(reply) = steering_reply {
                let _ = reply.send(result);
            }
            return;
        };
        if steering_reply.is_some() {
            invocation.pending_steers -= 1;
        }
        if let Some(reply) = steering_reply {
            if send_result == SendResult::Failed {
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
