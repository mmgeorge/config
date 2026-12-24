//! Stop a turn before handoff or interrupt it through the provider.

use forge_provider_api::operations::InterruptInput;
use forge_provider_api::CoveredInput;
use tokio::sync::watch;
use tokio::task::AbortHandle;

use crate::session::provider::submission::{SendAttempt, SubmissionRetirement};
use crate::session::provider::{NativeInterrupt, SendObserver};

use super::*;

impl ThreadLoop {
    pub(super) fn resume_exchange(
        &mut self,
        collection: ExchangeCollection,
        reply: oneshot::Sender<Result<(), ProviderError>>,
    ) {
        let scope = &collection.scope;
        let current = match self.admission.collection_is_current(&collection, &self.commands) {
            Ok(current) => current,
            Err(error) => {
                let _ = reply.send(Err(error));
                return;
            }
        };
        let collected = |invocation: &Invocation| {
            invocation.pending_controls == 0
                && invocation.terminal.is_some()
                && (matches!(invocation.terminal, Some(Ok(_)))
                    || self.ledger.not_started(&invocation.scope))
                && matches!(invocation.callbacks, CallbackCollection::Settled)
        };
        let previous_collected = match self.invocation.as_ref()
            .filter(|turn| turn.scope.turn_id == scope.turn_id)
        {
            Some(invocation) => &invocation.scope == scope && collected(invocation),
            None => self.settled_turns.contains_key(scope),
        } || self.admission.was_prevented(scope);
        let all_collected = self.invocation.as_ref()
            .filter(|turn| turn.scope.exchange_id == scope.exchange_id)
            .is_none_or(collected);
        if self.cleanup.failed()
            || scope.thread() != self.thread
            || !current
            || !previous_collected
        {
            let _ = reply.send(Err(ProviderError::failure(
                forge_provider_api::ProviderOperation::ThreadConfigure,
                forge_provider_api::ProviderErrorKind::WrongInvocation,
            )));
            return;
        }
        if self.ledger.active_scope().is_some() || !all_collected {
            let _ = reply.send(Err(ProviderError::failure(
                forge_provider_api::ProviderOperation::ThreadConfigure,
                forge_provider_api::ProviderErrorKind::ExecutionActive,
            )));
            return;
        }
        self.admission.clear_fence(&scope.exchange_id);
        let _ = reply.send(Ok(()));
    }

    pub(super) fn cancel_exchange(
        &mut self,
        scope: InvocationScope,
        input: InterruptInput,
        progress: Option<watch::Sender<NativeInterrupt>>,
        reply: oneshot::Sender<Result<ExchangeCollection, ProviderError>>,
    ) {
        let collection = self.admission.install_fence(&scope, self.commands.clone());
        let target = self
            .ledger
            .active_scope()
            .filter(|active| {
                active.thread_id() == scope.thread_id() && active.exchange_id == scope.exchange_id
            })
            .cloned()
            .unwrap_or_else(|| collection.scope.clone());
        self.cancel(target, input, CancellationReply {
            collection,
            progress,
            reply,
        });
    }

    fn cancel(
        &mut self,
        scope: InvocationScope,
        input: InterruptInput,
        mut reply: CancellationReply,
    ) {
        if self.cleanup.failed() || scope.thread() != self.thread {
            reply.complete(Err(protocol("cancellation has no live thread")));
            return;
        }
        let current = self.invocation.as_ref().filter(|turn| turn.scope == scope);
        let native_ended = match current {
            Some(turn) => matches!(turn.terminal, Some(Ok(_)))
                && matches!(turn.callbacks, CallbackCollection::Settled),
            None => self.settled_turns.contains_key(&scope) && !self.ledger.not_started(&scope),
        };
        if native_ended {
            reply.complete(Ok(()));
            return;
        }
        let Some(turn) = current else {
            reply.complete(self.admission.cancel_unsent(scope));
            return;
        };
        let cancellation = match turn.start.cancel() {
            Ok(cancellation) => cancellation,
            Err(error) => {
                reply.complete(Err(error));
                return;
            }
        };
        let provider = self.provider.clone();
        let progress = reply.progress.take();
        let commands = self.commands.clone();
        self.output_tasks.spawn(async move {
            let (kind, result) = cancellation.collect(&provider, &scope, input, progress).await;
            if let Ok(slot) = commands.reserve().await {
                slot.send(Command::CancellationFinished { scope, outcome: kind, result, reply });
            } else {
                reply.complete_with_withdrawal(result);
            }
            Ok(())
        });
    }

    pub(super) fn cancellation_finished(
        &mut self,
        scope: InvocationScope,
        outcome: CancellationKind,
        result: Result<Option<CoveredInput>, ProviderError>,
        reply: CancellationReply,
    ) {
        if result.is_ok() && matches!(outcome, CancellationKind::Native) {
            match self.ledger.cancel_unstarted(&scope) {
                Ok(true) => {
                    if let Some(invocation) = self.invocation.as_mut().filter(|turn| turn.scope == scope) {
                        invocation.terminal = Some(Err(ProviderError::Cancelled));
                    }
                    self.begin_host_collection(&scope);
                    self.settle(&scope.turn_id);
                }
                Ok(false) => {}
                Err(error) => {
                    self.fail_execution(
                        ExecutionError::ownership_conflict().with_cause(
                            "execution state rejected native cancellation",
                            error,
                        ),
                    );
                }
            }
        }
        if let CancellationKind::Prevented(prevented) = outcome
            && result.is_ok()
        {
            // The attempt can settle while collection awaits its worker.
            // The successful collection result owns the proof needed for replacement.
            self.admission.record_prevention(scope.clone(), prevented);
            if let Some(turn) = self.invocation.as_mut().filter(|turn| turn.scope == scope) {
                let input = &turn.start.input;
                if self.ledger.record_send(
                    &scope,
                    input.submission.receipt_id(),
                    &input.attempt_id,
                    SendState::NotConsumed,
                ).is_err() {
                    reply.complete(Err(protocol(
                        "prevented cancellation conflicts with the send result",
                    )));
                    return;
                }
                turn.terminal = Some(Err(ProviderError::Cancelled));
            }
            self.begin_host_collection(&scope);
            self.settle(&scope.turn_id);
        }
        reply.complete_with_withdrawal(result);
    }

    pub(super) fn abandon_exchange(
        &mut self,
        exchange: crate::session::provider::ExchangeId,
        admitted: oneshot::Sender<Result<(), ProviderError>>,
        reply: oneshot::Sender<Result<(), ProviderError>>,
    ) {
        if self.cleanup.failed() {
            let _ = admitted.send(Err(protocol("abandoned exchange has no live thread")));
            return;
        }
        // A send the provider has not accepted is abandoned like any other. The Stop
        // interrupts it natively, and the attempt's cancellation withdraws the send or
        // interrupts the turn it started.
        let _ = admitted.send(Ok(()));
        self.abandoned_exchanges
            .insert(exchange.clone(), Some(reply));
        if let Some(turn) = &self.invocation
            && turn.scope.exchange_id == exchange
        {
            let id = turn.scope.turn_id.clone();
            self.settle(&id);
        }
        self.answer_abandoned(&exchange);
    }
}

/// Wait for the exact worker or the native interrupt, depending on when Stop arrived.
enum Cancellation {
    /// The worker is being aborted before native handoff.
    Prevented {
        evidence: PreventedInput,
        finished: watch::Receiver<bool>,
    },
    /// The provider may already have received the send.
    Native(SendObserver),
}

impl Cancellation {
    /// Collect the prepared worker or provider interrupt before completing Stop.
    async fn collect(
        self,
        provider: &Provider,
        scope: &InvocationScope,
        input: InterruptInput,
        progress: Option<watch::Sender<NativeInterrupt>>,
    ) -> (CancellationKind, Result<Option<CoveredInput>, ProviderError>) {
        match self {
            Self::Prevented { evidence, mut finished } => {
                let result = match finished.wait_for(|finished| *finished).await.map(drop) {
                    Ok(()) => provider
                        .cancel_prepared_invocation(scope, SubmissionRetirement::Cancelled, progress)
                        .await
                        .map(|()| None),
                    Err(error) => Err(protocol("prevented submission lost task collection evidence")
                        .with_source(error)),
                };
                (CancellationKind::Prevented(evidence), result)
            }
            Self::Native(mut send_observer) => {
                let result = match send_observer.wait().await {
                    Ok(confirmation) if confirmation.scope() == scope => provider
                        .collect_invocation_with_input(scope.clone(), input, progress)
                        .await
                        .map(|receipt| receipt.withdrawn),
                    Ok(_) => Err(protocol("cancellation input changed")),
                    Err(error) => Err(ProviderError::MutationUnconfirmed.with_source(error)),
                };
                (CancellationKind::Native, result)
            }
        }
    }
}

/// A turn's original send, kept until its result and outstanding controls settle.
pub(super) struct StartAttempt {
    pub(super) input: SendAttempt,
    pub(super) send_observer: SendObserver,
    pub(super) task: AbortHandle,
    pub(super) finished: watch::Receiver<bool>,
}

impl StartAttempt {
    /// Prevent a prepared send or wait for native handoff before interrupting.
    fn cancel(&self) -> Result<Cancellation, ProviderError> {
        let SendAttempt { submission, attempt_id } = &self.input;
        match submission.retire_prepared_attempt(attempt_id)? {
            SubmissionRetirement::Cancelled => {
                self.task.abort();
                Ok(Cancellation::Prevented {
                    evidence: PreventedInput {
                        submission_id: submission.receipt_id().clone(),
                        attempt_id: attempt_id.clone(),
                    },
                    finished: self.finished.clone(),
                })
            }
            SubmissionRetirement::Sending | SubmissionRetirement::Accepted => {
                Ok(Cancellation::Native(self.send_observer.clone()))
            }
        }
    }
}
