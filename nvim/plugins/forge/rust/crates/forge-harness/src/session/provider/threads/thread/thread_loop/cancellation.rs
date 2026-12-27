//! Stop a turn before handoff or interrupt it through the provider.

use tokio::sync::watch;
use tokio::task::AbortHandle;

use crate::session::provider::submission::{SendAttempt, SubmissionRetirement};
use crate::session::provider::{NativeInterrupt, SendConfirmationReceiver};

use super::*;

/// Resume the suspended exchange after checking its collection fence.
pub(super) fn resume_exchange(
    thread_loop: &mut ThreadLoop,
    collection: ExchangeCollection,
    reply: oneshot::Sender<Result<(), ProviderError>>,
) {
    let scope = collection.fence.as_ref();
    let current = thread_loop.admission.collection_is_current(&collection);
    let collected = |invocation: &Invocation| {
        !invocation.native.pending()
            && invocation.terminal()
            && (invocation.native.completion().is_some() || invocation.native.not_started())
            && matches!(invocation.callbacks, CallbackCollection::Settled)
    };
    let previous_collected = match thread_loop
        .invocation
        .as_ref()
        .filter(|turn| turn.scope().turn_id == scope.turn_id)
    {
        Some(invocation) => invocation.scope() == scope && collected(invocation),
        None => thread_loop.retired(scope).is_some(),
    } || thread_loop.admission.is_stopped(scope);
    let all_collected = thread_loop
        .invocation
        .as_ref()
        .filter(|turn| turn.scope().exchange_id == scope.exchange_id)
        .is_none_or(collected);
    if thread_loop.cleanup.failed() || scope.thread() != thread_loop.thread || !current || !previous_collected
    {
        let _ = reply.send(Err(ProviderError::failure(
            forge_provider_api::ProviderOperation::ThreadConfigure,
            forge_provider_api::ProviderErrorKind::WrongInvocation,
        )));
        return;
    }
    if thread_loop.invocation.as_ref().is_some_and(|turn| turn.native.active()) || !all_collected {
        let _ = reply.send(Err(ProviderError::failure(
            forge_provider_api::ProviderOperation::ThreadConfigure,
            forge_provider_api::ProviderErrorKind::ExecutionActive,
        )));
        return;
    }
    thread_loop.admission.clear_fence(&scope.exchange_id);
    let _ = reply.send(Ok(()));
}

/// Interrupt the matching invocation or collect a prevented start.
pub(super) fn cancel_exchange(
    thread_loop: &mut ThreadLoop,
    scope: InvocationScope,
    progress: Option<watch::Sender<NativeInterrupt>>,
    reply: oneshot::Sender<Result<ExchangeCollection, ProviderError>>,
) {
    let collection = thread_loop.admission.install_fence(&scope);
    let target = thread_loop
        .invocation
        .as_ref()
        .filter(|turn| turn.native.active())
        .map(Invocation::scope)
        .filter(|active| {
            active.thread_id() == scope.thread_id() && active.exchange_id == scope.exchange_id
        })
        .cloned()
        .unwrap_or_else(|| collection.fence.as_ref().clone());
    cancel(thread_loop,
        target,
        CancellationReply {
            collection,
            progress,
            reply,
        },
    );
}

fn cancel(thread_loop: &mut ThreadLoop, scope: InvocationScope, mut reply: CancellationReply) {
    if thread_loop.cleanup.failed() || scope.thread() != thread_loop.thread {
        reply.complete(Err(turn_protocol_error()));
        return;
    }
    let current = thread_loop.invocation.as_ref().filter(|turn| turn.scope() == &scope);
    let native_ended = match current {
        Some(turn) => {
            turn.native.completion().is_some()
                && matches!(turn.callbacks, CallbackCollection::Settled)
        }
        None => thread_loop.retired(&scope).is_some_and(|turn| turn.receipt.completed()),
    };
    if native_ended {
        reply.complete(Ok(()));
        return;
    }
    let Some(turn) = current else {
        thread_loop.admission.stop(scope);
        reply.complete(Ok(()));
        return;
    };
    let cancellation = match turn.start.cancel() {
        Ok(cancellation) => cancellation,
        Err(error) => {
            reply.complete(Err(error));
            return;
        }
    };
    let provider = thread_loop.provider.clone();
    let progress = reply.progress.take();
    let commands = thread_loop.commands.clone();
    thread_loop.controls.spawn(async move {
        let (kind, result) = cancellation.collect(&provider, &scope, progress).await;
        if let Ok(slot) = commands.reserve().await {
            slot.send(Command::CancellationFinished {
                scope,
                outcome: kind,
                result,
                reply,
            });
        } else {
            reply.complete(result);
        }
        Ok(())
    });
}

/// Reconcile the interrupt outcome before releasing the cancellation waiter.
pub(super) fn cancellation_finished(
    thread_loop: &mut ThreadLoop,
    scope: InvocationScope,
    outcome: CancellationKind,
    result: Result<(), ProviderError>,
    reply: CancellationReply,
) {
    if result.is_ok() && matches!(outcome, CancellationKind::Native) {
        if let Some(turn) = thread_loop.invocation.as_mut().filter(|turn| turn.scope() == &scope)
            && turn.native.cancel_unstarted()
        {
            turn.failure = Some(ProviderError::Cancelled);
            settlement::begin_host_collection(thread_loop, &scope);
            settlement::settle(thread_loop, &scope.turn_id);
        }
    }
    if matches!(outcome, CancellationKind::Prevented) && result.is_ok() {
        // The attempt can settle while collection awaits its worker.
        // The successful collection result owns the proof needed for replacement.
        thread_loop.admission.stop(scope.clone());
        if let Some(turn) = thread_loop.invocation.as_mut().filter(|turn| turn.scope() == &scope) {
            let input = &turn.start.input;
            if turn
                .native
                .record_send(
                    input.submission.receipt_id(),
                    &input.attempt_id,
                    SendResult::NotConsumed,
                )
                .is_err()
            {
                reply.complete(Err(turn_protocol_error()));
                return;
            }
            turn.failure = Some(ProviderError::Cancelled);
        }
        settlement::begin_host_collection(thread_loop, &scope);
        settlement::settle(thread_loop, &scope.turn_id);
    }
    reply.complete(result);
}

/// Release the exchange waiter once its admitted work settles.
pub(super) fn abandon_exchange(
    thread_loop: &mut ThreadLoop,
    exchange: crate::session::provider::ExchangeId,
    admitted: oneshot::Sender<Result<(), ProviderError>>,
    reply: oneshot::Sender<Result<(), ProviderError>>,
) {
    if thread_loop.cleanup.failed() {
        let _ = admitted.send(Err(turn_protocol_error()));
        return;
    }
    // A send the provider has not accepted is abandoned like any other. The Stop
    // interrupts it natively, and the attempt's cancellation withdraws the send or
    // interrupts the turn it started.
    let _ = admitted.send(Ok(()));
    thread_loop.abandoned_exchanges
        .insert(exchange.clone(), Some(reply));
    if let Some(turn) = &thread_loop.invocation
        && turn.scope().exchange_id == exchange
    {
        let id = turn.scope().turn_id.clone();
        settlement::settle(thread_loop, &id);
    }
    settlement::answer_abandoned(thread_loop, &exchange);
}

/// Wait for the exact worker or the native interrupt, depending on when Stop arrived.
enum Cancellation {
    /// The worker is being aborted before native handoff.
    Prevented(watch::Receiver<bool>),
    /// The provider may already have received the send.
    Native(SendConfirmationReceiver),
}

impl Cancellation {
    /// Collect the prepared worker or provider interrupt before completing Stop.
    async fn collect(
        self,
        provider: &Provider,
        scope: &InvocationScope,
        progress: Option<watch::Sender<NativeInterrupt>>,
    ) -> (CancellationKind, Result<(), ProviderError>) {
        match self {
            Self::Prevented(mut finished) => {
                let result = match finished.wait_for(|finished| *finished).await.map(drop) {
                    Ok(()) => provider.cancel_unsent_invocation(scope, progress).await,
                    Err(error) => Err(turn_protocol_error().with_source(error)),
                };
                (CancellationKind::Prevented, result)
            }
            Self::Native(mut send_confirmation) => {
                let result = match send_confirmation.wait().await {
                    Ok(confirmation) if confirmation.scope() == scope => {
                        provider.interrupt_invocation(scope.clone(), progress).await
                    }
                    Ok(_) => Err(turn_protocol_error()),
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
    pub(super) send_confirmation: SendConfirmationReceiver,
    pub(super) task: AbortHandle,
    pub(super) finished: watch::Receiver<bool>,
}

impl StartAttempt {
    /// Prevent a prepared send or wait for native handoff before interrupting.
    fn cancel(&self) -> Result<Cancellation, ProviderError> {
        let SendAttempt {
            submission,
            attempt_id,
        } = &self.input;
        match submission.retire_attempt(Some(attempt_id), None)? {
            SubmissionRetirement::Cancelled => {
                self.task.abort();
                Ok(Cancellation::Prevented(self.finished.clone()))
            }
            SubmissionRetirement::Sending | SubmissionRetirement::Accepted => {
                Ok(Cancellation::Native(self.send_confirmation.clone()))
            }
        }
    }
}
