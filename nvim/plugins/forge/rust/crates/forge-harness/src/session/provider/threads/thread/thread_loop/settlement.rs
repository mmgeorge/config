//! Keep the turn until the provider, callbacks and session have all finished.

use super::*;

/// Attach the session waiter to the active turn unless it already has a ticket.
pub(super) fn wait_ready(
    thread_loop: &mut ThreadLoop,
    scope: InvocationScope,
    abandoned: Arc<AtomicBool>,
    reply: TurnReply,
) {
    let Some(invocation) = thread_loop.invocation.as_mut().filter(|turn| turn.scope() == &scope) else {
        let _ = reply.send(Err(turn_protocol_error()));
        return;
    };
    if invocation.abandoned.load(Ordering::Acquire) {
        invocation.reply.take();
        invocation.ticket_nonce = None;
    }
    if invocation.reply.is_some() || invocation.ticket_nonce.is_some() {
        let _ = reply.send(Err(turn_protocol_error()));
        return;
    }
    invocation.reply = Some(reply);
    invocation.abandoned = abandoned;
    settle(thread_loop, &scope.turn_id);
}

/// Retire the current invocation only when the session acknowledges its exact revision.
pub(super) fn acknowledge_settlement(
    thread_loop: &mut ThreadLoop,
    revision: SettlementRevision,
    reply: oneshot::Sender<Result<(), SettlementError>>,
) {
    if thread_loop.retired(&revision.scope).is_some_and(|turn| turn.nonce == Some(revision.nonce)) {
        let _ = reply.send(Ok(()));
        return;
    }
    let Some(invocation) = thread_loop.invocation.as_mut().filter(|turn| {
        turn.scope() == &revision.scope && turn.ticket_nonce == Some(revision.nonce)
    }) else {
        let _ = reply.send(Err(SettlementError::Stale));
        return;
    };
    if !invocation.terminal() || !invocation.settlement_ready(&revision) {
        invocation.ticket_nonce = None;
        let _ = reply.send(Err(SettlementError::Stale));
        return;
    }
    match invocation.updates.take_revision(revision.updates_revision) {
        Ok(true) => {
            let turn = thread_loop.invocation.take().expect("validated settlement");
            thread_loop.retire(turn, Some(revision.nonce));
            let _ = reply.send(Ok(()));
        }
        Ok(false) => {
            invocation.ticket_nonce = None;
            let _ = reply.send(Err(SettlementError::Stale));
        }
        Err(error) => {
            let _ = reply.send(Err(SettlementError::Provider(error.clone())));
            thread_loop.fail_with_source("provider settlement failed", error);
        }
    }
}

/// Mark the callbacks collected and drain earlier events before settling the turn.
pub(super) fn callbacks_collected(
    thread_loop: &mut ThreadLoop,
    scope: InvocationScope,
    result: Result<(), ProviderError>,
) {
    let Some(invocation) = thread_loop.invocation.as_mut().filter(|turn| {
        turn.scope() == &scope && matches!(turn.callbacks, CallbackCollection::Collecting)
    }) else {
        return;
    };
    match result {
        Ok(()) => {
            // The command channel can overtake a host update in the event stream.
            // Wait for this prefix only. New child events must not hold the reply open.
            let queued = thread_loop.events.queued();
            if queued > 0 {
                invocation.callbacks = CallbackCollection::Draining(queued);
                return;
            }
            invocation.callbacks = CallbackCollection::Settled;
        }
        Err(error) => {
            tracing::warn!(turn_id = %scope.turn_id.as_str(), %error, "tool callback collection failed");
            let error = if thread_loop.provider.session_lost() {
                error.with_source(
                    crate::session::provider::lifecycle_error::UnconfirmedToolError,
                )
            } else {
                error
            };
            thread_loop.fail_execution_with_origin(ExecutionError::ResultUnconfirmed, Some(error));
            return;
        }
    }
    settle(thread_loop, &scope.turn_id);
}

/// Count one delivered event toward callback collection.
pub(super) fn event_drained(thread_loop: &mut ThreadLoop) {
    let Some(turn) = thread_loop.invocation.as_mut() else {
        return;
    };
    let CallbackCollection::Draining(remaining) = &mut turn.callbacks else {
        return;
    };
    *remaining -= 1;
    if *remaining == 0 {
        turn.callbacks = CallbackCollection::Settled;
        let id = turn.scope().turn_id.clone();
        settle(thread_loop, &id);
    }
}

/// Start collecting callbacks once the native turn or unstarted operation has ended.
pub(super) fn begin_host_collection(thread_loop: &mut ThreadLoop, scope: &InvocationScope) {
    let Some(invocation) = thread_loop.invocation.as_mut().filter(|turn| turn.scope() == scope) else {
        return;
    };
    if !matches!(invocation.callbacks, CallbackCollection::Pending) {
        return;
    }
    invocation.callbacks = CallbackCollection::Collecting;
    let provider = thread_loop.provider.clone();
    let commands = thread_loop.commands.clone();
    let scope = scope.clone();
    thread_loop.controls.spawn(async move {
        let result = provider.collect_callbacks(&scope).await;
        let _ = commands
            .send(Command::CallbacksCollected { scope, result })
            .await;
        Ok(())
    });
}

/// Release the stopped exchange after its provider events reach the session.
pub(super) fn answer_abandoned(thread_loop: &mut ThreadLoop, exchange: &crate::session::provider::ExchangeId) {
    if thread_loop
        .invocation
        .as_ref()
        .is_some_and(|turn| &turn.scope().exchange_id == exchange)
    {
        return;
    }
    if let Some(reply) = thread_loop
        .abandoned_exchanges
        .get_mut(exchange)
        .and_then(Option::take)
    {
        let _ = reply.send(Ok(()));
    }
}

/// Answer the session when the native reply, sends and callbacks agree.
pub(super) fn settle(thread_loop: &mut ThreadLoop, id: &TurnId) {
    let Some(invocation) = thread_loop
        .invocation
        .as_mut()
        .filter(|turn| &turn.scope().turn_id == id)
    else {
        return;
    };
    if !invocation.terminal() || invocation.native.pending() {
        return;
    }
    match invocation.native.settlement_status() {
        SettlementStatus::Waiting => return,
        SettlementStatus::Ready => {}
        SettlementStatus::InputFailed => return fail_input(thread_loop),
    }
    let not_started = invocation.native.not_started();
    if (invocation.native.completion().is_some() || not_started)
        && !matches!(invocation.callbacks, CallbackCollection::Settled)
    {
        return;
    }
    if thread_loop
        .abandoned_exchanges
        .contains_key(&invocation.scope().exchange_id)
    {
        // The session recorded this exchange as stopped before its provider settled,
        // so no waiter will read or acknowledge the terminal result.
        let exchange = invocation.scope().exchange_id.clone();
        let turn = thread_loop.invocation.take().expect("checked current turn");
        thread_loop.retire(turn, None);
        answer_abandoned(thread_loop, &exchange);
        return;
    }
    if !not_started
        && matches!(
            &invocation.failure,
            Some(
                ProviderError::InputNotConsumed(_) | ProviderError::Cancelled
            )
        )
    {
        let mut invocation = thread_loop.invocation.take().expect("checked current turn");
        if let (Some(reply), Some(error)) =
            (invocation.reply.take(), invocation.failure.take())
        {
            let _ = reply.send(Err(error));
        }
        thread_loop.retire(invocation, None);
        return;
    }
    let Some(reply) = invocation.reply.take() else {
        return;
    };
    let result = match &invocation.failure {
        None => Ok(invocation.native.completion().expect("checked native result")),
        Some(error) if not_started => Err(error.clone()),
        Some(error) => {
            let _ = reply.send(Err(error.clone()));
            thread_loop.fail_invariant("invalid terminal observation");
            return;
        }
    };
    let (updates_revision, batches) = match invocation.updates.snapshot() {
        Ok(snapshot) => snapshot,
        Err(error) => {
            let _ = reply.send(Err(error.clone()));
            thread_loop.fail_with_source("provider terminal observation failed", error);
            return;
        }
    };
    let report = invocation
        .evidence
        .resolve(invocation.scope(), result, &batches);
    let Some(nonce) = thread_loop.next_ticket_nonce.checked_add(1) else {
        let _ = reply.send(Err(turn_protocol_error()));
        thread_loop.fail_invariant("settlement ticket identity exhausted");
        return;
    };
    thread_loop.next_ticket_nonce = nonce;
    let result = Ok(PromptReply::Ready {
        report,
        batches,
        revision: SettlementRevision {
            scope: invocation.scope().clone(),
            invocation_revision: invocation.revision,
            updates_revision,
            nonce,
        },
    });
    invocation.ticket_nonce = Some(nonce);
    let _ = reply.send(result);
}

fn fail_input(thread_loop: &mut ThreadLoop) {
    let invocation = thread_loop.invocation.as_mut().expect("checked current turn");
    let failure = ExecutionError::ResultUnconfirmed;
    let origin = invocation.failure.clone();
    let Some(reply) = thread_loop.abandoned_exchanges.get_mut(&invocation.scope().exchange_id) else {
        thread_loop.fail_execution_with_origin(failure, origin);
        return;
    };
    // Stop joins both waiters before replacing the binding. Keep the invocation
    // until the old generation has finished collecting callbacks.
    let error = origin.unwrap_or(ProviderError::Execution(failure));
    if let Some(reply) = reply.take() {
        let _ = reply.send(Err(error.clone()));
    }
    if let Some(waiter) = invocation.reply.take() {
        let _ = waiter.send(Err(error));
    }
}
