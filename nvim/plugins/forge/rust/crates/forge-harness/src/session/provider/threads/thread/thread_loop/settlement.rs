//! Keep the turn until the provider, callbacks and session have all finished.

use super::*;

impl ThreadLoop {
    pub(super) fn wait_ready(
        &mut self,
        scope: InvocationScope,
        abandoned: Arc<AtomicBool>,
        reply: oneshot::Sender<Result<NativeReady, ProviderError>>,
    ) {
        let Some(invocation) = self.invocation.as_mut().filter(|turn| turn.scope == scope)
        else {
            let _ =
                reply.send(Err(protocol("settlement invocation is no longer retained")));
            return;
        };
        if invocation.abandoned.load(Ordering::Acquire) {
            invocation.reply.take();
            invocation.ticket_nonce = None;
        }
        if invocation.reply.is_some() || invocation.ticket_nonce.is_some() {
            let _ = reply.send(Err(protocol("a readiness waiter is already registered")));
            return;
        }
        invocation.reply = Some(reply);
        invocation.abandoned = abandoned;
        self.settle(&scope.turn_id);
    }

    pub(super) fn acknowledge_settlement(
        &mut self,
        scope: InvocationScope,
        revision: u64,
        updates_revision: u64,
        nonce: u64,
        reply: oneshot::Sender<Result<(), SettlementError>>,
    ) {
        if self.settled_turns.get(&scope) == Some(&Some(nonce)) {
            let _ = reply.send(Ok(()));
            return;
        }
        let Some(invocation) = self.invocation.as_mut().filter(|turn| turn.scope == scope)
        else {
            let _ = reply.send(Err(SettlementError::Stale));
            return;
        };
        if invocation.ticket_nonce != Some(nonce) {
            let _ = reply.send(Err(SettlementError::Stale));
            return;
        }
        if invocation.revision != revision
            || invocation.pending_controls != 0
            || invocation.terminal.is_none()
            || !matches!(
                self.ledger.settlement_status(&scope),
                Ok(SettlementStatus::Ready)
            )
        {
            invocation.ticket_nonce = None;
            let _ = reply.send(Err(SettlementError::Stale));
            return;
        }
        match invocation.updates.take_revision(updates_revision) {
            Ok(true) => {
                self.invocation = None;
                self.settled_turns.insert(scope, Some(nonce));
                let _ = reply.send(Ok(()));
            }
            Ok(false) => {
                invocation.ticket_nonce = None;
                let _ = reply.send(Err(SettlementError::Stale));
            }
            Err(error) => {
                let _ = reply.send(Err(SettlementError::Provider(error.clone())));
                self.fail_with_source("provider settlement failed", error);
            }
        }
    }

    pub(super) fn callbacks_collected(
        &mut self,
        scope: InvocationScope,
        result: Result<(), ProviderError>,
    ) {
        let Some(invocation) = self.invocation.as_mut().filter(|turn| {
            turn.scope == scope && matches!(turn.callbacks, CallbackCollection::Collecting)
        })
        else {
            return;
        };
        match result {
            Ok(()) => {
                // The command channel can overtake a host update while output is blocked.
                // Wait for this prefix only. New child events must not hold the reply open.
                let queued = self.events.queued();
                if queued > 0 {
                    invocation.callbacks = CallbackCollection::Draining(queued);
                    return;
                }
                invocation.callbacks = CallbackCollection::Settled;
            }
            Err(error) => {
                tracing::warn!(turn_id = %scope.turn_id.as_str(), %error, "tool callback collection failed");
                let error = if self.provider.session_lost() {
                    error.with_source(crate::session::provider::threads::UnconfirmedToolError)
                } else {
                    error
                };
                self.fail_execution_with_origin(
                    ExecutionError::ResultUnconfirmed,
                    Some(error),
                );
                return;
            }
        }
        self.settle(&scope.turn_id);
    }

    pub(super) fn event_drained(&mut self) {
        let Some(turn) = self.invocation.as_mut() else { return };
        let CallbackCollection::Draining(remaining) = &mut turn.callbacks else { return };
        *remaining -= 1;
        if *remaining == 0 {
            turn.callbacks = CallbackCollection::Settled;
            let id = turn.scope.turn_id.clone();
            self.settle(&id);
        }
    }

    /// Start collecting callbacks once the native turn or unstarted operation has ended.
    pub(super) fn begin_host_collection(&mut self, scope: &InvocationScope) {
        let Some(invocation) = self.invocation.as_mut().filter(|turn| &turn.scope == scope) else {
            return;
        };
        if !matches!(invocation.callbacks, CallbackCollection::Pending) {
            return;
        }
        invocation.callbacks = CallbackCollection::Collecting;
        let provider = self.provider.clone();
        let commands = self.commands.clone();
        let scope = scope.clone();
        self.output_tasks.spawn(async move {
            let result = provider.collect_callbacks(&scope).await;
            let _ = commands.send(Command::CallbacksCollected { scope, result }).await;
            Ok(())
        });
    }

    /// Answer the thread once a stopped exchange owns no invocation.
    pub(super) fn answer_abandoned(&mut self, exchange: &crate::session::provider::ExchangeId) {
        if self.invocation.as_ref().is_some_and(|turn| &turn.scope.exchange_id == exchange) {
            return;
        }
        if let Some(reply) = self
            .abandoned_exchanges
            .get_mut(exchange)
            .and_then(Option::take)
        {
            let _ = reply.send(Ok(()));
        }
    }

    pub(super) fn settle(&mut self, id: &TurnId) {
        let Some(invocation) = self.invocation.as_mut().filter(|turn| &turn.scope.turn_id == id) else {
            return;
        };
        if invocation.terminal.is_none() || invocation.pending_controls > 0 {
            return;
        }
        let ready = self.ledger.settlement_status(&invocation.scope);
        let origin = match &ready {
            Ok(SettlementStatus::InputFailed) => invocation
                .terminal
                .as_ref()
                .and_then(|result| result.as_ref().err())
                .cloned(),
            _ => None,
        };
        let failure = match ready {
            Ok(SettlementStatus::Waiting) => return,
            Ok(SettlementStatus::Ready) => None,
            Ok(SettlementStatus::ProviderFailed(failure)) => Some(failure),
            Ok(SettlementStatus::InputFailed) => Some(ExecutionError::ResultUnconfirmed),
            Err(error) => Some(
                ExecutionError::InvalidRequiredEvent
                    .with_cause("execution readiness failed", error),
            ),
        };
        if let Some(failure) = failure {
            if let Some(reply) = self
                .abandoned_exchanges
                .get_mut(&invocation.scope.exchange_id)
            {
                // Stop joins the foreground waiter before replacing the binding. Answer both
                // waiters while retaining the invocation for the old generation's cleanup.
                let error = origin.unwrap_or(ProviderError::Execution(failure));
                if let Some(reply) = reply.take() {
                    let _ = reply.send(Err(error.clone()));
                }
                if let Some(waiter) = invocation.reply.take() {
                    let _ = waiter.send(Err(error));
                }
                return;
            }
            self.fail_execution_with_origin(failure, origin);
            return;
        }
        let not_started = self.ledger.not_started(&invocation.scope);
        if (matches!(invocation.terminal, Some(Ok(_))) || not_started)
            && !matches!(invocation.callbacks, CallbackCollection::Settled)
        {
            return;
        }
        if self.abandoned_exchanges.contains_key(&invocation.scope.exchange_id) {
            // The session recorded this exchange as stopped before its provider settled,
            // so no waiter will read or acknowledge the terminal result.
            let exchange = invocation.scope.exchange_id.clone();
            self.invocation = None;
            self.answer_abandoned(&exchange);
            return;
        }
        if !not_started && matches!(
            &invocation.terminal,
            Some(Err(ProviderError::InputNotConsumed(_) | ProviderError::Cancelled))
        )
        {
            let mut invocation = self.invocation.take().expect("checked current turn");
            if let (Some(reply), Some(Err(error))) =
                (invocation.reply.take(), invocation.terminal.take())
                && !self.output.push(ThreadOutput::Reply {
                    reply,
                    result: Box::new(Err(error)),
                })
            {
                self.fail_invariant("execution result output closed");
            }
            return;
        }
        let Some(reply) = invocation.reply.take() else {
            return;
        };
        let terminal = invocation
            .terminal
            .as_ref()
            .expect("settlement requires a retained terminal disposition");
        let result = match terminal {
            Ok(completed) => Ok(completed),
            Err(error) if not_started => Err(error.clone()),
            Err(error) => {
                let _ = reply.send(Err(error.clone()));
                self.fail_invariant("invalid terminal observation");
                return;
            }
        };
        let (updates_revision, batches) = match invocation.updates.snapshot() {
            Ok(snapshot) => snapshot,
            Err(error) => {
                let _ = reply.send(Err(error.clone()));
                self.fail_with_source("provider terminal observation failed", error);
                return;
            }
        };
        let TurnDisposition {
            outcome,
            unanswered_denial,
            terminal_failure,
        } = invocation.evidence.resolve(&invocation.scope, result, &batches);
        let Some(nonce) = self.next_ticket_nonce.checked_add(1) else {
            let _ = reply.send(Err(protocol("settlement ticket identity exhausted")));
            self.fail_invariant("settlement ticket identity exhausted");
            return;
        };
        self.next_ticket_nonce = nonce;
        let result = Ok(NativeReady {
            unanswered_denial,
            outcome,
            batches,
            ticket: SettlementTicket {
                terminal_failure,
                scope: invocation.scope.clone(),
                revision: invocation.revision,
                updates_revision,
                nonce,
                commands: self.commands.clone(),
                abandoned: invocation.abandoned.clone(),
            },
        });
        invocation.ticket_nonce = Some(nonce);
        if !self.output.push(ThreadOutput::Reply {
            reply,
            result: Box::new(result),
        }) {
            self.fail_invariant("execution result output closed");
        }
    }
}
