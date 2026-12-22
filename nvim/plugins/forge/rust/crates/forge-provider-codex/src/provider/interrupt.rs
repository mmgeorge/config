//! Cancel an exact invocation and handle the interval before native registration.

use super::CodexProvider;
use super::session::CodexBinding;
use super::turn::{CollectedInvocation, NativeTurnId, collect_invocation};
use crate::error::{combine_errors, failure};
use crate::transport::requests;
use forge_provider_api::ProviderError;
use forge_provider_api::error::{ProviderFailureKind, ProviderOperation};
use forge_provider_api::session::BindingId;
use std::{sync::atomic::Ordering, time::Instant};

impl CodexProvider {
    /// Collect only the interrupted attempt's binding, without selecting a later pending or active successor.
    pub(super) async fn collect_interrupted_input(
        &self,
        binding: &BindingId,
        scope: &forge_provider_api::InvocationScope,
    ) -> Result<(), ProviderError> {
        let session = match self.binding(binding).await {
            Ok(session) => session,
            Err(_) if self.closed_bindings.lock().await.contains(binding) => return Ok(()),
            Err(error) => return Err(error),
        };
        let admission = session.admission.lock().await;
        if session
            .admitting
            .lock()
            .await
            .as_ref()
            .is_some_and(|admitting| &admitting.scope != scope)
            || session
                .active
                .lock()
                .await
                .as_ref()
                .is_some_and(|execution| &execution.scope != scope)
            || session
                .settlements
                .lock()
                .await
                .get(scope)
                .is_some_and(Result::is_ok)
        {
            return Ok(());
        }
        session.fenced.store(true, Ordering::Release);
        drop(admission);
        self.close_binding(binding).await
    }

    /// Interrupt only the named invocation, sharing retained completion with automatic collection.
    pub(super) async fn cancel_invocation(
        &self,
        binding: &BindingId,
        scope: &forge_provider_api::InvocationScope,
    ) -> Result<CollectedInvocation, ProviderError> {
        self.pending_inputs.cancel(binding, scope).await;
        let session = self.binding(binding).await?;
        let admitting = session
            .admitting
            .lock()
            .await
            .as_ref()
            .filter(|admitting| &admitting.scope == scope)
            .cloned();
        if let Some(admitting) = admitting {
            admitting.cancel.store(true, Ordering::Release);
            let mut done = admitting.done.subscribe();
            while !*done.borrow() {
                done.changed().await.map_err(|source| {
                    failure(
                        ProviderOperation::TurnInterrupt,
                        ProviderFailureKind::Transport,
                    )
                    .with_source(source)
                })?;
            }
        }
        if let Some(settlement) = session.settlements.lock().await.get(scope).cloned() {
            return settlement;
        }
        let task = {
            let _admission = session.admission.lock().await;
            let active = session.active.lock().await;
            let Some(execution) = active
                .as_ref()
                .filter(|execution| &execution.scope == scope)
            else {
                drop(active);
                if let Some(settlement) = session.settlements.lock().await.get(scope).cloned() {
                    return settlement;
                }
                return Err(failure(
                    ProviderOperation::TurnInterrupt,
                    ProviderFailureKind::WrongInvocation,
                ));
            };
            let task = execution.task.clone().ok_or_else(|| {
                failure(
                    ProviderOperation::TurnInterrupt,
                    ProviderFailureKind::Protocol,
                )
            })?;
            if !task.is_finished() && execution.turn_updates.borrow().is_some() {
                execution.cancel.send(()).map_err(|source| {
                    failure(
                        ProviderOperation::TurnInterrupt,
                        ProviderFailureKind::Transport,
                    )
                    .with_source(source)
                })?;
            }
            task
        };
        let collection = collect_invocation(session.clone(), scope.clone(), task).await;
        tracing::trace!(
            target: "forge::record",
            event_name = "adapter.interrupt.collection",
            provider = "codex",
            session_id = scope.thread_id.host_parts().ok().map(|(session, _)| session).as_deref(),
            binding_id = binding.as_str(),
            exchange_id = scope.exchange_id.as_str(),
            turn_id = scope.turn_id.as_str(),
            succeeded = collection.is_ok(),
            kind = collection.as_ref().err().and_then(ProviderError::primary_failure)
                .map(|failure| tracing::field::debug(failure.kind())),
            outcome = match &collection {
                Ok(()) => "collected",
                Err(error) if error.is_clean_cancellation() => "cancelled",
                Err(_) => "failed",
            },
        );
        collection?;
        session
            .settlements
            .lock()
            .await
            .get(scope)
            .cloned()
            .ok_or_else(|| {
                failure(
                    ProviderOperation::TurnInterrupt,
                    ProviderFailureKind::Protocol,
                )
            })?
    }
}

/// Report whether Codex registered the root turn named by one `turn/interrupt` request.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) enum NativeInterrupt {
    /// Codex accepted the interrupt, or no root turn was named.
    Delivered,
    /// Codex positively rejected the interrupt because it had no matching active turn.
    NotActive,
}

/// Interrupt the native foreground and descendants while retaining independent terminal identities.
pub(super) async fn interrupt_native(
    session: &CodexBinding,
    thread_id: &str,
    turn_id: Option<&NativeTurnId>,
    descendants: &crate::events::descendants::DescendantTracker,
) -> Result<NativeInterrupt, ProviderError> {
    let mut errors = Vec::new();
    let mut root = NativeInterrupt::Delivered;
    if let Some(turn_id) = turn_id {
        match interrupt_turn(session, thread_id, turn_id.as_str(), "root").await {
            Ok(receipt) => root = receipt,
            Err(error) => errors.push(error),
        }
    }
    for (thread_id, turn_id) in descendants.active_turns() {
        if let Some(turn_id) = turn_id
            && let Err(error) = interrupt_turn(session, &thread_id, &turn_id, "child").await
        {
            errors.push(error);
        }
    }
    combine_errors(errors).map(|()| root)
}

/// Interrupt a known turn and distinguish a stale target from a failed request.
pub(super) async fn interrupt_turn(
    session: &CodexBinding,
    thread_id: &str,
    turn_id: &str,
    route: &'static str,
) -> Result<NativeInterrupt, ProviderError> {
    let started = Instant::now();
    trace_native_interrupt(session, thread_id, turn_id, route, None);
    let receipt = match session
        .rpc
        .lock()
        .await
        .acknowledge(
            "turn/interrupt",
            requests::Interrupt { thread_id, turn_id },
            ProviderOperation::TurnInterrupt,
        )
        .await
    {
        Ok(()) => Ok(NativeInterrupt::Delivered),
        Err(error) if interrupt_found_no_active_turn(&error) => Ok(NativeInterrupt::NotActive),
        Err(error) => Err(error),
    };
    trace_native_interrupt(session, thread_id, turn_id, route, Some((started, &receipt)));
    receipt
}

fn trace_native_interrupt(
    session: &CodexBinding,
    thread_id: &str,
    turn_id: &str,
    route: &'static str,
    receipt: Option<(Instant, &Result<NativeInterrupt, ProviderError>)>,
) {
    let outcome = match receipt {
        None => "requested",
        Some((_, Ok(NativeInterrupt::Delivered))) => "acknowledged",
        Some((_, Ok(NativeInterrupt::NotActive))) => "not_active",
        Some((_, Err(_))) => "failed",
    };
    tracing::trace!(
        target: "forge::record",
        event_name = "adapter.interrupt.native",
        provider = "codex",
        method = "turn/interrupt",
        session_id = session.owner.host_parts().ok().map(|(session, _)| session).as_deref(),
        binding_id = session.binding.id.as_str(),
        thread_id,
        turn_id,
        route,
        outcome,
        duration_ms = receipt.map(|(started, _)| started.elapsed().as_millis() as u64),
        kind = receipt.and_then(|(_, result)| result.as_ref().err())
            .and_then(ProviderError::primary_failure)
            .map(|failure| tracing::field::debug(failure.kind())),
    );
}

/// Get whether Codex positively rejected `turn/interrupt` because it had no matching active turn.
///
/// Codex answers an interrupt with an invalid-request error, leaving the thread unchanged, in
/// two windows: after acknowledging `turn/start` but before registering the turn, and after the
/// turn finished natively. Neither window leaves native work for the interrupt to stop.
pub(super) fn interrupt_found_no_active_turn(error: &ProviderError) -> bool {
    matches!(error, ProviderError::Failure { failure, .. } if failure.kind() == ProviderFailureKind::Rejected && failure.disposition() == forge_provider_api::FailureDisposition::Unchanged)
}

/// Record one root interrupt attempt for the turn driver.
///
/// Codex rejects an interrupt while the turn is not yet interruptible: before `turn/started`,
/// and briefly after it. The driver therefore retries on each later root notification. If the
/// turn instead ended natively, its own `turn/completed` notification ends the retries.
pub(super) fn record_interrupt_attempt(
    attempt: Result<NativeInterrupt, ProviderError>,
    retry_pending: &mut bool,
    errors: &mut Vec<ProviderError>,
) {
    match attempt {
        Ok(NativeInterrupt::Delivered) => {}
        Ok(NativeInterrupt::NotActive) => *retry_pending = true,
        Err(error) => errors.push(error),
    }
}
