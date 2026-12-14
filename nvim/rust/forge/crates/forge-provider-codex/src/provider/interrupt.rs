//! Cancel an exact invocation and handle the interval before native registration.

use super::CodexProvider;
use super::session::CodexBinding;
use super::turn::{CollectedInvocation, NativeTurnId, collect_invocation};
use crate::error::{combine_errors, failure};
use crate::transport::requests;
use forge_provider_api::ProviderError;
use forge_provider_api::error::{ProviderFailureKind, ProviderOperation};
use forge_provider_api::session::BindingId;
use std::sync::atomic::Ordering;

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
        collect_invocation(session.clone(), scope.clone(), task).await?;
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
    if let Some(turn_id) = turn_id
        && let Err(error) = session
            .rpc
            .lock()
            .await
            .acknowledge(
                "turn/interrupt",
                requests::Interrupt {
                    thread_id,
                    turn_id: turn_id.as_str(),
                },
                ProviderOperation::TurnInterrupt,
            )
            .await
    {
        if interrupt_found_no_active_turn(&error) {
            root = NativeInterrupt::NotActive;
        } else {
            errors.push(error);
        }
    }
    for (thread_id, turn_id) in descendants.active_turns() {
        if let Some(turn_id) = turn_id
            && let Err(error) = session
                .rpc
                .lock()
                .await
                .acknowledge(
                    "turn/interrupt",
                    requests::Interrupt {
                        thread_id: &thread_id,
                        turn_id: &turn_id,
                    },
                    ProviderOperation::TurnInterrupt,
                )
                .await
            && !interrupt_found_no_active_turn(&error)
        {
            errors.push(error);
        }
    }
    combine_errors(errors).map(|()| root)
}

/// Get whether Codex positively rejected `turn/interrupt` because it had no matching active turn.
///
/// Codex answers an interrupt with an invalid-request error, leaving the thread unchanged, in
/// two windows: after acknowledging `turn/start` but before registering the turn, and after the
/// turn finished natively. Neither window leaves native work for the interrupt to stop.
fn interrupt_found_no_active_turn(error: &ProviderError) -> bool {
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
