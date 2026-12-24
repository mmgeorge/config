//! Validate Stop and restart selections before the owner commits their effects.

use super::RunningTurn;
use crate::error::Result;
use crate::session::Exchange;
use crate::session::command::InputId;
use crate::session::provider::InvocationScope;
use crate::session::ForegroundCollection;

/// Require the selected exchange to still be current before stopping it.
pub(in crate::session) fn validate_target(
    current: Option<&Exchange>,
    selected: &Exchange,
) -> Result<()> {
    crate::error::ensure!(
        current.is_some_and(|exchange| exchange.id == selected.id),
        "selected cancellation exchange changed"
    );
    Ok(())
}

/// Confirm the invocation is still running and the captured inputs are still pending.
pub(in crate::session) fn pending_steering(
    exchange: &Exchange,
    scope: &InvocationScope,
    queue: &crate::session::input::InputSnapshot,
    inputs: &[InputId],
) -> bool {
    exchange.state() == crate::session::ExchangeState::Running
        && exchange.turn.last().is_some_and(|turn| {
            &turn.provider().scope == scope
                && turn.state() == forge_exchange::turn::TurnState::Running
        })
        && crate::session::input::pending_for_restart(scope, exchange, queue, inputs)
}

/// Reject a transfer if collection waiting a different invocation.
pub(in crate::session) fn validate_restart(
    exchange: &Exchange,
    scope: &InvocationScope,
) -> Result<()> {
    crate::error::ensure!(
        exchange.id == scope.exchange_id.as_str()
            && exchange.is_waiting()
            && owns_last_turn(exchange, scope),
        "interrupted invocation no longer owns continuation"
    );
    Ok(())
}

/// Decide whether a cancellation may restore its prompt instead of persisting a partial exchange.
///
/// Both owner-collected cancellation and foreground failure settlement consult this one rule,
/// so a restoring Ctrl-C cannot depend on which path observed the native termination.
pub(super) fn restores_prompt(transaction: &RunningTurn) -> bool {
    transaction
        .context
        .runtime
        .as_ref()
        .is_some_and(|runtime| runtime.can_restore_prompt)
        && matches!(
            transaction.collection,
            Some(ForegroundCollection::Cancel(
                crate::session::command::CancelledInputPolicy::RestoreIfUnconsumed
            ))
        )
}

/// Match the exact invocation even when a continuation reuses the exchange.
fn owns_last_turn(exchange: &Exchange, scope: &InvocationScope) -> bool {
    exchange
        .turn
        .last()
        .is_some_and(|turn| &turn.provider().scope == scope)
}
