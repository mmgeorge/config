//! Select unread user steering independently of ordinary queue scheduling.

use std::collections::HashSet;

use crate::error::Result;
use forge_provider_api::{ExchangeId, InvocationScope};

use super::{InputSnapshot, UserInputContent};
use crate::session::{
    Exchange, InputIntent,
    command::{AdmittedPrompt, InputId},
};

/// Capture each candidate once in exchange, queue and admission order.
/// A steering receiver can open before the exchange is visible.
pub(crate) fn interrupt_candidates(
    target: Option<&ExchangeId>,
    exchange: Option<&Exchange>,
    queue: &InputSnapshot,
    admitted: &[AdmittedPrompt],
) -> Result<Vec<InputId>> {
    let Some(target) = target else {
        return Ok(Vec::new());
    };
    if queue.suspended
        || exchange.is_some_and(|record| record.id != target.as_str() || record.is_finished())
    {
        return Ok(Vec::new());
    }
    let intake = admitted
        .iter()
        .filter(|prompt| prompt.can_steer)
        .map(|prompt| &prompt.id);
    let mut seen = HashSet::new();
    let mut selected = unread(exchange)
        .filter(|id| seen.insert(*id))
        .map(InputId::new)
        .collect::<std::result::Result<Vec<_>, _>>()?;
    // Keep the selection stable across receipt acknowledgement. Execution still requires
    // the exchange to own an accepted steer before it can restart with that input.
    let candidates = queue
        .messages
        .iter()
        .filter(|message| message.is_pending_steering() || message.is_accepted_user_steer())
        .map(|message| &message.id);
    selected.extend(
        candidates
            .chain(intake)
            .filter(|&id| available(exchange, id.as_str()) && seen.insert(id.as_str()))
            .cloned(),
    );
    Ok(selected)
}

/// Recheck document availability after a live patch changes consumption or acceptance.
pub(crate) fn interrupt_available(exchange: Option<&Exchange>, candidates: &[InputId]) -> bool {
    !exchange.is_some_and(Exchange::is_finished)
        && (unread(exchange).next().is_some()
            || candidates.iter().any(|id| available(exchange, id.as_str())))
}

/// Authorize only captured work that remains pending on the executing invocation.
pub(crate) fn pending_for_restart(
    scope: &InvocationScope,
    exchange: &Exchange,
    queue: &InputSnapshot,
    selected: &[InputId],
) -> bool {
    if queue.suspended || exchange.id != scope.exchange_id.as_str() {
        return false;
    }
    unread(Some(exchange))
        .chain(queued(queue).filter(|id| available(Some(exchange), id)))
        .any(|id| selected.iter().any(|input| input.as_str() == id))
}

/// Get acknowledged user steers still awaiting their native echo.
fn unread(exchange: Option<&Exchange>) -> impl Iterator<Item = &str> {
    exchange
        .into_iter()
        .flat_map(Exchange::awaiting_inputs)
        .filter_map(|input| {
            matches!(
                &input.intent,
                InputIntent::User {
                    content: UserInputContent::UserText { .. }
                }
            )
            .then_some(input.id.as_str())
        })
}

/// Get unsent and in-flight user steers in queue order.
fn queued(queue: &InputSnapshot) -> impl Iterator<Item = &str> {
    queue
        .messages
        .iter()
        .filter(|message| message.is_pending_steering())
        .map(|message| message.id.as_str())
}

/// Let the exchange supersede a stale queue or intake copy as soon as it owns the row.
fn available(exchange: Option<&Exchange>, id: &str) -> bool {
    exchange.and_then(|record| record.input_node(id)).is_none()
}
