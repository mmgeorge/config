//! Select unread user steering independently of ordinary queue scheduling.

use std::collections::HashSet;

use anyhow::Result;
use forge_provider_api::{ExchangeId, InvocationScope};

use super::{InputSnapshot, UserInputContent};
use crate::exchange::{
    Exchange, InputIntent,
    command::{AdmittedPrompt, InputId},
};

/// Capture each candidate once in exchange, queue and admission order.
/// An open receiver can precede publication of its exchange.
pub(crate) fn interrupt_candidates(
    target: Option<&ExchangeId>,
    exchange: Option<&Exchange>,
    queue: &InputSnapshot,
    admitted: &[AdmittedPrompt],
) -> Result<Vec<InputId>> {
    let Some(target) = target else {
        return Ok(Vec::new());
    };
    if queue.suspended || exchange.is_some_and(|record| record.id != target.as_str() || record.is_finished()) {
        return Ok(Vec::new());
    }
    let intake = admitted.iter().filter(|prompt| prompt.can_steer).map(|prompt| prompt.id.as_str());
    let mut seen = HashSet::new();
    // Keep the selection stable across receipt acknowledgement. Execution still requires
    // the exchange to own an accepted steer before it can restart with that input.
    let candidates = queue.messages.iter()
        .filter(|message| message.is_pending_steering() || message.is_accepted_user_steer())
        .map(|message| message.id.as_str());
    unread(exchange)
        .chain(candidates.chain(intake).filter(|id| available(exchange, id)))
        .filter(|id| seen.insert(*id))
        .map(|id| Ok(InputId::new(id)?))
        .collect()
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
    exchange.into_iter().flat_map(Exchange::awaiting_inputs).filter_map(|input| {
        matches!(&input.intent, InputIntent::User { content: UserInputContent::UserText { .. } })
            .then_some(input.id.as_str())
    })
}

/// Get unsent and in-flight user steers in queue order.
fn queued(queue: &InputSnapshot) -> impl Iterator<Item = &str> {
    queue.messages.iter().filter(|message| message.is_pending_steering()).map(|message| message.id.as_str())
}

/// Let the exchange supersede a stale queue or intake copy as soon as it owns the row.
fn available(exchange: Option<&Exchange>, id: &str) -> bool {
    exchange.and_then(|record| record.input_node(id)).is_none()
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::exchange::InputConsumption;
    use crate::input::{InputDraft, InputIntent, InputMessage, InputPurpose};

    /// Create an automatic user prompt with deliberately identical display content.
    fn message(id: &str) -> InputMessage {
        InputMessage::queued(InputDraft {
            id: id.into(),
            text: "same text".into(),
            attachments: Vec::new(),
            config: None,
            purpose: InputPurpose::User,
            intent: InputIntent::Auto,
        })
    }

    /// Preserve order across overlapping snapshots and let consumption supersede both copies.
    #[test]
    fn interrupt_uses_ordered_ids_and_rechecks_only_the_selection() -> Result<()> {
        let mut exchange = crate::storage::test::running_exchange("root");
        let address = crate::turn::test_support::address(&exchange, "first");
        exchange.start_turn(address.clone(), 11)?;
        let scope = &address.scope;
        let target = Some(&scope.exchange_id);
        let admitted = ["queued", "consumed", "admitted"].map(|id| AdmittedPrompt {
            id: id.into(),
            text: "same text".into(),
            intent: InputIntent::Auto,
            can_steer: true,
        });
        let mut queue = InputSnapshot {
            messages: ["queued", "consumed", "accepted"].map(message).into(),
            ..Default::default()
        };
        let before = interrupt_candidates(target, None, &queue, &admitted)?;
        assert_eq!(before.iter().map(InputId::as_str).collect::<Vec<_>>(),
            ["queued", "consumed", "accepted", "admitted"]);
        // The receipt is selectable while its exchange observation is still queued.
        // It cannot authorize a restart or a transfer of unsent text on its own.
        queue.messages[2] = serde_json::from_value(serde_json::json!({
            "id": "accepted", "text": "same text", "delivery": "accepted",
            "route": "steering", "submission_id": "accepted-submission"
        }))?;
        let receipt = [InputId::new("accepted")?];
        assert_eq!(interrupt_candidates(target, Some(&exchange), &queue, &admitted)?, before);
        assert!(interrupt_available(Some(&exchange), &receipt));
        assert!(!pending_for_restart(scope, &exchange, &queue, &receipt));
        exchange.restore_retained_steering(
            1, "consumed".into(), "same text".into(), InputConsumption::Consumed, 12, None,
        );
        let consumed = [InputId::new("consumed")?];
        assert!(!interrupt_available(Some(&exchange), &consumed));
        exchange.restore_retained_steering(
            2, "accepted".into(), "same text".into(),
            InputConsumption::AwaitingConsumption { invocation: scope.clone() }, 13, None,
        );
        let selection = interrupt_candidates(target, Some(&exchange), &queue, &admitted)?;
        assert_eq!(selection.iter().map(InputId::as_str).collect::<Vec<_>>(),
            ["accepted", "queued", "admitted"]);
        assert!(interrupt_available(Some(&exchange), &[]));
        assert!(pending_for_restart(scope, &exchange, &queue, &receipt));
        assert!(pending_for_restart(scope, &exchange, &queue, &selection));
        assert!(!pending_for_restart(scope, &exchange, &queue, &consumed));
        assert!(interrupt_candidates(None, Some(&exchange), &queue, &admitted)?.is_empty());
        let other = ExchangeId::from("other");
        assert!(interrupt_candidates(Some(&other), Some(&exchange), &queue, &admitted)?.is_empty());
        queue.suspended = true;
        assert!(interrupt_candidates(target, Some(&exchange), &queue, &admitted)?.is_empty());
        assert!(!pending_for_restart(scope, &exchange, &queue, &selection));
        Ok(())
    }
}
