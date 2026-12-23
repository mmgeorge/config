use crate::session::provider::HarnessEvent;
use forge_exchange::turn::TurnOutcome;
use forge_exchange::turn::test_support::{self as native, NativeEvent};
use forge_provider_api::{AgentMessageRole, ItemEvent, TurnAddress};

pub(crate) use native::{address, tool, tool_updates};

fn observation(event: NativeEvent) -> HarnessEvent {
    crate::session::provider::test_support::native_event(event.scope, event.event)
}

pub(crate) fn turn_event(
    address: &TurnAddress,
    event: forge_provider_api::TurnEvent,
) -> HarnessEvent {
    observation(native::turn_event(address, event))
}

/// Collect one real retained terminal fixture and preserve its original host scope.
pub(crate) fn completed_event(
    address: &TurnAddress,
    outcome: TurnOutcome,
    completed_at_ms: i64,
) -> HarnessEvent {
    let result =
        forge_provider_api::TurnResult::new(outcome, completed_at_ms, None, vec![], vec![], None)
            .unwrap();
    let completed =
        crate::session::provider::test_support::completed_turn(address.scope.clone(), result)
            .unwrap();
    turn_event(address, forge_provider_api::TurnEvent::Completed(completed))
}

pub(crate) fn item_event(
    address: &TurnAddress,
    id: impl Into<String>,
    event: ItemEvent,
) -> HarnessEvent {
    observation(native::item_event(address, id, event))
}

pub(crate) fn reasoning(
    address: &TurnAddress,
    id: impl Into<String>,
    kind: forge_provider_api::ReasoningKind,
    text: impl Into<String>,
) -> HarnessEvent {
    observation(native::reasoning(address, id, kind, text))
}

pub(crate) fn message(
    turn: &TurnAddress,
    id: impl Into<String>,
    role: Option<AgentMessageRole>,
    text: impl Into<String>,
) -> HarnessEvent {
    observation(native::message(turn, id, role, text))
}

pub(crate) fn message_completed(turn: &TurnAddress, id: &str, text: &str) -> HarnessEvent {
    observation(native::message_completed(turn, id, text))
}
