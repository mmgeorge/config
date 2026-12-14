mod agents;
mod changes;
mod checks;
mod content;
mod context;
mod input;
mod projection;
mod record;
mod timing;
mod turn;

use forge_exchange::turn::{
    TurnOutcome,
    test_support::{NativeEvent, turn_event},
};
use forge_provider_api::{TurnAddress, TurnEvent};

/// Collect one real retained terminal fixture and preserve its original host scope.
fn completed_event(
    address: &TurnAddress,
    outcome: TurnOutcome,
    completed_at_ms: i64,
) -> NativeEvent {
    let result =
        forge_provider_api::TurnResult::new(outcome, completed_at_ms, None, vec![], vec![], None)
            .unwrap();
    let completed =
        forge_provider_runtime::test_fixtures::completed_turn(address.scope.clone(), result)
            .unwrap();
    turn_event(address, TurnEvent::Completed(completed))
}
