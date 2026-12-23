use crate::error::{Result, bail};
use forge_provider_api::{ProviderEvent, TurnAddress, TurnEvent};

use super::{
    Exchange, ExchangeChange, MessageUpdate, NativeTurnStart, ToolEdit, ToolLifecycleUpdate,
};
use crate::session::provider::EventScope;

/// Capture the exact native admission for fixtures that exercise its writer separately.
pub(crate) fn start(
    exchange: &mut Exchange,
    scope: &EventScope,
    event: &ProviderEvent,
) -> Result<Option<NativeTurnStart>> {
    let ProviderEvent::Turn {
        thread_id,
        turn_id,
        event: TurnEvent::Started(start),
    } = event
    else {
        bail!("expected a native turn start")
    };
    let invocation = scope.invocation().expect("fixture invocation");
    let address = TurnAddress {
        scope: invocation.clone(),
        thread_id: thread_id.clone(),
        turn_id: turn_id.clone(),
    };
    let mut admitted = None;
    exchange
        .edit(invocation)?
        .apply_start(&address, start, None, |_, edit| {
            admitted = Some(edit.clone());
            Ok::<_, crate::HarnessError>((true, false))
        })?;
    Ok(admitted)
}

/// Extract a message edit for an addressed writer fixture.
pub(crate) fn message(change: ExchangeChange) -> Option<MessageUpdate> {
    let ExchangeChange::Message(message) = change else {
        return None;
    };
    Some(message.update)
}

/// Extract a lifecycle transition for an addressed writer fixture.
pub(crate) fn lifecycle(change: ExchangeChange) -> Option<ToolLifecycleUpdate> {
    let ExchangeChange::Tool(ToolEdit::Lifecycle(update)) = change else {
        return None;
    };
    Some(update)
}
