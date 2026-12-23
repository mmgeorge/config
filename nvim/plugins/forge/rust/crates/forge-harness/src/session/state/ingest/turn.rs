use super::*;

pub(super) fn apply(
    target: &mut crate::session::ExchangeEdit<'_>,
    context: IngestionContext<'_>,
    address: &forge_provider_api::TurnAddress,
    event: &TurnEvent,
) -> Result<ExchangeChange> {
    let now = context.observed_at_ms;
    let store = context.store;
    let pending = context.pending_message_ids;
    match event {
        TurnEvent::Started(start) => {
            target.apply_start(address, start, context.access_label, |record, edit| {
                store.stage_root_native_turn_start(
                    record,
                    edit,
                    pending,
                    context.submission,
                    Some(context.pending),
                )
            })
        }
        TurnEvent::Error { .. } | TurnEvent::ModelResolved(_) => {
            target.apply_metadata(address, event, now, |_, _| Ok(()))
        }
        TurnEvent::Usage(report) => Ok(target.apply_usage(address, report, now)?),
        TurnEvent::InstructionRead(read) => target.apply_read(
            address,
            forge_exchange::ReadEvidence::Instruction(read),
            now,
            |_, _| Ok(true),
        ),
        TurnEvent::Completed(completed) => target.apply_terminal(
            address,
            completed,
            now,
            context.terminal_policy,
            |exchange, terminal| {
                if terminal.turn.previous_state != forge_exchange::turn::TurnState::Running {
                    tracing::debug!(
                        session_id = %exchange.session_id,
                        exchange_id = %exchange.id,
                        turn_id = %address.scope.turn_id.as_str(),
                        "dropping late terminal turn event after turn settled"
                    );
                    return Ok(None);
                }
                store
                    .stage_terminal_turn_in_memory(
                        exchange,
                        terminal,
                        pending,
                        Some(context.pending),
                    )
                    .map(Some)
            },
        ),
        TurnEvent::TodosChanged | TurnEvent::Status(_) => Ok(ExchangeChange::Unchanged),
    }
}
