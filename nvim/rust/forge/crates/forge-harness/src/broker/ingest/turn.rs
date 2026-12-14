use super::*;

pub(super) fn apply(
    target: &mut crate::exchange::ExchangeEdit<'_>,
    context: IngestionContext<'_>,
    address: &forge_provider_api::TurnAddress,
    event: &TurnEvent,
) -> Result<ExchangeChange> {
    let now = context.observed_at_ms;
    let store = context.store;
    let pending = context.pending_message_ids;
    match event {
        TurnEvent::Started(start) => target.apply_start(
            address,
            start,
            context.access_label,
            |record, edit| match context.start {
                TurnStartInputs::Root {
                    submission,
                    pending: inbox,
                } => store.save_root_native_turn_start(
                    record,
                    edit,
                    pending,
                    submission,
                    Some(inbox),
                ),
                TurnStartInputs::Child => store
                    .save_native_turn_start(record, edit, pending)
                    .map(|saved| (saved, false)),
            },
        ),
        TurnEvent::Error { .. } | TurnEvent::ModelResolved(_) => {
            target.apply_metadata(address, event, now, |record, edit| {
                store.save_turn_metadata(record, edit)
            })
        }
        TurnEvent::Usage(report) => Ok(target.apply_usage(address, report, now)?),
        TurnEvent::InstructionRead(read) => target.apply_read(
            address,
            forge_exchange::ReadEvidence::Instruction(read),
            now,
            |record, start| store.save_addressed_read_rows(record, address, start, now),
        ),
        TurnEvent::Completed(completed) => target.apply_terminal(
            address,
            completed,
            now,
            context.terminal_policy,
            |exchange, terminal| {
                let result = terminal.turn.completed.result();
                let prepared_steering = if terminal.turn.previous_state
                    == crate::turn::TurnState::Running
                    && matches!(result.outcome(), crate::turn::TurnOutcome::Completed { .. })
                {
                    let inbox = context.writer.pending(&exchange.session_id);
                    crate::storage::prepare_pending_steering(
                        exchange,
                        &address.scope,
                        inbox.as_deref(),
                        pending,
                        result.completed_at_ms(),
                    )?
                } else {
                    Vec::new()
                };
                if terminal.turn.previous_state == crate::turn::TurnState::Running {
                    store.save_terminal_turn(exchange, terminal, pending)?;
                } else if !store.save_retained_terminal_turn(exchange, terminal)? {
                    return Ok(None);
                }
                Ok(Some(prepared_steering))
            },
        ),
        TurnEvent::TodosChanged => Ok(ExchangeChange::Unchanged),
    }
}
