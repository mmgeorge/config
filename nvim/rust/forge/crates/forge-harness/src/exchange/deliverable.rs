use super::services::OwnerServices;
use crate::input::{InputDraft, InputIntent, InputMessage, InputPurpose};
use crate::error::Result;
use forge_provider_api::InvocationScope;

/// Select an owed deliverable only for the exchange still resident in this owner.
pub(super) fn pending(
    services: &OwnerServices,
    exchange_id: &str,
    active: Option<&InvocationScope>,
    in_flight: impl Fn(&str) -> bool,
) -> Result<Option<InputMessage>> {
    for message in services.pending.snapshot() {
        let payload = message.decode()?;
        if payload.deliverable_exchange() != Some(exchange_id)
            || in_flight(&message.id)
            || !super::question_input::pending_delivery_ready(services, &message.id, active)?
        {
            continue;
        }
        let (input, _) = payload.into_input_and_source()?;
        let purpose = match input.turn().kind() {
            forge_provider_api::forge::TurnKind::CheckResult { result } => {
                InputPurpose::CheckResult {
                    exchange_id: exchange_id.to_owned(),
                    run_id: result.run_id.clone(),
                }
            }
            _ => InputPurpose::ChildResults {
                exchange_id: exchange_id.to_owned(),
            },
        };
        return Ok(Some(
            InputMessage::queued(InputDraft {
                id: message.id.clone(),
                text: input.turn().label(),
                purpose,
                attachments: Vec::new(),
                config: None,
                intent: InputIntent::Auto,
            })
            .with_turn(input.turn().clone()),
        ));
    }
    Ok(None)
}
