use super::services::OwnerServices;
use crate::input::{InputDraft, InputIntent, InputMessage, InputPurpose};
use anyhow::Result;
use forge_provider_api::InvocationScope;

/// Avoid repeating a deferral trace until the delivery barrier changes.
#[derive(Default)]
pub(super) struct Deliverables {
    deferred: Option<(String, DeliveryDeferral)>,
}

/// Name the actual owner boundary retaining a result without logging its contents.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) enum DeliveryDeferral {
    /// Owner shutdown or lifecycle work currently excludes dispatch.
    OwnerBusy,
    /// Another preparation operation owns the control permit.
    ControlBusy,
    /// The originating provider cannot currently accept another input.
    ProviderBusy,
    /// An approval must settle before execution can continue.
    ApprovalPending,
    /// Another exchange owns the active provider turn.
    OtherExchange,
}

impl Deliverables {
    /// Log a changed delivery barrier once instead of once per owner iteration.
    pub(super) fn defer(
        &mut self,
        session: &str,
        message: &InputMessage,
        reason: DeliveryDeferral,
    ) {
        let observation = (message.id.clone(), reason);
        if self.deferred.as_ref() != Some(&observation) {
            tracing::info!(target: "forge::harness", event_name = "deliverable.deferred", session_id = session,
                exchange_id = message.purpose.deliverable_exchange(), input_id = message.id, deferral = ?reason, "Deliverable dispatch deferred");
            self.deferred = Some(observation);
        }
    }

    /// Record dispatch after the result's delivery claim commits.
    pub(super) fn dispatched(
        &mut self,
        session: &str,
        message: &InputMessage,
        route: crate::input::InputRoute,
    ) {
        self.deferred = None;
        tracing::info!(target: "forge::harness", event_name = "deliverable.dispatched", session_id = session,
            exchange_id = message.purpose.deliverable_exchange(), input_id = message.id, ?route, "Dispatching deliverable");
    }
}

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
