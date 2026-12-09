use super::services::OwnerServices;
use crate::input::{InputDraft, InputIntent, InputMessage, InputPurpose};
use anyhow::Result;
use forge_provider_api::InvocationScope;

/// Avoid repeating a deferral trace until the delivery barrier changes.
#[derive(Default)]
pub(super) struct CheckResults {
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

impl CheckResults {
    /// Log a changed delivery barrier once instead of once per owner iteration.
    pub(super) fn defer(
        &mut self,
        session: &str,
        message: &InputMessage,
        reason: DeliveryDeferral,
    ) {
        let observation = (message.id.clone(), reason);
        if self.deferred.as_ref() != Some(&observation) {
            if let InputPurpose::CheckResult {
                exchange_id,
                run_id,
            } = &message.purpose
            {
                tracing::info!(target: "forge::harness", event_name = "check_result.deferred", session_id = session,
                    exchange_id, run_id, input_id = message.id, deferral = ?reason, "Check result delivery deferred");
            }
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
        if let InputPurpose::CheckResult {
            exchange_id,
            run_id,
        } = &message.purpose
        {
            tracing::info!(target: "forge::harness", event_name = "check_result.dispatched", session_id = session,
                exchange_id, run_id, input_id = message.id, ?route, "Dispatching check result");
        }
    }
}

/// Select an owed check result only for the exchange still resident in this owner.
pub(super) fn pending(
    services: &OwnerServices,
    exchange_id: &str,
    active: Option<&InvocationScope>,
    in_flight: impl Fn(&str) -> bool,
) -> Result<Option<InputMessage>> {
    for (message, run_id) in services.pending.pending_check_results(exchange_id) {
        if in_flight(&message.id)
            || !super::question_input::pending_delivery_ready(services, &message.id, active)?
        {
            continue;
        }
        let (input, _) = message.decode()?.into_input_and_source()?;
        return Ok(Some(
            InputMessage::queued(InputDraft {
                id: message.id.clone(),
                text: input.turn().label(),
                purpose: InputPurpose::CheckResult {
                    exchange_id: exchange_id.to_owned(),
                    run_id,
                },
                attachments: Vec::new(),
                config: None,
                intent: InputIntent::Auto,
            })
            .with_turn(input.turn().clone()),
        ));
    }
    Ok(None)
}
