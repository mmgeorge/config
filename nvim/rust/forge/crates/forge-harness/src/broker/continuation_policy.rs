//! Decide continuation from work retained by the current exchange owner.

use anyhow::Result;

use super::HarnessBroker;
use crate::{
    agent::{AgentSource, AgentTask},
    exchange::{Exchange, ExchangeState},
    input::{InputDraft, InputIntent, InputMessage, InputPurpose},
    provider::ProviderInput,
};

impl HarnessBroker {
    /// Offer one queued report to the live exchange that assigned the child.
    pub(crate) fn pending_child_result_input(
        &self,
        exchange_id: &str,
    ) -> Result<Option<InputMessage>> {
        let Some(exchange) = self
            .exchange_runtime
            .as_ref()
            .and_then(|runtime| runtime.parked.as_ref())
        else {
            return Ok(None);
        };
        if exchange.id != exchange_id
            || exchange.session_id != self.session.id
            || !exchange.is_parked()
            || exchange.awaiting_input()
            || exchange.cancellation_requested
            || exchange.collection.is_some()
            || self.requires_explicit_continuation(exchange)?
        {
            return Ok(None);
        }
        let Some((id, input)) = self
            .pending_child_reports(exchange_id)?
            .into_iter()
            .find(|(_, input)| self.child_report_wakes_parent(input))
        else {
            return Ok(None);
        };
        let turn = input.turn().clone();
        Ok(Some(
            InputMessage::queued(InputDraft {
                id,
                text: turn.label(),
                purpose: InputPurpose::ChildResults {
                    exchange_id: exchange_id.to_owned(),
                },
                attachments: Vec::new(),
                config: None,
                intent: InputIntent::Auto,
            })
            .with_turn(turn),
        ))
    }

    /// Check whether the original assignment is eligible to wake an idle parent.
    pub(super) fn child_report_wakes_parent(&self, input: &ProviderInput) -> bool {
        input.turn().child_results().iter().any(|report| {
            self.agent_coordinator
                .task_handle(&report.task_id)
                .is_some_and(|task| task.starts_parent_continuation())
        })
    }

    /// Hold automatic continuation when the owner still owes a failed child result.
    pub(super) fn requires_explicit_continuation(&self, exchange: &Exchange) -> Result<bool> {
        if exchange
            .turn
            .last()
            .is_some_and(|turn| turn.requires_explicit_continuation())
        {
            return Ok(true);
        }
        let blocked = self.agent_coordinator.unreported_results(|task| {
            task.source == AgentSource::Model
                && task.parent_exchange_id == exchange.id
                && matches!(
                    task.state,
                    ExchangeState::Interrupted | ExchangeState::Failed
                )
                && self.pending.contains(&AgentTask::report_id(&task.id))
        });
        Ok(!blocked.is_empty())
    }
}
