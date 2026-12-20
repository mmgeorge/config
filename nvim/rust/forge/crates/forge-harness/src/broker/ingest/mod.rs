//! Apply native evidence to the addressed record before the execution owner publishes it.

use super::*;
use crate::exchange::{ExchangeChange, MessageAddress};
use forge_provider_api::TurnEvent;

mod root;
pub(super) mod thread;
mod turn;

/// The only persistence decision that needs to distinguish a foreground start.
enum TurnStartInputs<'a> {
    Root {
        submission: Option<&'a crate::provider::submission::Submission>,
        pending: &'a crate::storage::pending_messages::PendingInbox,
    },
}

struct IngestionContext<'a> {
    store: &'a mut SqliteStore,
    writer: &'a crate::storage::writer::HistoryWriter,
    terminal_policy: crate::exchange::TerminalCompactionPolicy,
    start: TurnStartInputs<'a>,
    pending_message_ids: &'a [String],
    access_label: Option<&'a str>,
    dependencies: forge_exchange::ResponseDependencies,
    observed_at_ms: i64,
    activity_at: std::time::Instant,
}

/// Apply exactly one observation against its invocation. Only the owner may publish the result.
fn ingest(
    mut target: crate::exchange::ExchangeEdit<'_>,
    context: IngestionContext<'_>,
    observation: &HarnessEvent,
) -> Result<ExchangeChange> {
    let now = context.observed_at_ms;
    let activity = context.activity_at;
    let Some(address) =
        native_turn_address(observation).or_else(|| HarnessBroker::read_row_turn(observation))
    else {
        return Ok(ExchangeChange::Unchanged);
    };
    let event = match observation {
        HarnessEvent::Host {
            event: HostEvent::SkillRead { read, .. },
            ..
        } => {
            return target.apply_read(
                &address,
                forge_exchange::ReadEvidence::Skills(read),
                now,
                |_, _| Ok(true),
            );
        }
        HarnessEvent::Host { .. } => return Ok(ExchangeChange::Unchanged),
        HarnessEvent::Native { event, .. } => event.as_ref(),
    };
    let change = match event {
        ProviderEvent::Item { event, item_id, .. } => {
            let store = context.store;
            let inbox = match context.start {
                TurnStartInputs::Root { pending, .. } => Some(pending),
            };
            if crate::exchange::tool_event(event) {
                target.apply_tool(
                    &crate::turn::ToolAddress {
                        turn: address.clone(),
                        item_id: item_id.clone(),
                    },
                    event,
                    now,
                    |source, edit| store.stage_tool_in_memory(source, edit, inbox),
                )?
            } else {
                target.apply_message(
                    &MessageAddress::new(address.clone(), item_id.clone()),
                    event,
                    now,
                    context.dependencies,
                    |source, edit| store.stage_message_in_memory(source, edit, inbox),
                )?
            }
        }
        ProviderEvent::Turn { event, .. } => turn::apply(&mut target, context, &address, event)?,
        ProviderEvent::Agent {
            agent_id,
            event: forge_provider_api::agent::AgentEvent::Interaction(interaction),
        } => return Ok(target.apply_agent_interaction(&address, agent_id, interaction, now)?),
        ProviderEvent::Provider { .. }
        | ProviderEvent::Thread { .. }
        | ProviderEvent::Agent { .. } => {
            return Ok(ExchangeChange::Unchanged);
        }
    };
    if !matches!(
        change,
        ExchangeChange::Unchanged | ExchangeChange::Terminal(_)
    ) {
        target.record_model_activity(&address, event, activity)?;
    }
    Ok(change)
}

impl HarnessBroker {
    fn terminal_policy(
        &self,
        observation: &HarnessEvent,
    ) -> crate::exchange::TerminalCompactionPolicy {
        if self.capability.compaction.background {
            crate::exchange::TerminalCompactionPolicy::Preserve
        } else {
            crate::exchange::TerminalCompactionPolicy::UnconfirmThread {
                observed_at_ms: observation.observed_at_ms(self.clock.now_ms()),
            }
        }
    }
}
