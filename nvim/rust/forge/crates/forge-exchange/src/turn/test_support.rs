//! Produce native turn observations with the invocation that actually owns each item.

use super::{Turn, TurnOutcome};
use crate::Exchange;
use anyhow::Result;
use forge_provider_api::{
    AgentMessageRole, AgentMessageStart, EventScope, InvocationScope, ItemCompletion, ItemEvent,
    ItemId, ItemStart, MessageClassification, ProviderEvent, ToolCompletion, ToolItemEvent,
    TurnAddress, TurnEvent,
};
use forge_thread_identity::{ScopeOwner, ThreadOwner};
use serde::{Deserialize, Serialize};

pub struct NativeEvent {
    pub scope: EventScope,
    pub event: ProviderEvent,
}

/// Apply test evidence without a host binding or broker.
pub trait ObserveEvent {
    fn observe_event(&mut self, observation: &NativeEvent, now_ms: i64) -> Result<bool>;
}

impl ObserveEvent for Exchange {
    fn observe_event(&mut self, observation: &NativeEvent, now_ms: i64) -> Result<bool> {
        self.observe_provider_event(&observation.scope, &observation.event, now_ms)
    }
}

pub fn turn_event(address: &TurnAddress, event: TurnEvent) -> NativeEvent {
    NativeEvent {
        scope: address.scope.clone().into(),
        event: ProviderEvent::Turn {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            event,
        },
    }
}

/// Create a fixture address with distinct checked normalized identities.
pub fn address(exchange: &Exchange, turn_id: &str) -> TurnAddress {
    let scope = InvocationScope {
        thread_id: forge_provider_api::ThreadId::from(
            ThreadOwner::new(
                exchange.session_id.clone().into(),
                forge_provider_api::agent::AgentId::new(exchange.agent_id.clone()).unwrap(),
            )
            .expect("fixture owner is registered"),
        ),
        exchange_id: exchange.id.clone().into(),
        turn_id: forge_provider_api::TurnId::new(format!("{}:invocation:{turn_id}", exchange.id))
            .unwrap(),
    };
    TurnAddress {
        thread_id: scope.owner().thread_id(),
        turn_id: scope.turn_id().unwrap(),
        scope,
    }
}

#[cfg(test)]
/// Collect one real retained terminal fixture and preserve its original host scope.
pub fn completed_event(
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

/// Preserve original ownership for a native item fixture.
pub fn item_event(address: &TurnAddress, id: impl Into<String>, event: ItemEvent) -> NativeEvent {
    item_observation(address, ItemId::new(id).unwrap(), event)
}

fn item_observation(address: &TurnAddress, item_id: ItemId, event: ItemEvent) -> NativeEvent {
    NativeEvent {
        scope: address.scope.clone().into(),
        event: ProviderEvent::Item {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            item_id,
            event,
        },
    }
}

/// Start an explicitly identified native reasoning representation.
pub fn reasoning(
    address: &TurnAddress,
    id: impl Into<String>,
    kind: forge_provider_api::ReasoningKind,
    text: impl Into<String>,
) -> NativeEvent {
    item_event(
        address,
        id,
        ItemEvent::Started(ItemStart::Reasoning(forge_provider_api::ReasoningStart {
            text: text.into(),
            kind,
        })),
    )
}

/// Admit a real typed assistant item under its original turn.
pub fn message(
    turn: &TurnAddress,
    id: impl Into<String>,
    role: Option<AgentMessageRole>,
    text: impl Into<String>,
) -> NativeEvent {
    item_event(
        turn,
        id,
        ItemEvent::Started(ItemStart::AgentMessage(AgentMessageStart {
            text: std::sync::Arc::new(text.into()),
            classification: role.map_or(
                MessageClassification::Unclassified,
                MessageClassification::Known,
            ),
        })),
    )
}

/// Complete an admitted assistant message with authoritative final text.
pub fn message_completed(turn: &TurnAddress, id: &str, text: &str) -> NativeEvent {
    item_event(
        turn,
        id,
        ItemEvent::Completed(ItemCompletion::AgentMessage(
            forge_provider_api::MessageCompletion {
                text: text.to_owned().into(),
                outcome: forge_provider_api::MessageOutcome::Completed,
            },
        )),
    )
}

/// Observe an admitted typed tool item followed by its ordered activity.
pub fn tool(
    exchange: &mut Exchange,
    turn: &TurnAddress,
    id: &str,
    start: ItemStart,
    events: impl IntoIterator<Item = ItemEvent>,
    now_ms: i64,
) -> Result<()> {
    let item_id = ItemId::new(id)?;
    for event in std::iter::once(ItemEvent::Started(start)).chain(events) {
        exchange.observe_event(&item_observation(turn, item_id.clone(), event), now_ms)?;
    }
    Ok(())
}

/// Create typed fixture activity with a completion matching the admitted item family.
pub fn tool_updates(
    start: &ItemStart,
    status: forge_provider_api::ToolStatus,
    output: Option<String>,
    changes: forge_provider_api::ProviderChangeSet,
) -> Vec<ItemEvent> {
    use forge_provider_api::{ToolOutcome, ToolStatus};
    let mut events = Vec::new();
    if status == ToolStatus::Running {
        events.push(ItemEvent::Tool {
            event: ToolItemEvent::ExecutionStarted,
        });
    }
    if let Some(output) = output {
        events.push(ItemEvent::Tool {
            event: ToolItemEvent::Output(forge_provider_api::TextUpdate::Replace(output)),
        });
    }
    if !changes.is_empty() {
        events.push(ItemEvent::Tool {
            event: ToolItemEvent::Changes(changes),
        });
    }
    let outcome = match status {
        ToolStatus::Running => return events,
        ToolStatus::Succeeded => ToolOutcome::Succeeded,
        ToolStatus::Failed => ToolOutcome::Failed {
            diagnostic: forge_provider_api::ToolDiagnostic {
                kind: forge_provider_api::ProviderFailureKind::Unknown,
                message: forge_provider_api::SanitizedMessage::new("Tool execution failed")
                    .unwrap(),
            },
        },
        ToolStatus::Denied => ToolOutcome::Denied {
            reason: forge_provider_api::SanitizedMessage::new("Tool execution denied").unwrap(),
        },
        ToolStatus::Cancelled => ToolOutcome::Cancelled,
        ToolStatus::Interrupted => ToolOutcome::Interrupted,
    };
    let completion = ToolCompletion {
        outcome,
        descriptor: None,
        output: None,
        changes: Default::default(),
    };
    let completion = match start {
        ItemStart::CommandExecution(_) => ItemCompletion::CommandExecution(completion),
        ItemStart::FileChange(_) => ItemCompletion::FileChange(completion),
        ItemStart::ToolCall(_) => ItemCompletion::ToolCall(completion),
        ItemStart::UserMessage(_) | ItemStart::AgentMessage(_) | ItemStart::Reasoning(_) => {
            panic!("tool fixture requires a tool item start")
        }
    };
    events.push(ItemEvent::Completed(completion));
    events
}

#[derive(Serialize, Deserialize)]
pub struct TestTurn {
    exchange: Exchange,
}

impl TestTurn {
    pub fn new(id: String, address: TurnAddress, now_ms: i64) -> Self {
        let mut exchange: Exchange = serde_json::from_value(serde_json::json!({
            "id":address.scope.exchange_id, "session_id":address.scope.owner().session_id(),
            "agent_id":address.scope.owner().agent_id(), "ordinal":1,
            "prompt":"Work", "state":"running", "created_at_ms":now_ms,
            "attributed_matches_checkpoint":false, "node_list":[]
        }))
        .unwrap();
        // Production exchanges start their active clock at admission; tool timers read it.
        exchange.clock.resume(now_ms);
        exchange.turn.push(Turn::new(id, address, now_ms));
        exchange.index_turns();
        Self { exchange }
    }

    /// Apply a native item fixture through the same reducer as production observations.
    pub fn record_tool(&mut self, id: &str, event: &ItemEvent, now_ms: i64) -> Result<()> {
        let address = self.exchange.turn[0].provider().clone();
        self.exchange.observe_event(
            &item_observation(&address, ItemId::new(id)?, event.clone()),
            now_ms,
        )?;
        Ok(())
    }

    pub fn record_usage(
        &mut self,
        report: forge_provider_api::TurnUsageReport,
        now_ms: i64,
    ) -> Result<()> {
        let address = self.exchange.turn[0].provider().clone();
        self.exchange
            .observe_event(&turn_event(&address, TurnEvent::Usage(report)), now_ms)?;
        Ok(())
    }

    pub fn finish(&mut self, outcome: TurnOutcome, now_ms: i64) -> Result<()> {
        self.exchange.turn[0].finish(outcome, now_ms)?;
        self.exchange.settle_tools(now_ms);
        Ok(())
    }

    pub fn into_exchange(self) -> Exchange {
        self.exchange
    }
}

impl std::ops::Deref for TestTurn {
    type Target = Turn;
    fn deref(&self) -> &Turn {
        &self.exchange.turn[0]
    }
}

impl std::ops::DerefMut for TestTurn {
    fn deref_mut(&mut self) -> &mut Turn {
        &mut self.exchange.turn[0]
    }
}
