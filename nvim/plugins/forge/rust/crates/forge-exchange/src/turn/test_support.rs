//! Build native turn events with their original invocation.

use super::Turn;
use crate::error::Result;
use crate::exchange::InputOrigin;
use crate::input::UserInputContent;
use crate::{Exchange, ExchangeInput, PreparedInput};
use forge_provider_api::{
    AgentMessageRole, AgentMessageStart, EventScope, FinishedItem, InvocationScope, ItemEvent,
    ItemId, ItemStart, MessageClassification, ProviderEvent, SubmissionId, ToolItemEvent,
    ToolSnapshot, TurnAddress, TurnEvent,
};
use forge_thread_identity::{ThreadIdentity, ThreadScope};

pub struct NativeEvent {
    pub scope: EventScope,
    pub event: ProviderEvent,
}

impl Exchange {
    /// Apply a fixture event and report whether it changed the exchange.
    pub fn apply_event(&mut self, event: &NativeEvent, now_ms: i64) -> Result<bool> {
        Ok(!matches!(
            self.update(&event.scope, &event.event, now_ms, Vec::new())?,
            crate::ExchangeChange::Unchanged
        ))
    }

    /// Record steering the provider acknowledged, optionally without a submission to track.
    pub fn append_acknowledged_input(
        &mut self,
        invocation: &InvocationScope,
        id: Option<String>,
        submission_id: Option<SubmissionId>,
        content: UserInputContent,
        now_ms: i64,
    ) -> Result<ExchangeInput> {
        let origin = InputOrigin::Steering(invocation);
        let input = PreparedInput::new(self, origin, id, submission_id, content, now_ms)?;
        Ok(self.apply_prepared_input(input).clone())
    }

    /// Record input the provider accepted as the prompt of `invocation`.
    pub fn append_fallback_prompt(
        &mut self,
        invocation: &InvocationScope,
        id: Option<String>,
        submission_id: Option<SubmissionId>,
        content: UserInputContent,
        now_ms: i64,
    ) -> Result<ExchangeInput> {
        let origin = InputOrigin::TurnPrompt(invocation);
        let input = PreparedInput::new(self, origin, id, submission_id, content, now_ms)?;
        Ok(self.apply_prepared_input(input).clone())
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
            ThreadIdentity::new(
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
        thread_id: scope.thread_id.clone(),
        turn_id: scope.turn_id.clone(),
        scope,
    }
}

/// Preserve original ownership for a native item fixture.
pub fn item_event(address: &TurnAddress, id: impl Into<String>, event: ItemEvent) -> NativeEvent {
    native_item_event(address, ItemId::new(id).unwrap(), event)
}

fn native_item_event(address: &TurnAddress, item_id: ItemId, event: ItemEvent) -> NativeEvent {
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
        ItemEvent::Completed(FinishedItem::AgentMessage(
            forge_provider_api::MessageSnapshot {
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
        exchange.apply_event(&native_item_event(turn, item_id.clone(), event), now_ms)?;
    }
    Ok(())
}

/// Create typed fixture activity with a result matching the admitted item family.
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
                kind: forge_provider_api::ProviderErrorKind::Unknown,
                message: forge_provider_api::SanitizedMessage::new("Tool execution failed")
                    .unwrap(),
            },
        },
        ToolStatus::Denied => ToolOutcome::Denied {
            reason: forge_provider_api::SanitizedMessage::new("Tool execution denied").unwrap(),
        },
        ToolStatus::Cancelled => ToolOutcome::Cancelled,
        ToolStatus::Interrupted => ToolOutcome::Interrupted,
        ToolStatus::Unknown => ToolOutcome::Unknown,
    };
    let finished = ToolSnapshot {
        outcome,
        descriptor: None,
        output: None,
        changes: Default::default(),
    };
    let finished = match start {
        ItemStart::CommandExecution(_) => FinishedItem::CommandExecution(finished),
        ItemStart::FileChange(_) => FinishedItem::FileChange(finished),
        ItemStart::ToolCall(_) => FinishedItem::ToolCall(finished),
        ItemStart::UserMessage(_) | ItemStart::AgentMessage(_) | ItemStart::Reasoning(_) => {
            panic!("tool fixture requires a tool item start")
        }
    };
    events.push(ItemEvent::Completed(finished));
    events
}

pub struct TestTurn {
    exchange: Exchange,
}

impl TestTurn {
    pub fn new(id: String, address: TurnAddress, now_ms: i64) -> Self {
        let mut exchange = Exchange::retained_root(
            address.scope.exchange_id.to_string(),
            address.scope.thread().session_id().as_str().to_owned(),
            1,
            "Work".into(),
            Default::default(),
            crate::ExchangeState::Running,
            now_ms,
        )
        .unwrap();
        exchange.agent_id = address.scope.thread().agent_id().as_str().to_owned();
        exchange.turn.push(Turn::new(id, address, now_ms));
        exchange.index_turns();
        Self { exchange }
    }

    /// Apply a native item fixture through the same reducer as production observations.
    pub fn record_tool(&mut self, id: &str, event: &ItemEvent, now_ms: i64) -> Result<()> {
        let address = self.exchange.turn[0].provider().clone();
        self.exchange.apply_event(
            &native_item_event(&address, ItemId::new(id)?, event.clone()),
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
            .apply_event(&turn_event(&address, TurnEvent::Usage(report)), now_ms)?;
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
