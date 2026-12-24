//! Normalize user messages, agent messages, and reasoning parts.

use super::{
    CodexNormalization, ItemPart, NativeItem, NativeItemKind, Result, item_event,
    observation_warning, protocol_error,
};
use crate::events::decode::{NativeAddress, NativeField, NativeItemData, Observation, first_identity};
use crate::transport::protocol::NativeMessage;
use forge_provider_api::{
    AdapterActivity, AgentMessageRole, AgentMessageStart, FinishedItem, ItemEvent, ItemStart,
    MessageClassification, MessageItemEvent, MessageOutcome, MessageSnapshot, ProviderNoticeSeverity,
    ProviderWarning, ProviderWarningKind, ReasoningKind, ReasoningStart, SanitizedMessage,
    TurnAddress, UserMessageStart, WarningScope,
};
use serde::Deserialize;
use std::collections::hash_map::Entry;

#[derive(Deserialize, Default)]
struct MessageParts<'a> {
    #[serde(borrow)]
    content: Option<Observation<Vec<MessagePart<'a>>>>,
    #[serde(borrow)]
    summary: Option<Observation<Vec<MessagePart<'a>>>>,
}

#[derive(Deserialize)]
#[serde(untagged)]
enum MessagePart<'a> {
    Plain(&'a str),
    Structured { text: &'a str },
    Other(serde::de::IgnoredAny),
}

impl<'a> MessagePart<'a> {
    fn text(&self) -> Option<&'a str> {
        match self {
            Self::Plain(text) | Self::Structured { text } => Some(text),
            Self::Other(_) => None,
        }
    }
}

#[derive(Deserialize)]
struct MessageItem<'a> {
    #[serde(borrow)]
    item: MessageParts<'a>,
}

fn message_parts(message: &NativeMessage) -> MessageParts<'_> {
    MessageItem::deserialize(&message.params)
        .map(|notice| notice.item)
        .unwrap_or_default()
}

/// Distinguish a native text delta from an authoritative final snapshot.
enum NativeTextObservation<'a> {
    Progress(Option<&'a str>),
    Completed(Option<&'a str>),
}

/// Apply one native user message and retire an agent draft ended by a steer.
pub(super) fn user_message(
    state: &mut CodexNormalization,
    message: &NativeMessage,
    params: &NativeAddress<'_>,
    item_data: &NativeItemData<'_>,
    address: &TurnAddress,
    events: &mut Vec<AdapterActivity>,
) -> Result<()> {
    let method = message.method.as_str();
    let native = params
        .item
        .as_ref()
        .and_then(|item| first_identity([item.id]))
        .ok_or_else(|| protocol_error("user message event omitted its item identity"))?;
    if !state.items.contains_key(&(
        address.turn_id.clone(),
        native.clone(),
        ItemPart::Message,
    )) {
        abandon_streaming_drafts(state, address, events);
    }
    let parts = message_parts(message);
    let text = parts
        .content
        .and_then(Observation::known)
        .map(|content| {
            content
                .iter()
                .filter_map(|part| match part {
                    MessagePart::Structured { text } => Some(*text),
                    _ => None,
                })
                .collect::<Vec<_>>()
                .join("\n")
        })
        .or_else(|| item_data.text.text().map(str::to_owned));
    record_text(
        state,
        address,
        native,
        ItemPart::Message,
        ItemStart::UserMessage(UserMessageStart {
            text: String::new(),
            submission_id: item_data
                .client_id
                .text()
                .and_then(crate::provider::input::submission_from_client_id),
        }),
        if method == "item/completed" {
            NativeTextObservation::Completed(text.as_deref())
        } else {
            NativeTextObservation::Progress(text.as_deref())
        },
        events,
    )?;
    Ok(())
}

/// Apply one Codex agent message snapshot or delta.
pub(super) fn agent_message(
    state: &mut CodexNormalization,
    params: &NativeAddress<'_>,
    item_data: &NativeItemData<'_>,
    method: &str,
    agent_delta: bool,
    address: &TurnAddress,
    events: &mut Vec<AdapterActivity>,
) -> Result<()> {
    let Some(native) = params.item_identity() else {
        events.push(observation_warning(
            address,
            "Codex message has no item ID. Skipped the unaddressed message.",
        ));
        return Ok(());
    };
    let text = if agent_delta { params.delta } else { item_data.text };
    if matches!(text, NativeField::Invalid(_)) || (agent_delta && text.text().is_none()) {
        events.push(observation_warning(
            address,
            "Codex message has missing or invalid text. Kept the previous text.",
        ));
        if agent_delta {
            return Ok(());
        }
    }
    let classification = match item_data.phase.or(params.phase) {
        NativeField::Absent | NativeField::Null => MessageClassification::Unclassified,
        NativeField::Text("commentary") => {
            MessageClassification::Known(AgentMessageRole::Commentary)
        }
        NativeField::Text("final_answer") => {
            MessageClassification::Known(AgentMessageRole::Response)
        }
        NativeField::Text(_) => {
            events.push(AdapterActivity::Warning(ProviderWarning {
                severity: ProviderNoticeSeverity::Warning,
                scope: WarningScope::Turn {
                    thread_id: address.thread_id.clone(),
                    turn_id: address.turn_id.clone(),
                },
                kind: ProviderWarningKind::UnsupportedMessageClassification,
                message: SanitizedMessage::new(
                    "Provider reported an unsupported message phase.",
                )
                .expect("static text"),
            }));
            MessageClassification::Unclassified
        }
        NativeField::Invalid(_) => {
            events.push(observation_warning(
                address,
                "Codex message phase is malformed. Preserved the text without assigning a phase.",
            ));
            MessageClassification::Unclassified
        }
    };
    let completed = method == "item/completed";
    record_text(
        state,
        address,
        native,
        ItemPart::Message,
        ItemStart::AgentMessage(AgentMessageStart {
            text: Default::default(),
            classification,
        }),
        if completed {
            NativeTextObservation::Completed(text.text())
        } else {
            NativeTextObservation::Progress(text.text())
        },
        events,
    )?;
    Ok(())
}

/// Apply one reasoning part update or a full native reasoning snapshot.
pub(super) fn reasoning(
    state: &mut CodexNormalization,
    message: &NativeMessage,
    params: &NativeAddress<'_>,
    address: &TurnAddress,
    events: &mut Vec<AdapterActivity>,
) -> Result<()> {
    let method = message.method.as_str();
    let Some(native) = params.item_identity() else {
        events.push(observation_warning(
            address,
            "Codex reasoning has no item ID. Skipped this reasoning update.",
        ));
        return Ok(());
    };
    if method.ends_with("summaryTextDelta")
        || method.ends_with("textDelta")
        || method.ends_with("summaryPartAdded")
    {
        let summary =
            method.ends_with("summaryTextDelta") || method.ends_with("summaryPartAdded");
        let part = if summary { &params.summary_index } else { &params.content_index };
        let Some(&index) = part.as_ref().and_then(Observation::value) else {
            events.push(observation_warning(
                address,
                "Codex reasoning has a missing or invalid part index. Skipped this reasoning update.",
            ));
            return Ok(());
        };
        if !method.ends_with("summaryPartAdded") && params.delta.text().is_none() {
            events.push(observation_warning(
                address,
                "Codex reasoning has missing or invalid text. Skipped this reasoning update.",
            ));
            return Ok(());
        }
        record_text(
        state,
            address,
            native,
            if summary {
                ItemPart::Summary(index)
            } else {
                ItemPart::Reasoning(index)
            },
            ItemStart::Reasoning(ReasoningStart {
                text: String::new(),
                kind: if summary {
                    ReasoningKind::Summary
                } else {
                    ReasoningKind::Full
                },
            }),
            NativeTextObservation::Progress(params.delta.text()),
            events,
        )?;
    } else if matches!(method, "item/started" | "item/completed") {
        let parts = message_parts(message);
        for (field, summary) in [(parts.summary, true), (parts.content, false)] {
            let field = field.and_then(Observation::known);
            for (index, text) in field.into_iter().flatten().enumerate() {
                let index = u64::try_from(index).map_err(|source| {
                    protocol_error(
                        "native reasoning part index exceeds the supported range",
                    )
                    .with_source(source)
                })?;
                record_text(
        state,
                    address,
                    native.clone(),
                    if summary {
                        ItemPart::Summary(index)
                    } else {
                        ItemPart::Reasoning(index)
                    },
                    ItemStart::Reasoning(ReasoningStart {
                        text: String::new(),
                        kind: if summary {
                            ReasoningKind::Summary
                        } else {
                            ReasoningKind::Full
                        },
                    }),
                    if method == "item/completed" {
                        NativeTextObservation::Completed(text.text())
                    } else {
                        NativeTextObservation::Progress(text.text())
                    },
                    events,
                )?;
            }
        }
    }
    Ok(())
}

impl CodexNormalization {
    /// Preserve live responses, including unphased messages that may already be the answer.
    pub(crate) fn needs_child_reply(&self, address: &TurnAddress) -> bool {
        !self.terminal.contains_key(&address.turn_id)
            && !self.items.iter().any(|((turn, _, _), item)| {
                turn == &address.turn_id
                    && item.completed.is_some()
                    && matches!(
                        item.kind,
                        NativeItemKind::AgentMessage(
                            MessageClassification::Known(AgentMessageRole::Response)
                                | MessageClassification::Unclassified
                        )
                    )
            })
    }

    /// Complete a missing final answer through the live message path without replacing
    /// an unrelated item, a conflicting partial text or an abandoned draft.
    pub(crate) fn recover_child_reply(
        &mut self,
        address: &TurnAddress,
        id: String,
        text: &str,
    ) -> Vec<AdapterActivity> {
        if id.trim().is_empty() || text.trim().is_empty() || !self.needs_child_reply(address) {
            return Vec::new();
        }
        let classification = MessageClassification::Known(AgentMessageRole::Response);
        if self.items.iter().any(|((turn, native, _), item)| {
            if turn != &address.turn_id {
                return false;
            }
            let reply = matches!(item.kind, NativeItemKind::AgentMessage(role)
                if role == classification || role == MessageClassification::Unclassified);
            if native == &id {
                !reply || !text.starts_with(&item.text)
            } else {
                reply
            }
        }) {
            return Vec::new();
        }
        let mut events = Vec::new();
        if record_text(
            self,
            address,
            id,
            ItemPart::Message,
            ItemStart::AgentMessage(AgentMessageStart {
                text: Default::default(),
                classification,
            }),
            NativeTextObservation::Completed(Some(text)),
            &mut events,
        )
        .is_err()
        {
            return Vec::new();
        }
        events
    }
}

/// Freeze partial or final text while retaining the admitted message representation.
pub(super) fn finish_message(
    address: &TurnAddress,
    item: &mut NativeItem,
    outcome: MessageOutcome,
) -> AdapterActivity {
    let snapshot = MessageSnapshot {
        text: item.text.clone().into(),
        outcome,
    };
    item.completed = Some(item.text.clone());
    let snapshot = match item.kind {
        NativeItemKind::UserMessage => FinishedItem::UserMessage(snapshot),
        NativeItemKind::AgentMessage(_) => FinishedItem::AgentMessage(snapshot),
        NativeItemKind::Reasoning => FinishedItem::Reasoning(snapshot),
        NativeItemKind::Tool(_) => {
            unreachable!("text completion only applies to message items")
        }
    };
    item_event(address, &item.id, ItemEvent::Completed(snapshot))
}

/// Admit immutable text types and reject conflicting final snapshots or post-completion deltas.
fn record_text(
    state: &mut CodexNormalization,
    address: &TurnAddress,
    native: String,
    part: ItemPart,
    start: ItemStart,
    observation: NativeTextObservation<'_>,
    events: &mut Vec<AdapterActivity>,
) -> Result<()> {
    let (text, completed) = match observation {
        NativeTextObservation::Progress(text) => (text, false),
        NativeTextObservation::Completed(text) => (text, true),
    };
    let key = (address.turn_id.clone(), native, part);
    if state.abandoned_drafts.contains(&key) {
        return Ok(());
    }
    let incoming = match &start {
        ItemStart::UserMessage(_) => NativeItemKind::UserMessage,
        ItemStart::AgentMessage(message) => {
            NativeItemKind::AgentMessage(message.classification)
        }
        ItemStart::Reasoning(_) => NativeItemKind::Reasoning,
        ItemStart::CommandExecution(_) | ItemStart::FileChange(_) | ItemStart::ToolCall(_) => {
            unreachable!("message observation requires a message start")
        }
    };
    let item = match state.items.entry(key) {
        Entry::Vacant(entry) => {
            if state.terminal.contains_key(&address.turn_id) {
                return Err(
                    protocol_error("native message arrived after its turn completed").into(),
                );
            }
            let item = entry.insert(NativeItem::new(incoming));
            events.push(item_event(address, &item.id, ItemEvent::Started(start)));
            item
        }
        Entry::Occupied(entry) => {
            let item = entry.into_mut();
            let same_kind = matches!(
                (item.kind, incoming),
                (NativeItemKind::UserMessage, NativeItemKind::UserMessage)
                    | (
                        NativeItemKind::AgentMessage(_),
                        NativeItemKind::AgentMessage(_)
                    )
                    | (NativeItemKind::Reasoning, NativeItemKind::Reasoning)
            );
            if !same_kind {
                return Err(protocol_error(
                    "native item changed from one message kind to another",
                )
                .into());
            }
            if let (NativeItemKind::AgentMessage(old), NativeItemKind::AgentMessage(incoming)) =
                (&mut item.kind, incoming)
                && incoming != MessageClassification::Unclassified
                && incoming != *old
            {
                if *old != MessageClassification::Unclassified || item.completed.is_some() {
                    return Err(protocol_error(
                        "native message classification changed after it was established",
                    )
                    .into());
                }
                *old = incoming;
                events.push(item_event(
                    address,
                    &item.id,
                    ItemEvent::Message {
                        event: MessageItemEvent::Classified(incoming),
                    },
                ));
            }
            if item.completed.is_some() {
                if completed && text.is_some_and(|text| text == item.text) {
                    return Ok(());
                }
                return Err(protocol_error(
                    "native message completion conflicts with its previously observed text",
                )
                .into());
            }
            item
        }
    };
    if completed {
        if let Some(text) = text {
            item.text = text.to_owned();
        }
        events.push(finish_message(address, item, MessageOutcome::Completed));
    } else if let Some(text) = text {
        item.text.push_str(text);
        events.push(item_event(
            address,
            &item.id,
            ItemEvent::Message {
                event: MessageItemEvent::Delta(text.to_owned()),
            },
        ));
    }
    Ok(())
}

/// End the agent messages a turn is still streaming when a user message joins that turn.
///
/// A user message that arrives during a turn is a steer. Codex abandons the draft it was
/// streaming, never records it, and answers again from the start, so the draft ends
/// interrupted when the steer is delivered rather than when the turn ends; the transcript
/// hides an interrupted response. The turn's opening message arrives before any answer,
/// so it ends nothing.
fn abandon_streaming_drafts(
    state: &mut CodexNormalization,
    address: &TurnAddress,
    events: &mut Vec<AdapterActivity>,
) {
    for (key, item) in &mut state.items {
        if key.0 == address.turn_id
            && item.completed.is_none()
            && matches!(item.kind, NativeItemKind::AgentMessage(_))
        {
            events.push(finish_message(address, item, MessageOutcome::Interrupted));
            state.abandoned_drafts.insert(key.clone());
        }
    }
}
