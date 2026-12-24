use crate::error::Result;
use forge_provider_api::{ItemEvent, ItemId, ItemStart, MessageItemEvent};

use super::{
    Exchange, ExchangeNode, MessageChange,
    content::{EntryPosition, MessageEntrySettlement},
    exchange::{AdmissionInputUndo, NativeInput},
};
use crate::turn::{MessageAppendUndo, MessageKind, MessageLifecycleUndo, TurnItem, TurnState};

#[derive(Debug)]
enum PreviousMessage {
    Admission,
    Append(MessageAppendUndo),
    Lifecycle(Box<MessageLifecycleUndo>, Option<EntryPosition>),
}

/// The fields and source positions that one provisional message can change.
#[derive(Debug)]
pub(super) struct MessageUndo {
    turn_index: usize,
    item: ItemId,
    elapsed_ms: u64,
    entry: MessageEntrySettlement,
    source_length: Option<usize>,
    inputs: Vec<AdmissionInputUndo>,
    previous: PreviousMessage,
}

impl MessageUndo {
    /// Restore the source before removing its owner from the turn index.
    pub(super) fn restore(self, record: &mut Exchange) {
        let index = self.turn_index;
        if let Some(length) = self.source_length {
            record.restore_message_source(index, &self.item, length);
        }
        for input in self.inputs {
            input.restore(record);
        }
        let turn = &mut record.turn[index];
        let id = turn
            .provider_message(&self.item)
            .expect("staged message")
            .id()
            .to_owned();
        match self.previous {
            PreviousMessage::Admission => turn.restore_message_admission(&self.item),
            PreviousMessage::Append(previous) => {
                if turn.restore_message_append(&id, previous) {
                    record.refresh_message_entry(index, &id);
                }
            }
            PreviousMessage::Lifecycle(previous, position) => {
                turn.restore_message_lifecycle(&id, *previous);
                record.refresh_message_entry_at(index, &id, position);
            }
        }
        record.restore_message_entry_settlement(self.entry);
        record.metrics.elapsed_ms = self.elapsed_ms;
    }
}

/// Validate the original owner and stage only the fields touched by this message event.
pub(super) fn stage(
    record: &mut Exchange,
    address: &forge_provider_api::TurnAddress,
    item: &ItemId,
    event: &ItemEvent,
    now_ms: i64,
    pending_checks: Vec<String>,
) -> Result<Option<(MessageChange, MessageUndo)>> {
    let Some(index) = record.turn_position(address) else {
        return Ok(None);
    };
    let turn = &record.turn[index];
    if turn.state() != TurnState::Running {
        return Ok(None);
    }
    let existing = turn.provider_message(item);
    let old_role = existing.and_then(visible_role);
    let layout =
        existing.map(|message| (message.role(), message.has_visible_text, message.state()));
    let previous = match event {
        ItemEvent::Started(_) => Some(PreviousMessage::Admission),
        ItemEvent::Message {
            event: MessageItemEvent::Delta(_),
        } => existing.map(|message| PreviousMessage::Append(message.stage_append())),
        ItemEvent::Message {
            event: MessageItemEvent::Classified(_),
        }
        | ItemEvent::Completed(_) => existing.and_then(|message| {
            let previous = message.stage_lifecycle(event, !pending_checks.is_empty())?;
            Some(PreviousMessage::Lifecycle(
                Box::new(previous),
                record.message_entry_position(turn.id(), message.id()),
            ))
        }),
        ItemEvent::Tool { .. } => crate::error::bail!("item cannot change content family"),
    };
    let submission = match event {
        ItemEvent::Started(ItemStart::UserMessage(start)) => start.submission_id.as_ref(),
        _ => existing.and_then(crate::turn::Message::submission_id),
    };
    let inputs = submission.map_or_else(Vec::new, |id| record.stage_admission_inputs(id));
    let source_length = (existing.is_none()
        || existing.is_some_and(|message| message.kind() == MessageKind::User))
    .then(|| record.node_list.len());
    let entry = record.message_entry_settlement();
    let elapsed_ms = record.metrics.elapsed_ms;
    if !record.turn[index].record_item_message(item, event, pending_checks, now_ms)? {
        return Ok(None);
    }
    let undo = MessageUndo {
        turn_index: index,
        item: item.clone(),
        elapsed_ms,
        entry,
        source_length,
        inputs,
        previous: previous.expect("accepted transition has an undo record"),
    };
    let message = record.turn[index]
        .provider_message(item)
        .expect("accepted message");
    let layout_changed =
        layout != Some((message.role(), message.has_visible_text, message.state()));
    let append_from = match event {
        ItemEvent::Message {
            event: MessageItemEvent::Delta(text),
        } => Some(message.text().len() - text.len()),
        _ => None,
    };
    let role = visible_role(message);
    let changed = role != old_role;
    let corrected = matches!(&undo.previous, PreviousMessage::Lifecycle(previous, _) if previous.text.is_some());
    let mut change = MessageChange {
        turn: address.clone(),
        item_id: item.clone(),
        layout_changed: changed,
        text_changed: changed || (role.is_some() && (corrected || append_from.is_some())),
        append_from,
        consumed: None,
        restarted: Vec::new(),
        placed: false,
        moved: None,
    };
    if source_length.is_some() || layout_changed {
        let id = message.id().to_owned();
        if source_length.is_some() {
            place(record, index, &id, &mut change);
        }
        if layout_changed {
            record.refresh_message_entry(index, &id);
        }
    }
    record.metrics.record_elapsed(record.elapsed(now_ms));
    Ok(Some((change, undo)))
}

fn visible_role(message: &crate::turn::Message) -> Option<Option<forge_provider_api::AgentMessageRole>> {
    use forge_provider_api::AgentMessageRole;
    (message.kind().is_assistant_prose()
        && message.has_visible_text
        && !(message.role() == Some(AgentMessageRole::Response)
            && message.state() == crate::turn::MessageState::Interrupted))
        .then(|| message.role())
}

/// Place a newly readable message once, preserving an earlier unacknowledged echo.
fn place(record: &mut Exchange, index: usize, id: &str, change: &mut MessageChange) {
    let turn_id = record.turn[index].id().to_owned();
    let node = ExchangeNode::TurnContent {
        id: format!("{turn_id}:content:{id}"),
        turn_id,
        item: TurnItem::Message { id: id.to_owned() },
    };
    if record.has_content_node(node.id()) {
        return;
    }
    match record.classify_native_input(index, id) {
        NativeInput::NotInput | NativeInput::Foreign => record.append_content_node(node),
        NativeInput::Submission(submission) => {
            change.consumed = record
                .consume_input(index, &submission, node, change)
                .map(Box::new);
        }
        NativeInput::HarnessAuthored | NativeInput::Unread => {}
    }
}
