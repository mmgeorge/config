use crate::error::Result;
use forge_provider_api::{ItemEvent, ItemId, ItemStart, MessageItemEvent};

use super::{
    Exchange, ExchangeNode, MessageAppend, MessageChange, MessagePredecessor, MessageUpdate,
    NativeInputChange, NativeInputHistoryEdit,
    content::{EntryPosition, MessageEntrySettlement},
    record::{AdmissionInputUndo, MessageAddress, NativeInput},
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
        record.metrics.observed_elapsed_ms = self.elapsed_ms;
    }
}

/// Validate the original owner and stage only the fields touched by this message event.
pub(super) fn stage(
    record: &mut Exchange,
    address: &MessageAddress,
    event: &ItemEvent,
    now_ms: i64,
    dependencies: crate::ResponseDependencies,
) -> Result<Option<(MessageChange, MessageUndo)>> {
    let Some(index) = record.turn_position(&address.turn) else {
        return Ok(None);
    };
    let turn = &record.turn[index];
    if turn.state() != TurnState::Running {
        return Ok(None);
    }
    let item = &address.item;
    let existing = turn.provider_message(item);
    let layout =
        existing.map(|message| (message.role(), message.has_visible_text, message.state()));
    let mut owner = MessageAddress::new(address.turn.clone(), item.clone());
    let previous = match event {
        ItemEvent::Started(_) => Some(PreviousMessage::Admission),
        ItemEvent::Message {
            event: MessageItemEvent::Delta(_),
        } => existing.map(|message| PreviousMessage::Append(message.stage_append())),
        ItemEvent::Message {
            event: MessageItemEvent::Classified(_),
        }
        | ItemEvent::Completed(_) => existing.and_then(|message| {
            let previous = message.stage_lifecycle(event, !dependencies.checks.is_empty())?;
            owner.durable_predecessor = Some(MessagePredecessor {
                bytes: message.text().len(),
                sequence: message.append_sequence,
                state: message.state(),
            });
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
    let elapsed_ms = record.metrics.observed_elapsed_ms;
    if !record.turn[index].record_item_message(item, event, dependencies.checks, now_ms)? {
        return Ok(None);
    }
    if dependencies.awaiting_child {
        record.turn[index].mark_awaiting_child(item);
    }
    let undo = MessageUndo {
        turn_index: index,
        item: item.clone(),
        elapsed_ms,
        entry,
        source_length,
        inputs,
        previous: previous.expect("accepted transition has a message predecessor"),
    };
    let message = record.turn[index]
        .provider_message(item)
        .expect("accepted message");
    let id = message.id().to_owned();
    let layout_changed =
        layout != Some((message.role(), message.has_visible_text, message.state()));
    let update = match event {
        ItemEvent::Started(_) => MessageUpdate::Started(owner),
        ItemEvent::Message {
            event: MessageItemEvent::Classified(_),
        } => MessageUpdate::Classified(owner),
        ItemEvent::Message {
            event: MessageItemEvent::Delta(text),
        } => MessageUpdate::Appended(std::sync::Arc::new(MessageAppend {
            turn: owner.turn,
            item: owner.item,
            offset: message.text().len() - text.len(),
            sequence: message.append_sequence,
            text: text.clone(),
            may_change_input_ownership: message.kind() == MessageKind::User,
        })),
        ItemEvent::Completed(_) => MessageUpdate::Completed(owner),
        ItemEvent::Tool { .. } => unreachable!("validated message family"),
    };
    let input = source_length.and_then(|_| place(record, index, &id));
    if layout_changed {
        record.refresh_message_entry(index, &id);
    }
    record.metrics.observe_elapsed(record.elapsed(now_ms));
    Ok(Some((
        MessageChange {
            update,
            input: input.map(Box::new),
        },
        undo,
    )))
}

/// Place a newly readable message once, preserving an earlier unacknowledged echo.
fn place(record: &mut Exchange, index: usize, id: &str) -> Option<NativeInputChange> {
    let turn_id = record.turn[index].id().to_owned();
    let node = ExchangeNode::TurnContent {
        id: format!("{turn_id}:content:{id}"),
        turn_id,
        item: TurnItem::Message { id: id.to_owned() },
    };
    if record.has_content_node(node.id()) {
        return None;
    }
    match record.classify_native_input(index, id) {
        NativeInput::NotInput | NativeInput::Foreign => record.append_content_node(node),
        NativeInput::Submission(submission) => {
            let mut edit = NativeInputHistoryEdit::default();
            let consumed = record.consume_input(index, &submission, node, &mut edit);
            if edit.source.is_some() || !edit.restarted.is_empty() {
                return Some(NativeInputChange { edit, consumed });
            }
        }
        NativeInput::HarnessAuthored | NativeInput::Unread => {}
    }
    None
}
