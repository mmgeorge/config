use crate::error::Result;
use forge_provider_api::{FinishedItem, ItemEvent, ItemId, MessageItemEvent};

use super::{Exchange, ExchangeNode, MessageChange, exchange::NativeInput};
use crate::turn::{MessageKind, TurnItem, TurnState};

/// Apply one message event to the turn that owns it.
pub(super) fn apply(
    record: &mut Exchange,
    address: &forge_provider_api::TurnAddress,
    item: &ItemId,
    event: &ItemEvent,
    now_ms: i64,
    pending_checks: Vec<String>,
) -> Result<Option<MessageChange>> {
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
    let places_input = existing.is_none_or(|message| message.kind() == MessageKind::User);
    let corrected = existing.is_some_and(|message| replaces_text(message, event));
    if !record.turn[index].record_item_message(item, event, pending_checks, now_ms)? {
        return Ok(None);
    }
    let message = record.turn[index]
        .provider_message(item)
        .expect("accepted message");
    let entry_changed = layout != Some((message.role(), message.has_visible_text, message.state()));
    let append_from = match event {
        ItemEvent::Message {
            event: MessageItemEvent::Delta(text),
        } => Some(message.text().len() - text.len()),
        _ => None,
    };
    let role = visible_role(message);
    let role_changed = role != old_role;
    let mut change = MessageChange {
        turn: address.clone(),
        item_id: item.clone(),
        layout_changed: role_changed,
        text_changed: role_changed || (role.is_some() && (corrected || append_from.is_some())),
        append_from,
        restarted: Vec::new(),
        placed: false,
        moved: None,
    };
    if places_input || entry_changed {
        let id = message.id().to_owned();
        if places_input {
            place(record, index, &id, &mut change);
        }
        if entry_changed {
            record.refresh_message_entry(index, &id);
        }
    }
    record.metrics.record_elapsed(record.elapsed(now_ms));
    Ok(Some(change))
}

/// Check whether the finished item differs from the text streamed so far.
fn replaces_text(message: &crate::turn::Message, event: &ItemEvent) -> bool {
    matches!(event, ItemEvent::Completed(
        FinishedItem::AgentMessage(completed)
        | FinishedItem::Reasoning(completed)
        | FinishedItem::UserMessage(completed),
    ) if message.text() != completed.text.as_str())
}

fn visible_role(
    message: &crate::turn::Message,
) -> Option<Option<forge_provider_api::AgentMessageRole>> {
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
            record.consume_input(index, &submission, node, change);
        }
        NativeInput::HarnessAuthored | NativeInput::Unread => {}
    }
}
