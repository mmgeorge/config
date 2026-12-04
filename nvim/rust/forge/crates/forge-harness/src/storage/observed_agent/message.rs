use anyhow::{Context, Result, ensure};
use forge_provider_api::{
    AgentMessageRole, ItemCompletion, ItemEvent, MessageItemEvent, ProviderEvent,
};
use rusqlite::{Connection, OptionalExtension, params};

use crate::exchange::{MessagePredecessor, MessageUpdate};
use crate::provider::TurnAddress;
use crate::turn::{Message, MessageKind, MessageState};

use super::super::{decode, encode};
use super::exchange::{self, TurnOwner};
use super::{ObservedAgentContent, read_count, source, user};

/// Classify only message metadata, or replace an addressed stream from a native final snapshot.
pub(super) fn apply(
    connection: &Connection,
    owner: &TurnOwner,
    address: &TurnAddress,
    event: &ProviderEvent,
    now_ms: i64,
) -> Result<Option<ObservedAgentContent>> {
    let ProviderEvent::Item { item_id, event, .. } = event else {
        return Ok(None);
    };
    let replace_text = match event {
        ItemEvent::Message {
            event: MessageItemEvent::Classified(_),
        } => false,
        ItemEvent::Completed(
            ItemCompletion::UserMessage(_)
            | ItemCompletion::AgentMessage(_)
            | ItemCompletion::Reasoning(_),
        ) => true,
        _ => return Ok(None),
    };
    let boundary = || {
        Some(ObservedAgentContent::Boundary {
            exchange_id: owner.id.clone(),
        })
    };
    if !owner.running {
        return Ok(boundary());
    }
    let prior: Option<(String, String, usize, usize, u64)> = connection
        .query_row(
            "SELECT local_id,projection,bytes,characters,sequence FROM observed_item_record
         WHERE exchange_id=?1 AND item_id=?2 AND kind='message'",
            params![owner.id, item_id.as_str()],
            |row| {
                Ok((
                    row.get(0)?,
                    row.get(1)?,
                    read_count(row, 2)?,
                    read_count(row, 3)?,
                    read_count(row, 4)?,
                ))
            },
        )
        .optional()?;
    let Some((local_id, projection, bytes, characters, sequence)) = prior else {
        return Ok(None);
    };
    let mut metadata: serde_json::Value = decode(&projection)?;
    let visible = metadata["has_visible_text"]
        .as_bool()
        .context("observed message has no visibility summary")?;
    metadata["text"] = "".into();
    let mut message: Message = crate::codec::from_value(metadata)?;
    ensure!(
        message.id() == local_id && message.provider_id() == item_id,
        "observed message lifecycle changed its original item owner"
    );
    let is_user = message.kind() == MessageKind::User;
    message.has_visible_text = visible;
    message.append_sequence = sequence;
    let state = message.state();
    let role = message.role();
    if replace_text && state != MessageState::Streaming {
        message.text = exchange::read_chunks(connection, &owner.id, item_id.as_str(), bytes)?;
    }
    if !message.record_provider_lifecycle(event, Vec::new())? {
        return Ok(boundary());
    }
    let (next_bytes, next_characters) = if replace_text {
        exchange::replace_chunks(connection, &owner.id, item_id.as_str(), message.text())?;
        (message.text().len(), message.text().chars().count())
    } else {
        (bytes, characters)
    };
    let mut next_projection = crate::codec::to_value(message.metadata())?;
    next_projection["has_visible_text"] = message.has_visible_text.into();
    let changed = connection.execute(
        "UPDATE observed_item_record SET projection=?6,bytes=?7,characters=?8
         WHERE exchange_id=?1 AND item_id=?2 AND kind='message' AND projection=?3 AND bytes=?4 AND sequence=?5",
        params![owner.id, item_id.as_str(), projection, i64::try_from(bytes)?, i64::try_from(sequence)?,
            encode(&next_projection)?, i64::try_from(next_bytes)?, i64::try_from(next_characters)?],
    )?;
    ensure!(
        changed == 1,
        "observed message lifecycle changed its durable predecessor"
    );
    if !is_user && (role != message.role() || visible != message.has_visible_text) {
        let response = message.role() == Some(AgentMessageRole::Response);
        let boundary = source::message_boundary(&message);
        let node = format!("{}:content:{local_id}", owner.turn_id);
        let changed = connection.execute(
            "UPDATE observed_source_node SET boundary=CASE WHEN ?4 IS NOT NULL THEN ?4
                WHEN ?5 AND EXISTS(SELECT 1 FROM observed_tool_location AS location WHERE location.exchange_id=?1
                    AND location.anchor_node_id=?3) THEN 'barrier' ELSE NULL END
             WHERE exchange_id=?1 AND native_item_id=?2 AND node_id=?3",
            params![owner.id, item_id.as_str(), node, boundary, response],
        )?;
        ensure!(
            changed == 1,
            "observed message lifecycle changed its original source"
        );
    }
    let elapsed_ms = owner.elapsed_ms.max(owner.clock.elapsed(now_ms));
    exchange::advance_elapsed(connection, owner, elapsed_ms)?;
    let predecessor = MessagePredecessor {
        bytes,
        sequence,
        state,
        replace_text,
    };
    let update = if replace_text {
        MessageUpdate::completed(address.clone(), item_id.clone(), predecessor)
    } else {
        MessageUpdate::classified(address.clone(), item_id.clone(), predecessor)
    };
    let committed = if is_user {
        ObservedAgentContent::UserMessage(Box::new(user::commit(
            connection, owner, update, message, visible, now_ms,
        )?))
    } else {
        ObservedAgentContent::Message {
            exchange_id: owner.id.clone(),
            elapsed_ms,
            update,
            message: Box::new(message),
        }
    };
    Ok(Some(committed))
}
