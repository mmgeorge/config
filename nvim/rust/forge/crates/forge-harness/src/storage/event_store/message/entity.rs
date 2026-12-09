//! Persist the message and body range owned by a resident provider turn.

use anyhow::{Context, Result, ensure};
use forge_provider_api::{AgentMessageRole, ItemId, MessageClassification};
use rusqlite::{Connection, params};

use crate::{
    exchange::{Exchange, MessageAppend, MessagePredecessor},
    turn::{Message, MessageContent, MessageState, SavedMessage, StreamingMessageFinish},
};

use super::super::{
    activity::{StreamRange, TextKind},
    admission::row_id,
    content,
    state_code::{StateCode, stored_state},
};
use super::MessageOwner;

stored_state!(MessageState {
    Streaming = 0,
    Completed = 1,
    Interrupted = 2,
});

/// A saved message and the owning display and turn keys.
pub(in crate::storage::event_store) struct SavedMessageRow {
    /// Row key used to resolve ties at the same display time.
    pub(in crate::storage::event_store) id: i64,
    /// The original local turn that owns the row.
    pub(in crate::storage::event_store) turn_id: i64,
    /// Saved message presented by explicit inspection.
    pub(in crate::storage::event_store) message: Message,
}

impl MessageOwner<'_> {
    /// Persist the admitted message and its initial body in the caller's transaction.
    pub(in crate::storage::event_store) fn open_entity(
        self,
        connection: &Connection,
        message: &Message,
    ) -> Result<()> {
        require_transaction(connection)?;
        ensure!(
            self.item_id == message.id() && message.state() == MessageState::Streaming,
            "message opening must name the new streaming item"
        );
        let stream = stream_id(self.item_id);
        let characters = i64::try_from(message.text_character_count())?;
        connection.execute(
            "INSERT INTO exchange_text (exchange_id, turn_id, item_id, native_item_id, display_at_ms,
                kind, content_json, pending_check_ids_json, state, stream_id, text_end_byte,
                text_end_character, append_sequence)
             VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8, ?9, ?10, ?11, ?12, 0)",
            params![
                row_id(self.turn.exchange_id)?,
                row_id(self.turn.turn_id)?,
                self.item_id,
                message.provider_id().as_str(),
                message.opened_at_ms(),
                display_kind(message, false),
                serde_json::to_string(&message.content)?,
                serde_json::to_string(&message.pending_check_results)?,
                StateCode(MessageState::Streaming),
                stream,
                i64::try_from(message.text().len())?,
                characters,
            ],
        )?;
        if !message.text().is_empty() {
            content::append_prepared(connection, &stream, 0, 0, message.text())?;
        }
        Ok(())
    }

    /// Extend the original message from the resident byte and character frontiers.
    pub(in crate::storage::event_store) fn append_entity(
        self,
        connection: &Connection,
        append: &MessageAppend,
    ) -> Result<()> {
        require_transaction(connection)?;
        let byte_offset = i64::try_from(append.offset)?;
        let character_offset = i64::try_from(append.character_offset)?;
        let sequence = i64::try_from(append.sequence)?;
        ensure!(sequence > 0, "message append sequence must be positive");
        let byte_end = byte_offset
            .checked_add(i64::try_from(append.text.len())?)
            .context("message byte range exceeds SQLite integer range")?;
        let character_end = character_offset
            .checked_add(i64::try_from(append.text.chars().count())?)
            .context("message character range exceeds SQLite integer range")?;
        let changed = connection.execute(
            "UPDATE exchange_text
             SET text_end_byte = ?7, text_end_character = ?8, append_sequence = ?9
             WHERE exchange_id = ?1 AND turn_id = ?2 AND item_id = ?3
               AND state = ?4 AND text_end_byte = ?5 AND text_end_character = ?6
               AND append_sequence = ?10 AND native_item_id = ?11",
            params![
                row_id(self.turn.exchange_id)?,
                row_id(self.turn.turn_id)?,
                self.item_id,
                StateCode(MessageState::Streaming),
                byte_offset,
                character_offset,
                byte_end,
                character_end,
                sequence,
                sequence - 1,
                append.item.as_str(),
            ],
        )?;
        ensure!(
            changed == 1,
            "message append changed its committed predecessor"
        );
        content::append_prepared(
            connection,
            &stream_id(self.item_id),
            byte_offset,
            character_offset,
            &append.text,
        )
    }

    /// Apply accepted classification or completion at the original display position.
    pub(in crate::storage::event_store) fn update_entity(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        predecessor: MessagePredecessor,
        message: &Message,
        response_waits_for_check: bool,
    ) -> Result<()> {
        require_transaction(connection)?;
        let updated = self.write_lifecycle(
            connection,
            occurred_at_ms,
            predecessor,
            message,
            response_waits_for_check,
        )?;
        ensure!(
            updated,
            "message lifecycle changed its committed predecessor"
        );
        if predecessor.replace_text {
            let stream = stream_id(self.item_id);
            connection.execute("DELETE FROM content_chunk WHERE stream_id = ?1", [&stream])?;
            if !message.text().is_empty() {
                content::append_prepared(connection, &stream, 0, 0, message.text())?;
            }
        }
        Ok(())
    }

    /// Write the resident Stop classification for a message still streaming in storage.
    ///
    /// A provider interruption can already have committed the row. Keep that finish and
    /// its timestamp when Stop settles the rest of the turn.
    pub(in crate::storage::event_store) fn finish_stopped_entity(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        message: &Message,
    ) -> Result<bool> {
        require_transaction(connection)?;
        ensure!(
            message.state() == MessageState::Interrupted,
            "resident Stop requires a settled message"
        );
        self.write_lifecycle(
            connection,
            occurred_at_ms,
            MessagePredecessor {
                bytes: message.text().len(),
                sequence: message.append_sequence,
                state: MessageState::Streaming,
                replace_text: false,
            },
            message,
            false,
        )
    }

    fn write_lifecycle(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        predecessor: MessagePredecessor,
        message: &Message,
        response_waits_for_check: bool,
    ) -> Result<bool> {
        let finished_at = (predecessor.state == MessageState::Streaming
            && message.state() != MessageState::Streaming)
            .then_some(occurred_at_ms);
        let changed = connection.execute(
            "UPDATE exchange_text SET kind = ?7, content_json = ?8, pending_check_ids_json = ?9,
                state = ?10, text_end_byte = ?11, text_end_character = ?12,
                finished_at_ms = coalesce(?13, finished_at_ms)
             WHERE exchange_id = ?1 AND turn_id = ?2 AND item_id = ?3
               AND state = ?4 AND text_end_byte = ?5 AND append_sequence = ?6
               AND native_item_id = ?14",
            params![
                row_id(self.turn.exchange_id)?,
                row_id(self.turn.turn_id)?,
                self.item_id,
                StateCode(predecessor.state),
                i64::try_from(predecessor.bytes)?,
                i64::try_from(predecessor.sequence)?,
                display_kind(message, response_waits_for_check),
                serde_json::to_string(&message.content)?,
                serde_json::to_string(&message.pending_check_results)?,
                StateCode(message.state()),
                i64::try_from(message.text().len())?,
                i64::try_from(message.text_character_count())?,
                finished_at,
                message.provider_id().as_str(),
            ],
        )?;
        Ok(changed == 1)
    }

    /// Settle an outstanding message from the owning turn's prepared completion.
    pub(in crate::storage::event_store) fn finish_entity(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        edit: &StreamingMessageFinish,
    ) -> Result<()> {
        require_transaction(connection)?;
        let content = edit
            .settled_role
            .map(|role| {
                serde_json::to_string(&MessageContent::Agent {
                    classification: MessageClassification::Known(role),
                })
            })
            .transpose()?;
        let commentary = (edit.settled_role == Some(AgentMessageRole::Commentary))
            .then_some(StateCode(TextKind::Commentary));
        let changed = connection.execute(
            "UPDATE exchange_text SET state = ?8, finished_at_ms = ?9,
                content_json = coalesce(?10, content_json), kind = coalesce(?11, kind)
             WHERE exchange_id = ?1 AND turn_id = ?2 AND item_id = ?3 AND native_item_id = ?4
               AND state = ?5 AND text_end_byte = ?6 AND append_sequence = ?7",
            params![
                row_id(self.turn.exchange_id)?,
                row_id(self.turn.turn_id)?,
                self.item_id,
                edit.provider_id.as_str(),
                StateCode(MessageState::Streaming),
                i64::try_from(edit.bytes)?,
                i64::try_from(edit.append_sequence)?,
                StateCode(MessageState::Interrupted),
                occurred_at_ms,
                content,
                commentary,
            ],
        )?;
        ensure!(
            changed == 1,
            "terminal message changed its committed predecessor"
        );
        Ok(())
    }
}

/// Interrupt only the streaming messages owned by a detached exchange.
pub(in crate::storage::event_store) fn interrupt_detached_for_exchange(
    connection: &Connection,
    exchange_id: i64,
    occurred_at_ms: i64,
) -> Result<()> {
    require_transaction(connection)?;
    connection.execute(
        "UPDATE exchange_text SET state = ?3, finished_at_ms = ?4
         WHERE exchange_id = ?1 AND state = ?2",
        params![
            exchange_id,
            StateCode(MessageState::Streaming),
            StateCode(MessageState::Interrupted),
            occurred_at_ms,
        ],
    )?;
    Ok(())
}

/// Get the resident response range and display time for an exchange summary.
pub(in crate::storage::event_store) fn resident_response(
    exchange: &Exchange,
) -> Option<(StreamRange, i64)> {
    let (_, message) = exchange.response()?;
    Some((
        StreamRange {
            stream_id: stream_id(message.id()),
            end_byte: message.text().len(),
        },
        message.opened_at_ms(),
    ))
}

/// Read the addressed exchange's message rows and their committed ranges for inspection.
pub(in crate::storage::event_store) fn read_exchange(
    connection: &Connection,
    exchange_id: i64,
) -> Result<Vec<SavedMessageRow>> {
    let mut statement = connection.prepare_cached(
        "SELECT id, turn_id, item_id, native_item_id, display_at_ms, content_json,
                pending_check_ids_json, state, stream_id, text_end_byte, text_end_character,
                append_sequence
         FROM exchange_text WHERE exchange_id = ?1 ORDER BY display_at_ms, id",
    )?;
    let mut rows = statement.query([exchange_id])?;
    let mut messages = Vec::new();
    while let Some(row) = rows.next()? {
        let stream_id: String = row.get("stream_id")?;
        let byte_end: usize = row.get("text_end_byte")?;
        let text = if byte_end == 0 {
            String::new()
        } else {
            let body = content::read_bytes(connection, &stream_id, 0, byte_end)?.content;
            ensure!(body.len() == byte_end, "saved message body is truncated");
            String::from_utf8(body)?
        };
        let message = Message::from_saved(SavedMessage {
            id: row.get("item_id")?,
            provider_id: ItemId::new(row.get::<_, String>("native_item_id")?)?,
            content: serde_json::from_str(&row.get::<_, String>("content_json")?)?,
            pending_check_results: serde_json::from_str(
                &row.get::<_, String>("pending_check_ids_json")?,
            )?,
            state: row.get::<_, StateCode<MessageState>>("state")?.0,
            text,
            opened_at_ms: row.get("display_at_ms")?,
            append_sequence: row.get("append_sequence")?,
        });
        ensure!(
            message.text_character_count() == row.get::<_, usize>("text_end_character")?,
            "saved message character range disagrees with its body"
        );
        messages.push(SavedMessageRow {
            id: row.get("id")?,
            turn_id: row.get("turn_id")?,
            message,
        });
    }
    Ok(messages)
}

fn stream_id(item_id: &str) -> String {
    format!("message:{item_id}")
}

fn display_kind(message: &Message, response_waits_for_check: bool) -> Option<StateCode<TextKind>> {
    match message.role() {
        Some(AgentMessageRole::Commentary) => Some(StateCode(TextKind::Commentary)),
        Some(AgentMessageRole::Response) if message.state() == MessageState::Completed => {
            let kind = if response_waits_for_check {
                TextKind::Commentary
            } else {
                TextKind::EarlierAnswer
            };
            Some(StateCode(kind))
        }
        Some(AgentMessageRole::Response) | None => None,
    }
}

fn require_transaction(connection: &Connection) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "message write requires a transaction"
    );
    Ok(())
}

#[cfg(test)]
mod tests;
