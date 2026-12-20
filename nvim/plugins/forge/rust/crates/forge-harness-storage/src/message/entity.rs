//! Persist message identity and finished text under the owning provider turn.

use crate::Result;
use crate::ensure;
use forge_provider_api::{AgentMessageRole, ItemId, MessageClassification};
use rusqlite::{Connection, params};

use forge_exchange::{
    Exchange, MessagePredecessor,
    turn::{Message, MessageContent, MessageState, SavedMessage, StreamingMessageFinish},
};

use super::super::{
    activity::{StreamRange, TextKind},
    identity::row_id,
    state_code::StateCode,
};
use super::MessageOwner;

/// A saved message and the owning display and turn keys.
pub struct SavedMessageRow {
    /// Row key used to resolve ties at the same display time.
    pub id: i64,
    /// The original local turn that owns the row.
    pub turn_id: i64,
    /// Whether a committed replacement retired this message from answer selection.
    pub response_replaced: bool,
    /// Saved message presented by explicit inspection.
    pub message: Message,
}

impl MessageOwner<'_> {
    /// Persist the admitted message identity in the caller's transaction.
    pub fn open_entity(self, connection: &Connection, message: &Message) -> Result<()> {
        require_transaction(connection)?;
        ensure!(
            self.item_id == message.id() && message.state() == MessageState::Streaming,
            "message opening must name the new streaming item"
        );
        let stream = stream_id(self.item_id);
        connection.execute(
            "INSERT INTO exchange_text (exchange_id, turn_id, item_id, native_item_id, display_at_ms,
                kind, content_json, pending_check_ids_json, state, stream_id, text_end_byte)
             VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8, ?9, ?10, 0)",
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
            ],
        )?;
        Ok(())
    }

    /// Apply accepted classification or completion at the original display position.
    pub fn update_entity(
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
        Ok(())
    }

    /// Write the resident Stop classification for a message still streaming in storage.
    ///
    /// A provider interruption can already have committed the row. Keep that finish and
    /// its timestamp when Stop settles the rest of the turn.
    pub fn finish_stopped_entity(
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
        if message.state() == MessageState::Streaming {
            return Ok(true);
        }
        let body = (predecessor.state == MessageState::Streaming
            && message.state() == MessageState::Completed)
            .then(|| message.text());
        let changed = connection.execute(
            "UPDATE exchange_text SET kind = ?5, content_json = ?6, pending_check_ids_json = ?7,
                state = ?8, body = coalesce(?9, body),
                text_end_byte = coalesce(length(CAST(?9 AS BLOB)), text_end_byte),
                finished_at_ms = coalesce(?10, finished_at_ms)
             WHERE exchange_id = ?1 AND turn_id = ?2 AND item_id = ?3 AND state = ?4
               AND native_item_id = ?11",
            params![
                row_id(self.turn.exchange_id)?,
                row_id(self.turn.turn_id)?,
                self.item_id,
                StateCode(predecessor.state),
                display_kind(message, response_waits_for_check),
                serde_json::to_string(&message.content)?,
                serde_json::to_string(&message.pending_check_results)?,
                StateCode(message.state()),
                body,
                finished_at,
                message.provider_id().as_str(),
            ],
        )?;
        Ok(changed == 1)
    }

    /// Settle an outstanding message from the owning turn's prepared completion.
    pub fn finish_entity(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        edit: &StreamingMessageFinish,
    ) -> Result<()> {
        require_transaction(connection)?;
        let role = edit.settled_role.or(match edit.classification {
            MessageClassification::Known(role) => Some(role),
            MessageClassification::Unclassified => None,
        });
        let content = role
            .map(|role| {
                serde_json::to_string(&MessageContent::Agent {
                    classification: MessageClassification::Known(role),
                    awaiting_child: edit.awaiting_child,
                })
            })
            .transpose()?;
        let kind = match role {
            Some(_) if edit.awaiting_child => Some(StateCode(TextKind::Commentary)),
            Some(AgentMessageRole::Commentary) => Some(StateCode(TextKind::Commentary)),
            Some(AgentMessageRole::Response) if edit.body.is_some() => {
                Some(StateCode(TextKind::EarlierAnswer))
            }
            _ => None,
        };
        let state = if edit.body.is_some() {
            MessageState::Completed
        } else {
            MessageState::Interrupted
        };
        let changed = connection.execute(
            "UPDATE exchange_text SET state = ?6, finished_at_ms = ?7,
                content_json = coalesce(?8, content_json), kind = coalesce(?9, kind),
                body = ?10, text_end_byte = coalesce(length(CAST(?10 AS BLOB)), 0)
             WHERE exchange_id = ?1 AND turn_id = ?2 AND item_id = ?3 AND native_item_id = ?4
               AND state = ?5",
            params![
                row_id(self.turn.exchange_id)?,
                row_id(self.turn.turn_id)?,
                self.item_id,
                edit.provider_id.as_str(),
                StateCode(MessageState::Streaming),
                StateCode(state),
                occurred_at_ms,
                content,
                kind,
                edit.body,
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
pub fn interrupt_detached_for_exchange(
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

/// Keep completed prose in history while retiring it from the exchange answer.
pub fn retire_replaced_responses(connection: &Connection, exchange_id: i64) -> Result<()> {
    require_transaction(connection)?;
    connection.execute(
        "UPDATE exchange_text
         SET kind = ?3, content_json = json_set(content_json, '$.response_replaced', 1)
         WHERE exchange_id = ?1 AND state = ?2 AND kind IN (?3, ?4)
           AND json_extract(content_json, '$.classification') = ?5
           AND json_extract(content_json, '$.response_replaced') IS NULL",
        params![
            exchange_id,
            StateCode(MessageState::Completed),
            StateCode(TextKind::Commentary),
            StateCode(TextKind::EarlierAnswer),
            serde_json::to_string(&MessageClassification::Known(AgentMessageRole::Response))?,
        ],
    )?;
    Ok(())
}

/// Get the resident response range and display time for an exchange summary.
pub fn resident_response(exchange: &Exchange) -> Option<(StreamRange, i64)> {
    let (_, message) = exchange.response()?;
    if message.state() != MessageState::Completed {
        return None;
    }
    Some((
        StreamRange {
            stream_id: stream_id(message.id()),
            end_byte: message.text().len(),
        },
        message.opened_at_ms(),
    ))
}

/// Read the addressed exchange's message rows and their committed ranges for inspection.
pub fn read_exchange(connection: &Connection, exchange_id: i64) -> Result<Vec<SavedMessageRow>> {
    read_scope(connection, exchange_id, None)
}

/// Load only the requested owner, including messages with colliding provider item IDs.
pub fn read_scope(
    connection: &Connection,
    exchange_id: i64,
    agent: Option<&str>,
) -> Result<Vec<SavedMessageRow>> {
    let mut statement = connection.prepare_cached(
        "SELECT exchange_text.id, turn_id, item_id, native_item_id, display_at_ms, content_json,
                pending_check_ids_json, state, coalesce(body, saved.response_text) AS body, text_end_byte,
                coalesce(json_extract(content_json, '$.response_replaced'), 0) AS response_replaced
         FROM exchange_text LEFT JOIN exchange_summary AS saved
           ON saved.exchange_id = exchange_text.exchange_id AND saved.response_stream_id = exchange_text.stream_id
         WHERE exchange_text.exchange_id = ?1 AND turn_id IN (SELECT id FROM turn WHERE exchange_id = ?1 AND agent_id IS ?2) ORDER BY display_at_ms, exchange_text.id",
    )?;
    let mut rows = statement.query(params![exchange_id, agent])?;
    let mut messages = Vec::new();
    while let Some(row) = rows.next()? {
        let text = row.get::<_, Option<String>>("body")?.unwrap_or_default();
        ensure!(
            text.len() == row.get::<_, usize>("text_end_byte")?,
            "saved message body is incomplete"
        );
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
            append_sequence: 0,
        });
        messages.push(SavedMessageRow {
            id: row.get("id")?,
            turn_id: row.get("turn_id")?,
            response_replaced: row.get("response_replaced")?,
            message,
        });
    }
    Ok(messages)
}

/// Stable transcript address shared by live and saved replies.
pub fn stream_id(item_id: &str) -> String {
    format!("message:{item_id}")
}

/// Classify the retained message for an owning timeline and continuation.
pub fn display_kind(
    message: &Message,
    response_waits_for_check: bool,
) -> Option<StateCode<TextKind>> {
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
