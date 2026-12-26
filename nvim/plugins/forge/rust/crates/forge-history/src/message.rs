//! Persist message identity and finished text under the owning provider turn.

use std::collections::BTreeMap;

use forge_exchange::{
    Exchange,
    turn::{Message, MessageState, SavedMessage},
};
use forge_provider_api::{AgentMessageRole, ItemId, MessageClassification};
use rusqlite::{Connection, OptionalExtension, params};

use crate::{
    Context, Result,
    activity::{StreamRange, TextKind, write::TurnRowIds},
    ensure,
    identity::row_id,
    state_code::StateCode,
};

/// Display treatment for a finished response in history.
#[derive(Clone, Copy)]
pub enum ResponseDisplay {
    /// Eligible response from an earlier turn.
    EarlierAnswer,
    /// Response shown as commentary until its pending checks finish.
    WaitingForCheck,
    /// Response retained as commentary and excluded from answer selection.
    Replaced,
}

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

/// Save a message at its original display position in the caller's settlement transaction.
///
/// Omit partial text. Preserve answer replacement and reuse previously pinned revisions
/// unless the current write supplies revisions.
/// The supplied finish time applies only to messages that have stopped streaming.
pub fn save(
    connection: &Connection,
    turn_rows: TurnRowIds,
    message: &Message,
    display_at_ms: i64,
    finished_at_ms: i64,
    response: ResponseDisplay,
    pinned_revisions: Option<(&str, &BTreeMap<String, String>)>,
) -> Result<()> {
    require_transaction(connection)?;
    let body = (message.state() == MessageState::Completed).then(|| message.text());
    let finished_at = (message.state() != MessageState::Streaming).then_some(finished_at_ms);
    let stream = stream_id(message.id());
    let revisions = pinned_revisions
        .filter(|(target_stream, _)| *target_stream == stream)
        .map(|(_, revisions)| revisions);
    let content_json = content_json(message, response, revisions)?;
    connection.execute(
        "INSERT INTO exchange_text (
             exchange_id, turn_id, item_id, native_item_id, display_at_ms,
             kind, content_json, pending_check_ids_json, state, finished_at_ms,
             stream_id, body, text_end_byte
         ) VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8, ?9, ?10, ?11, ?12, ?13)
         ON CONFLICT(turn_id, item_id) DO UPDATE SET
             kind = CASE
                 WHEN json_extract(exchange_text.content_json, '$.response_replaced') IS NOT NULL
                 THEN exchange_text.kind
                 ELSE excluded.kind
             END,
             content_json = CASE
                 WHEN json_extract(exchange_text.content_json, '$.response_replaced') IS NOT NULL
                 THEN json_insert(
                     CASE
                         WHEN json_extract(exchange_text.content_json, '$.diff_revisions') IS NOT NULL
                         THEN json_insert(excluded.content_json, '$.diff_revisions',
                              json(json_extract(exchange_text.content_json, '$.diff_revisions')))
                         ELSE excluded.content_json
                     END,
                     '$.response_replaced',
                     json(json_extract(exchange_text.content_json, '$.response_replaced'))
                 )
                 WHEN json_extract(exchange_text.content_json, '$.diff_revisions') IS NOT NULL
                 THEN json_insert(excluded.content_json, '$.diff_revisions',
                      json(json_extract(exchange_text.content_json, '$.diff_revisions')))
                 ELSE excluded.content_json
             END,
             pending_check_ids_json = excluded.pending_check_ids_json,
             state = excluded.state,
             finished_at_ms = COALESCE(exchange_text.finished_at_ms, excluded.finished_at_ms),
             body = COALESCE(excluded.body, exchange_text.body),
             text_end_byte = CASE
                 WHEN excluded.body IS NOT NULL THEN excluded.text_end_byte
                 ELSE exchange_text.text_end_byte
             END",
        params![
            turn_rows.exchange_id,
            turn_rows.turn_id,
            message.id(),
            message.provider_id().as_str(),
            display_at_ms,
            display_kind(message, response),
            content_json,
            serde_json::to_string(&message.pending_check_results)?,
            StateCode(message.state()),
            finished_at,
            stream,
            body,
            i64::try_from(body.map_or(0, str::len))?,
        ],
    )?;
    Ok(())
}

/// Save a child message at its original position and update its current lifecycle on retry.
pub(crate) fn save_child(
    connection: &Connection,
    turn_rows: TurnRowIds,
    message: &Message,
    display_at_ms: i64,
    finished_at_ms: i64,
) -> Result<()> {
    let finished = (message.state() != MessageState::Streaming).then_some(finished_at_ms);
    let body = (message.state() == MessageState::Completed).then(|| message.text());
    let text_end_byte = body.map_or(0, str::len);
    connection.execute(
        "INSERT INTO exchange_text(exchange_id,turn_id,item_id,native_item_id,display_at_ms,
            content_json,pending_check_ids_json,state,finished_at_ms,stream_id,body,text_end_byte,kind)
         VALUES (?1,?2,?3,?4,?5,?6,?7,?8,?9,?10,?11,?12,?13)
         ON CONFLICT(turn_id,item_id) DO UPDATE SET content_json=excluded.content_json,kind=excluded.kind,
            pending_check_ids_json=excluded.pending_check_ids_json,state=excluded.state,
            finished_at_ms=excluded.finished_at_ms,body=excluded.body,text_end_byte=excluded.text_end_byte",
        params![
            turn_rows.exchange_id,
            turn_rows.turn_id,
            message.id(),
            message.provider_id().as_str(),
            display_at_ms,
            serde_json::to_string(&message.content)?,
            serde_json::to_string(&message.pending_check_results)?,
            StateCode(message.state()),
            finished,
            format!("agent:{}:{}", turn_rows.turn_id, message.id()),
            body,
            i64::try_from(text_end_byte)?,
            display_kind(message, ResponseDisplay::EarlierAnswer),
        ],
    )?;
    Ok(())
}

/// Interrupt only the streaming messages owned by a detached exchange.
pub(crate) fn interrupt_detached_for_exchange(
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

/// Get the cached response range and display time for an exchange summary.
pub(crate) fn response_range(exchange: &Exchange) -> Option<(StreamRange, i64)> {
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
pub(crate) fn read_scope(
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

/// Read the Git revisions pinned by the response writer for this display block.
pub fn diff_revisions(
    connection: &Connection,
    exchange: &str,
    block: &str,
) -> Result<BTreeMap<String, String>> {
    let exchange_id = row_id(exchange)?;
    let stream = response_stream_id(block)?;
    let revisions = connection
        .query_row(
            "SELECT json_extract(content_json, '$.diff_revisions') FROM exchange_text
         WHERE exchange_id = ?1 AND stream_id = ?2 AND state = ?3",
            params![exchange_id, stream, StateCode(MessageState::Completed)],
            |row| row.get::<_, Option<String>>(0),
        )
        .optional()?
        .flatten();
    Ok(revisions
        .as_deref()
        .map(serde_json::from_str)
        .transpose()?
        .unwrap_or_default())
}

/// Resolve the message stream identifier shared by live message nodes and indexed history.
pub fn response_stream_id(block: &str) -> Result<String> {
    let (turn, item) = block
        .split_once(":content:")
        .context("invalid response address")?;
    let stream = stream_id(item);
    ensure!(
        display_address(&stream) == Some((turn, item)),
        "response block does not address a message stream"
    );
    Ok(stream)
}

/// Get the turn and message identity associated with the owning body stream.
pub fn display_address(stream_id: &str) -> Option<(&str, &str)> {
    let item = stream_id.strip_prefix("message:")?;
    let (turn, ordinal) = item.rsplit_once(":message:")?;
    if turn.is_empty() {
        return None;
    }
    ordinal.parse::<std::num::NonZeroUsize>().ok()?;
    Some((turn, item))
}

/// Stable transcript address shared by live and saved replies.
pub fn stream_id(item_id: &str) -> String {
    format!("message:{item_id}")
}

/// Classify the retained message for an owning timeline and continuation.
pub(crate) fn display_kind(
    message: &Message,
    response: ResponseDisplay,
) -> Option<StateCode<TextKind>> {
    match message.role() {
        Some(AgentMessageRole::Commentary) => Some(StateCode(TextKind::Commentary)),
        Some(AgentMessageRole::Response) if message.state() == MessageState::Completed => {
            let kind = match response {
                ResponseDisplay::EarlierAnswer => TextKind::EarlierAnswer,
                ResponseDisplay::WaitingForCheck | ResponseDisplay::Replaced => {
                    TextKind::Commentary
                }
            };
            Some(StateCode(kind))
        }
        Some(AgentMessageRole::Response) | None => None,
    }
}

fn content_json(
    message: &Message,
    response: ResponseDisplay,
    revisions: Option<&BTreeMap<String, String>>,
) -> Result<String> {
    let replaced = matches!(response, ResponseDisplay::Replaced);
    if !replaced && revisions.is_none() {
        return Ok(serde_json::to_string(&message.content)?);
    }
    let mut content = serde_json::to_value(&message.content)?;
    if let Some(fields) = content.as_object_mut() {
        if replaced {
            fields.insert("response_replaced".into(), serde_json::json!(1));
        }
        if let Some(revisions) = revisions {
            fields.insert("diff_revisions".into(), serde_json::to_value(revisions)?);
        }
    }
    Ok(serde_json::to_string(&content)?)
}

fn require_transaction(connection: &Connection) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "message write requires a transaction"
    );
    Ok(())
}
