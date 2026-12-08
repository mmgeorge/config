use crate::storage::event_store::schema;
use anyhow::Result;
use rusqlite::{Connection, params};

#[test]
fn conversation_text_reads_current_local_prose_in_display_order() -> Result<()> {
    let mut connection = database()?;
    session(&connection, "parent", None, None)?;
    let before_fork = exchange(&connection, "parent", "1")?;
    session(&connection, "child", Some("parent"), Some(before_fork))?;
    let opening = exchange(&connection, "child", "2")?;
    exchange(&connection, "child", "3")?;
    event(
        &connection,
        "child",
        "3",
        "exchange_rolled_back",
        None,
        None,
    )?;
    let transaction = connection.transaction()?;
    for (stream, text) in [
        ("prompt", "Original"),
        ("assistant", "Reply"),
        ("steer", "Follow up"),
    ] {
        super::super::content::append(&transaction, stream, 0, text)?;
    }
    transaction.execute(
        "UPDATE session_event SET stream_id = 'prompt' WHERE event_id = ?1",
        [opening],
    )?;
    let reply = event(
        &transaction,
        "child",
        "2",
        "message_opened",
        Some("assistant"),
        Some("assistant"),
    )?;
    transaction.execute(
        "UPDATE session_event SET details = ?1 WHERE event_id = ?2",
        params![serde_json::json!({
            "native_item_id":"assistant", "kind":"assistant", "classification":{"kind":"unclassified"},
            "pending_check_ids":[], "body":{"byte_end":5}
        }).to_string(), reply],
    )?;
    super::super::content::append(&transaction, "assistant", 5, " with detail")?;
    let appended = event(
        &transaction,
        "child",
        "2",
        "message_text",
        Some("assistant"),
        Some("assistant"),
    )?;
    transaction.execute(
        "UPDATE session_event SET details = '{\"byte_end\":17}' WHERE event_id = ?1",
        [appended],
    )?;
    let confirmed = event(
        &transaction,
        "child",
        "2",
        "steering_confirmed",
        Some("steer"),
        Some("steer"),
    )?;
    transaction.execute(
        "UPDATE session_event SET details = ?1, source_event_id = ?2,
                                  source_relative_position = 0 WHERE event_id = ?3",
        params![
            serde_json::json!({"prompt_id":"steer"}).to_string(),
            reply,
            confirmed
        ],
    )?;
    event(
        &transaction,
        "child",
        "2",
        "tool_opened",
        Some("tool"),
        None,
    )?;
    assert_eq!(
        super::local_conversation_lines(&transaction, "child")?,
        [
            "User: Original",
            "User: Follow up",
            "Assistant: Reply with detail"
        ]
    );
    Ok(())
}

fn database() -> Result<Connection> {
    let mut connection = Connection::open_in_memory()?;
    schema::initialize_current(&mut connection)?;
    Ok(connection)
}

fn session(
    connection: &Connection,
    id: &str,
    parent: Option<&str>,
    cutoff: Option<i64>,
) -> Result<()> {
    let session_type = if parent.is_some() { 5 } else { 0 };
    connection.execute(
        "INSERT INTO session (id, workspace_path, name, session_type, parent_id,
                             provider, settings, deleted, created_at_ms, updated_at_ms)
         VALUES (?1, '.', ?1, ?2, ?3, 'codex', '{}', 0, 0, 0)",
        params![id, session_type, parent],
    )?;
    if let Some(cutoff) = cutoff {
        let (owner, exchange_id): (String, i64) = connection.query_row(
            "SELECT session_id, exchange_id FROM session_event WHERE event_id = ?1",
            [cutoff],
            |row| Ok((row.get(0)?, row.get(1)?)),
        )?;
        let turn_id: i64 = connection.query_row(
            "INSERT INTO turn (exchange_id, provider, state, requested_at_ms, finished_at_ms)
             VALUES (?1, 'codex', 2, 0, 0) RETURNING id",
            [exchange_id],
            |row| row.get(0),
        )?;
        connection.execute(
            "INSERT INTO session_event (session_id, exchange_id, turn_id, kind, occurred_at_ms)
             VALUES (?1, ?2, ?3, 'turn_finished', 0)",
            params![owner, exchange_id, turn_id],
        )?;
        connection.execute(
            "INSERT INTO fork (session_id, state, source_turn_id) VALUES (?1, 0, ?2)",
            params![id, turn_id],
        )?;
    }
    Ok(())
}

fn exchange(connection: &Connection, owner: &str, id: &str) -> Result<i64> {
    connection.execute(
        "INSERT INTO exchange (id, session_id, state, opening_kind, opened_at_ms) VALUES (?1, ?2, 1, 0, 0)",
        params![id, owner],
    )?;
    let opening = event(connection, owner, id, "exchange_opened", None, None)?;
    connection.execute(
        "UPDATE exchange SET opening_source_event_id = ?1 WHERE id = ?2",
        params![opening, id],
    )?;
    Ok(opening)
}

fn event(
    connection: &Connection,
    owner: &str,
    exchange: &str,
    kind: &str,
    item: Option<&str>,
    stream: Option<&str>,
) -> Result<i64> {
    Ok(connection.query_row(
        "INSERT INTO session_event (session_id, exchange_id, kind, item_id, stream_id, occurred_at_ms)
         VALUES (?1, ?2, ?3, ?4, ?5, 0) RETURNING event_id",
        params![owner, exchange, kind, item, stream],
        |row| row.get(0),
    )?)
}
