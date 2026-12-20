use forge_harness_storage::Result;
use rusqlite::{Connection, params};

use forge_exchange::{ExchangeOutcome, ExchangeState, HistoryDisposition};
use forge_harness_storage::{
    activity::TextKind,
    exchange_summary::record::CompletedExchangeSummary,
    state_code::{OpeningKind, StateCode},
    transcript::{self, Role},
};

#[test]
fn recap_uses_only_main_prompts_and_responses() -> Result<()> {
    let connection = conversation()?;
    let mut lines = Vec::new();
    transcript::recap_lines(&connection, "session", |role, bytes| {
        if let Some(bytes) = bytes {
            lines.push((matches!(role, Role::User), String::from_utf8(bytes)?));
        }
        Ok(())
    })?;
    assert_eq!(
        lines,
        [
            (true, "Main prompt".to_owned()),
            (false, "Earlier answer".to_owned()),
            (false, "Selected answer".to_owned()),
            (true, "Another prompt".to_owned()),
            (false, "Committed reply".to_owned()),
            (true, "Open prompt".to_owned()),
        ]
    );
    Ok(())
}

#[test]
fn session_name_uses_full_messages_and_an_open_prompt_without_retracted_text() -> Result<()> {
    let connection = summarized_conversation()?;
    let mut lines = Vec::new();
    transcript::session_name_lines(&connection, "session", |_, text| {
        lines.push(text.to_owned())
    })?;
    assert_eq!(
        lines,
        [
            "Main prompt plus extra text",
            "Earlier answer",
            "Final answer plus extra text",
            "Next subject",
            "Open prompt",
        ]
    );
    Ok(())
}

#[test]
fn initial_name_rejects_a_retracted_prompt_and_ignores_replies() -> Result<()> {
    let connection = summarized_conversation()?;
    assert_eq!(
        transcript::opening_prompt(&connection, "session", "1")?,
        "Main prompt plus extra text"
    );
    connection.execute("UPDATE exchange SET retracted_at_ms = 5 WHERE id = 1", [])?;
    assert!(transcript::opening_prompt(&connection, "session", "1").is_err());
    assert_eq!(
        transcript::opening_prompt(&connection, "session", "3")?,
        "Next subject"
    );
    Ok(())
}

#[test]
fn settlement_transfers_an_empty_response_to_its_single_body_address() -> Result<()> {
    let mut connection = super::database(&["session"])?;
    let transaction = connection.transaction()?;
    let id = exchange(
        &transaction,
        "session",
        "prompt",
        "Review",
        ExchangeState::Complete,
    )?;
    let turn = turn(&transaction, id)?;
    text(
        &transaction,
        id,
        turn,
        "response",
        "",
        3,
        TextKind::EarlierAnswer,
    )?;
    let mut summary = CompletedExchangeSummary::new(id, ExchangeOutcome::Complete);
    summary.response_stream_id = Some("response".into());
    summary.response_text_end_byte = Some(0);
    summary.response_at_ms = Some(3);
    summary.response_text = Some(String::new());
    super::deny_selects(&transaction)?;
    summary.write_row(&transaction)?;
    transaction.commit()?;
    super::allow_reads(&connection)?;
    let bodies: u64 = connection.query_row(
        "SELECT count(*) FROM saved_body WHERE body_id = 'response'",
        [],
        |row| row.get(0),
    )?;
    assert_eq!(bodies, 1);
    assert_eq!(
        forge_harness_storage::content::read_bytes(&connection, "response", 0, 1)?.content,
        b""
    );
    Ok(())
}

fn summarized_conversation() -> Result<Connection> {
    let mut connection = super::database(&["session", "other"])?;
    let transaction = connection.transaction()?;
    let completed = exchange(
        &transaction,
        "session",
        "opening",
        "Main prompt plus extra text",
        ExchangeState::Complete,
    )?;
    let turn_id = turn(&transaction, completed)?;
    text(
        &transaction,
        completed,
        turn_id,
        "answer",
        "Final answer plus extra text",
        3,
        TextKind::EarlierAnswer,
    )?;
    summary(
        &transaction,
        completed,
        "Main prompt".len(),
        Some(("answer", "Final answer".len())),
    )?;
    text(
        &transaction,
        completed,
        turn_id,
        "earlier",
        "Earlier answer",
        1,
        TextKind::EarlierAnswer,
    )?;

    let retracted = exchange(
        &transaction,
        "session",
        "removed",
        "Removed prompt",
        ExchangeState::Complete,
    )?;
    summary(&transaction, retracted, "Removed prompt".len(), None)?;
    transaction.execute(
        "UPDATE exchange SET retracted_at_ms = 1 WHERE id = ?1",
        [retracted],
    )?;
    let later = exchange(
        &transaction,
        "session",
        "later",
        "Next subject",
        ExchangeState::Complete,
    )?;
    summary(&transaction, later, "Next subject".len(), None)?;
    add_open_prompts(&transaction)?;
    transaction.commit()?;

    super::deny_event_reads(&connection)?;
    Ok(connection)
}

fn conversation() -> Result<Connection> {
    let mut connection = super::database(&["session", "other"])?;
    let transaction = connection.transaction()?;
    let completed = exchange(
        &transaction,
        "session",
        "opening",
        "Main prompt",
        ExchangeState::Complete,
    )?;
    let turn_id = turn(&transaction, completed)?;
    for (stream, body, time, kind) in [
        ("earlier", "Earlier answer", 1, TextKind::EarlierAnswer),
        ("commentary", "Progress update", 2, TextKind::Commentary),
        ("selected", "Selected answer", 3, TextKind::EarlierAnswer),
    ] {
        text(&transaction, completed, turn_id, stream, body, time, kind)?;
    }
    summary(
        &transaction,
        completed,
        "Main prompt".len(),
        Some(("selected", "Selected answer".len())),
    )?;
    let hidden = exchange(
        &transaction,
        "session",
        "hidden",
        "Hidden prompt",
        ExchangeState::Complete,
    )?;
    transaction.execute(
        "UPDATE exchange SET history_disposition = ?2 WHERE id = ?1",
        params![hidden, StateCode(HistoryDisposition::RolledBack)],
    )?;
    let task = exchange(
        &transaction,
        "session",
        "task",
        "Internal task instructions",
        ExchangeState::Running,
    )?;
    transaction.execute(
        "UPDATE exchange SET opening_kind = ?2, opening_task_title = 'Continue' WHERE id = ?1",
        params![task, StateCode(OpeningKind::TaskContinuation)],
    )?;
    let running = exchange(
        &transaction,
        "session",
        "running",
        "Another prompt",
        ExchangeState::Running,
    )?;
    text(
        &transaction,
        running,
        turn(&transaction, running)?,
        "committed",
        "Committed reply",
        5,
        TextKind::EarlierAnswer,
    )?;
    add_open_prompts(&transaction)?;
    transaction.commit()?;

    super::deny_event_reads(&connection)?;
    Ok(connection)
}

fn add_open_prompts(connection: &Connection) -> Result<()> {
    exchange(
        connection,
        "session",
        "pending",
        "Open prompt",
        ExchangeState::Running,
    )?;
    exchange(
        connection,
        "other",
        "other",
        "Unrelated prompt",
        ExchangeState::Running,
    )?;
    Ok(())
}

fn exchange(
    connection: &Connection,
    session: &str,
    stream: &str,
    prompt: &str,
    state: ExchangeState,
) -> Result<i64> {
    let closed = (state == ExchangeState::Complete).then_some(4);
    let exchange = connection.query_row(
        "INSERT INTO exchange (
             session_id, state, opening_kind, opened_at_ms, opening_stream_id, opening_text_end_byte,
             closed_at_ms, opening_text, workspace_path
         ) VALUES (?1, ?2, ?3, 0, ?4, ?5, ?6, ?7, 'workspace') RETURNING id",
        params![session, StateCode(state), StateCode(OpeningKind::User), stream, prompt.len(), closed, prompt],
        |row| row.get(0),
    )?;
    connection.execute(
        "INSERT INTO exchange_summary (exchange_id) VALUES (?1)",
        [exchange],
    )?;
    Ok(exchange)
}

fn turn(connection: &Connection, exchange: i64) -> Result<i64> {
    Ok(connection.query_row(
        "INSERT INTO turn (exchange_id, provider, state, requested_at_ms, finished_at_ms)
         VALUES (?1, 'codex', 2, 0, 4) RETURNING id",
        [exchange],
        |row| row.get(0),
    )?)
}

fn text(
    connection: &Connection,
    exchange_id: i64,
    turn_id: i64,
    stream: &str,
    body: &str,
    timestamp: i64,
    kind: TextKind,
) -> Result<()> {
    connection.execute(
        "INSERT INTO exchange_text (exchange_id, turn_id, item_id, native_item_id, display_at_ms,
             kind, content_json, pending_check_ids_json, state, finished_at_ms, stream_id,
             text_end_byte, body)
         VALUES (?1, ?2, ?3, ?3, ?4, ?5, 'null', '[]', 1, ?4, ?3, ?6, ?7)",
        params![
            exchange_id,
            turn_id,
            stream,
            timestamp,
            StateCode(kind),
            body.len(),
            body,
        ],
    )?;
    Ok(())
}

fn summary(
    connection: &Connection,
    exchange: i64,
    opening_end: usize,
    response: Option<(&str, usize)>,
) -> Result<()> {
    let mut summary = CompletedExchangeSummary::new(exchange, ExchangeOutcome::Complete);
    summary.opening_text_end_byte = Some(u64::try_from(opening_end)?);
    if let Some((stream, end_byte)) = response {
        summary.response_stream_id = Some(stream.to_owned());
        summary.response_text_end_byte = Some(u64::try_from(end_byte)?);
        summary.response_at_ms = Some(3);
        summary.response_text = connection.query_row(
            "SELECT body FROM exchange_text WHERE exchange_id = ?1 AND stream_id = ?2",
            params![exchange, stream],
            |row| row.get(0),
        )?;
    }
    summary.write(connection)
}
