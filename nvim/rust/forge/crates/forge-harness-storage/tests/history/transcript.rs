use anyhow::Result;
use rusqlite::{
    Connection,
    hooks::{AuthAction, AuthContext, Authorization},
    params,
};

use forge_exchange::{ExchangeOutcome, ExchangeState, HistoryDisposition};
use forge_harness_storage::{
    activity::TextKind,
    exchange_summary::record::CompletedExchangeSummary,
    state_code::{OpeningKind, StateCode},
    transcript::{self, Role},
};

#[test]
fn recap_uses_only_main_prompts_and_responses() -> Result<()> {
    let mut connection = database()?;
    let transaction = connection.transaction()?;
    let completed = exchange(
        &transaction,
        "session",
        "opening",
        "Main prompt",
        ExchangeState::Complete,
    )?;
    let turn_id = turn(&transaction, completed)?;
    text(
        &transaction,
        completed,
        turn_id,
        "earlier",
        "Earlier answer",
        1,
        TextKind::EarlierAnswer,
    )?;
    text(
        &transaction,
        completed,
        turn_id,
        "commentary",
        "Progress update",
        2,
        TextKind::Commentary,
    )?;
    let selected = "Selected answer";
    text(
        &transaction,
        completed,
        turn_id,
        "selected",
        selected,
        3,
        TextKind::EarlierAnswer,
    )?;
    summary(
        &transaction,
        completed,
        "Main prompt".len(),
        Some(("selected", selected.len())),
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
    exchange(
        &transaction,
        "session",
        "pending",
        "Open prompt",
        ExchangeState::Running,
    )?;
    exchange(
        &transaction,
        "other",
        "other",
        "Unrelated prompt",
        ExchangeState::Running,
    )?;
    transaction.commit()?;

    connection.authorizer(Some(|context: AuthContext<'_>| match context.action {
        AuthAction::Read {
            table_name: "session_event",
            ..
        } => Authorization::Deny,
        _ => Authorization::Allow,
    }))?;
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
fn session_name_uses_only_saved_exchange_summaries() -> Result<()> {
    let mut connection = database()?;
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
    exchange(
        &transaction,
        "session",
        "pending",
        "Open prompt",
        ExchangeState::Running,
    )?;
    exchange(
        &transaction,
        "other",
        "other",
        "Unrelated prompt",
        ExchangeState::Running,
    )?;
    transaction.commit()?;

    connection.authorizer(Some(|context: AuthContext<'_>| match context.action {
        AuthAction::Read {
            table_name: "session_event",
            ..
        } => Authorization::Deny,
        _ => Authorization::Allow,
    }))?;
    let mut lines = Vec::new();
    transcript::session_name_lines(&connection, "session", |role, bytes| {
        if let Some(bytes) = bytes {
            lines.push((matches!(role, Role::User), String::from_utf8(bytes)?));
        }
        Ok(())
    })?;
    assert_eq!(
        lines,
        [
            (true, "Main prompt".to_owned()),
            (false, "Final answer".to_owned()),
            (true, "Next subject".to_owned())
        ],
    );
    transcript::session_name_lines(&connection, "other", |_, _| {
        anyhow::bail!("unrelated session produced a name")
    })?;
    Ok(())
}

fn database() -> Result<Connection> {
    let connection = super::database(&[])?;
    connection.execute_batch(
        "INSERT INTO session (id, workspace_path, name, session_type, provider, settings,
                              deleted, created_at_ms, updated_at_ms)
         VALUES ('session', '.', '', 0, 'codex', '{}', 0, 0, 0),
                ('other', '.', '', 0, 'codex', '{}', 0, 0, 0);",
    )?;
    Ok(connection)
}

fn exchange(
    connection: &Connection,
    session: &str,
    stream: &str,
    prompt: &str,
    state: ExchangeState,
) -> Result<i64> {
    let closed = (state == ExchangeState::Complete).then_some(4);
    Ok(connection.query_row(
        "INSERT INTO exchange (
             session_id, state, opening_kind, opened_at_ms, opening_stream_id, opening_text_end_byte,
             closed_at_ms, opening_text
         ) VALUES (?1, ?2, ?3, 0, ?4, ?5, ?6, ?7) RETURNING id",
        params![session, StateCode(state), StateCode(OpeningKind::User), stream, prompt.len(), closed, prompt],
        |row| row.get(0),
    )?)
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
    }
    summary.write(connection)
}
