//! Read and commit durable question records and answer receipts.
use crate::ensure;
use crate::{Context, Result};
use rusqlite::{Connection, OptionalExtension, params};

use forge_exchange::question::{QuestionId, QuestionMessage, QuestionRecord, QuestionSnapshot};

use super::identity::{read_id, row_id};
use super::{exchange::ExchangeKey, state_code::StateCode};

pub mod display;
mod transaction;

pub use transaction::QuestionTransaction;

/// Read the session revision and questions in a single snapshot.
pub fn snapshot(connection: &Connection, session_id: &str) -> Result<QuestionSnapshot> {
    let read = connection
        .is_autocommit()
        .then(|| connection.unchecked_transaction())
        .transpose()?;
    let connection = read.as_deref().unwrap_or(connection);
    let revision = connection.query_row(
        "SELECT question_revision FROM session WHERE id = ?1 AND deleted = 0",
        [session_id],
        |row| row.get(0),
    )?;
    Ok(QuestionSnapshot {
        revision,
        questions: records(connection, session_id, None)?,
    })
}

/// Check whether Stop revoked the original exchange's continuation.
pub fn exchange_stopped(
    connection: &Connection,
    session_id: &str,
    exchange_id: &str,
) -> Result<bool> {
    let cancelled: bool = connection.query_row(
        "SELECT EXISTS(SELECT 1 FROM exchange
         WHERE session_id = ?1 AND id = ?2 AND close_cause = 'stopped')",
        params![session_id, exchange_id],
        |row| row.get(0),
    )?;
    Ok(cancelled)
}

/// Read the exact committed decision before attempting prompt preparation.
pub fn plan_answer_receipt(
    connection: &Connection,
    session_id: &str,
    operation: &str,
) -> Result<Option<(String, String)>> {
    let previous: Option<(String, String)> = connection
        .query_row(
            "SELECT request_json, result_json FROM command_receipt
             WHERE session_id = ?1 AND command_id = ?2 AND state = 'committed'",
            params![session_id, format!("plan-question-answer:{operation}")],
            |row| Ok((row.get(0)?, row.get(1)?)),
        )
        .optional()?;
    Ok(previous)
}

/// Get the workspace of an active session.
pub fn session_workspace(connection: &Connection, session_id: &str) -> Result<String> {
    Ok(connection.query_row(
        "SELECT workspace_path FROM session WHERE id = ?1 AND deleted = 0",
        [session_id],
        |row| row.get(0),
    )?)
}

/// Store the original request and committed result under one operation.
pub fn retain_plan_answer(
    connection: &Connection,
    session_id: &str,
    operation: &str,
    request: &impl serde::Serialize,
    result: &impl serde::Serialize,
) -> Result<()> {
    require_transaction(connection)?;
    connection.execute(
        "INSERT INTO command_receipt (session_id, command_id, request_json, state, result_json)
         VALUES (?1, ?2, ?3, 'committed', ?4)",
        params![
            session_id,
            format!("plan-question-answer:{operation}"),
            serde_json::to_string(request)?,
            serde_json::to_string(result)?
        ],
    )?;
    Ok(())
}

/// Restore the Stop fence for answers that must wait for a later invocation.
pub fn stopped_sources(
    connection: &Connection,
    session: &str,
) -> Result<std::collections::BTreeSet<String>> {
    use forge_exchange::ExchangeState;

    let mut statement = connection.prepare_cached(
        "SELECT DISTINCT exchange.id FROM exchange
         JOIN question ON question.exchange_id = exchange.id
         WHERE exchange.session_id = ?1 AND exchange.state IN (?2, ?3)
           AND question.delivery IS NOT NULL",
    )?;
    Ok(statement
        .query_map(
            params![
                session,
                StateCode(ExchangeState::Cancelled),
                StateCode(ExchangeState::Interrupted)
            ],
            |row| read_id(row, 0),
        )?
        .collect::<rusqlite::Result<_>>()?)
}

/// Find question sources that were still open when the replacement owner attached.
pub fn detached_sources(
    connection: &Connection,
    session: &str,
) -> Result<std::collections::BTreeSet<String>> {
    let mut statement = connection.prepare_cached(
        "SELECT DISTINCT exchange.id FROM exchange
         JOIN question ON question.exchange_id = exchange.id
         WHERE exchange.session_id = ?1 AND exchange.closed_at_ms IS NULL
           AND question.delivery IS NOT NULL",
    )?;
    Ok(statement
        .query_map([session], |row| read_id(row, 0))?
        .collect::<rusqlite::Result<_>>()?)
}

/// Read current operational questions, optionally constrained to one local exchange.
pub fn records(
    connection: &Connection,
    session_id: &str,
    exchange: Option<&str>,
) -> Result<Vec<QuestionRecord>> {
    let exchange = exchange.map(row_id).transpose()?;
    let mut statement = connection.prepare_cached(
        "SELECT question.id FROM exchange
         JOIN question ON question.exchange_id = exchange.id
         WHERE exchange.session_id = ?1 AND (?2 IS NULL OR exchange.id = ?2)
           AND question.delivery IS NOT NULL
         ORDER BY question.display_at_ms, question.question_set_id, question.ordinal, question.id",
    )?;
    statement
        .query_map(params![session_id, exchange], |row| row.get::<_, String>(0))?
        .map(|key| {
            let id = display::local_id(session_id, &key?)?;
            display::record(connection, session_id, &id)?.context("listed question lost its row")
        })
        .collect()
}

/// Load a question with its revision and discussion in the supplied snapshot.
pub fn record(
    connection: &Connection,
    session_id: &str,
    id: &QuestionId,
) -> Result<Option<QuestionRecord>> {
    display::record(connection, session_id, id)
}

/// Attach questions to the exact native tool row as it commits.
pub fn position_for_tool(
    connection: &Connection,
    turn: super::turn::TurnKey<'_>,
    native_item: &str,
    tool_call_id: i64,
) -> Result<()> {
    require_transaction(connection)?;
    connection.execute(
        "UPDATE question SET asking_tool_call_id = ?4
         WHERE exchange_id = ?1 AND asking_turn_id = ?2 AND asking_item_id = ?3
           AND asking_tool_call_id IS NULL",
        params![
            row_id(turn.exchange_id)?,
            row_id(turn.turn_id)?,
            native_item,
            tool_call_id
        ],
    )?;
    Ok(())
}

/// Retire the pending questions of the addressed exchange.
pub fn retire_for_exchange(
    connection: &Connection,
    exchange_key: ExchangeKey<'_>,
    reason: &str,
) -> Result<()> {
    require_transaction(connection)?;
    let exchange_id = row_id(exchange_key.exchange_id)?;
    let retired = display::retire_pending_for_exchange(connection, exchange_id, reason)?;
    if retired != 0 {
        connection.execute(
            "UPDATE session SET question_revision = question_revision + 1 WHERE id = ?1",
            [exchange_key.session_id],
        )?;
    }
    Ok(())
}

/// Retire pending questions attributed to a task being removed from this session.
pub fn retire_task_questions(
    connection: &Connection,
    session: &str,
    task_id: &str,
) -> Result<std::collections::BTreeSet<String>> {
    let retired = display::retire_pending_for_task(connection, session, task_id)?;
    if !retired.is_empty() {
        connection.execute(
            "UPDATE session SET question_revision = question_revision + 1 WHERE id = ?1",
            [session],
        )?;
    }
    Ok(retired)
}

pub fn require_transaction(connection: &Connection) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "question mutation requires a write transaction"
    );
    Ok(())
}

fn save_display_message(
    connection: &Connection,
    session_id: &str,
    id: &QuestionId,
    message: &QuestionMessage,
    revision: u64,
    occurred_at_ms: i64,
) -> Result<()> {
    let key = display::stored_id(session_id, id);
    let text = display::QuestionText::write(
        format!("question:{}:{key}:message:{}", key.len(), message.id),
        &message.text,
    )?;
    display::discuss(
        connection,
        session_id,
        id,
        &display::SavedQuestionMessage {
            id: message.id.clone(),
            exchange_id: None,
            display_at_ms: occurred_at_ms,
            kind: message.kind,
            text,
            reply_to_id: message.reply_to.clone(),
        },
        revision,
    )
}

#[cfg(test)]
mod tests {
    use super::*;
    use forge_exchange::question::{QuestionContent, QuestionRequirement, QuestionResolution};

    #[test]
    fn task_retirement_advances_question_revision_and_releases_required_gate() -> Result<()> {
        let mut connection = crate::tests::history_database()?;
        let transaction = connection.transaction()?;
        let exchange = fixture_exchange(&transaction)?;
        let id = QuestionId::try_from("required".to_owned())?;
        let questions = QuestionTransaction::new(transaction, "source");
        questions.add_question(
            &QuestionRecord {
                id: id.clone(),
                exchange_id: exchange,
                previous: Vec::new(),
                discussion: Vec::new(),
                resolution: QuestionResolution::Pending,
                task_id: Some("task".to_owned()),
                phase: None,
                requirement: QuestionRequirement::Required,
                content: QuestionContent {
                    revision: 1,
                    header: "Scope".to_owned(),
                    question: "Which files?".to_owned(),
                    options: Vec::new(),
                },
            },
            2,
        )?;
        questions.commit()?;
        let transaction = connection.transaction()?;
        assert!(
            record(&transaction, "source", &id)?
                .context("missing pending question")?
                .pending()
        );
        retire_task_questions(&transaction, "source", "task")?;
        let retired = record(&transaction, "source", &id)?.context("missing retired question")?;
        assert!(matches!(
            retired.resolution,
            QuestionResolution::Retired { .. }
        ));
        assert_eq!(
            transaction.query_row(
                "SELECT question_revision FROM session WHERE id = 'source'",
                [],
                |row| row.get::<_, i64>(0),
            )?,
            1
        );
        transaction.commit()?;
        Ok(())
    }

    fn fixture_exchange(transaction: &rusqlite::Transaction<'_>) -> Result<String> {
        transaction.execute(
            "INSERT INTO session (id, workspace_path, name, session_type, provider, settings,
                                  deleted, created_at_ms, updated_at_ms)
             VALUES ('source', '/workspace', 'Source', 0, 'mock', '{}', 0, 0, 0)",
            [],
        )?;
        let id: i64 = transaction.query_row(
            "INSERT INTO exchange (session_id, state, opened_at_ms, opening_kind, workspace_path)
             VALUES ('source', 1, 1, 0, '/workspace') RETURNING id",
            [],
            |row| row.get(0),
        )?;
        transaction.execute(
            "INSERT INTO exchange_summary(exchange_id) VALUES (?1)",
            [id],
        )?;
        Ok(id.to_string())
    }
}
