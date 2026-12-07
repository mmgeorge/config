//! Address current questions and replay responses at committed session revisions.

use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, Params, Transaction, params};

use super::{FORMAT_VERSION, QuestionId, QuestionRecord, QuestionSnapshot, QuestionState};
use crate::storage::event_questions;

mod event;

const CURRENT_QUESTIONS: &str = "
    SELECT current.question_id,current.exchange_id,version.payload
    FROM session_question_record current
    LEFT JOIN session_question_revision version
      ON version.session_id=current.session_id AND version.question_id=current.question_id
     AND version.revision=current.current_revision
    WHERE current.session_id=?1 ORDER BY current.ordinal";

const EXCHANGE_QUESTIONS: &str = "
    SELECT current.question_id,current.exchange_id,version.payload
    FROM session_question_record current
    LEFT JOIN session_question_revision version
      ON version.session_id=current.session_id AND version.question_id=current.question_id
     AND version.revision=current.current_revision
    WHERE current.session_id=?1 AND current.exchange_id=?2 ORDER BY current.ordinal";

const HISTORICAL_QUESTIONS: &str = "
    SELECT question.question_id,question.exchange_id,version.payload
    FROM session_question_record question
    LEFT JOIN session_question_revision version
      ON version.session_id=question.session_id AND version.question_id=question.question_id
     AND version.revision=(
        SELECT MAX(prior.revision) FROM session_question_revision prior
        WHERE prior.session_id=question.session_id AND prior.question_id=question.question_id
          AND prior.revision<=?2
     )
    WHERE question.session_id=?1 AND question.created_revision<=?2 ORDER BY question.ordinal";

/// Pair an authenticated request with its immutable question response revision.
pub(super) struct OperationReceipt {
    pub(super) request: String,
    pub(super) revision: u64,
}

/// Load the question controller's current records and delivery metadata together.
pub(super) fn load_state(connection: &Connection, session_id: &str) -> Result<QuestionState> {
    // Writer-owner mutations already hold a transaction. Independent reads need the same
    // database view for the head and all its records.
    let read = connection
        .is_autocommit()
        .then(|| connection.unchecked_transaction())
        .transpose()?;
    let connection = read.as_deref().unwrap_or(connection);
    if event_questions::enabled(connection)? {
        return event::load_state(connection, session_id);
    }
    let head = connection
        .query_row(
            "SELECT format_version,revision,payload FROM session_question_state WHERE session_id=?1",
            [session_id],
            |row| Ok((row.get::<_, u32>(0)?, row.get::<_, i64>(1)?, row.get::<_, String>(2)?)),
        )
        .optional()?;
    let Some((format_version, revision, payload)) = head else {
        return Ok(QuestionState::default());
    };
    validate_format(format_version)?;
    let mut state: QuestionState = serde_json::from_str(&payload)?;
    state.snapshot = QuestionSnapshot {
        revision: decode_revision(revision)?,
        questions: query_questions(connection, CURRENT_QUESTIONS, [session_id])?,
    };
    Ok(state)
}

/// Read the full current question list without deserializing delivery or wait metadata.
pub(super) fn snapshot(connection: &Connection, session_id: &str) -> Result<QuestionSnapshot> {
    let transaction = connection.unchecked_transaction()?;
    if event_questions::enabled(&transaction)? {
        return event::snapshot(&transaction, session_id);
    }
    let head = transaction
        .query_row(
            "SELECT format_version,revision FROM session_question_state WHERE session_id=?1",
            [session_id],
            |row| Ok((row.get::<_, u32>(0)?, row.get::<_, i64>(1)?)),
        )
        .optional()?;
    let Some((format_version, revision)) = head else {
        return Ok(QuestionSnapshot::default());
    };
    validate_format(format_version)?;
    Ok(QuestionSnapshot {
        revision: decode_revision(revision)?,
        questions: query_questions(&transaction, CURRENT_QUESTIONS, [session_id])?,
    })
}

/// Read the continuation gate and runtime facts without opening old resolved questions.
pub(super) fn continuation_state(
    connection: &Connection,
    session_id: &str,
) -> Result<(bool, QuestionState)> {
    if event_questions::enabled(connection)? {
        let read = connection
            .is_autocommit()
            .then(|| connection.unchecked_transaction())
            .transpose()?;
        let connection = read.as_deref().unwrap_or(connection);
        return Ok((
            event_questions::required_pending(connection, session_id)?,
            event::runtime_state(connection, session_id)?,
        ));
    }
    let state = load_state(connection, session_id)?;
    Ok((state.snapshot.required_pending(), state))
}

/// Read the live transcript records owned by one exchange in their creation order.
pub(super) fn exchange_questions(
    connection: &Connection,
    session_id: &str,
    exchange_id: &str,
) -> Result<Vec<QuestionRecord>> {
    if event_questions::enabled(connection)? {
        let read = connection
            .is_autocommit()
            .then(|| connection.unchecked_transaction())
            .transpose()?;
        return event_questions::records(
            read.as_deref().unwrap_or(connection),
            session_id,
            Some(exchange_id),
            i64::MAX,
        );
    }
    query_questions(connection, EXCHANGE_QUESTIONS, [session_id, exchange_id])
}

/// Read one exact committed request by its session and operation identity.
pub(super) fn operation(
    connection: &Connection,
    session_id: &str,
    operation_id: &str,
) -> Result<Option<OperationReceipt>> {
    if event_questions::enabled(connection)? {
        return event::operation(connection, session_id, operation_id);
    }
    connection
        .query_row(
            "SELECT request,revision FROM session_question_operation WHERE session_id=?1 AND operation_id=?2",
            [session_id, operation_id],
            |row| Ok((row.get::<_, String>(0)?, row.get::<_, i64>(1)?)),
        )
        .optional()?
        .map(|(request, revision)| Ok(OperationReceipt {
            request,
            revision: decode_revision(revision)?,
        }))
        .transpose()
}

/// Reconstruct a response from the question revisions visible when its operation committed.
pub(super) fn replay(
    connection: &Connection,
    session_id: &str,
    revision: u64,
) -> Result<QuestionSnapshot> {
    if event_questions::enabled(connection)? {
        return event::replay(connection, session_id, revision);
    }
    Ok(QuestionSnapshot {
        revision,
        questions: query_questions(
            connection,
            HISTORICAL_QUESTIONS,
            params![session_id, encode_revision(revision)?],
        )?,
    })
}

/// Get the ordered identities admitted by the creation operation's revision.
pub(super) fn created_questions(
    connection: &Connection,
    session_id: &str,
    exchange_id: &str,
    revision: u64,
) -> Result<Vec<QuestionId>> {
    if event_questions::enabled(connection)? {
        return event::created_questions(connection, session_id, exchange_id, revision);
    }
    let mut statement = connection.prepare(
        "SELECT question_id FROM session_question_record
         WHERE session_id=?1 AND created_revision=?2 AND exchange_id=?3 ORDER BY ordinal",
    )?;
    let rows = statement.query_map(
        params![session_id, encode_revision(revision)?, exchange_id],
        |row| row.get::<_, String>(0),
    )?;
    rows.map(|row| QuestionId::try_from(row?)).collect()
}

/// Commit the request identity and its response reference in the question transaction.
pub(super) fn record_operation(
    transaction: &Transaction<'_>,
    session_id: &str,
    operation_id: &str,
    request: &str,
    revision: u64,
) -> Result<()> {
    if event_questions::enabled(transaction)? {
        return event::record_operation(transaction, session_id, operation_id, request, revision);
    }
    transaction.execute(
        "INSERT INTO session_question_operation(session_id,operation_id,request,revision) VALUES(?1,?2,?3,?4)",
        params![session_id, operation_id, request, encode_revision(revision)?],
    )?;
    Ok(())
}

/// Store the new controller head and the question records changed at its revision.
pub(super) fn save(
    transaction: &Connection,
    session_id: &str,
    state: &QuestionState,
) -> Result<()> {
    if event_questions::enabled(transaction)? {
        return event::save(
            transaction,
            session_id,
            state,
            crate::provider::retry::now_ms(),
        );
    }
    let revision = encode_revision(state.snapshot.revision)?;
    transaction.execute(
        "INSERT INTO session_question_state(session_id,format_version,revision,payload) VALUES(?1,?2,?3,?4)
         ON CONFLICT(session_id) DO UPDATE SET format_version=excluded.format_version,
           revision=excluded.revision,payload=excluded.payload",
        params![session_id, FORMAT_VERSION, revision, serde_json::to_string(state)?],
    )?;
    let mut update_question = transaction.prepare_cached(
        "INSERT INTO session_question_record(session_id,question_id,exchange_id,ordinal,created_revision,current_revision)
         VALUES(?1,?2,?3,?4,?5,?5)
         ON CONFLICT(session_id,question_id) DO UPDATE SET current_revision=excluded.current_revision
         WHERE session_question_record.ordinal=excluded.ordinal
           AND session_question_record.exchange_id=excluded.exchange_id
           AND session_question_record.current_revision<excluded.current_revision",
    )?;
    let mut write_revision = transaction.prepare_cached(
        "INSERT INTO session_question_revision(session_id,question_id,revision,payload) VALUES(?1,?2,?3,?4)",
    )?;
    for &position in &state.changed_questions {
        let question = &state.snapshot.questions[position];
        let id = question.id.as_str();
        let updated = update_question.execute(params![
            session_id,
            id,
            question.exchange_id,
            i64::try_from(position)?,
            revision,
        ])?;
        ensure!(updated == 1, "question identity or creation order changed");
        write_revision.execute(params![
            session_id,
            id,
            revision,
            serde_json::to_string(question)?
        ])?;
    }
    Ok(())
}

pub(super) fn save_event_at(
    connection: &Connection,
    session_id: &str,
    state: &QuestionState,
    now_ms: i64,
) -> Result<()> {
    event::save(connection, session_id, state, now_ms)
}

fn query_questions(
    connection: &Connection,
    sql: &str,
    parameters: impl Params,
) -> Result<Vec<QuestionRecord>> {
    let mut statement = connection.prepare_cached(sql)?;
    let mut rows = statement.query(parameters)?;
    let mut questions = Vec::new();
    while let Some(row) = rows.next()? {
        let id: String = row.get(0)?;
        let exchange_id: String = row.get(1)?;
        let question: QuestionRecord = serde_json::from_str(&row.get::<_, String>(2)?)?;
        ensure!(
            question.id.as_str() == id && question.exchange_id == exchange_id,
            "question record disagrees with its stored identity"
        );
        super::validate_question(&question)?;
        questions.push(question);
    }
    Ok(questions)
}

fn validate_format(format_version: u32) -> Result<()> {
    ensure!(
        format_version == FORMAT_VERSION,
        "unsupported question state format {format_version}; expected {FORMAT_VERSION}"
    );
    Ok(())
}

fn decode_revision(revision: i64) -> Result<u64> {
    ensure!(revision > 0, "invalid stored question revision {revision}");
    u64::try_from(revision).context("stored question revision cannot be represented")
}

fn encode_revision(revision: u64) -> Result<i64> {
    ensure!(revision > 0, "question revision must be positive");
    i64::try_from(revision).context("question revision cannot be stored as a SQLite integer")
}
