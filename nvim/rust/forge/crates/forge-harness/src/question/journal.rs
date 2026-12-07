//! Address current questions and replay responses at committed session revisions.

use anyhow::Result;
use rusqlite::{Connection, Transaction};

use super::{QuestionId, QuestionRecord, QuestionSnapshot, QuestionState};
use crate::storage::event_questions;

mod event;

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
    {
        return event::load_state(connection, session_id);
    }
}

/// Read the full current question list without deserializing delivery or wait metadata.
pub(super) fn snapshot(connection: &Connection, session_id: &str) -> Result<QuestionSnapshot> {
    let transaction = connection.unchecked_transaction()?;
    {
        return event::snapshot(&transaction, session_id);
    }
}

/// Read the continuation gate and runtime facts without opening old resolved questions.
pub(super) fn continuation_state(
    connection: &Connection,
    session_id: &str,
) -> Result<(bool, QuestionState)> {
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

/// Read the live transcript records owned by one exchange in their creation order.
pub(super) fn exchange_questions(
    connection: &Connection,
    session_id: &str,
    exchange_id: &str,
) -> Result<Vec<QuestionRecord>> {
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

/// Read one exact committed request by its session and operation identity.
pub(super) fn operation(
    connection: &Connection,
    session_id: &str,
    operation_id: &str,
) -> Result<Option<OperationReceipt>> {
    return event::operation(connection, session_id, operation_id);
}

/// Reconstruct a response from the question revisions visible when its operation committed.
pub(super) fn replay(
    connection: &Connection,
    session_id: &str,
    revision: u64,
) -> Result<QuestionSnapshot> {
    return event::replay(connection, session_id, revision);
}

/// Get the ordered identities admitted by the creation operation's revision.
pub(super) fn created_questions(
    connection: &Connection,
    session_id: &str,
    exchange_id: &str,
    revision: u64,
) -> Result<Vec<QuestionId>> {
    return event::created_questions(connection, session_id, exchange_id, revision);
}

/// Commit the request identity and its response reference in the question transaction.
pub(super) fn record_operation(
    transaction: &Transaction<'_>,
    session_id: &str,
    operation_id: &str,
    request: &str,
    revision: u64,
) -> Result<()> {
    return event::record_operation(transaction, session_id, operation_id, request, revision);
}

/// Store the new controller head and the question records changed at its revision.
pub(super) fn save(
    transaction: &Connection,
    session_id: &str,
    state: &QuestionState,
) -> Result<()> {
    return event::save(
        transaction,
        session_id,
        state,
        crate::provider::retry::now_ms(),
    );
}

pub(super) fn save_event_at(
    connection: &Connection,
    session_id: &str,
    state: &QuestionState,
    now_ms: i64,
) -> Result<()> {
    event::save(connection, session_id, state, now_ms)
}
