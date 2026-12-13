//! Persist command receipts in the transaction that owns each terminal effect.
use crate::{Result};
use crate::ensure;
use rusqlite::{Connection, OptionalExtension, params};
use serde::{Deserialize, Serialize};
/// Persist whether recorded terminal intent still waits or reached a definite disposition.
#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
#[serde(tag = "state", rename_all = "snake_case")]
pub enum TerminalDisposition<T> {
    /// The owning invocation has not committed or rejected this request.
    Pending,
    /// The task transition committed atomically with its replay result.
    Committed { result: T },
    /// A definite failure or superseding control prevents later advancement.
    Rejected { reason: String },
}

/// Commit this receipt in the same SQL transaction as its task transition.
pub struct TerminalCommit<T> {
    pub id: String,
    pub result: T,
}

pub fn committed_plan_acceptance(
    connection: &Connection,
    session: &str,
    key: &str,
) -> Result<Option<String>> {
    let id: Option<String> = connection
        .query_row(
            "SELECT command_id FROM command_receipt
             WHERE session_id = ?1 AND acceptance_key = ?2 AND state = 'committed'",
            params![session, key],
            |row| row.get(0),
        )
        .optional()?;

    Ok(id)
}
/// Read the original owners of commands that still require a disposition.
pub fn pending_terminal_requests(
    connection: &Connection,
    session: &str,
) -> Result<Vec<(String, Option<String>)>> {
    let mut query = connection.prepare_cached(
        "SELECT command_id, task_id FROM command_receipt
             WHERE session_id = ?1 AND state = 'pending' AND json_type(request_json) IS NOT NULL
             ORDER BY command_id",
    )?;
    Ok(query
        .query_map([session], |row| Ok((row.get(0)?, row.get(1)?)))?
        .collect::<rusqlite::Result<Vec<_>>>()?)
}

pub fn reject(
    transaction: &rusqlite::Transaction<'_>,
    session: &str,
    id: &str,
    reason: &str,
) -> Result<bool> {
    let changed = transaction.execute(
        "UPDATE command_receipt SET state = 'rejected', error = ?3
             WHERE session_id = ?1 AND command_id = ?2 AND state = 'pending'",
        params![session, id, reason],
    )?;

    Ok(changed != 0)
}

/// Preserve the first receipt and reject an attempt to reuse it for another task or request.
pub fn record(
    transaction: &rusqlite::Transaction<'_>,
    session: &str,
    id: &str,
    task: Option<&str>,
    intent: &str,
    acceptance: Option<&str>,
) -> Result<bool> {
    let inserted = transaction.execute(
            "INSERT INTO command_receipt (session_id, command_id, task_id, request_json, state, acceptance_key)
             VALUES (?1, ?2, ?3, ?4, 'pending', ?5)
             ON CONFLICT(session_id, command_id) DO NOTHING",
            params![session, id, task, intent, acceptance],
        )?;
    if inserted == 0 {
        let matches: bool = transaction.query_row(
            "SELECT task_id IS ?3 AND request_json = ?4 AND acceptance_key IS ?5
                 FROM command_receipt WHERE session_id = ?1 AND command_id = ?2",
            params![session, id, task, intent, acceptance],
            |row| row.get(0),
        )?;
        ensure!(
            matches,
            "terminal request identity was reused with different intent"
        );
    }
    Ok(inserted == 1)
}

/// Return a changed disposition only when this transaction committed the first result.
pub fn commit<T: Serialize + serde::de::DeserializeOwned + PartialEq>(
    transaction: &rusqlite::Transaction<'_>,
    session: &str,
    receipt: TerminalCommit<T>,
) -> Result<Option<(String, TerminalDisposition<T>)>> {
    let result = serde_json::to_string(&receipt.result)?;
    let changed = transaction.execute(
        "UPDATE command_receipt SET state = 'committed', result_json = ?3
         WHERE session_id = ?1 AND command_id = ?2 AND state = 'pending'",
        params![session, receipt.id, result],
    )?;
    let next = TerminalDisposition::Committed {
        result: receipt.result,
    };
    if changed == 1 {
        return Ok(Some((receipt.id, next)));
    }
    ensure!(
        disposition::<T>(transaction, session, &receipt.id)?.as_ref() == Some(&next),
        "terminal request is no longer pending"
    );
    Ok(None)
}

pub fn disposition<T: serde::de::DeserializeOwned>(
    connection: &rusqlite::Connection,
    session: &str,
    id: &str,
) -> Result<Option<TerminalDisposition<T>>> {
    let row = connection
        .query_row(
            "SELECT state, result_json, error FROM command_receipt
         WHERE session_id = ?1 AND command_id = ?2",
            params![session, id],
            |row| {
                Ok((
                    row.get::<_, String>(0)?,
                    row.get::<_, Option<String>>(1)?,
                    row.get::<_, Option<String>>(2)?,
                ))
            },
        )
        .optional()?;
    row.map(
        |(state, result, error)| match (state.as_str(), result, error) {
            ("pending", None, None) => Ok(TerminalDisposition::Pending),
            ("committed", Some(result), None) => Ok(TerminalDisposition::Committed {
                result: serde_json::from_str(&result)?,
            }),
            ("rejected", None, Some(reason)) => Ok(TerminalDisposition::Rejected { reason }),
            _ => crate::bail!("invalid stored terminal disposition {state}"),
        },
    )
    .transpose()
}
