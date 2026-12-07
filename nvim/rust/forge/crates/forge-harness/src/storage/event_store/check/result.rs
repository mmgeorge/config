use anyhow::{Result, ensure};
use rusqlite::{Connection, params};
use serde::Serialize;

use super::ExchangeOwner;

#[derive(Serialize)]
pub(in crate::storage::event_store) struct DeliveryPosition {
    pub(in crate::storage::event_store) source_event_id: i64,
    pub(in crate::storage::event_store) acknowledgement_event_id: i64,
}

/// Retain enough of the accepted result to resolve response dependencies without its body.
pub(in crate::storage::event_store) fn record(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    run_id: &str,
    position: &DeliveryPosition,
    occurred_at_ms: i64,
) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "check result evidence requires a write transaction"
    );
    let details = serde_json::to_string(position)?;
    connection.prepare_cached(
        "INSERT INTO session_event (session_id, exchange_id, item_id, kind, occurred_at_ms, details)
         SELECT ?1, ?2, ?3, 'check_result_delivered', ?4, ?5
         WHERE NOT EXISTS (SELECT 1 FROM session_event WHERE session_id = ?1 AND exchange_id = ?2
             AND item_id = ?3 AND kind = 'check_result_delivered'
             AND CAST(json_extract(details, '$.source_event_id') AS INTEGER) = ?6
             AND CAST(json_extract(details, '$.acknowledgement_event_id') AS INTEGER) = ?7)",
    )?.execute(params![owner.session_id, owner.exchange_id, run_id, occurred_at_ms, details,
        position.source_event_id, position.acknowledgement_event_id])?;
    Ok(())
}

/// Test whether the visible section already contained a complete result before a message.
pub(in crate::storage::event_store) fn precedes_response(
    connection: &Connection,
    opening_event_id: i64,
    run_id: &str,
    section_start: i64,
    message_position: i64,
    cutoff: i64,
) -> Result<bool> {
    Ok(connection
        .prepare_cached(
            "SELECT EXISTS(SELECT 1 FROM session_event AS result
         WHERE exchange_id = (SELECT exchange_id FROM session_event WHERE event_id = ?1)
           AND session_id = (SELECT session_id FROM session_event WHERE event_id = ?1)
           AND item_id = ?2 AND kind = 'check_result_delivered'
           AND CAST(json_extract(details, '$.source_event_id') AS INTEGER) > ?3
           AND CAST(json_extract(details, '$.source_event_id') AS INTEGER) < ?4
           AND CAST(json_extract(details, '$.acknowledgement_event_id') AS INTEGER) <= ?5)",
        )?
        .query_row(
            params![
                opening_event_id,
                run_id,
                section_start,
                message_position,
                cutoff
            ],
            |row| row.get(0),
        )?)
}
