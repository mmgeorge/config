//! Read admission facts without loading a conversation.
use crate::Result;
use crate::{identity::read_id, state_code::StateCode};
use rusqlite::{Connection, OptionalExtension};

/// Check automatic naming eligibility without loading root content or output.
pub fn has_current_root_exchange(connection: &Connection, session_id: &str) -> Result<bool> {
    Ok(connection.query_row(
        "SELECT EXISTS (
                    SELECT 1 FROM exchange WHERE session_id = ?1 AND history_disposition = 0
                    AND retracted_at_ms IS NULL
                 )",
        [session_id],
        |row| row.get(0),
    )?)
}

pub fn latest_exchange_id(connection: &Connection, session_id: &str) -> Result<Option<String>> {
    let id: Option<String> = connection
        .query_row(
            "SELECT id FROM exchange WHERE session_id = ?1 AND retracted_at_ms IS NULL
                     ORDER BY opened_at_ms DESC, id DESC LIMIT 1",
            [session_id],
            |row| read_id(row, 0),
        )
        .optional()?;

    Ok(id)
}

/// Read the latest check setup eligible to carry into an ordinary exchange.
pub fn follow_up_check_setup(
    connection: &Connection,
    session_id: &str,
) -> Result<Option<(forge_exchange::checks::CheckSetupState, i64)>> {
    let latest = connection
        .query_row(
            "SELECT id, state, history_disposition, opened_at_ms,
                    CASE WHEN close_cause IS NOT 'stopped' THEN check_setup END FROM exchange
             WHERE session_id = ?1 AND retracted_at_ms IS NULL
             ORDER BY opened_at_ms DESC, id DESC LIMIT 1",
            [session_id],
            |row| {
                read_id(row, 0)?;
                let state = row.get::<_, StateCode<forge_exchange::ExchangeState>>(1)?.0;
                let disposition = row
                    .get::<_, StateCode<forge_exchange::HistoryDisposition>>(2)?
                    .0;
                let opened_at_ms = row.get(3)?;
                let setup = super::hydrate::read_check_setup(row, 4)?;
                if state == forge_exchange::ExchangeState::Cancelled
                    || disposition != forge_exchange::HistoryDisposition::Current
                {
                    return Ok(None);
                }
                Ok(setup.map(|setup| (setup, opened_at_ms)))
            },
        )
        .optional()?;
    Ok(latest.flatten())
}
