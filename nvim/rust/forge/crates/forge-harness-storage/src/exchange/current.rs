//! Read admission facts without hydrating a conversation.
use crate::{
    identity::{read_id, read_optional_id},
    state_code::StateCode,
};
use anyhow::Result;
use rusqlite::{Connection, OptionalExtension, params};
use serde::Deserialize;
#[derive(Default, PartialEq)]
pub struct CurrentExchangeState {
    pub latest: Option<AdmissionExchange>,
    pending: Option<String>,
}

#[derive(Clone, Deserialize, PartialEq)]
pub struct AdmissionExchange {
    pub id: String,
    pub state: forge_exchange::ExchangeState,
    pub disposition: forge_exchange::HistoryDisposition,
    pub check_setup: Option<forge_exchange::checks::CheckSetupState>,
    pub created_at_ms: i64,
}

impl CurrentExchangeState {
    /// Capture only the setup hint that may carry into a new ordinary exchange.
    pub fn follow_up_check_setup(&self) -> Option<(forge_exchange::checks::CheckSetupState, i64)> {
        let previous = self.latest.as_ref()?;
        if previous.state == forge_exchange::ExchangeState::Cancelled
            || previous.disposition != forge_exchange::HistoryDisposition::Current
        {
            return None;
        }
        previous
            .check_setup
            .map(|setup| (setup, previous.created_at_ms))
    }
}

pub struct ExchangeFrontier {
    pub id: String,
    pub turn_count: i64,
    pub last_turn: Option<String>,
}

pub fn latest_exchange_frontier(
    connection: &Connection,
    session_id: &str,
) -> Result<Option<ExchangeFrontier>> {
    let record = connection
        .query_row(
            "WITH latest AS (
                 SELECT id FROM exchange
                 WHERE session_id = ?1 AND retracted_at_ms IS NULL
                 ORDER BY opened_at_ms DESC, id DESC LIMIT 1
             ), started AS (
                 SELECT turn.id FROM latest JOIN turn ON turn.exchange_id = latest.id
                 WHERE turn.started_at_ms IS NOT NULL
             )
             SELECT latest.id, (SELECT count(*) FROM started),
                 (SELECT id FROM started ORDER BY id DESC LIMIT 1)
             FROM latest",
            [session_id],
            |row| {
                Ok((
                    read_id(row, 0)?,
                    row.get::<_, i64>(1)?,
                    read_optional_id(row, 2)?,
                ))
            },
        )
        .optional()?;

    Ok(record.map(|(id, turn_count, last_turn)| ExchangeFrontier {
        id,
        turn_count,
        last_turn,
    }))
}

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
/// Identify the next root exchange that needs settlement without loading its history.
pub fn exchange_id_in_state(
    connection: &Connection,
    session_id: &str,
    state: forge_exchange::ExchangeState,
) -> Result<Option<String>> {
    Ok(connection
        .query_row(
            "SELECT id FROM exchange WHERE session_id = ?1 AND state = ?2
                 AND retracted_at_ms IS NULL ORDER BY opened_at_ms, id LIMIT 1",
            params![session_id, StateCode(state)],
            |row| read_id(row, 0),
        )
        .optional()?)
}
pub fn read_current_exchange_state(
    connection: &Connection,
    session_id: &str,
) -> Result<CurrentExchangeState> {
    let latest = connection
        .query_row(
            "SELECT id, state, history_disposition, opened_at_ms,
                    CASE WHEN close_cause IS NOT 'stopped' THEN check_setup END FROM exchange
             WHERE session_id = ?1 AND retracted_at_ms IS NULL
             ORDER BY opened_at_ms DESC, id DESC LIMIT 1",
            [session_id],
            |row| {
                Ok(AdmissionExchange {
                    id: read_id(row, 0)?,
                    state: row.get::<_, StateCode<forge_exchange::ExchangeState>>(1)?.0,
                    disposition: row
                        .get::<_, StateCode<forge_exchange::HistoryDisposition>>(2)?
                        .0,
                    check_setup: super::hydrate::read_check_setup(row, 4)?,
                    created_at_ms: row.get(3)?,
                })
            },
        )
        .optional()?;
    let pending = super::lifecycle::waiting_exchanges(connection, session_id)?.pop();
    Ok(CurrentExchangeState { latest, pending })
}
