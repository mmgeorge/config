//! Load a partial exchange at its committed opening and response boundaries.
use super::exchange::VISIBLE_OPENINGS;
use crate::state_code::StateCode;
use anyhow::Result;
use forge_exchange::ExchangeState;
use rusqlite::{Connection, OptionalExtension, params};

/// Pin a visible response in a partial exchange at a turn boundary.
#[derive(Debug)]
pub struct SavedResponse {
    pub stream_id: String,
    pub text_end_byte: u64,
    pub at_ms: i64,
}

/// A visible, unclosed exchange with its last committed clock reading and close evidence.
pub struct UnfinishedExchange {
    pub exchange_id: i64,
    pub state: ExchangeState,
    pub opening_text_end_byte: Option<u64>,
    pub opening_access_label: Option<String>,
    pub observation: Observation,
}

/// Decode only the evidence appropriate for a live owner or a detached preview.
pub enum Observation {
    Recorded {
        elapsed_ms: Option<u64>,
    },
    Detached {
        close_intent: Option<String>,
        stopped: bool,
    },
}

/// Select the newest visible unclosed exchange or the exact addressed one.
pub fn unfinished_exchange(
    connection: &Connection,
    session_id: &str,
    exchange_id: Option<i64>,
    recorded: bool,
) -> Result<Option<UnfinishedExchange>> {
    let sql = format!(
        "SELECT owner.id, owner.state,
                owner.opening_text_end_byte, owner.observed_elapsed_ms, owner.opening_access_label,
                owner.close_intent_json, coalesce(owner.close_cause = 'stopped', 0)
         FROM exchange AS owner {VISIBLE_OPENINGS}
         AND owner.closed_at_ms IS NULL AND owner.state IN (?2, ?3, ?4)
         AND (?5 IS NULL OR owner.id = ?5)
         ORDER BY owner.opened_at_ms DESC, owner.id DESC LIMIT 1"
    );
    let mut statement = connection.prepare_cached(&sql)?;
    let mut rows = statement.query(params![
        session_id,
        StateCode(ExchangeState::Queued),
        StateCode(ExchangeState::Running),
        StateCode(ExchangeState::Finalizing),
        exchange_id,
    ])?;
    let Some(row) = rows.next()? else {
        return Ok(None);
    };
    let exchange_id = row.get(0)?;
    let StateCode(state) = row.get::<_, StateCode<ExchangeState>>(1)?;

    Ok(Some(UnfinishedExchange {
        exchange_id,
        state,
        opening_text_end_byte: row
            .get::<_, Option<i64>>(2)?
            .map(u64::try_from)
            .transpose()?,
        opening_access_label: row.get(4)?,
        observation: if recorded {
            Observation::Recorded {
                elapsed_ms: row.get(3)?,
            }
        } else {
            Observation::Detached {
                close_intent: row.get(5)?,
                stopped: row.get(6)?,
            }
        },
    }))
}

/// Count successes, denials and all calls for the addressed exchange.
pub fn tool_counts(connection: &Connection, exchange_id: i64) -> Result<(i64, i64, i64)> {
    let tools = connection.query_row(
        "SELECT coalesce(sum(outcome = 0), 0), coalesce(sum(outcome = 2), 0), count(*)
         FROM tool_call WHERE exchange_id = ?1",
        [exchange_id],
        |row| {
            Ok((
                row.get::<_, i64>(0)?,
                row.get::<_, i64>(1)?,
                row.get::<_, i64>(2)?,
            ))
        },
    )?;

    Ok(tools)
}

pub fn last_saved_response(
    connection: &Connection,
    exchange_id: i64,
) -> Result<Option<SavedResponse>> {
    Ok(connection
        .query_row(
            "SELECT stream_id, text_end_byte, display_at_ms FROM exchange_text
         WHERE exchange_id = ?1 AND kind = 1 AND state = 1 AND text_end_byte > 0
         ORDER BY display_at_ms DESC, id DESC LIMIT 1",
            [exchange_id],
            |row| {
                Ok(SavedResponse {
                    stream_id: row.get(0)?,
                    text_end_byte: row.get(1)?,
                    at_ms: row.get(2)?,
                })
            },
        )
        .optional()?)
}
