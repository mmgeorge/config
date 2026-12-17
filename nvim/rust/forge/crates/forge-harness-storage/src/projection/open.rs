//! Project retained openings that have no settled exchange result.

use super::exchange::{
    HAS_VISIBLE_CHILD, OPENING_COLUMNS, OpeningRecord, VISIBLE_OPENINGS, read_opening,
};
use crate::{Result, state_code::StateCode};
use forge_exchange::ExchangeState;
use rusqlite::{Connection, params};

/// Retain only the saved facts needed to show a visible unfinished exchange.
pub struct UnfinishedExchange {
    pub exchange_id: i64,
    pub opening: OpeningRecord,
    pub state: ExchangeState,
    pub opening_text_end_byte: Option<u64>,
    pub opening_access_label: Option<String>,
    pub elapsed_ms: Option<u64>,
    pub tool_success_count: usize,
    pub tool_denial_count: usize,
    pub tool_count: usize,
    pub thinking_has_detail: bool,
}

/// Read every visible unfinished opening, or just the one explicitly addressed.
pub fn unfinished_exchanges(
    connection: &Connection,
    session_id: &str,
    exchange_id: Option<i64>,
) -> Result<Vec<UnfinishedExchange>> {
    let sql = format!(
        "SELECT {OPENING_COLUMNS}, {HAS_VISIBLE_CHILD} AS has_agents, owner.id,
                owner.opening_text_end_byte, owner.opening_access_label,
                coalesce(owner.close_cause = 'stopped', 0) AS stopped,
                max(owner.observed_elapsed_ms, coalesce((
                    SELECT sum(observed_duration_ms) FROM turn WHERE exchange_id = owner.id
                ), 0)) AS elapsed_ms,
                (SELECT count(*) FROM tool_call WHERE exchange_id = owner.id AND outcome = 0)
                    AS tool_success_count,
                (SELECT count(*) FROM tool_call WHERE exchange_id = owner.id AND outcome = 2)
                    AS tool_denial_count,
                (SELECT count(*) FROM tool_call WHERE exchange_id = owner.id) AS tool_count,
                EXISTS(SELECT 1 FROM tool_call WHERE exchange_id = owner.id)
                 OR EXISTS(SELECT 1 FROM skill_read WHERE exchange_id = owner.id)
                 OR EXISTS(SELECT 1 FROM instruction_read WHERE exchange_id = owner.id)
                 OR EXISTS(SELECT 1 FROM exchange_text WHERE exchange_id = owner.id
                           AND kind IS NOT NULL AND text_end_byte > 0)
                 OR EXISTS(SELECT 1 FROM steer WHERE exchange_id = owner.id)
                 OR EXISTS(SELECT 1 FROM compaction WHERE exchange_id = owner.id
                           AND visible = 1 AND state <> 0)
                 OR {HAS_VISIBLE_CHILD} AS thinking_has_detail
         FROM exchange AS owner {VISIBLE_OPENINGS}
         AND owner.closed_at_ms IS NULL AND owner.state IN (?2, ?3, ?4)
         AND {address}",
        address = if exchange_id.is_some() { "owner.id = ?5" } else { "?5 IS NULL" },
    );
    let mut statement = connection.prepare_cached(&sql)?;
    let mut rows = statement.query(params![
        session_id,
        StateCode(ExchangeState::Queued),
        StateCode(ExchangeState::Running),
        StateCode(ExchangeState::Finalizing),
        exchange_id,
    ])?;
    let mut exchanges = Vec::new();
    while let Some(row) = rows.next()? {
        exchanges.push(UnfinishedExchange {
            exchange_id: row.get("id")?,
            opening: OpeningRecord {
                session_id: session_id.to_owned(),
                opened_at_ms: row.get("opened_at_ms")?,
                opening: read_opening(row)?,
                opening_stream_id: row.get("opening_stream_id")?,
                has_agents: row.get("has_agents")?,
                failure: None,
            },
            state: detached_state(row.get("stopped")?),
            opening_text_end_byte: row.get("opening_text_end_byte")?,
            opening_access_label: row.get("opening_access_label")?,
            elapsed_ms: row.get("elapsed_ms")?,
            tool_success_count: row.get("tool_success_count")?,
            tool_denial_count: row.get("tool_denial_count")?,
            tool_count: row.get("tool_count")?,
            thinking_has_detail: row.get("thinking_has_detail")?,
        });
    }
    Ok(exchanges)
}

pub(super) fn detached_state(stopped: bool) -> ExchangeState {
    if stopped {
        ExchangeState::Cancelled
    } else {
        ExchangeState::Interrupted
    }
}
