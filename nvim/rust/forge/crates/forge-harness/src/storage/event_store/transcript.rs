use anyhow::Result;
use rusqlite::{Connection, params};

use super::{
    activity::TextKind,
    state_code::{OpeningKind, StateCode},
};
use crate::exchange::HistoryDisposition;

impl crate::storage::SqliteStore {
    /// Read opening prompts and selected responses from this session's saved summaries.
    pub(crate) fn indexed_session_name_lines(&self, session_id: &str) -> Result<Vec<String>> {
        self.read_snapshot(|| session_name_lines(&self.connection, session_id))
    }

    /// Read opening prompts and committed responses from this session's visible exchanges.
    pub(crate) fn indexed_recap_lines(&self, session_id: &str) -> Result<Vec<String>> {
        self.read_snapshot(|| recap_lines(&self.connection, session_id))
    }
}

fn session_name_lines(connection: &Connection, session_id: &str) -> Result<Vec<String>> {
    let mut statement = connection.prepare_cached(
        "SELECT substr(CAST(owner.opening_text AS BLOB), 1, saved.opening_text_end_byte),
                substr(CAST(response.body AS BLOB), 1, saved.response_text_end_byte)
         FROM exchange AS owner JOIN exchange_summary AS saved ON saved.exchange_id = owner.id
         LEFT JOIN exchange_text AS response ON response.exchange_id = owner.id
             AND response.stream_id = saved.response_stream_id AND response.body IS NOT NULL
         WHERE owner.session_id = ?1 AND owner.history_disposition = ?2 AND owner.retracted_at_ms IS NULL
         ORDER BY owner.opened_at_ms, owner.id",
    )?;
    let mut rows = statement.query(params![session_id, StateCode(HistoryDisposition::Current)])?;
    let mut lines = Vec::new();
    while let Some(row) = rows.next()? {
        append_text(&mut lines, "User", row.get(0)?)?;
        append_text(&mut lines, "Assistant", row.get(1)?)?;
    }
    Ok(lines)
}

fn recap_lines(connection: &Connection, session_id: &str) -> Result<Vec<String>> {
    let mut exchanges = connection.prepare_cached(
        "SELECT owner.id,
                CASE WHEN owner.opening_kind IN (?3, ?4) THEN substr(
                    CAST(owner.opening_text AS BLOB), 1, coalesce(saved.opening_text_end_byte,
                        length(CAST(owner.opening_text AS BLOB)))) END,
                saved.response_stream_id, saved.response_at_ms, saved.response_text_end_byte
         FROM exchange AS owner LEFT JOIN exchange_summary AS saved ON saved.exchange_id = owner.id
         WHERE owner.session_id = ?1 AND owner.history_disposition = ?2 AND owner.retracted_at_ms IS NULL
         ORDER BY owner.opened_at_ms, owner.id",
    )?;
    let mut responses = connection.prepare_cached(
        "SELECT CAST(body AS BLOB), display_at_ms, id
         FROM exchange_text
         WHERE exchange_id = ?1 AND kind = ?2 AND stream_id IS NOT ?3 AND body IS NOT NULL
         UNION ALL
         SELECT substr(CAST(body AS BLOB), 1, ?5), ?4, NULL
         FROM exchange_text WHERE exchange_id = ?1 AND stream_id = ?3 AND body IS NOT NULL
         ORDER BY 2, 3 NULLS LAST",
    )?;

    let mut exchanges = exchanges.query(params![
        session_id,
        StateCode(HistoryDisposition::Current),
        StateCode(OpeningKind::User),
        StateCode(OpeningKind::Delegated),
    ])?;
    let mut lines = Vec::new();
    while let Some(exchange) = exchanges.next()? {
        append_text(&mut lines, "User", exchange.get(1)?)?;
        let mut responses = responses.query(params![
            exchange.get::<_, i64>(0)?,
            StateCode(TextKind::EarlierAnswer),
            exchange.get::<_, Option<String>>(2)?,
            exchange.get::<_, Option<i64>>(3)?,
            exchange.get::<_, Option<usize>>(4)?,
        ])?;
        while let Some(response) = responses.next()? {
            append_text(&mut lines, "Assistant", response.get(0)?)?;
        }
    }
    Ok(lines)
}

fn append_text(lines: &mut Vec<String>, role: &str, bytes: Option<Vec<u8>>) -> Result<()> {
    if let Some(bytes) = bytes {
        let text = String::from_utf8(bytes)?;
        if !text.trim().is_empty() {
            lines.push(format!("{role}: {text}"));
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests;
