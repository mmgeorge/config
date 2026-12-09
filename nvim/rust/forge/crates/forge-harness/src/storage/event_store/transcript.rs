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
        "SELECT owner.opening_stream_id, saved.opening_text_end_byte,
                saved.response_stream_id, saved.response_text_end_byte
         FROM exchange AS owner JOIN exchange_summary AS saved ON saved.exchange_id = owner.id
         WHERE owner.session_id = ?1 AND owner.history_disposition = ?2 AND owner.retracted_at_ms IS NULL
         ORDER BY owner.opened_at_ms, owner.id",
    )?;
    let mut rows = statement.query(params![session_id, StateCode(HistoryDisposition::Current)])?;
    let mut lines = Vec::new();
    while let Some(row) = rows.next()? {
        let opening_stream: Option<String> = row.get(0)?;
        let opening_end: Option<usize> = row.get(1)?;
        let response_stream: Option<String> = row.get(2)?;
        let response_end: Option<usize> = row.get(3)?;
        if let Some((stream, end)) = opening_stream.zip(opening_end) {
            append_text(connection, &mut lines, "User", &stream, end)?;
        }
        if let Some((stream, end)) = response_stream.zip(response_end) {
            append_text(connection, &mut lines, "Assistant", &stream, end)?;
        }
    }
    Ok(lines)
}

fn recap_lines(connection: &Connection, session_id: &str) -> Result<Vec<String>> {
    let mut exchanges = connection.prepare_cached(
        "SELECT owner.id,
                CASE WHEN owner.opening_kind IN (?3, ?4) THEN owner.opening_stream_id END,
                saved.opening_text_end_byte, saved.response_stream_id,
                saved.response_at_ms, saved.response_text_end_byte
         FROM exchange AS owner LEFT JOIN exchange_summary AS saved ON saved.exchange_id = owner.id
         WHERE owner.session_id = ?1 AND owner.history_disposition = ?2 AND owner.retracted_at_ms IS NULL
         ORDER BY owner.opened_at_ms, owner.id",
    )?;
    let mut responses = connection.prepare_cached(
        "SELECT stream_id, text_end_byte, display_at_ms, id
         FROM exchange_text
         WHERE exchange_id = ?1 AND kind = ?2 AND stream_id IS NOT ?3
         UNION ALL
         SELECT ?3, ?5, ?4, NULL WHERE ?3 IS NOT NULL
         ORDER BY display_at_ms, id NULLS LAST",
    )?;

    let mut exchanges = exchanges.query(params![
        session_id,
        StateCode(HistoryDisposition::Current),
        StateCode(OpeningKind::User),
        StateCode(OpeningKind::Delegated),
    ])?;
    let mut lines = Vec::new();
    while let Some(exchange) = exchanges.next()? {
        let exchange_id: i64 = exchange.get(0)?;
        let opening_stream: Option<String> = exchange.get(1)?;
        let opening_end: Option<usize> = exchange.get(2)?;
        if let Some(stream) = opening_stream {
            // An unfinished exchange does not have a summary, but its opening stream is immutable.
            append_text(
                connection,
                &mut lines,
                "User",
                &stream,
                opening_end.unwrap_or(usize::MAX),
            )?;
        }
        let response_stream: Option<String> = exchange.get(3)?;
        let response_at: Option<i64> = exchange.get(4)?;
        let response_end: Option<usize> = exchange.get(5)?;
        let mut responses = responses.query(params![
            exchange_id,
            StateCode(TextKind::EarlierAnswer),
            response_stream,
            response_at,
            response_end,
        ])?;
        while let Some(response) = responses.next()? {
            let stream: String = response.get(0)?;
            append_text(
                connection,
                &mut lines,
                "Assistant",
                &stream,
                response.get(1)?,
            )?;
        }
    }
    Ok(lines)
}

fn append_text(
    connection: &Connection,
    lines: &mut Vec<String>,
    role: &str,
    stream: &str,
    byte_end: usize,
) -> Result<()> {
    if byte_end != 0 {
        let bytes = super::content::read_bytes(connection, stream, 0, byte_end)?.content;
        let text = String::from_utf8(bytes)?;
        if !text.trim().is_empty() {
            lines.push(format!("{role}: {text}"));
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests;
