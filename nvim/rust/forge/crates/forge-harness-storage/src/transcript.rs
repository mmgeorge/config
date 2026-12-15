use crate::{Context, Result};
use rusqlite::{Connection, params};

use super::{
    activity::TextKind,
    state_code::{OpeningKind, StateCode},
};
use forge_exchange::HistoryDisposition;

#[derive(Clone, Copy)]
pub enum Role {
    User,
    Assistant,
}

/// Visit the inherited conversation and visible local exchanges, including an open prompt.
pub fn session_name_lines(
    connection: &Connection,
    session_id: &str,
    mut append: impl FnMut(Role, &str),
) -> Result<()> {
    for (owner, exchange_id) in crate::fork_lineage::inherited_exchanges(connection, session_id)? {
        crate::continuation::conversation_lines(connection, &owner, exchange_id, &mut append)?;
    }
    let mut local = connection.prepare_cached(
        "SELECT id FROM exchange WHERE session_id = ?1 AND assigning_exchange_id IS NULL
         AND history_disposition = ?2 AND retracted_at_ms IS NULL ORDER BY opened_at_ms, id",
    )?;
    let mut rows = local.query(params![session_id, StateCode(HistoryDisposition::Current)])?;
    while let Some(row) = rows.next()? {
        crate::continuation::conversation_lines(connection, session_id, row.get(0)?, &mut append)?;
    }
    Ok(())
}

/// Read only the first visible local prompt. Fail if it was removed or replaced.
pub fn opening_prompt(
    connection: &Connection,
    session_id: &str,
    exchange_id: &str,
) -> Result<String> {
    let (id, text): (i64, Option<String>) = connection.query_row(
        "SELECT id, CASE WHEN opening_kind = ?3 THEN opening_task_title ELSE opening_text END
         FROM exchange WHERE session_id = ?1
         AND assigning_exchange_id IS NULL AND history_disposition = ?2 AND retracted_at_ms IS NULL
         ORDER BY opened_at_ms, id LIMIT 1",
        params![
            session_id,
            StateCode(HistoryDisposition::Current),
            StateCode(OpeningKind::TaskStarted)
        ],
        |row| Ok((row.get(0)?, row.get(1)?)),
    )?;
    crate::ensure!(
        id.to_string() == exchange_id,
        "The first prompt has changed"
    );
    text.filter(|text| !text.trim().is_empty())
        .context("There is no opening prompt to name yet")
}

pub fn recap_lines(
    connection: &Connection,
    session_id: &str,
    mut append: impl FnMut(Role, Option<Vec<u8>>) -> Result<()>,
) -> Result<()> {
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

    while let Some(exchange) = exchanges.next()? {
        append(Role::User, exchange.get(1)?)?;
        let mut responses = responses.query(params![
            exchange.get::<_, i64>(0)?,
            StateCode(TextKind::EarlierAnswer),
            exchange.get::<_, Option<String>>(2)?,
            exchange.get::<_, Option<i64>>(3)?,
            exchange.get::<_, Option<usize>>(4)?,
        ])?;
        while let Some(response) = responses.next()? {
            append(Role::Assistant, response.get(0)?)?;
        }
    }
    Ok(())
}
