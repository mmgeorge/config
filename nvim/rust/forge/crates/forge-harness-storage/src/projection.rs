//! Read display rows and pinned text ranges in the caller's history snapshot.
use crate::{activity::DisplayOrder, content, fork_lineage};
use anyhow::{Result, ensure};
use rusqlite::{Connection, OptionalExtension, params};
use std::{collections::HashMap, sync::Arc};

pub mod exchange;
pub mod open;

/// Pin a body to the byte extent visible to the requesting transcript.
pub struct Body<'entry> {
    pub stream_id: &'entry str,
    pub byte_end: Option<usize>,
}

impl Body<'_> {
    /// Read up to `limit` bytes inside the event's visible body extent.
    ///
    /// The caller owns the read snapshot. Invalid offsets and zero limits fail.
    /// Byte boundaries can split UTF-8 sequences.
    pub fn read(
        &self,
        connection: &Connection,
        offset: usize,
        limit: usize,
    ) -> Result<content::ContentPage<Vec<u8>>> {
        ensure!(limit > 0, "body page limit must be greater than zero");
        let Some(byte_end) = self.byte_end else {
            return content::read_bytes(connection, self.stream_id, offset, limit);
        };
        ensure!(offset <= byte_end, "body offset exceeds its visible extent");
        let count = limit.min(byte_end - offset);
        if count == 0 {
            return Ok(content::ContentPage {
                content: Vec::new(),
                total: byte_end,
                next_offset: None,
            });
        }
        let mut page = content::read_bytes(connection, self.stream_id, offset, count)?;
        ensure!(
            page.total >= byte_end,
            "body extent exceeds its committed stream"
        );
        page.total = byte_end;
        page.next_offset = (offset + count < byte_end).then_some(offset + count);
        Ok(page)
    }
}

pub type TextPrefixBatch<'source> = HashMap<(&'source str, u64), Arc<[u8]>>;

/// Read the unique opening and reply prefixes in one statement.
pub fn text_prefixes<'source>(
    connection: &Connection,
    ranges: Vec<(&'source str, u64, bool)>,
    page_bytes: usize,
) -> Result<TextPrefixBatch<'source>> {
    if ranges.is_empty() {
        return Ok(HashMap::new());
    }
    let mut prefixes = vec![Vec::new(); ranges.len()];
    let mut statement = connection.prepare_cached(
        "WITH requested AS (
             SELECT CAST(key AS INTEGER) AS request_id,
                    json_extract(value, '$[0]') AS body_id,
                    json_extract(value, '$[1]') AS byte_end,
                    json_extract(value, '$[2]') AS is_opening
             FROM json_each(?1)
         )
         SELECT request_id,
                substr(CAST(coalesce(opening.opening_text, response.body) AS BLOB),
                    1, min(byte_end, ?2)),
                length(CAST(coalesce(opening.opening_text, response.body) AS BLOB))
         FROM requested
         LEFT JOIN exchange AS opening ON requested.is_opening
             AND opening.opening_stream_id = requested.body_id AND opening.opening_text IS NOT NULL
         LEFT JOIN exchange_text AS response ON NOT requested.is_opening
             AND response.stream_id = requested.body_id AND response.body IS NOT NULL",
    )?;
    let mut rows = statement.query(params![serde_json::to_string(&ranges)?, page_bytes])?;
    while let Some(row) = rows.next()? {
        let request: usize = row.get(0)?;
        let extent = row.get::<_, Option<u64>>(2)?.unwrap_or_default();
        let (body_id, end, _) = ranges[request];
        ensure!(end <= extent, "saved body {body_id} is incomplete");
        prefixes[request] = row.get::<_, Option<Vec<u8>>>(1)?.unwrap_or_default();
    }
    for ((stream, end, _), prefix) in ranges.iter().zip(&prefixes) {
        ensure!(
            prefix.len() == usize::try_from(*end)?.min(page_bytes),
            "saved text prefix for {stream} is incomplete"
        );
    }
    Ok(ranges
        .into_iter()
        .map(|(body_id, end, _)| (body_id, end))
        .zip(prefixes.into_iter().map(Arc::from))
        .collect())
}

/// Get the saved tool identity for its exact owner and provider item.
pub fn indexed_tool_opening(
    connection: &Connection,
    session_id: &str,
    address: &forge_exchange::turn::ToolAddress,
) -> Result<Option<i64>> {
    let scope = &address.turn.scope;
    let exchange_id = scope.exchange_id.as_str().parse::<i64>()?;
    let turn_id = scope.turn_id.as_str().parse::<i64>()?;
    Ok(connection.query_row(
            "SELECT tool.id FROM tool_call AS tool JOIN exchange AS owner ON owner.id = tool.exchange_id
             WHERE owner.session_id = ?1 AND tool.exchange_id = ?2 AND tool.turn_id = ?3 AND tool.item_id = ?4",
            params![session_id, exchange_id, turn_id, address.item_id.as_str()],
            |row| row.get(0),
        ).optional()?)
}

/// Read the workspace and provider needed to resolve a saved preview's display settings.
pub fn indexed_preview_scope(
    connection: &Connection,
    session_id: &str,
) -> Result<Option<(String, String)>> {
    Ok(connection
        .query_row(
            "SELECT workspace_path, provider FROM session WHERE id = ?1 AND deleted = 0",
            [session_id],
            |row| Ok((row.get(0)?, row.get(1)?)),
        )
        .optional()?)
}

/// Check whether a saved exchange needs a separator before its opening.
pub fn has_preceding_entry(
    connection: &Connection,
    session_id: &str,
    inherited_ids: &[i64],
    opening: DisplayOrder,
) -> Result<bool> {
    Ok(connection.query_row(
        "SELECT EXISTS(SELECT 1 FROM exchange
                       WHERE session_id = ?1 AND (opened_at_ms, id) < (?2, ?3)
                         AND history_disposition = 0 AND retracted_at_ms IS NULL)
             OR EXISTS(SELECT 1 FROM exchange
                       WHERE id IN (SELECT value FROM json_each(?4))
                         AND (opened_at_ms, id) < (?2, ?3))
             OR EXISTS(SELECT 1 FROM notice
                       WHERE session_id = ?1 AND exchange_id IS NULL
                         AND display_at_ms < ?2 AND kind NOT IN (0, 1, 2, 18, 19, 20)
                         AND retired_at_ms IS NULL)
             OR EXISTS(SELECT 1 FROM compaction
                       WHERE session_id = ?1 AND exchange_id IS NULL
                         AND display_at_ms < ?2 AND visible = 1 AND state IN (1, 2, 3))",
        params![
            session_id,
            opening.0,
            opening.2,
            serde_json::to_string(inherited_ids)?
        ],
        |row| row.get(0),
    )?)
}

/// Only exchange-owned, inherited rows may be opened through their source session.
pub enum InheritedRow {
    Notice,
    Compaction,
}

pub fn inherited_row_exchange(
    connection: &Connection,
    session_id: &str,
    kind: InheritedRow,
    row_id: i64,
) -> Result<Option<i64>> {
    let owner_query = match kind {
        InheritedRow::Notice => "SELECT exchange_id FROM notice WHERE id = ?1",
        InheritedRow::Compaction => "SELECT exchange_id FROM compaction WHERE id = ?1",
    };
    let owner = connection
        .prepare_cached(owner_query)?
        .query_row([row_id], |row| row.get::<_, Option<i64>>(0))
        .optional()?
        .flatten();
    let Some(exchange_id) = owner else {
        return Ok(None);
    };
    let inherited_ids = fork_lineage::inherited_exchange_ids(connection, session_id)?;
    Ok(inherited_ids.contains(&exchange_id).then_some(exchange_id))
}

/// Distinguish an invisible exchange from a visible opening without a question set.
pub fn opening_question(
    connection: &Connection,
    viewing_session: &str,
    exchange_id: i64,
) -> Result<Option<Option<String>>> {
    let local = connection
        .query_row(
            "SELECT target.question_set_id FROM exchange AS owner
         LEFT JOIN question AS target ON target.id = owner.opening_question_id
         WHERE owner.id = ?1 AND owner.session_id = ?2
           AND owner.history_disposition = 0 AND owner.retracted_at_ms IS NULL",
            params![exchange_id, viewing_session],
            |row| row.get::<_, Option<String>>(0),
        )
        .optional()?;

    Ok(local)
}

/// Validate a standalone compaction's session and lack of exchange ownership.
pub fn standalone_compaction(connection: &Connection, session_id: &str, id: i64) -> Result<bool> {
    let standalone = connection
        .query_row(
            "SELECT exchange_id IS NULL FROM compaction WHERE id = ?1 AND session_id = ?2",
            params![id, session_id],
            |row| row.get::<_, bool>(0),
        )
        .optional()?;

    Ok(standalone == Some(true))
}

/// Get the source session for the addressed exchange's retained checks.
pub fn source_session(connection: &Connection, exchange_id: i64) -> Result<String> {
    let source_session_id: String = connection.query_row(
        "SELECT session_id FROM exchange WHERE id = ?1",
        [exchange_id],
        |row| row.get(0),
    )?;

    Ok(source_session_id)
}

/// Read the stream identity and pinned extent for opening-version checks.
pub fn opening_version(
    connection: &Connection,
    exchange_id: i64,
) -> Result<Option<(Option<String>, Option<i64>)>> {
    let source: Option<(Option<String>, Option<i64>)> = connection
        .query_row(
            "SELECT opening_stream_id, opening_text_end_byte FROM exchange WHERE id = ?1",
            [exchange_id],
            |row| Ok((row.get(0)?, row.get(1)?)),
        )
        .optional()?;

    Ok(source)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::exchange_summary::record::CompletedExchangeSummary;
    use forge_exchange::ExchangeOutcome;

    /// The source body may extend beyond a fork's visible prefix, even inside a page.
    #[test]
    fn saved_opening_requires_visibility_and_keeps_its_pinned_extent() -> Result<()> {
        #[expect(
            clippy::disallowed_methods,
            reason = "read a disposable projection snapshot without a live history owner"
        )]
        let mut connection = Connection::open_in_memory()?;
        connection.execute_batch(include_str!("schema.sql"))?;
        let snapshot = connection.transaction()?;
        crate::tests::seed_session(&snapshot, "source")?;
        crate::tests::seed_session(&snapshot, "fork")?;
        snapshot.execute(
            "INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind, closed_at_ms,
                                   opening_stream_id, opening_text, opening_text_end_byte)
             VALUES (1, 'source', 3, 1, 0, 5, 'opening', ?1, ?2)",
            params!["aébound", "aébound".len()],
        )?;
        let mut summary = CompletedExchangeSummary::new(1, ExchangeOutcome::Complete);
        summary.opening_text_end_byte = Some(3);
        summary.write_row(&snapshot)?;

        assert!(exchange::saved_exchange(&snapshot, "fork", 1, &[])?.is_none());
        let inherited = exchange::saved_exchange(&snapshot, "fork", 1, &[1])?.unwrap();
        assert_eq!(inherited.opening.session_id, "source");
        assert_eq!(inherited.summary.as_ref(), &summary);
        let visible = exchange::collapsed_exchanges(&snapshot, "fork", &[1])?;
        assert_eq!(visible.len(), 1);
        let stream = visible[0].opening.opening_stream_id.as_deref().unwrap();
        let end = visible[0].summary.opening_text_end_byte.unwrap();
        let prefixes = text_prefixes(&snapshot, vec![(stream, end, true)], 2)?;
        assert_eq!(prefixes[&(stream, end)].as_ref(), &"aé".as_bytes()[..2]);
        let body = Body {
            stream_id: stream,
            byte_end: Some(end.try_into()?),
        };
        let final_page = body.read(&snapshot, 2, 8)?;
        assert_eq!(final_page.content, &"aé".as_bytes()[2..]);
        assert_eq!(final_page.next_offset, None);
        assert_eq!(final_page.total, 3);
        assert!(body.read(&snapshot, 4, 1).is_err());
        assert!(text_prefixes(&snapshot, vec![(stream, 100, true)], 2).is_err());
        Ok(())
    }
}
