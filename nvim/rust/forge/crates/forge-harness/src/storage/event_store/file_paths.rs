use std::collections::BTreeSet;

use anyhow::{Result, ensure};
use forge_provider_api::ProviderChangeSet;
use rusqlite::{Connection, OptionalExtension, params};

use super::exchange::ExchangeOwner;

/// Share path identities with the Agents summary without reading the patch stream.
pub(super) fn record(
    connection: &Connection,
    source_id: i64,
    changes: &ProviderChangeSet,
) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "file paths require the source write transaction"
    );
    let owner: Option<(String, String, String, i64)> = connection.query_row(
        "SELECT source.session_id, source.exchange_id, source.turn_id, source.occurred_at_ms
         FROM session_event AS source
         JOIN exchange AS assignment ON assignment.id = source.exchange_id
             AND assignment.assigning_exchange_id IS NOT NULL
         WHERE source.event_id = ?1 AND (source.kind = 'managed_host_file_changed' OR (
             source.kind = 'tool_changes' AND EXISTS (
                 SELECT 1 FROM session_event AS opened
                 WHERE opened.session_id = source.session_id AND opened.exchange_id = source.exchange_id
                   AND opened.turn_id = source.turn_id AND opened.item_id = source.item_id
                   AND opened.kind = 'tool_opened' AND json_extract(opened.details, '$.kind') = 'file_change'
             )
         ))",
        [source_id],
        |row| Ok((row.get(0)?, super::admission::read_id(row, 1)?, super::admission::read_id(row, 2)?, row.get(3)?)),
    ).optional()?;
    let Some((session_id, exchange_id, turn_id, occurred_at_ms)) = owner else {
        return Ok(());
    };
    let paths: BTreeSet<_> = changes
        .files()
        .iter()
        .flat_map(crate::exchange::change_paths)
        .collect();
    connection.execute(
        "INSERT INTO session_event (session_id, exchange_id, turn_id, item_id, kind, occurred_at_ms, details)
         VALUES (?1, ?2, ?3, ?4, 'file_change_paths', ?5, ?6)",
        params![session_id, exchange_id, turn_id, source_id.to_string(), occurred_at_ms, serde_json::to_string(&paths)?],
    )?;
    Ok(())
}

/// Count distinct workspace paths from the child's original committed effects through the cutoff.
pub(super) fn count(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    cutoff: i64,
) -> Result<Option<usize>> {
    let mut statement = connection.prepare_cached(
        "WITH native AS (
             SELECT (
                 SELECT changed.event_id FROM session_event AS changed
                 WHERE changed.session_id = opened.session_id AND changed.exchange_id = opened.exchange_id
                   AND changed.turn_id = opened.turn_id AND changed.item_id = opened.item_id
                   AND changed.kind = 'tool_changes' AND changed.event_id <= ?3
                 ORDER BY changed.event_id DESC LIMIT 1
             ) AS source_id
             FROM session_event AS opened
             WHERE opened.session_id = ?1 AND opened.exchange_id = ?2 AND opened.kind = 'tool_opened'
               AND opened.event_id <= ?3 AND json_extract(opened.details, '$.kind') = 'file_change'
               AND EXISTS (
                   SELECT 1 FROM session_event AS finished
                   WHERE finished.session_id = opened.session_id AND finished.exchange_id = opened.exchange_id
                     AND finished.turn_id = opened.turn_id AND finished.item_id = opened.item_id
                     AND finished.kind = 'tool_finished' AND finished.event_id <= ?3
                     AND json_extract(finished.details, '$.outcome.kind') = 'succeeded'
               )
         ), host AS (
             SELECT max(event_id) AS source_id FROM session_event
             WHERE session_id = ?1 AND exchange_id = ?2 AND kind = 'managed_host_file_changed'
               AND event_id <= ?3 GROUP BY item_id
         ), sources AS (
             SELECT source_id FROM native WHERE source_id IS NOT NULL
             UNION ALL SELECT source_id FROM host
         )
         SELECT paths.details FROM sources
         LEFT JOIN session_event AS paths ON paths.session_id = ?1 AND paths.exchange_id = ?2
           AND paths.item_id = CAST(sources.source_id AS TEXT) AND paths.kind = 'file_change_paths'",
    )?;
    let mut rows = statement.query(params![owner.session_id, owner.exchange_id, cutoff])?;
    let mut paths = BTreeSet::new();
    while let Some(row) = rows.next()? {
        let Some(details) = row.get::<_, Option<String>>(0)? else {
            // Earlier retained effects lack a complete set of path identities.
            return Ok(None);
        };
        let changed: Vec<String> = serde_json::from_str(&details)?;
        paths.extend(
            changed
                .into_iter()
                .filter(|path| !crate::plan::is_authoring_path(path)),
        );
    }
    Ok(Some(paths.len()))
}
