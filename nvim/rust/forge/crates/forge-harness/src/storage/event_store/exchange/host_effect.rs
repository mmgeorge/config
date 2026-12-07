use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, params};
use serde::{Deserialize, Serialize};

use crate::{
    exchange::{Exchange, HostFileChangeEdit, ProviderDiffBuilder},
    provider::{ScopeOwner, ThreadOwner},
    tools::lsp::HostFileChange,
};

use super::super::{checkpoint::EditsSummary, content, exchange_summary, lineage};
use super::ExchangeOwner;

#[derive(Deserialize, Serialize)]
struct Record {
    position: usize,
    scope: crate::provider::InvocationScope,
    call_id: forge_provider_api::control::ToolCallId,
    native_item_id: Option<forge_provider_api::ItemId>,
    display: Option<DisplayFacts>,
}

/// Capture the width-independent heading of a committed host callback.
#[derive(Debug, Deserialize, Serialize)]
pub(in crate::storage::event_store) struct DisplayFacts {
    pub(in crate::storage::event_store) identity: String,
    pub(in crate::storage::event_store) summary: EditsSummary,
}

/// Read callback headings in their original order and resolve any correlated native opening.
pub(in crate::storage::event_store) fn display(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    cutoff: i64,
) -> Result<Vec<(i64, DisplayFacts, Option<i64>)>> {
    let mut statement = connection.prepare_cached(
        "WITH callbacks AS (
             SELECT min(event_id) AS opening, max(event_id) AS latest
             FROM session_event
             WHERE exchange_id = ?1 AND session_id = ?2 AND event_id <= ?3
                AND kind IN ('host_file_recorded', 'host_file_correlated')
             GROUP BY turn_id, item_id
         )
         SELECT callbacks.opening, json_extract(event.details, '$.display'),
                (SELECT tool.event_id FROM session_event AS tool
                 WHERE tool.session_id = event.session_id AND tool.exchange_id = event.exchange_id
                   AND tool.turn_id = event.turn_id AND tool.kind = 'tool_opened'
                   AND tool.kind IN ('message_opened', 'commentary_opened', 'tool_opened')
                   AND json_extract(tool.details, '$.native_item_id') = json_extract(event.details, '$.native_item_id')
                   AND tool.event_id <= ?3)
         FROM callbacks JOIN session_event AS event ON event.event_id = callbacks.latest
         WHERE json_type(event.details, '$.display') = 'object'
         ORDER BY callbacks.opening",
    )?;
    let rows = statement.query_map(
        params![owner.exchange_id, owner.session_id, cutoff],
        |row| Ok((row.get(0)?, row.get::<_, String>(1)?, row.get(2)?)),
    )?;
    rows.map(|row| {
        let (event_id, display, native_event_id) = row?;
        Ok((event_id, serde_json::from_str(&display)?, native_event_id))
    })
    .collect()
}

/// Load the immutable operations from the original callback of a visible local exchange.
pub(in crate::storage::event_store) fn load_patch(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    event_id: i64,
) -> Result<String> {
    ensure!(
        !lineage::exchange_retracted(connection, owner.exchange_id, i64::MAX)?,
        "host file changes are outside the visible transcript"
    );
    let stream_id: String = connection.query_row(
        "SELECT event.stream_id FROM session_event AS event JOIN session AS active ON active.id = event.session_id
         WHERE event.event_id = ?1 AND event.session_id = ?2 AND event.exchange_id = ?3
           AND event.kind = 'host_file_recorded' AND active.deleted = 0",
        params![event_id, owner.session_id, owner.exchange_id],
        |row| row.get(0),
    ).context("host file changes lost the original callback")?;
    let changes = load_changes(connection, &stream_id)?;
    ProviderDiffBuilder::build_changes(&changes).context("saved host callback has no patch")
}

/// Persist one root callback edit after fencing the original invocation and predecessor.
pub(in crate::storage) fn record(
    connection: &Connection,
    exchange: &Exchange,
    edit: HostFileChangeEdit,
    occurred_at_ms: i64,
) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "host file effect requires a transaction"
    );
    let position = edit.position();
    let change = exchange
        .host_file_changes
        .get(position)
        .context("missing staged host file change")?;
    let owner = ExchangeOwner {
        session_id: &exchange.session_id,
        exchange_id: &exchange.id,
    };
    let thread = ThreadOwner::root(owner.session_id);
    ensure!(
        thread == change.scope.owner()
            && thread.agent_id().as_str() == exchange.agent_id
            && change.scope.exchange_id.as_str() == owner.exchange_id
            && owner.disposition(connection, i64::MAX)?
                == crate::exchange::HistoryDisposition::Current
            && !lineage::exchange_retracted(connection, owner.exchange_id, i64::MAX)?,
        "host file effect crosses root exchange ownership"
    );
    let turn_id = change.scope.turn_id.as_str();
    let requested: bool = connection.query_row(
        "SELECT EXISTS(SELECT 1 FROM session_event WHERE session_id=?1 AND exchange_id=?2
          AND turn_id=?3 AND kind='turn_requested')",
        params![owner.session_id, owner.exchange_id, turn_id],
        |row| row.get(0),
    )?;
    ensure!(
        requested,
        "host file effect has no original admitted invocation"
    );
    if let Some(item) = &change.native_item_id {
        let admitted: bool = connection.query_row(
            "SELECT EXISTS(SELECT 1 FROM session_event WHERE session_id=?1 AND exchange_id=?2
              AND turn_id=?3 AND kind='tool_opened' AND json_extract(details,'$.native_item_id')=?4
              AND kind IN ('message_opened','commentary_opened','tool_opened'))",
            params![owner.session_id, owner.exchange_id, turn_id, item.as_str()],
            |row| row.get(0),
        )?;
        ensure!(admitted, "host file effect has no original native item");
    }
    let previous = current_record(connection, owner, change)?;
    let last_position: Option<i64> = connection
        .prepare_cached(
            "SELECT json_extract(details,'$.position') FROM session_event
         WHERE exchange_id=?1 AND session_id=?2 AND kind='host_file_recorded'
           AND kind IN ('host_file_recorded', 'host_file_correlated')
         ORDER BY event_id DESC LIMIT 1",
        )?
        .query_row(params![owner.exchange_id, owner.session_id], |row| {
            row.get(0)
        })
        .optional()?;
    let last_position = last_position.map(usize::try_from).transpose()?;
    let (kind, display, stream_id) = match edit {
        HostFileChangeEdit::Append { .. } => {
            ensure!(
                previous.is_none() && last_position == position.checked_sub(1),
                "durable host file effect predecessor changed"
            );
            if let Some(previous_position) = position.checked_sub(1) {
                let expected = &exchange.host_file_changes[previous_position];
                let retained = current_record(connection, owner, expected)?;
                let (retained, stream_id) =
                    retained.context("durable host file effect predecessor is missing")?;
                ensure!(
                    retained.position == previous_position
                        && &retained.change(connection, &stream_id)? == expected,
                    "durable host file effect predecessor changed"
                );
            }
            let body = crate::codec::to_string(&change.changes)?;
            let stream_id = format!("host-file-changes:{}", crate::plan::digest(body.as_bytes()));
            content::append(connection, &stream_id, 0, &body)?;
            let display = if let Some(patch) = ProviderDiffBuilder::build_changes(&change.changes) {
                Some(DisplayFacts {
                    identity: change.heading_id()?,
                    summary: EditsSummary::from_patch(&patch),
                })
            } else {
                None
            };
            ("host_file_recorded", display, stream_id)
        }
        HostFileChangeEdit::Correlate { .. } => {
            let (previous, stream_id) =
                previous.context("host file correlation lost its original callback")?;
            ensure!(
                last_position == exchange.host_file_changes.len().checked_sub(1)
                    && previous.position == position
                    && previous.native_item_id.is_none()
                    && change.native_item_id.is_some(),
                "durable host file effect predecessor changed"
            );
            let mut retained = previous.change(connection, &stream_id)?;
            retained.native_item_id.clone_from(&change.native_item_id);
            ensure!(
                &retained == change,
                "durable host file effect predecessor changed"
            );
            ("host_file_correlated", previous.display, stream_id)
        }
    };
    let record = Record {
        position,
        scope: change.scope.clone(),
        call_id: change.call_id.clone(),
        native_item_id: change.native_item_id.clone(),
        display,
    };
    connection.execute(
        "INSERT INTO session_event (session_id, exchange_id, turn_id, item_id, kind, occurred_at_ms, details, stream_id)
         VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8)",
        params![owner.session_id, owner.exchange_id, turn_id, change.call_id.as_str(), kind,
                occurred_at_ms, serde_json::to_string(&record)?, stream_id],
    )?;
    exchange_summary::refresh_closed(connection, owner)
}

fn current_record(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    change: &HostFileChange,
) -> Result<Option<(Record, String)>> {
    let row: Option<(String, String)> = connection.prepare_cached(
        "SELECT details, stream_id FROM session_event WHERE exchange_id=?1 AND session_id=?2 AND turn_id=?3
           AND item_id=?4 AND kind IN ('host_file_recorded', 'host_file_correlated')
         ORDER BY event_id DESC LIMIT 1",
    )?.query_row(params![owner.exchange_id, owner.session_id, change.scope.turn_id.as_str(), change.call_id.as_str()],
        |row| Ok((row.get(0)?, row.get(1)?))).optional()?;
    row.map(|(details, stream_id)| Ok((serde_json::from_str(&details)?, stream_id)))
        .transpose()
}

/// Restore the last revision of each root callback visible through the exchange cutoff.
pub(super) fn restore(connection: &Connection, exchange: &mut Exchange, cutoff: i64) -> Result<()> {
    let mut statement = connection.prepare_cached(
        "WITH retained AS (
            SELECT max(event_id) AS latest FROM session_event
            WHERE exchange_id=?1 AND session_id=?2 AND event_id<=?3
              AND kind IN ('host_file_recorded', 'host_file_correlated')
            GROUP BY turn_id, item_id
         )
         SELECT event.details, event.stream_id FROM retained JOIN session_event AS event ON event.event_id=retained.latest
         ORDER BY CAST(json_extract(event.details,'$.position') AS INTEGER)",
    )?;
    let rows = statement.query_map(params![exchange.id, exchange.session_id, cutoff], |row| {
        Ok((row.get::<_, String>(0)?, row.get::<_, String>(1)?))
    })?;
    for row in rows {
        let (details, stream_id) = row?;
        let record: Record = serde_json::from_str(&details)?;
        ensure!(
            record.position == exchange.host_file_changes.len(),
            "host file effect history has lost a position"
        );
        exchange
            .host_file_changes
            .push(record.change(connection, &stream_id)?);
    }
    Ok(())
}

impl Record {
    fn change(&self, connection: &Connection, stream_id: &str) -> Result<HostFileChange> {
        Ok(HostFileChange {
            reservation: None,
            scope: self.scope.clone(),
            call_id: self.call_id.clone(),
            native_item_id: self.native_item_id.clone(),
            changes: load_changes(connection, stream_id)?,
        })
    }
}

fn load_changes(
    connection: &Connection,
    stream_id: &str,
) -> Result<forge_provider_api::ProviderChangeSet> {
    let content = content::read_bytes(connection, stream_id, 0, usize::MAX)?;
    Ok(crate::codec::from_slice(&content.content)?)
}
