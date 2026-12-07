use std::path::Path;

use anyhow::{Context, Result};
use forge_provider_api::ProviderChangeSet;
use rusqlite::{Connection, OptionalExtension, params};

use crate::exchange::ProviderDiffBuilder;

use super::super::{
    HISTORY_SCHEMA,
    checkpoint::EditsSummary,
    content,
    exchange::{ExchangeOwner, host_effect},
    transcript,
};
use super::ToolOwner;

#[cfg(test)]
mod tests;

/// Pin the reported patch of one displayed operation.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct IndexedFileChanges {
    session_id: String,
    address: ChangeAddress,
}

#[derive(Clone, Debug, Eq, PartialEq)]
enum ChangeAddress {
    Native {
        opening_event_id: i64,
        change_event_id: i64,
    },
    Host {
        exchange_id: String,
        callback_event_id: i64,
    },
}

struct Change {
    event_id: i64,
    occurred_at_ms: i64,
    summary: Option<EditsSummary>,
    stream_id: Option<String>,
}

impl IndexedFileChanges {
    /// Pin the callback where the host recorded the immutable operations.
    pub(in crate::storage::event_store) fn host(
        session_id: &str,
        exchange_id: &str,
        callback_event_id: i64,
    ) -> Self {
        Self {
            session_id: session_id.to_owned(),
            address: ChangeAddress::Host {
                exchange_id: exchange_id.to_owned(),
                callback_event_id,
            },
        }
    }

    /// Load the exact reported operations after rechecking the opening's visibility.
    pub(crate) fn load(&self, root: &Path) -> Result<String> {
        let history =
            crate::storage::database::HistoryConnection::read_only_schema(root, HISTORY_SCHEMA)?;
        let snapshot = history.unchecked_transaction()?;
        let (opening_event_id, change_event_id) = match &self.address {
            ChangeAddress::Host {
                exchange_id,
                callback_event_id,
            } => {
                let owner = ExchangeOwner {
                    session_id: &self.session_id,
                    exchange_id,
                };
                let patch = host_effect::load_patch(&snapshot, owner, *callback_event_id)?;
                snapshot.commit()?;
                return Ok(patch);
            }
            ChangeAddress::Native {
                opening_event_id,
                change_event_id,
            } => (*opening_event_id, *change_event_id),
        };
        transcript::entry(&snapshot, &self.session_id, opening_event_id)?
            .filter(|entry| entry.introduction.kind == transcript::EventKind::ToolOpened)
            .context("provider changes are outside the visible transcript")?;
        let stream_id: String = snapshot.query_row(
            "SELECT changes.stream_id FROM session_event AS changes
             JOIN session_event AS opening ON opening.event_id = ?1
              AND opening.session_id = changes.session_id AND opening.exchange_id = changes.exchange_id
              AND opening.turn_id = changes.turn_id AND opening.item_id = changes.item_id
             WHERE changes.event_id = ?2 AND changes.kind = 'tool_changes'",
            params![opening_event_id, change_event_id],
            |row| row.get(0),
        ).context("provider patch lost its original reported operations")?;
        let changes = read_changes(&snapshot, Some(&stream_id))?;
        let patch = ProviderDiffBuilder::build_changes(&changes)
            .context("saved provider changes have no patch")?;
        snapshot.commit()?;
        Ok(patch)
    }
}

/// Record a display summary and a single retained stream of the reported operations.
pub(super) fn record(
    connection: &Connection,
    owner: ToolOwner<'_>,
    now: i64,
    changes: &ProviderChangeSet,
) -> Result<i64> {
    let stream_id = if changes.is_empty() {
        None
    } else {
        let body = serde_json::to_string(changes)?;
        let stream_id = format!(
            "tool-changes:{}:{}",
            owner.item_id,
            crate::plan::digest(body.as_bytes())
        );
        content::append(connection, &stream_id, 0, &body)?;
        Some(stream_id)
    };
    let summary = ProviderDiffBuilder::build_changes(changes)
        .as_deref()
        .map(EditsSummary::from_patch);
    let source = owner.insert(
        connection,
        now,
        "tool_changes",
        Some(&serde_json::to_string(&summary)?),
        stream_id.as_deref(),
    )?;
    super::super::file_paths::record(connection, source, changes)?;
    Ok(source)
}

/// Read the latest change heading without loading any patch bytes.
pub(in crate::storage::event_store) fn display(
    connection: &Connection,
    owner: ToolOwner<'_>,
    session_id: &str,
    opening_event_id: i64,
) -> Result<Option<(EditsSummary, IndexedFileChanges)>> {
    let Some(Change {
        event_id,
        summary: Some(summary),
        stream_id: Some(_),
        ..
    }) = latest(connection, owner)?
    else {
        return Ok(None);
    };
    if matches!(summary, EditsSummary::Compared { files: 0, .. }) {
        return Ok(None);
    }
    Ok(Some((
        summary,
        IndexedFileChanges {
            session_id: session_id.to_owned(),
            address: ChangeAddress::Native {
                opening_event_id,
                change_event_id: event_id,
            },
        },
    )))
}

/// Read the latest native changes under their original owner during execution hydration.
pub(in crate::storage::event_store) fn current(
    connection: &Connection,
    owner: ToolOwner<'_>,
) -> Result<Option<(i64, ProviderChangeSet)>> {
    latest(connection, owner)?
        .map(|change| {
            Ok((
                change.occurred_at_ms,
                read_changes(connection, change.stream_id.as_deref())?,
            ))
        })
        .transpose()
}

fn latest(connection: &Connection, owner: ToolOwner<'_>) -> Result<Option<Change>> {
    let changed = connection
        .prepare_cached(
            "SELECT event_id, occurred_at_ms, details, stream_id FROM session_event
         WHERE session_id = ?1 AND item_id = ?2 AND exchange_id = ?3 AND turn_id = ?4
           AND kind = 'tool_changes' ORDER BY event_id DESC LIMIT 1",
        )?
        .query_row(
            params![
                owner.turn.session_id,
                owner.item_id,
                owner.turn.exchange_id,
                owner.turn.turn_id
            ],
            |row| {
                Ok((
                    row.get(0)?,
                    row.get(1)?,
                    row.get::<_, String>(2)?,
                    row.get(3)?,
                ))
            },
        )
        .optional()?;
    changed
        .map(|(event_id, occurred_at_ms, details, stream_id)| {
            Ok(Change {
                event_id,
                occurred_at_ms,
                summary: serde_json::from_str(&details)?,
                stream_id,
            })
        })
        .transpose()
}

fn read_changes(connection: &Connection, stream_id: Option<&str>) -> Result<ProviderChangeSet> {
    let Some(stream_id) = stream_id else {
        return Ok(ProviderChangeSet::default());
    };
    Ok(serde_json::from_slice(
        &content::read_bytes(connection, stream_id, 0, usize::MAX)?.content,
    )?)
}
