use std::path::Path;

use anyhow::{Context, Result};
use forge_provider_api::ProviderChangeSet;
use rusqlite::{Connection, OptionalExtension, params};

use crate::exchange::ProviderDiffBuilder;

use super::super::{
    activity::{FileChangeCount, FileChanges, write as display_write},
    artifact::record::ArtifactId,
    checkpoint::EditsSummary,
    content,
    exchange::host_effect,
    notice::NoticeKind,
    projection::display,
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
    SavedHost {
        notice_id: i64,
        artifact_id: ArtifactId,
    },
    SavedTool(String),
}

impl IndexedFileChanges {
    /// Pin host operations from a visible display record or fork snapshot.
    pub(in crate::storage::event_store) fn saved_host(
        session_id: &str,
        notice_id: i64,
        artifact_id: ArtifactId,
    ) -> Self {
        Self {
            session_id: session_id.to_owned(),
            address: ChangeAddress::SavedHost {
                notice_id,
                artifact_id,
            },
        }
    }

    /// Pin the operations stream from a visible tool call or its fork snapshot.
    pub(in crate::storage::event_store) fn saved_tool(session_id: &str, stream_id: &str) -> Self {
        Self {
            session_id: session_id.to_owned(),
            address: ChangeAddress::SavedTool(stream_id.to_owned()),
        }
    }

    /// Load the operations pinned by the saved display record.
    pub(crate) fn load(&self, root: &Path) -> Result<String> {
        let history = crate::storage::database::HistoryConnection::read_only(root)?;
        let snapshot = history.unchecked_transaction()?;
        let changes = match &self.address {
            ChangeAddress::SavedTool(stream_id) => read_changes(&snapshot, Some(stream_id))?,
            ChangeAddress::SavedHost {
                notice_id,
                artifact_id,
            } => {
                let objects = crate::storage::objects::ObjectStore::open(root)?;
                let retained =
                    display::visible_notice(&snapshot, &objects, &self.session_id, *notice_id)?;
                anyhow::ensure!(
                    retained.is_some_and(
                        |notice| notice.kind == NoticeKind::HostFileChange(*artifact_id)
                    ),
                    "saved host change lost its original notice",
                );
                host_effect::read_saved(&snapshot, &objects, *artifact_id)?
            }
        };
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
    let count = match summary {
        Some(EditsSummary::Compared {
            files,
            additions,
            deletions,
        }) => Some(FileChangeCount {
            files: u64::try_from(files)?,
            added_lines: u64::try_from(additions)?,
            deleted_lines: u64::try_from(deletions)?,
        }),
        Some(EditsSummary::Unavailable { .. }) | None => None,
    };
    let saved = stream_id.map(|stream_id| FileChanges { stream_id, count });
    let native_item_id = owner.native_item_id(connection)?;
    display_write::tool_changes(
        connection,
        owner.display_owner()?,
        &native_item_id,
        saved.as_ref(),
    )?;
    Ok(source)
}

/// Read the latest native changes under their original owner during execution hydration.
pub(in crate::storage::event_store) fn current(
    connection: &Connection,
    owner: ToolOwner<'_>,
) -> Result<Option<(i64, ProviderChangeSet)>> {
    let changed: Option<(i64, Option<String>)> = connection
        .prepare_cached(
            "SELECT occurred_at_ms, stream_id FROM session_event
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
            |row| Ok((row.get(0)?, row.get(1)?)),
        )
        .optional()?;
    changed
        .map(|(occurred_at_ms, stream_id)| {
            Ok((
                occurred_at_ms,
                read_changes(connection, stream_id.as_deref())?,
            ))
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
