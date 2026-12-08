use std::path::Path;

use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, params};
use serde::{Deserialize, Serialize};

use crate::{
    exchange::{Exchange, HostFileChangeEdit, ProviderDiffBuilder},
    provider::{ScopeOwner, ThreadOwner},
    storage::objects::ObjectStore,
    tools::lsp::HostFileChange,
};

use super::super::{
    artifact::{
        ReferenceScope,
        record::{ArtifactId, artifact_get, reference_put},
    },
    checkpoint::EditsSummary,
    exchange_summary, lineage,
    notice::{self, NoticeKind, NoticeOwner, NoticePosition, NoticeWrite},
};
use super::ExchangeOwner;

#[derive(Deserialize, Serialize)]
struct Record {
    position: usize,
    #[serde(flatten)]
    evidence: RetainedHostChange,
}

/// Keep an authenticated host callback and its exact operation bytes by artifact reference.
#[derive(Deserialize, Serialize)]
pub(in crate::storage::event_store) struct RetainedHostChange {
    scope: crate::provider::InvocationScope,
    call_id: forge_provider_api::control::ToolCallId,
    pub(in crate::storage::event_store) native_item_id: Option<forge_provider_api::ItemId>,
    pub(in crate::storage::event_store) artifact_id: ArtifactId,
}

/// Retain a host callback's change set and write its display notice when it produces a patch.
pub(in crate::storage::event_store) fn record_notice(
    connection: &Connection,
    objects: &ObjectStore,
    event_id: i64,
    display_at_ms: i64,
    change: &HostFileChange,
) -> Result<ArtifactId> {
    let scope = ReferenceScope {
        owner_kind: "event",
        owner_id: &event_id.to_string(),
        role: "host_file_change",
    };
    let artifact = reference_put(
        connection,
        objects,
        scope,
        0,
        None,
        &crate::codec::to_vec(&change.changes)?,
    )?;
    if let Some(patch) = ProviderDiffBuilder::build_changes(&change.changes) {
        let heading = match EditsSummary::from_patch(&patch) {
            EditsSummary::Compared {
                files,
                additions,
                deletions,
            } if files != 0 => {
                let unit = if files == 1 { "file" } else { "files" };
                Some(format!(
                    "Host file changes {files} {unit} +{additions} -{deletions}"
                ))
            }
            EditsSummary::Unavailable { reason, .. } => {
                Some(format!("Host file changes: preview unavailable ({reason})"))
            }
            EditsSummary::Compared { .. } => None,
        };
        if let Some(heading) = heading {
            let owner = change.scope.owner();
            notice::insert(
                connection,
                NoticeWrite {
                    owner: NoticeOwner::invocation(
                        owner.session_id().as_str(),
                        change.scope.exchange_id.as_str(),
                        change.scope.turn_id.as_str(),
                    )?,
                    position: NoticePosition::at(event_id),
                    display_at_ms,
                    heading: &heading,
                    body: None,
                    kind: NoticeKind::HostFileChange(artifact.id),
                },
            )?;
        }
    }
    Ok(artifact.id)
}

/// Load the original typed operations from a visible host change's artifact.
pub(in crate::storage::event_store) fn read_saved(
    connection: &Connection,
    objects: &ObjectStore,
    artifact_id: ArtifactId,
) -> Result<forge_provider_api::ProviderChangeSet> {
    let artifact = artifact_get(connection, artifact_id)?
        .with_context(|| format!("host file change has no artifact {artifact_id}"))?;
    Ok(crate::codec::from_slice(&artifact.read(objects, None)?)?)
}

/// Persist one root callback edit after fencing the original invocation and predecessor.
pub(in crate::storage) fn record(
    connection: &Connection,
    objects: &ObjectStore,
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
    let (kind, previous_artifact) = match edit {
        HostFileChangeEdit::Append { .. } => {
            ensure!(
                previous.is_none() && last_position == position.checked_sub(1),
                "durable host file effect predecessor changed"
            );
            if let Some(previous_position) = position.checked_sub(1) {
                let expected = &exchange.host_file_changes[previous_position];
                let retained = current_record(connection, owner, expected)?;
                let retained =
                    retained.context("durable host file effect predecessor is missing")?;
                ensure!(
                    retained.position == previous_position
                        && &retained.evidence.load(connection, objects)? == expected,
                    "durable host file effect predecessor changed"
                );
            }
            ("host_file_recorded", None)
        }
        HostFileChangeEdit::Correlate { .. } => {
            let previous = previous.context("host file correlation lost its original callback")?;
            ensure!(
                last_position == exchange.host_file_changes.len().checked_sub(1)
                    && previous.position == position
                    && previous.evidence.native_item_id.is_none()
                    && change.native_item_id.is_some(),
                "durable host file effect predecessor changed"
            );
            let mut retained = previous.evidence.load(connection, objects)?;
            retained.native_item_id.clone_from(&change.native_item_id);
            ensure!(
                &retained == change,
                "durable host file effect predecessor changed"
            );
            ("host_file_correlated", Some(previous.evidence.artifact_id))
        }
    };
    let event_id: i64 = connection.query_row(
        "INSERT INTO session_event (session_id, exchange_id, turn_id, item_id, kind, occurred_at_ms)
         VALUES (?1, ?2, ?3, ?4, ?5, ?6) RETURNING event_id",
        params![owner.session_id, owner.exchange_id, turn_id, change.call_id.as_str(), kind, occurred_at_ms],
        |row| row.get(0),
    )?;
    let artifact_id = match previous_artifact {
        Some(id) => id,
        None => record_notice(connection, objects, event_id, occurred_at_ms, change)?,
    };
    let record = Record {
        position,
        evidence: RetainedHostChange::new(change, artifact_id),
    };
    connection.execute(
        "UPDATE session_event SET details = ?2 WHERE event_id = ?1",
        params![event_id, serde_json::to_string(&record)?],
    )?;
    exchange_summary::refresh_closed(connection, owner)
}

fn current_record(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    change: &HostFileChange,
) -> Result<Option<Record>> {
    let row: Option<String> = connection.prepare_cached(
        "SELECT details FROM session_event WHERE exchange_id=?1 AND session_id=?2 AND turn_id=?3
           AND item_id=?4 AND kind IN ('host_file_recorded', 'host_file_correlated')
         ORDER BY event_id DESC LIMIT 1",
    )?.query_row(params![owner.exchange_id, owner.session_id, change.scope.turn_id.as_str(), change.call_id.as_str()],
        |row| row.get(0)).optional()?;
    row.map(|details| Ok(serde_json::from_str(&details)?))
        .transpose()
}

/// Restore the last revision of each root callback visible through the exchange cutoff.
pub(super) fn restore(
    connection: &Connection,
    history_root: &Path,
    exchange: &mut Exchange,
    cutoff: i64,
) -> Result<()> {
    let mut statement = connection.prepare_cached(
        "WITH retained AS (
            SELECT max(event_id) AS latest FROM session_event
            WHERE exchange_id=?1 AND session_id=?2 AND event_id<=?3
              AND kind IN ('host_file_recorded', 'host_file_correlated')
            GROUP BY turn_id, item_id
         )
         SELECT event.details FROM retained JOIN session_event AS event ON event.event_id=retained.latest
         ORDER BY CAST(json_extract(event.details,'$.position') AS INTEGER)",
    )?;
    let mut details = statement
        .query_map(params![exchange.id, exchange.session_id, cutoff], |row| {
            row.get::<_, String>(0)
        })?;
    let Some(first) = details.next() else {
        return Ok(());
    };
    let objects = ObjectStore::open(history_root)?;
    for detail in std::iter::once(first).chain(details) {
        let record: Record = serde_json::from_str(&detail?)?;
        ensure!(
            record.position == exchange.host_file_changes.len(),
            "host file effect history has lost a position"
        );
        exchange
            .host_file_changes
            .push(record.evidence.load(connection, &objects)?);
    }
    Ok(())
}

/// Restore the managed callback revisions for an operational exchange.
pub(super) fn restore_managed(
    connection: &Connection,
    history_root: &Path,
    exchange: &mut Exchange,
    cutoff: i64,
) -> Result<()> {
    let mut statement = connection.prepare_cached(
        "WITH recorded AS (
            SELECT min(event_id) AS first, max(event_id) AS latest FROM session_event
            WHERE session_id = ?1 AND exchange_id = ?2 AND kind = 'managed_host_file_changed'
              AND event_id <= ?3
            GROUP BY item_id
         )
         SELECT change.details FROM recorded JOIN session_event AS change ON change.event_id = recorded.latest
         ORDER BY recorded.first",
    )?;
    let mut changes = statement
        .query_map(params![exchange.session_id, exchange.id, cutoff], |row| {
            row.get::<_, String>(0)
        })?;
    let Some(first) = changes.next() else {
        return Ok(());
    };
    let objects = ObjectStore::open(history_root)?;
    for change in std::iter::once(first).chain(changes) {
        let evidence: RetainedHostChange = serde_json::from_str(&change?)?;
        exchange
            .host_file_changes
            .push(evidence.load(connection, &objects)?);
    }
    Ok(())
}

impl RetainedHostChange {
    /// Capture immutable attribution to save with the artifact-bearing event.
    pub(in crate::storage::event_store) fn new(
        change: &HostFileChange,
        artifact_id: ArtifactId,
    ) -> Self {
        Self {
            scope: change.scope.clone(),
            call_id: change.call_id.clone(),
            native_item_id: change.native_item_id.clone(),
            artifact_id,
        }
    }

    /// Restore a committed callback for operational continuation and correlation.
    pub(in crate::storage::event_store) fn load(
        &self,
        connection: &Connection,
        objects: &ObjectStore,
    ) -> Result<HostFileChange> {
        Ok(HostFileChange {
            reservation: None,
            scope: self.scope.clone(),
            call_id: self.call_id.clone(),
            native_item_id: self.native_item_id.clone(),
            changes: read_saved(connection, objects, self.artifact_id)?,
        })
    }
}
