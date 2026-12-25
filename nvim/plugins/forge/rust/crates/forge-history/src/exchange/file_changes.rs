//! Load committed host file operations and their original attribution.
use crate::ensure;
use crate::{Context, Result};
use crate::{
    artifact::record::artifact_put,
    identity::row_id,
    notice::{self, NoticeKind, NoticeLocation, NoticeRowWrite},
    state_code::StateCode,
};
use crate::{
    artifact::record::{ArtifactId, artifact_get},
    objects::ObjectStore,
};
use forge_exchange::{Exchange, HistoryDisposition, HostFileChange, HostFileChangeEdit};
use rusqlite::{Connection, params};
use serde::{Deserialize, Serialize};
use std::{
    collections::{BTreeSet, HashSet},
    path::Path,
};

const ROLE: &str = "host_file_change";

#[derive(Deserialize, Serialize)]
struct Attribution {
    scope: forge_provider_api::InvocationScope,
    call_id: forge_provider_api::host_tools::ToolCallId,
    native_item_id: Option<forge_provider_api::ItemId>,
    paths: BTreeSet<String>,
}

/// Load the original typed operations from a visible host change's artifact.
pub fn read_saved(
    connection: &Connection,
    objects: &ObjectStore,
    artifact_id: ArtifactId,
) -> Result<forge_provider_api::ProviderChangeSet> {
    let artifact = artifact_get(connection, artifact_id)?
        .with_context(|| format!("host file change has no artifact {artifact_id}"))?;
    Ok(forge_protocol::codec::from_slice(
        &artifact.read(objects, None)?,
    )?)
}

/// Load file callbacks for an addressed saved exchange in committed attribution order.
pub fn restore(
    connection: &Connection,
    history_root: &Path,
    exchange: &mut Exchange,
) -> Result<()> {
    let mut statement = connection.prepare_cached(
        "SELECT ordinal, artifact_id, details FROM artifact_reference
         WHERE owner_kind = 'exchange' AND owner_id = ?1 AND role = ?2 ORDER BY ordinal",
    )?;
    let mut rows = statement.query_map(params![exchange.id, ROLE], |row| {
        Ok((
            row.get::<_, usize>(0)?,
            row.get::<_, ArtifactId>(1)?,
            row.get::<_, String>(2)?,
        ))
    })?;
    let Some(first) = rows.next() else {
        return Ok(());
    };
    let objects = crate::objects::open(history_root)?;
    for row in std::iter::once(first).chain(rows) {
        let (ordinal, artifact_id, details) = row?;
        ensure!(
            ordinal == exchange.host_file_changes.len(),
            "host file effect history has lost a position"
        );
        let attribution: Attribution = serde_json::from_str(&details)?;
        exchange.host_file_changes.push(HostFileChange {
            reservation: None,
            scope: attribution.scope,
            call_id: attribution.call_id,
            native_item_id: attribution.native_item_id,
            changes: read_saved(connection, &objects, artifact_id)?,
        });
    }
    Ok(())
}

/// Find host callbacks saved before exchange settlement.
pub fn saved_positions(connection: &Connection, exchange_id: &str) -> Result<HashSet<usize>> {
    let mut statement = connection.prepare_cached(
        "SELECT ordinal FROM artifact_reference
         WHERE owner_kind = 'exchange' AND owner_id = ?1 AND role = 'host_file_change'",
    )?;
    let positions = statement
        .query_map([exchange_id], |row| row.get(0))?
        .collect::<rusqlite::Result<_>>()?;
    Ok(positions)
}

/// Reject callbacks after the exchange has been retired.
pub fn require_current(connection: &Connection, exchange: &Exchange) -> Result<()> {
    let available: bool = connection.query_row(
        "SELECT EXISTS(SELECT 1 FROM exchange WHERE session_id = ?1 AND id = ?2
               AND history_disposition = ?3 AND retracted_at_ms IS NULL)",
        params![
            exchange.session_id,
            row_id(&exchange.id)?,
            StateCode(HistoryDisposition::Current)
        ],
        |row| row.get(0),
    )?;
    ensure!(available, "host file effect lost its saved exchange");
    Ok(())
}

/// Persist the attribution, artifact and optional visible notice in the same transaction.
pub fn write(
    connection: &Connection,
    objects: &ObjectStore,
    exchange: &Exchange,
    edit: HostFileChangeEdit,
    occurred_at_ms: i64,
    heading: impl FnOnce(&HostFileChange) -> Option<String>,
) -> Result<()> {
    let position = edit.position();
    let change = exchange
        .host_file_changes
        .get(position)
        .context("missing staged host file change")?;
    let exchange_id = row_id(&exchange.id)?;
    let turn_id = row_id(change.scope.turn_id.as_str())?;
    let ordinal = i64::try_from(position)?;
    let mut attribution = Attribution {
        scope: change.scope.clone(),
        call_id: change.call_id.clone(),
        native_item_id: change.native_item_id.clone(),
        paths: forge_exchange::change::reported_paths(&change.changes),
    };
    let details = serde_json::to_string(&attribution)?;
    match edit {
        HostFileChangeEdit::Append { .. } => {
            let artifact = artifact_put(
                connection,
                objects,
                &forge_protocol::codec::to_vec(&change.changes)?,
            )?;
            connection.execute(
                "INSERT INTO artifact_reference
                     (owner_kind, owner_id, role, ordinal, artifact_id, details, host_exchange_id, host_turn_id)
                 VALUES ('exchange', ?1, ?2, ?3, ?4, ?5, ?6, ?7)",
                params![exchange.id, ROLE, ordinal, artifact.id, details, exchange_id, turn_id],
            ).context("host file effect has no original admitted invocation or conflicts with a saved callback")?;
            if let Some(heading) = heading(change) {
                notice::insert_row(
                    connection,
                    NoticeRowWrite {
                        location: NoticeLocation::invocation(
                            &exchange.session_id,
                            &exchange.id,
                            change.scope.turn_id.as_str(),
                        )?,
                        item_id: None,
                        detail_json: None,
                        display_at_ms: occurred_at_ms,
                        heading: &heading,
                        body: None,
                        kind: NoticeKind::HostFileChange(artifact.id),
                    },
                )?;
            }
        }
        HostFileChangeEdit::Correlate { .. } => {
            ensure!(
                attribution.native_item_id.take().is_some(),
                "host file correlation has no native item"
            );
            let previous = serde_json::to_string(&attribution)?;
            let changed = connection.execute(
                "UPDATE artifact_reference SET details = ?4
                 WHERE owner_kind = 'exchange' AND owner_id = ?1 AND role = ?2 AND ordinal = ?3
                   AND details = ?5 AND host_exchange_id = ?6 AND host_turn_id = ?7",
                params![
                    exchange.id,
                    ROLE,
                    ordinal,
                    details,
                    previous,
                    exchange_id,
                    turn_id
                ],
            )?;
            ensure!(changed == 1, "durable host file effect predecessor changed");
        }
    }
    Ok(())
}
