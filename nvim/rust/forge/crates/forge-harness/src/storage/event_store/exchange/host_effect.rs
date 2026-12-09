use std::{collections::BTreeSet, path::Path};

use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, params};
use serde::{Deserialize, Serialize};

use crate::{
    exchange::{Exchange, HistoryDisposition, HostFileChangeEdit, ProviderDiffBuilder},
    provider::ScopeOwner,
    storage::objects::ObjectStore,
    tools::lsp::HostFileChange,
};

use super::super::{
    admission::row_id,
    artifact::record::{ArtifactId, artifact_get, artifact_put},
    checkpoint::EditsSummary,
    exchange_summary,
    notice::{self, NoticeKind, NoticeOwner, NoticeRowWrite},
    state_code::StateCode,
};
use super::ExchangeOwner;

const ROLE: &str = "host_file_change";

#[derive(Deserialize, Serialize)]
struct Attribution {
    scope: crate::provider::InvocationScope,
    call_id: forge_provider_api::control::ToolCallId,
    native_item_id: Option<forge_provider_api::ItemId>,
    paths: BTreeSet<String>,
}

/// Commit one prepared host callback under its original invocation and exchange.
pub(in crate::storage) fn record(
    connection: &Connection,
    objects: &ObjectStore,
    exchange: &Exchange,
    edit: HostFileChangeEdit,
    occurred_at_ms: i64,
) -> Result<()> {
    if exchange.is_finished() {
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
    }
    write(connection, objects, exchange, edit, occurred_at_ms)?;
    if exchange.is_finished() && matches!(edit, HostFileChangeEdit::Append { .. }) {
        exchange_summary::refresh_closed(
            connection,
            ExchangeOwner {
                session_id: &exchange.session_id,
                exchange_id: &exchange.id,
            },
        )?;
    }
    Ok(())
}

/// Write a prepared host callback as part of an exchange close transaction.
pub(in crate::storage::event_store) fn write(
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
    let owner = change.scope.owner();
    ensure!(
        owner.session_id().as_str() == exchange.session_id
            && owner.agent_id().as_str() == exchange.agent_id
            && change.scope.exchange_id.as_str() == exchange.id
            && exchange.disposition() == HistoryDisposition::Current,
        "host file effect crosses original exchange ownership"
    );
    let exchange_id = row_id(&exchange.id)?;
    let turn_id = row_id(change.scope.turn_id.as_str())?;
    let ordinal = i64::try_from(position)?;
    let mut attribution = Attribution {
        scope: change.scope.clone(),
        call_id: change.call_id.clone(),
        native_item_id: change.native_item_id.clone(),
        paths: change
            .changes
            .files()
            .iter()
            .flat_map(crate::exchange::change_paths)
            .collect(),
    };
    let details = serde_json::to_string(&attribution)?;
    match edit {
        HostFileChangeEdit::Append { .. } => {
            let artifact =
                artifact_put(connection, objects, &crate::codec::to_vec(&change.changes)?)?;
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
                        owner: NoticeOwner::invocation(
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

/// Load file callbacks for an addressed saved exchange in committed attribution order.
pub(in crate::storage::event_store) fn restore(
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
    let objects = ObjectStore::open(history_root)?;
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

fn heading(change: &HostFileChange) -> Option<String> {
    let patch = ProviderDiffBuilder::build_changes(&change.changes)?;
    match EditsSummary::from_patch(&patch) {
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
    }
}
