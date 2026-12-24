//! Select reported plan edits from the tool and host records that own them.

use crate::{
    Result, activity::ToolOutcome, artifact::record::ArtifactId, exchange::file_changes,
    objects::ObjectStore, state_code::StoredState,
};
use forge_exchange::{
    change::{ProviderDiffBuilder, authoring_marker},
    turn::ToolKind,
};
use rusqlite::{Connection, params};
use std::collections::HashSet;

#[derive(serde::Deserialize)]
struct PendingFileChanges {
    #[serde(default)]
    pending_file_changes: Vec<forge_exchange::HostFileChange>,
}

/// Build an operation diff from the saved plan changes of a visible root exchange.
pub(super) fn patch(
    connection: &Connection,
    objects: &ObjectStore,
    session_id: &str,
    exchange_id: i64,
) -> Result<String> {
    let query = format!(
        "{} ORDER BY occurred_at, exchange_id, source_id, artifact_id",
        selection(
            "SELECT id FROM exchange WHERE id = ?1 AND session_id = ?2
            AND history_disposition = 0 AND retracted_at_ms IS NULL"
        ),
    );
    let mut child_changes = connection.prepare_cached(
        "SELECT turn.id, turn.agent_effects_json FROM turn JOIN exchange ON exchange.id = turn.exchange_id
         WHERE exchange.id = ?1 AND exchange.session_id = ?2
           AND exchange.history_disposition = 0 AND exchange.retracted_at_ms IS NULL
           AND turn.agent_id IS NOT NULL AND turn.agent_effects_json IS NOT NULL
         ORDER BY turn.started_at_ms, turn.id",
    )?;
    let mut change_rows = child_changes.query(params![exchange_id, session_id])?;
    let mut correlated = HashSet::new();
    let mut child_patch = String::new();
    while let Some(row) = change_rows.next()? {
        let turn_id = row.get::<_, i64>(0)?;
        let (_, changes): (
            Vec<forge_exchange::approval::PermissionApprovalEvent>,
            Vec<forge_exchange::HostFileChange>,
        ) = serde_json::from_str(&row.get::<_, String>(1)?)?;
        for change in changes {
            if let Some(operation) = ProviderDiffBuilder::build_authoring_changes(&change.changes) {
                if let Some(item) = change.native_item_id {
                    correlated.insert((turn_id, item.to_string()));
                }
                child_patch.push_str(&operation);
            }
        }
    }
    let mut statement = connection.prepare_cached(&query)?;
    let mut rows = statement.query(params![exchange_id, session_id])?;
    let mut patch = String::new();
    while let Some(row) = rows.next()? {
        if let Some(turn_id) = row.get::<_, Option<i64>>("child_turn_id")?
            && let Some(item_id) = row.get::<_, Option<String>>("item_id")?
            && correlated.contains(&(turn_id, item_id))
        {
            continue;
        }
        let changes = match row.get::<_, Option<ArtifactId>>("artifact_id")? {
            Some(artifact) => file_changes::read_saved(connection, objects, artifact)?,
            None => crate::tool::changes::saved(
                connection,
                &row.get::<_, String>("session_id")?,
                row.get("source_id")?,
            )?,
        };
        if let Some(operation) = ProviderDiffBuilder::build_authoring_changes(&changes) {
            patch.push_str(&operation);
        }
    }
    patch.push_str(&child_patch);
    let mut pending = connection.prepare_cached(
        "SELECT agent.ancillary_json FROM agent JOIN exchange ON exchange.id = agent.exchange_id
         WHERE exchange.id = ?1 AND exchange.session_id = ?2
           AND exchange.history_disposition = 0 AND exchange.retracted_at_ms IS NULL
           AND agent.ancillary_json IS NOT NULL
         ORDER BY agent.started_at_ms, agent.id",
    )?;
    let mut rows = pending.query(params![exchange_id, session_id])?;
    while let Some(row) = rows.next()? {
        let pending: PendingFileChanges = serde_json::from_str(&row.get::<_, String>(0)?)?;
        for change in pending.pending_file_changes {
            if let Some(operation) = ProviderDiffBuilder::build_authoring_changes(&change.changes) {
                patch.push_str(&operation);
            }
        }
    }
    Ok(patch)
}

fn selection(root: &str) -> String {
    // Correlated native items contribute through the committed host artifact alone.
    format!(
        "WITH owners(id) AS ({root})
         SELECT tool.session_id, tool.exchange_id, tool.id AS source_id, NULL AS artifact_id,
                CASE WHEN turn.agent_id IS NOT NULL THEN tool.turn_id END AS child_turn_id,
                tool.item_id AS item_id,
                coalesce(tool.completed_at_ms, tool.display_at_ms) AS occurred_at
         FROM owners JOIN tool_call AS tool ON tool.exchange_id = owners.id
         JOIN turn ON turn.id = tool.turn_id AND turn.exchange_id = tool.exchange_id
         WHERE tool.kind = {file_change} AND tool.outcome = {succeeded} AND tool.file_changed_count > 0
           AND instr(tool.file_paths_json, '{marker}') > 0
           AND NOT EXISTS (
               SELECT 1 FROM artifact_reference AS artifact
               WHERE artifact.owner_kind = 'exchange' AND artifact.owner_id = CAST(tool.exchange_id AS TEXT)
                 AND artifact.role = 'host_file_change' AND artifact.host_turn_id = tool.turn_id
                 AND json_extract(artifact.details, '$.native_item_id') = tool.item_id
                 AND instr(json_extract(artifact.details, '$.paths'), '{marker}') > 0
           )
         UNION ALL
         SELECT notice.session_id, notice.exchange_id, notice.id, artifact.artifact_id, NULL, NULL, notice.display_at_ms
         FROM owners JOIN artifact_reference AS artifact
           ON artifact.owner_kind = 'exchange' AND artifact.owner_id = CAST(owners.id AS TEXT)
          AND artifact.role = 'host_file_change'
         JOIN notice ON notice.exchange_id = artifact.host_exchange_id AND notice.turn_id = artifact.host_turn_id
                    AND notice.artifact_id = artifact.artifact_id AND notice.kind = 16 AND notice.retired_at_ms IS NULL
         WHERE instr(json_extract(artifact.details, '$.paths'), '{marker}') > 0
           AND artifact.host_turn_id IN (SELECT id FROM turn WHERE exchange_id = notice.exchange_id AND agent_id IS NULL)
         GROUP BY notice.id",
        marker = authoring_marker(),
        file_change = ToolKind::FileChange.storage_code(),
        succeeded = ToolOutcome::Succeeded.storage_code(),
    )
}
