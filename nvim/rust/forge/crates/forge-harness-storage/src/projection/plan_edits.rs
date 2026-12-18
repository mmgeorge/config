//! Select reported plan edits from the tool and host records that own them.

use crate::{
    Result, activity::ToolOutcome, artifact::record::ArtifactId, exchange::host_effect,
    objects::ObjectStore, state_code::StoredState,
};
use forge_exchange::{
    change::{ProviderDiffBuilder, authoring_marker},
    turn::ToolKind,
};
use rusqlite::{Connection, params};

/// Check for a successful plan edit without reading the retained patch bodies.
pub(super) fn exists() -> String {
    format!("owner.assigning_exchange_id IS NULL AND EXISTS ({})", selection("owner.id"))
}

/// Build an operation diff from the saved plan changes of a visible root exchange.
pub fn patch(
    connection: &Connection,
    objects: &ObjectStore,
    session_id: &str,
    exchange_id: i64,
) -> Result<String> {
    let query = format!(
        "{} ORDER BY occurred_at, exchange_id, source_id, artifact_id",
        selection("(SELECT id FROM exchange WHERE id = ?1 AND session_id = ?2
            AND assigning_exchange_id IS NULL AND history_disposition = 0 AND retracted_at_ms IS NULL)"),
    );
    let mut statement = connection.prepare_cached(&query)?;
    let mut rows = statement.query(params![exchange_id, session_id])?;
    let mut patch = String::new();
    while let Some(row) = rows.next()? {
        let changes = match row.get::<_, Option<ArtifactId>>("artifact_id")? {
            Some(artifact) => host_effect::read_saved(connection, objects, artifact)?,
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
    Ok(patch)
}

fn selection(root: &str) -> String {
    // The same metadata predicates drive heading discovery and expansion. Native items
    // correlated with a committed host write contribute through the host artifact alone.
    format!(
        "WITH RECURSIVE descendants(id) AS (
             SELECT {root}
             UNION ALL
             SELECT child.id FROM descendants JOIN exchange AS child ON child.assigning_exchange_id = descendants.id
             WHERE child.history_disposition = 0 AND child.retracted_at_ms IS NULL
         )
         SELECT tool.session_id, tool.exchange_id, tool.id AS source_id, NULL AS artifact_id,
                coalesce(tool.completed_at_ms, tool.display_at_ms) AS occurred_at
         FROM descendants JOIN tool_call AS tool ON tool.exchange_id = descendants.id
         WHERE tool.kind = {file_change} AND tool.outcome = {succeeded} AND tool.file_changed_count > 0
           AND instr(tool.file_paths_json, '{marker}') > 0
           AND NOT EXISTS (
               SELECT 1 FROM artifact_reference AS effect
               WHERE effect.owner_kind = 'exchange' AND effect.owner_id = CAST(tool.exchange_id AS TEXT)
                 AND effect.role = 'host_file_change' AND effect.host_turn_id = tool.turn_id
                 AND json_extract(effect.details, '$.native_item_id') = tool.item_id
                 AND instr(json_extract(effect.details, '$.paths'), '{marker}') > 0
           )
         UNION ALL
         SELECT notice.session_id, notice.exchange_id, notice.id, effect.artifact_id, notice.display_at_ms
         FROM descendants JOIN artifact_reference AS effect
           ON effect.owner_kind = 'exchange' AND effect.owner_id = CAST(descendants.id AS TEXT)
          AND effect.role = 'host_file_change'
         JOIN notice ON notice.exchange_id = effect.host_exchange_id AND notice.turn_id = effect.host_turn_id
                    AND notice.artifact_id = effect.artifact_id AND notice.kind = 16 AND notice.retired_at_ms IS NULL
         WHERE instr(json_extract(effect.details, '$.paths'), '{marker}') > 0
         GROUP BY notice.id",
        marker = authoring_marker(),
        file_change = ToolKind::FileChange.storage_code(),
        succeeded = ToolOutcome::Succeeded.storage_code(),
    )
}
