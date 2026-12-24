use std::collections::BTreeSet;

use crate::Result;
use rusqlite::{Connection, params};

use forge_exchange::turn::ToolKind;

use super::{
    activity::ToolOutcome, exchange::ExchangeKey, identity::row_id, state_code::StateCode,
};

/// Count distinct workspace paths from one saved managed exchange's own effects.
pub fn count(connection: &Connection, exchange_key: ExchangeKey<'_>) -> Result<Option<usize>> {
    let mut statement = connection.prepare_cached(
        "SELECT file_paths_json FROM tool_call WHERE session_id = ?1 AND exchange_id = ?2
         AND kind = ?3 AND outcome = ?4 AND file_changes_json IS NOT NULL
         UNION ALL
         SELECT json_extract(details, '$.paths') FROM artifact_reference
         WHERE owner_kind = 'exchange' AND owner_id = ?5 AND role = 'host_file_change'",
    )?;
    let mut rows = statement.query(params![
        exchange_key.session_id,
        row_id(exchange_key.exchange_id)?,
        StateCode(ToolKind::FileChange),
        StateCode(ToolOutcome::Succeeded),
        exchange_key.exchange_id,
    ])?;
    let mut paths = BTreeSet::new();
    while let Some(row) = rows.next()? {
        let Some(details) = row.get::<_, Option<String>>(0)? else {
            return Ok(None);
        };
        let changed: Vec<String> = serde_json::from_str(&details)?;
        paths.extend(forge_exchange::change::workspace_paths(changed));
    }
    Ok(Some(paths.len()))
}
