use std::collections::BTreeSet;

use anyhow::Result;
use rusqlite::{Connection, params};

use crate::turn::ToolKind;

use super::{
    activity::ToolOutcome, admission::row_id, exchange::ExchangeOwner, state_code::StateCode,
};

/// Count distinct workspace paths from one saved managed exchange's own effects.
pub(super) fn count(connection: &Connection, owner: ExchangeOwner<'_>) -> Result<Option<usize>> {
    let mut statement = connection.prepare_cached(
        "SELECT file_paths_json FROM tool_call WHERE session_id = ?1 AND exchange_id = ?2
         AND kind = ?3 AND outcome = ?4 AND file_changes_stream_id IS NOT NULL
         UNION ALL
         SELECT json_extract(details, '$.paths') FROM artifact_reference
         WHERE owner_kind = 'exchange' AND owner_id = ?5 AND role = 'host_file_change'",
    )?;
    let mut rows = statement.query(params![
        owner.session_id,
        row_id(owner.exchange_id)?,
        StateCode(ToolKind::FileChange),
        StateCode(ToolOutcome::Succeeded),
        owner.exchange_id,
    ])?;
    let mut paths = BTreeSet::new();
    while let Some(row) = rows.next()? {
        let Some(details) = row.get::<_, Option<String>>(0)? else {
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
