//! Select delegated exchange identities under their admitted parent session.
use crate::identity::read_id;
use anyhow::Result;
use rusqlite::{Connection, params};

const MANAGED_SESSION_TREE: &str = "
    WITH RECURSIVE member(id) AS (
        SELECT id FROM session WHERE id = ?1
        UNION
        SELECT child.id FROM session AS child JOIN member ON child.parent_id = member.id
        WHERE child.session_type = 4
    )";

const INDEXED_DELEGATED_EXCHANGES: &str = "
    FROM member JOIN session AS child ON child.id = member.id
    JOIN subagent ON subagent.session_id = child.id
    JOIN exchange AS work ON work.session_id = child.id
    JOIN exchange AS parent ON parent.id = work.assigning_exchange_id
    JOIN member AS owner ON owner.id = parent.session_id
    WHERE work.retracted_at_ms IS NULL";

/// Return the selected assignments in their original per-agent order.
pub fn delegated_exchanges(
    connection: &Connection,
    session: &str,
    requested: &[&str],
) -> Result<Vec<String>> {
    let mut statement = connection.prepare_cached(&format!(
        "{MANAGED_SESSION_TREE} SELECT work.id {INDEXED_DELEGATED_EXCHANGES}
                     AND child.deleted = 0 AND child.id IN (SELECT value FROM json_each(?2))
                     ORDER BY child.id, work.opened_at_ms, work.id",
    ))?;
    let ids = statement
        .query_map(params![session, serde_json::to_string(requested)?], |row| {
            read_id(row, 0)
        })?
        .collect::<rusqlite::Result<Vec<_>>>()?;
    Ok(ids)
}
