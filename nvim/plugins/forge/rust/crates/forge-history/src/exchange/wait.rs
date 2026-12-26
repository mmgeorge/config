use crate::Result;
use forge_exchange::approval::PermissionApprovalEvent;

/// Read structured terminal approval decisions for the addressed saved exchange.
pub(crate) fn read_approval_decisions(
    connection: &rusqlite::Connection,
    exchange_id: i64,
) -> Result<Vec<PermissionApprovalEvent>> {
    use crate::{notice::StatusNotice, state_code::StateCode};

    let mut statement = connection.prepare_cached(
        "SELECT detail_json FROM notice WHERE exchange_id = ?1 AND kind = ?2
           AND retired_at_ms IS NULL ORDER BY display_at_ms, id",
    )?;
    statement
        .query_map(
            rusqlite::params![exchange_id, StateCode(StatusNotice::ApprovalDecision)],
            |row| row.get::<_, String>(0),
        )?
        .map(|detail| Ok(forge_protocol::codec::from_str(&detail?)?))
        .collect()
}
