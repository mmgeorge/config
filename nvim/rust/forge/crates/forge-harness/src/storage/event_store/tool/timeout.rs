use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, params};

use crate::{exchange::Exchange, provider::tool_timeout::ToolTimeoutRecord};

use super::super::{
    admission::row_id,
    notice::{self, NoticeKind, NoticeOwner, NoticeRowWrite, StatusNotice},
    state_code::StateCode,
};

/// Commit each watchdog receipt under the tool that exceeded its deadline.
pub(in crate::storage::event_store) fn retain(
    connection: &Connection,
    exchange: &Exchange,
) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "tool timeout requires a write transaction"
    );
    for record in &exchange.tool_timeout {
        let address = exchange
            .turn
            .iter()
            .map(|turn| turn.provider())
            .find(|address| {
                address.thread_id == record.thread_id && address.turn_id == record.turn_id
            })
            .context("tool timeout has no original turn")?;
        let session_id = exchange.session_id.as_str();
        let exchange_id = row_id(&exchange.id)?;
        let turn_id = row_id(address.scope.turn_id.as_str())?;
        let item_id = record.item_id.as_str();
        let changed = connection.execute(
            "UPDATE tool_call SET outcome_diagnostic = ?5
             WHERE session_id = ?1 AND exchange_id = ?2 AND turn_id = ?3 AND item_id = ?4",
            params![
                session_id,
                exchange_id,
                turn_id,
                item_id,
                crate::buffer::tool_outcome::timeout_line(record),
            ],
        )?;
        ensure!(changed == 1, "tool timeout has no committed tool opening");
        let call = exchange.tools().find_map(|(owner, call)| {
            (owner.provider() == address && call.id == item_id).then_some(call)
        });
        let key = format!("tool-timeout:{turn_id}:{item_id}");
        let details = crate::codec::to_string(record)?;
        let heading = crate::buffer::tool_outcome::timeout_notice_for(call, record);
        notice::insert_row(
            connection,
            NoticeRowWrite {
                owner: NoticeOwner::Tool {
                    session_id,
                    exchange_id,
                    turn_id,
                    tool_item_id: item_id,
                },
                item_id: Some(&key),
                detail_json: Some(&details),
                display_at_ms: record.observed_at_ms,
                heading: &heading,
                body: None,
                kind: NoticeKind::Status(StatusNotice::ToolTimeout),
            },
        )?;
    }
    Ok(())
}

/// Read persisted tool timeout details for an explicit saved exchange view.
pub(in crate::storage::event_store) fn read_for_exchange(
    connection: &Connection,
    exchange_id: i64,
) -> Result<Vec<ToolTimeoutRecord>> {
    let mut statement = connection.prepare_cached(
        "SELECT detail_json FROM notice WHERE exchange_id = ?1 AND kind = ?2
           AND detail_json IS NOT NULL AND retired_at_ms IS NULL ORDER BY display_at_ms, id",
    )?;
    statement
        .query_map(
            params![exchange_id, StateCode(StatusNotice::ToolTimeout)],
            |row| row.get::<_, String>(0),
        )?
        .map(|record| Ok(crate::codec::from_str(&record?)?))
        .collect()
}
