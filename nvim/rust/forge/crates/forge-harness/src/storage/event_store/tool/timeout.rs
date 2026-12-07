use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, params};

use crate::{exchange::Exchange, provider::tool_timeout::ToolTimeoutRecord};

use super::super::{exchange::ExchangeOwner, item, turn::TurnOwner};

/// Commit each watchdog receipt under the tool that exceeded its deadline.
pub(in crate::storage::event_store) fn retain(
    connection: &Connection,
    exchange: &Exchange,
    occurred_at_ms: i64,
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
        let turn = TurnOwner {
            session_id: &exchange.session_id,
            exchange_id: &exchange.id,
            turn_id: address.scope.turn_id.as_str(),
        };
        let item = item::resolve(connection, turn, &record.item_id)?
            .filter(|item| item.class == item::Class::Tool)
            .context("tool timeout has no committed tool opening")?;
        let owner = ExchangeOwner {
            session_id: turn.session_id,
            exchange_id: turn.exchange_id,
        };
        if let Some(previous) = for_item(connection, owner, &item.id, i64::MAX)? {
            ensure!(
                previous == *record,
                "tool timeout changed its retained receipt"
            );
            continue;
        }
        connection.execute(
            "INSERT INTO session_event (session_id, exchange_id, turn_id, item_id, kind, occurred_at_ms, details)
             VALUES (?1, ?2, ?3, ?4, 'tool_timed_out', ?5, ?6)",
            params![turn.session_id, turn.exchange_id, turn.turn_id, item.id, occurred_at_ms,
                serde_json::to_string(record)?],
        )?;
    }
    Ok(())
}

/// Read the timeout visible at the selected document boundary.
pub(in crate::storage::event_store) fn for_item(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    item_id: &str,
    cutoff: i64,
) -> Result<Option<ToolTimeoutRecord>> {
    let details: Option<String> = connection
        .query_row(
            "SELECT details FROM session_event
         WHERE session_id = ?1 AND exchange_id = ?2 AND item_id = ?3
           AND kind = 'tool_timed_out' AND event_id <= ?4",
            params![owner.session_id, owner.exchange_id, item_id, cutoff],
            |row| row.get(0),
        )
        .optional()?;
    Ok(details.as_deref().map(serde_json::from_str).transpose()?)
}

/// Restore the tool diagnostics in the same order they entered this exchange.
pub(in crate::storage::event_store) fn restore(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    cutoff: i64,
) -> Result<Vec<ToolTimeoutRecord>> {
    let mut statement = connection.prepare_cached(
        "SELECT details FROM session_event WHERE session_id = ?1 AND exchange_id = ?2
           AND kind = 'tool_timed_out' AND event_id <= ?3 ORDER BY event_id",
    )?;
    let details = statement.query_map(
        params![owner.session_id, owner.exchange_id, cutoff],
        |row| row.get::<_, String>(0),
    )?;
    details
        .map(|details| Ok(serde_json::from_str(&details?)?))
        .collect()
}
