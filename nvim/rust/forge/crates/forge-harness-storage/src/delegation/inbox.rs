use crate::Result;
use forge_exchange::agent::AgentMessage;
use rusqlite::Connection;

/// Restore only the recipient's owed managed messages in preserved admission order.
pub fn inbox(connection: &Connection, child: &str) -> Result<Vec<AgentMessage>> {
    let mut statement = connection.prepare_cached(
        "SELECT receipt.result_json FROM pending_messages AS queued
         JOIN command_receipt AS receipt ON receipt.session_id = queued.recipient_session_id
             AND receipt.command_id = 'managed-send:' || substr(queued.id,
                 length('managed-message:' || length(?1) || ':' || ?1 || ':') + 1)
         WHERE queued.recipient_session_id = ?1 AND queued.id GLOB 'managed-message:*'
             AND receipt.state = 'committed'
         ORDER BY queued.rowid",
    )?;
    let records = statement.query_map([child], |row| row.get::<_, String>(0))?;
    records
        .map(|record| Ok(serde_json::from_str(&record?)?))
        .collect()
}
