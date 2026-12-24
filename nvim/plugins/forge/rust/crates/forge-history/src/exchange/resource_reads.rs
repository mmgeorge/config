//! Persist the reads attributed to the owning turns and tools.

use std::collections::HashMap;

use crate::{Result, ensure, identity::row_id};
use forge_exchange::{Exchange, ExchangeNode};
use forge_provider_api::ItemId;
use rusqlite::{Connection, OptionalExtension, params};

/// Save instruction and skill reads after the exchange's tools are written.
/// Resolve a missing tool ID from history when an earlier write saved the call.
pub fn save(
    tx: &Connection,
    exchange: &Exchange,
    exchange_row_id: i64,
    now_ms: i64,
    tool_ids: &HashMap<(i64, &str), i64>,
) -> Result<()> {
    ensure!(
        !tx.is_autocommit(),
        "saving reads requires a settlement transaction"
    );
    for node in &exchange.node_list {
        match node {
            ExchangeNode::InstructionRead { turn_id, read, .. } => {
                let Some(turn) = exchange.turn_by_id(turn_id) else {
                    continue;
                };
                let turn_row_id = row_id(turn.provider().scope.turn_id.as_str())?;
                let display_at_ms = turn.started_at_ms();
                tx.execute(
                    "INSERT INTO instruction_read (exchange_id, turn_id, display_at_ms, path, file_name)
                     VALUES (?1, ?2, ?3, ?4, ?5) ON CONFLICT (turn_id, path) DO NOTHING",
                    params![
                        exchange_row_id,
                        turn_row_id,
                        display_at_ms,
                        read.path,
                        read.file_name,
                    ],
                )?;
            }
            ExchangeNode::SkillRead { turn_id, read, .. } => {
                let Some(turn) = exchange.turn_by_id(turn_id) else {
                    continue;
                };
                let turn_row_id = row_id(turn.provider().scope.turn_id.as_str())?;
                let call = tool_ids.get(&(turn_row_id, read.tool_id.as_str())).copied();
                let tool_call_id = match call {
                    Some(id) => Some(id),
                    None => tx
                        .query_row(
                            "SELECT id FROM tool_call WHERE turn_id = ?1 AND item_id = ?2",
                            params![turn_row_id, read.tool_id],
                            |row| row.get(0),
                        )
                        .optional()?,
                };
                let Some(tool_call_id) = tool_call_id else {
                    continue;
                };
                let display_at_ms = ItemId::new(read.tool_id.clone())
                    .ok()
                    .and_then(|item_id| exchange.tool(turn.id(), &item_id))
                    .and_then(|t| t.started_at_ms)
                    .unwrap_or(now_ms);
                tx.execute(
                    "INSERT INTO skill_read (exchange_id, turn_id, display_at_ms, tool_call_id, resource_id, name, path)
                     VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7) ON CONFLICT (turn_id, resource_id) DO NOTHING",
                    params![
                        exchange_row_id,
                        turn_row_id,
                        display_at_ms,
                        tool_call_id,
                        read.resource_id,
                        read.name,
                        read.path,
                    ],
                )?;
            }
            _ => {}
        }
    }
    Ok(())
}
