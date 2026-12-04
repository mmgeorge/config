use anyhow::{Result, ensure};
use forge_provider_api::{ProviderEvent, TurnEvent};
use rusqlite::{Connection, params};

use crate::exchange::ExchangeNode;
use crate::provider::TurnAddress;
use crate::storage::CommittedReadRows;

use super::super::encode;
use super::exchange::TurnOwner;
use super::{ObservedAgentContent, source};

/// Append a native instruction read at the original observed turn's source tail.
pub(super) fn apply(
    connection: &Connection,
    owner: &TurnOwner,
    address: &TurnAddress,
    event: &ProviderEvent,
    now_ms: i64,
) -> Result<Option<ObservedAgentContent>> {
    let ProviderEvent::Turn {
        event: TurnEvent::InstructionRead(read),
        ..
    } = event
    else {
        return Ok(None);
    };
    if !owner.running {
        let has_native_result: bool = connection.query_row(
            "SELECT coalesce(json_type(payload, '$.turn[0].completed'), 'null') <> 'null'
             FROM observed_exchange_record WHERE id=?1",
            [&owner.id],
            |row| row.get(0),
        )?;
        ensure!(
            !has_native_result,
            "completed turn rejects instruction reads"
        );
    }
    let node = ExchangeNode::instruction_read(&owner.turn_id, read.clone());
    let exists: bool = connection.query_row(
        "SELECT EXISTS(SELECT 1 FROM observed_source_node WHERE exchange_id=?1 AND node_id=?2)",
        params![owner.id, node.id()],
        |row| row.get(0),
    )?;
    if exists {
        return Ok(Some(ObservedAgentContent::Boundary {
            exchange_id: owner.id.clone(),
        }));
    }

    let predecessor = source::predecessor(connection, &owner.id, owner.source_count)?;
    let elapsed_ms = owner.elapsed_ms.max(owner.clock.elapsed(now_ms));
    source::write_node(
        connection,
        &owner.id,
        owner.source_count,
        node.id(),
        None,
        Some(&encode(&node)?),
        None,
    )?;
    let changed = connection.execute(
        "UPDATE observed_exchange_record SET source_count=source_count+1, elapsed_ms=?2
         WHERE id=?1 AND source_count=?3 AND elapsed_ms=?4",
        params![
            owner.id,
            i64::try_from(elapsed_ms)?,
            i64::try_from(owner.source_count)?,
            i64::try_from(owner.elapsed_ms)?
        ],
    )?;
    ensure!(
        changed == 1,
        "observed instruction read changed its committed source predecessor"
    );
    Ok(Some(ObservedAgentContent::Read {
        address: address.clone(),
        edit: CommittedReadRows {
            exchange_id: owner.id.clone(),
            turn_id: owner.turn_id.clone(),
            turn_settled: !owner.running,
            clock: owner.clock,
            predecessor,
            rows: vec![node],
            elapsed_ms,
        },
    }))
}
