use anyhow::{Result, ensure};
use rusqlite::{Connection, params};

use crate::agent::{ObservedAgentHistory, ObservedAgentKey, ObservedThreadEvent};

use super::super::{decode, encode};

/// Retain ordered provider thread evidence without rewriting prior host or native events.
pub(super) fn append(
    connection: &Connection,
    key: &ObservedAgentKey,
    event: &ObservedThreadEvent,
) -> Result<()> {
    let sequence = event.sequence().get().to_be_bytes();
    connection.execute(
        "INSERT INTO observed_thread_event(binding_id,agent_id,sequence,payload) VALUES(?1,?2,?3,?4)",
        params![key.binding_id().as_str(), key.agent_id().as_str(), sequence.as_slice(), encode(event)?],
    )?;
    Ok(())
}

/// Restore complete observed thread evidence only when the caller requests full child history.
pub(super) fn hydrate(
    connection: &Connection,
    key: &ObservedAgentKey,
    history: &mut ObservedAgentHistory,
) -> Result<()> {
    let mut statement = connection.prepare(
        "SELECT sequence,payload FROM observed_thread_event WHERE binding_id=?1 AND agent_id=?2 ORDER BY sequence",
    )?;
    let mut rows = statement.query(params![key.binding_id().as_str(), key.agent_id().as_str()])?;
    while let Some(row) = rows.next()? {
        let sequence = u64::from_be_bytes(row.get(0)?);
        let event: ObservedThreadEvent = decode(&row.get::<_, String>(1)?)?;
        ensure!(
            sequence > 0 && event.sequence().get() == sequence,
            "observed thread event changed its original order"
        );
        history.push_thread(event);
    }
    Ok(())
}
