use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, params};

use crate::{
    agent::Delegation,
    exchange::{Exchange, ExchangeNode},
};

use super::{ExchangeOwner, Opening, content};

pub(in crate::storage::event_store) struct ParentReference {
    pub(in crate::storage::event_store) position: i64,
    occurred_at_ms: i64,
    operation_id: String,
    child_session_id: String,
    child_exchange_id: String,
    instruction_stream: Option<String>,
    local_turn_id: Option<String>,
}

/// Read assignment introductions owned by this parent through the visible history cutoff.
pub(in crate::storage::event_store) fn parent_references(
    connection: &Connection,
    parent: ExchangeOwner<'_>,
    cutoff: i64,
    read_instruction: bool,
) -> Result<Vec<ParentReference>> {
    parent_references_between(connection, parent, i64::MIN, cutoff, read_instruction)
}

/// Read assignment introductions within one page's inclusive event range.
pub(in crate::storage::event_store) fn parent_references_between(
    connection: &Connection,
    parent: ExchangeOwner<'_>,
    first: i64,
    cutoff: i64,
    read_instruction: bool,
) -> Result<Vec<ParentReference>> {
    // Start at the selected parent's assignments, then seek each shared instruction stream.
    let mut statement = connection.prepare_cached(
        "SELECT event.event_id, event.occurred_at_ms, event.details, event.stream_id,
                child.id, child.session_id, (
                  SELECT requested.turn_id FROM session_event AS requested
                  WHERE requested.session_id = event.session_id
                    AND requested.exchange_id = event.exchange_id AND requested.kind = 'turn_requested'
                    AND requested.event_id < event.event_id AND EXISTS (
                      SELECT 1 FROM session_event AS timing WHERE timing.turn_id = requested.turn_id
                        AND timing.kind = 'turn_timing' AND timing.event_id < event.event_id
                        AND json_extract(timing.details, '$.native_started_at_ms') IS NOT NULL
                    ) AND NOT EXISTS (
                      SELECT 1 FROM session_event AS finished WHERE finished.turn_id = requested.turn_id
                        AND finished.kind = 'turn_finished' AND finished.event_id < event.event_id
                    )
                  ORDER BY requested.event_id DESC LIMIT 1
                )
         FROM delegation AS assignment
         JOIN exchange AS child ON child.id = assignment.child_exchange_id
         CROSS JOIN session_event AS event ON event.stream_id = 'exchange-prompt:' || assignment.child_exchange_id
           AND event.item_id = assignment.child_exchange_id AND event.exchange_id = assignment.parent_exchange_id
         WHERE assignment.parent_exchange_id = ?1 AND event.session_id = ?2
           AND event.kind = 'delegation' AND event.event_id BETWEEN ?3 AND ?4
         ORDER BY event.event_id",
    )?;
    let mut rows = statement.query(params![
        parent.exchange_id,
        parent.session_id,
        first,
        cutoff
    ])?;
    let mut references = Vec::new();
    while let Some(row) = rows.next()? {
        let details: String = row.get(2)?;
        let opening: Opening<'_> = serde_json::from_str(&details)?;
        let child_exchange_id: String = row.get(4)?;
        let child_session_id: String = row.get(5)?;
        ensure!(
            opening.child_exchange_id == child_exchange_id
                && opening.child_session_id == child_session_id,
            "delegation source disagrees with its admitted child"
        );
        references.push(ParentReference {
            position: row.get(0)?,
            occurred_at_ms: row.get(1)?,
            operation_id: opening.operation_id.to_owned(),
            child_session_id,
            child_exchange_id,
            instruction_stream: read_instruction.then(|| row.get(3)).transpose()?,
            local_turn_id: row.get(6)?,
        });
    }
    Ok(references)
}

impl ParentReference {
    /// Address the visible spawn using its original assignment identity.
    pub(in crate::storage::event_store) fn display(&self, parent_id: &str) -> Delegation {
        Delegation {
            id: Delegation::reference_id(parent_id, &self.child_session_id, &self.operation_id),
            parent_exchange_id: parent_id.to_owned(),
            parent_turn_id: None,
            child_agent_id: self.child_session_id.clone(),
            child_exchange_id: self.child_exchange_id.clone(),
            task: String::new(),
            created_at_ms: self.occurred_at_ms,
        }
    }

    pub(in crate::storage::event_store) fn restore(
        self,
        connection: &Connection,
        exchange: &mut Exchange,
    ) -> Result<()> {
        let mut reference = self.display(&exchange.id);
        reference.parent_turn_id = self
            .local_turn_id
            .map(|local| {
                exchange
                    .turn
                    .iter()
                    .rev()
                    .find(|turn| turn.provider().scope.turn_id.as_str() == local)
                    .map(|turn| turn.id().to_owned())
                    .context("delegation parent turn is missing")
            })
            .transpose()?;
        reference.task = match self.instruction_stream {
            Some(stream) => {
                String::from_utf8(content::read_bytes(connection, &stream, 0, usize::MAX)?.content)?
            }
            None => String::new(),
        };
        exchange.append_content_node(ExchangeNode::AgentReference { agent: reference });
        Ok(())
    }
}
