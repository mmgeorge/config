use anyhow::{Context, Result};
use rusqlite::{Connection, params};

use crate::{
    agent::Delegation,
    exchange::{Exchange, ExchangeNode},
};

use super::{ExchangeOwner, content};
use crate::storage::event_store::admission::{read_optional_id, row_id};

pub(in crate::storage::event_store) struct ParentReference {
    /// Stable row identity of the child exchange that owns the assignment.
    pub(in crate::storage::event_store) row_id: i64,
    /// Original assignment admission time in the parent timeline.
    pub(in crate::storage::event_store) display_at_ms: i64,
    operation_id: String,
    child_session_id: String,
    child_exchange_id: String,
    instruction_stream: Option<String>,
    local_turn_id: Option<String>,
}

/// Read assignment introductions owned by this parent in display order.
pub(in crate::storage::event_store) fn parent_references(
    connection: &Connection,
    parent: ExchangeOwner<'_>,
    read_instruction: bool,
) -> Result<Vec<ParentReference>> {
    let mut statement = connection.prepare_cached(
        "SELECT id, opened_at_ms, assignment_operation_id, opening_stream_id,
                session_id, assigning_turn_id
         FROM exchange
         WHERE assigning_exchange_id = ?1 AND assigning_session_id = ?2
           AND assignment_operation_id IS NOT NULL ORDER BY opened_at_ms, id",
    )?;
    let mut rows = statement.query(params![row_id(parent.exchange_id)?, parent.session_id])?;
    let mut references = Vec::new();
    while let Some(row) = rows.next()? {
        let row_id: i64 = row.get(0)?;
        references.push(ParentReference {
            row_id,
            display_at_ms: row.get(1)?,
            operation_id: row.get(2)?,
            child_session_id: row.get(4)?,
            child_exchange_id: row_id.to_string(),
            instruction_stream: row
                .get::<_, Option<String>>(3)?
                .filter(|_| read_instruction),
            local_turn_id: read_optional_id(row, 5)?,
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
            created_at_ms: self.display_at_ms,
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
