use crate::{Context, Result};
use rusqlite::{Connection, params};

use forge_exchange::{Delegation, Exchange, ExchangeNode};

use crate::identity::{read_optional_id, row_id};
use crate::{content, exchange::ExchangeOwner};

pub struct ParentReference {
    /// Stable row identity of the child exchange that owns the assignment.
    pub row_id: i64,
    /// Original assignment admission time in the parent timeline.
    pub display_at_ms: i64,
    /// Display name captured by the child session.
    pub name: String,
    /// Provider that owns the child's native thread.
    pub provider: String,
    /// Profile used to create the child identity.
    pub profile: String,
    /// Model selected for the child identity.
    pub model_id: String,
    /// Speed tier selected for the child identity.
    pub service_tier: forge_provider_api::ServiceTier,
    operation_id: String,
    child_session_id: String,
    child_exchange_id: String,
    instruction_stream: Option<String>,
    local_turn_id: Option<String>,
}

/// Read assignment introductions owned by this parent in display order.
pub fn parent_references(
    connection: &Connection,
    parent: ExchangeOwner<'_>,
    read_instruction: bool,
) -> Result<Vec<ParentReference>> {
    let mut statement = connection.prepare_cached(
        "SELECT child.id, child.opened_at_ms, child.assignment_operation_id,
                child.opening_stream_id, child.session_id, child.assigning_turn_id,
                session.name, session.provider, subagent.profile, subagent.model_id,
                subagent.service_tier,
                CASE WHEN child.assignment_ordinal > 1 THEN child.assignment_selection_json END
         FROM exchange AS child JOIN session ON session.id = child.session_id
         JOIN subagent ON subagent.session_id = child.session_id
         WHERE child.assigning_exchange_id = ?1 AND child.assigning_session_id = ?2
           AND child.assignment_operation_id IS NOT NULL
         ORDER BY child.opened_at_ms, child.id",
    )?;
    let mut rows = statement.query(params![row_id(parent.exchange_id)?, parent.session_id])?;
    let mut references = Vec::new();
    while let Some(row) = rows.next()? {
        let row_id: i64 = row.get(0)?;
        let provider = row.get::<_, String>(7)?;
        let model_id = row.get::<_, String>(9)?;
        let service_tier = row
            .get::<_, crate::state_code::StateCode<forge_provider_api::ServiceTier>>(10)?
            .0;
        let selection = row
            .get::<_, Option<String>>(11)?
            .map(|json| serde_json::from_str::<forge_exchange::agent::AgentSelection>(&json))
            .transpose()
            .context("decode selected model for child assignment")?;
        let (provider, model_id, service_tier) =
            selection.map_or((provider, model_id, service_tier), |selection| {
                (
                    selection.provider.as_str().to_owned(),
                    selection.model,
                    selection.service_tier,
                )
            });
        references.push(ParentReference {
            row_id,
            display_at_ms: row.get(1)?,
            name: row.get(6)?,
            provider,
            profile: row.get(8)?,
            model_id,
            service_tier,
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
    pub fn display(&self, parent_id: &str) -> Delegation {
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

    pub fn restore(self, connection: &Connection, exchange: &mut Exchange) -> Result<()> {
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
