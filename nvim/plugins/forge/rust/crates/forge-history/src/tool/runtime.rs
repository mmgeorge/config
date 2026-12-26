use super::ToolKey;
use crate::{Context, Result};
use forge_exchange::turn::{ToolCall, ToolExecution, ToolOutputText};
use forge_provider_api::{ItemId, ToolOutcome};
use rusqlite::{Connection, params};
use serde::{Deserialize, Serialize, Serializer};

/// Retain execution facts needed to validate native callbacks after a turn ends.
#[derive(Clone, Deserialize, Serialize)]
pub struct Snapshot {
    #[serde(serialize_with = "serialize_tool_metadata")]
    pub tool: ToolCall,
    #[serde(serialize_with = "serialize_execution_metadata")]
    pub execution: ToolExecution,
}

/// One saved tool under the original exchange.
pub struct SavedTool {
    /// Stable tool row used to order activity with equal display timestamps.
    pub id: i64,
    /// The local turn row that owns this tool.
    pub turn_id: i64,
    /// Native item identity within the owning turn.
    pub item_id: ItemId,
    /// Position timestamp captured at admission.
    pub display_at_ms: i64,
    /// Most recent committed native execution facts.
    pub snapshot: Option<Snapshot>,
}

fn serialize_tool_metadata<S: Serializer>(
    tool: &ToolCall,
    serializer: S,
) -> std::result::Result<S::Ok, S::Error> {
    let mut metadata = tool.clone();
    metadata.output = ToolOutputText::default();
    metadata.change = Default::default();
    metadata.serialize(serializer)
}

fn serialize_execution_metadata<S: Serializer>(
    execution: &ToolExecution,
    serializer: S,
) -> std::result::Result<S::Ok, S::Error> {
    let mut metadata = execution.clone();
    metadata.input = ToolOutputText::default();
    metadata.remove_history_output();
    metadata.serialize(serializer)
}

impl Snapshot {
    pub(crate) fn new(tool: &ToolCall, execution: &ToolExecution) -> Self {
        let mut tool = tool.clone();
        tool.output = ToolOutputText::default();
        Self {
            tool,
            execution: execution.clone(),
        }
    }
}

/// Save the input and reported file changes under an already saved tool row.
pub(crate) fn retain_final_details(
    connection: &Connection,
    tool_key: ToolKey<'_>,
    tool: &ToolCall,
    execution: &ToolExecution,
) -> Result<()> {
    retain_input(connection, tool_key, &execution.input)?;
    if !tool.change.is_empty() {
        super::changes::record(connection, tool_key, &tool.change)?;
    }
    Ok(())
}

fn retain_input(
    connection: &Connection,
    tool_key: ToolKey<'_>,
    input: &ToolOutputText,
) -> Result<()> {
    let turn_rows = tool_key.turn_rows()?;
    let input = (!input.is_empty()).then_some(&**input);
    connection.execute(
        "UPDATE tool_call SET input_text = ?4
         WHERE exchange_id = ?1 AND turn_id = ?2 AND item_id = ?3",
        params![
            turn_rows.exchange_id,
            turn_rows.turn_id,
            tool_key.item_id,
            input
        ],
    )?;
    Ok(())
}

pub fn saved_for_exchange(
    connection: &Connection,
    exchange_id: i64,
    read_details: bool,
) -> Result<Vec<SavedTool>> {
    saved_for_scope(connection, exchange_id, read_details, None)
}

/// Load retained tools for the root turns or the specified agent's turns.
pub(crate) fn saved_for_scope(
    connection: &Connection,
    exchange_id: i64,
    read_details: bool,
    agent: Option<&str>,
) -> Result<Vec<SavedTool>> {
    let mut statement = connection.prepare_cached(
        "SELECT turn_id, item_id, display_at_ms, execution_json, native_outcome_json,
           completed_at_ms, completed_active_ms, CASE WHEN ?2 THEN input_text END, id,
           CASE WHEN ?2 THEN file_changes_json END, outcome_diagnostic
         FROM tool_call WHERE exchange_id = ?1 AND turn_id IN (SELECT id FROM turn WHERE exchange_id = ?1 AND agent_id IS ?3) ORDER BY display_at_ms, id",
    )?;
    let mut rows = statement.query(params![exchange_id, read_details, agent])?;
    let mut tools = Vec::new();
    while let Some(row) = rows.next()? {
        let id = row.get(8)?;
        let mut snapshot = SavedSnapshot::read(row, 3)?.decode(read_details)?;
        if let Some(snapshot) = snapshot.as_mut() {
            snapshot.execution.retain_saved_tool_id(id)?;
            snapshot.tool.set_saved_diagnostic(row.get(10)?);
            if read_details {
                let body: Option<String> = row.get(9)?;
                snapshot.tool.change = super::changes::read_changes(body.as_deref())?;
            }
        }
        tools.push(SavedTool {
            id,
            turn_id: row.get(0)?,
            item_id: ItemId::new(row.get::<_, String>(1)?)?,
            display_at_ms: row.get(2)?,
            snapshot,
        });
    }
    Ok(tools)
}

struct SavedSnapshot {
    execution_json: Option<String>,
    native_outcome_json: Option<String>,
    completed_at_ms: Option<i64>,
    completed_active_ms: Option<u64>,
    input_text: Option<String>,
}

impl SavedSnapshot {
    fn read(row: &rusqlite::Row<'_>, start: usize) -> rusqlite::Result<Self> {
        Ok(Self {
            execution_json: row.get(start)?,
            native_outcome_json: row.get(start + 1)?,
            completed_at_ms: row.get(start + 2)?,
            completed_active_ms: row.get(start + 3)?,
            input_text: row.get(start + 4)?,
        })
    }

    fn decode(self, read_input: bool) -> Result<Option<Snapshot>> {
        let Some(execution) = self.execution_json else {
            return Ok(None);
        };
        let mut snapshot: Snapshot = forge_protocol::codec::from_str(&execution)?;
        if read_input && let Some(text) = self.input_text {
            snapshot.execution.input = text.into();
        }
        if let Some(outcome) = self.native_outcome_json {
            let outcome: ToolOutcome = forge_protocol::codec::from_str(&outcome)?;
            snapshot.execution.restore_committed_finish(
                &mut snapshot.tool,
                outcome,
                self.completed_at_ms
                    .context("settled tool has no completion time")?,
                self.completed_active_ms,
            );
        }
        Ok(Some(snapshot))
    }
}
