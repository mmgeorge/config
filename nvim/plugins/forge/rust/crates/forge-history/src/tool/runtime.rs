use super::{ToolFinish, ToolOwner, descriptor_shell};
use crate::ensure;
use crate::{Context, Result};
use crate::{exchange::ExchangeOwner, identity::row_id, turn::TurnOwner};
use forge_exchange::{
    ToolClock,
    turn::{ToolAddress, ToolCall, ToolExecution, ToolInstant, ToolOutputText},
};
use forge_provider_api::{ItemId, ToolOutcome};
use rusqlite::{Connection, OptionalExtension, params};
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
    pub fn new(tool: &ToolCall, execution: &ToolExecution) -> Self {
        let mut tool = tool.clone();
        tool.output = ToolOutputText::default();
        Self {
            tool,
            execution: execution.clone(),
        }
    }
}

pub fn retain_final_details(
    connection: &Connection,
    owner: ToolOwner<'_>,
    tool: &ToolCall,
    execution: &ToolExecution,
    occurred_at_ms: i64,
) -> Result<()> {
    retain_input(connection, owner, &execution.input)?;
    if !tool.change.is_empty() {
        owner.changes(connection, occurred_at_ms, &tool.change)?;
    }
    Ok(())
}

pub fn retain_input(
    connection: &Connection,
    owner: ToolOwner<'_>,
    input: &ToolOutputText,
) -> Result<()> {
    let address = owner.display_owner()?;
    let input = (!input.is_empty()).then_some(&**input);
    connection.execute(
        "UPDATE tool_call SET input_text = ?4
         WHERE exchange_id = ?1 AND turn_id = ?2 AND item_id = ?3",
        params![address.exchange_id, address.turn_id, owner.item_id, input],
    )?;
    Ok(())
}

pub fn find_snapshot(
    connection: &Connection,
    owner: ToolOwner<'_>,
    call: &ToolAddress,
    read_input: bool,
) -> Result<Option<Snapshot>> {
    let details: Option<(i64, SavedSnapshot)> = connection
        .query_row(
            "SELECT execution_json, native_outcome_json, completed_at_ms, completed_active_ms,
                    input_text, id
             FROM tool_call
             WHERE session_id = ?1 AND exchange_id = ?2 AND turn_id = ?3 AND item_id = ?4",
            params![
                owner.turn.session_id,
                row_id(owner.turn.exchange_id)?,
                row_id(owner.turn.turn_id)?,
                owner.item_id,
            ],
            |row| Ok((row.get(5)?, SavedSnapshot::read(row, 0)?)),
        )
        .optional()?;
    let Some((id, details)) = details else {
        return Ok(None);
    };
    let Some(snapshot) = details.decode(read_input)? else {
        return Ok(None);
    };
    ensure!(
        snapshot.execution.address == call.turn && snapshot.execution.item_id == call.item_id,
        "tool update has no exact native owner"
    );
    snapshot.execution.retain_saved_tool_id(id)?;
    Ok(Some(snapshot))
}

/// Read tools under the requested exchange without replaying native observations.
pub fn saved_for_exchange(
    connection: &Connection,
    exchange_id: i64,
    read_details: bool,
) -> Result<Vec<SavedTool>> {
    saved_for_scope(connection, exchange_id, read_details, None)
}

/// Address retained tools by their own turn owner.
pub fn saved_for_scope(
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

pub fn save_snapshot(
    connection: &Connection,
    owner: ToolOwner<'_>,
    old: &Snapshot,
    new: &Snapshot,
    instant: ToolInstant,
) -> Result<()> {
    ensure!(
        old.execution.outcome.is_none() || old.execution.outcome == new.execution.outcome,
        "tool update changes a committed outcome"
    );
    if old.tool != new.tool || old.execution != new.execution {
        if old.execution.input != new.execution.input {
            retain_input(connection, owner, &new.execution.input)?;
        }
        if old.tool.change != new.tool.change {
            owner.changes(connection, instant.wall_ms, &new.tool.change)?;
        }
        persist_snapshot(connection, owner, new, instant)?;
    }
    Ok(())
}

pub fn retain_late_outcome(
    transaction: &Connection,
    exchange: ExchangeOwner<'_>,
    previous: &ToolCall,
    current: &ToolCall,
) -> Result<()> {
    let previous = forge_exchange::ToolCounter::contribution(previous);
    let current = forge_exchange::ToolCounter::contribution(current);
    let success_delta = i64::try_from(current.completed)? - i64::try_from(previous.completed)?;
    let failure_delta = i64::try_from(current.failed)? - i64::try_from(previous.failed)?;
    let denial_delta = i64::try_from(current.denied)? - i64::try_from(previous.denied)?;
    if success_delta == 0 && failure_delta == 0 && denial_delta == 0 {
        return Ok(());
    }

    let exchange_id = row_id(exchange.exchange_id)?;
    transaction.execute(
        "UPDATE exchange_summary SET tool_success_count = tool_success_count + ?2,
           tool_failure_count = tool_failure_count + ?3, tool_denial_count = tool_denial_count + ?4
         WHERE exchange_id = ?1 AND EXISTS (
             SELECT 1 FROM exchange WHERE id = ?1 AND closed_at_ms IS NOT NULL AND state IN (3, 4, 5, 7)
         )",
        params![exchange_id, success_delta, failure_delta, denial_delta],
    )?;
    Ok(())
}

pub fn persist_snapshot(
    connection: &Connection,
    owner: ToolOwner<'_>,
    snapshot: &Snapshot,
    instant: ToolInstant,
) -> Result<()> {
    let address = owner.display_owner()?;
    let tool = &snapshot.tool;
    let execution = &snapshot.execution;
    let background = execution.is_running_background(tool);
    let duration = tool.elapsed_ms(instant);
    let changed = connection.execute(
        "UPDATE tool_call SET execution_json = ?4, title = ?5, command_shell = ?6,
           started_at_ms = ?7, started_active_ms = ?8, completed_active_ms = ?9,
           background = ?10,
           duration_ms = CASE WHEN outcome IS NULL THEN ?11 ELSE duration_ms END
         WHERE exchange_id = ?1 AND turn_id = ?2 AND item_id = ?3",
        params![
            address.exchange_id,
            address.turn_id,
            owner.item_id,
            forge_protocol::codec::to_string(snapshot)?,
            execution.descriptor.title,
            descriptor_shell(&execution.descriptor),
            tool.started_at_ms,
            tool.started_active_ms,
            tool.completed_active_ms,
            background,
            duration,
        ],
    )?;
    ensure!(changed == 1, "tool update has no matching committed owner");
    if let Some(outcome) = &execution.outcome {
        owner.finish(
            connection,
            tool.completed_at_ms.unwrap_or(instant.wall_ms),
            &ToolFinish {
                outcome: outcome.clone(),
                observed_duration_ms: duration,
                cause: None,
            },
        )?;
    }
    Ok(())
}

pub fn settled(connection: &Connection, turn: TurnOwner<'_>) -> Result<Option<bool>> {
    Ok(connection
        .query_row(
            "SELECT finished_at_ms IS NOT NULL FROM turn WHERE id = ?1 AND exchange_id = ?2",
            params![row_id(turn.turn_id)?, row_id(turn.exchange_id)?],
            |row| row.get(0),
        )
        .optional()?)
}

pub fn late_clock(connection: &Connection, owner: ExchangeOwner<'_>) -> Result<ToolClock> {
    let (elapsed_ms, closed_at_ms) = connection.query_row(
        "SELECT observed_elapsed_ms, closed_at_ms FROM exchange WHERE session_id = ?1 AND id = ?2",
        params![owner.session_id, row_id(owner.exchange_id)?],
        |row| Ok((row.get::<_, u64>(0)?, row.get::<_, Option<i64>>(1)?)),
    )?;
    Ok(ToolClock {
        clock: forge_exchange::ExchangeClock::Paused { elapsed_ms },
        running: false,
        completed_at_ms: closed_at_ms,
    })
}
