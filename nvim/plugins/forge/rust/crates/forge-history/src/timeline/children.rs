//! Read compact native child summaries for a saved exchange.

use crate::Result;
use forge_exchange::agent::{AgentState, AgentTotals, ChildSummary, task_label};
use forge_provider_api::{TurnAddress, agent::AgentOutcome};
use rusqlite::{Connection, Row, params};

/// A child transcript address and display label for the session picker.
#[derive(Clone, Debug, serde::Serialize)]
pub struct AgentDestination {
    pub id: String,
    pub parent_exchange: String,
    pub nickname: String,
    pub state: &'static str,
    pub created_at_ms: i64,
}

/// Rows from one child in one read snapshot.
pub struct SavedChild {
    pub identity_json: String,
    pub turns: Vec<SavedChildTurn>,
    pub messages: Vec<crate::message::SavedMessageRow>,
    pub tools: Vec<crate::tool::runtime::SavedTool>,
}

/// The addressed provider turn and its saved terminal metadata.
pub struct SavedChildTurn {
    pub id: i64,
    pub address: TurnAddress,
    pub started_at_ms: i64,
    pub result_json: Option<String>,
    pub host_changes_json: Option<String>,
}

/// List the saved child destinations visible in this session, including its fork prefix.
pub fn destinations(connection: &Connection, session: &str) -> Result<Vec<AgentDestination>> {
    let inherited = crate::fork_lineage::inherited_exchange_ids(connection, session)?;
    let mut statement = connection.prepare_cached(
        "WITH visible(id) AS (
             SELECT id FROM exchange WHERE session_id = ?1 AND history_disposition = 0 AND retracted_at_ms IS NULL
             UNION ALL SELECT value FROM json_each(?2)
         )
         SELECT a.id, a.exchange_id, a.started_at_ms, coalesce(a.nickname, a.definition, a.native_id),
                CASE WHEN a.state = 'incomplete' AND a.failure_json IS NOT NULL
                     THEN 'unknown' ELSE a.state END
         FROM visible v JOIN agent a ON a.exchange_id = v.id ORDER BY a.started_at_ms, a.exchange_id, a.id",
    )?;
    let mut rows = statement.query(params![session, serde_json::to_string(&inherited)?])?;
    let mut destinations = Vec::new();
    while let Some(row) = rows.next()? {
        destinations.push(AgentDestination {
            id: row.get(0)?,
            parent_exchange: crate::identity::read_id(row, 1)?,
            created_at_ms: row.get(2)?,
            nickname: row.get(3)?,
            state: settled_state_label(&row.get::<_, String>(4)?),
        });
    }
    Ok(destinations)
}

/// Read only the selected child's turns, messages and tools after verifying session visibility.
pub fn load(
    connection: &Connection,
    session: &str,
    key: &str,
    exchange: &str,
) -> Result<SavedChild> {
    let snapshot = connection.unchecked_transaction()?;
    let exchange_id = crate::identity::row_id(exchange)?;
    let (visible, identity_json): (bool, String) = snapshot.query_row(
        "SELECT e.session_id=?3 AND e.history_disposition=0 AND e.retracted_at_ms IS NULL,
         a.identity_json FROM agent a JOIN exchange e ON e.id=a.exchange_id
         WHERE a.exchange_id=?1 AND a.id=?2",
        params![exchange_id, key, session],
        |row| Ok((row.get(0)?, row.get(1)?)),
    )?;
    crate::ensure!(
        visible
            || crate::fork_lineage::inherited_exchange_ids(&snapshot, session)?
                .contains(&exchange_id),
        "native child is outside the selected history"
    );
    let turns = read_turns(&snapshot, exchange_id, key)?;
    let messages = crate::message::read_scope(&snapshot, exchange_id, Some(key))?;
    let tools = crate::tool::runtime::saved_for_scope(&snapshot, exchange_id, true, Some(key))?;
    snapshot.commit()?;
    Ok(SavedChild {
        identity_json,
        turns,
        messages,
        tools,
    })
}

fn read_turns(
    connection: &Connection,
    exchange_id: i64,
    agent: &str,
) -> Result<Vec<SavedChildTurn>> {
    let mut statement = connection.prepare_cached(
        "SELECT id,agent_address_json,started_at_ms,agent_completion_json,agent_effects_json
         FROM turn WHERE exchange_id=?1 AND agent_id=?2 ORDER BY id",
    )?;
    let mut rows = statement.query(params![exchange_id, agent])?;
    let mut turns = Vec::new();
    while let Some(row) = rows.next()? {
        turns.push(SavedChildTurn {
            id: row.get(0)?,
            address: serde_json::from_str(&row.get::<_, String>(1)?)?,
            started_at_ms: row.get(2)?,
            result_json: row.get(3)?,
            host_changes_json: row.get(4)?,
        });
    }
    Ok(turns)
}

/// Normalize persisted child states for saved inspection.
pub(crate) fn settled_state_label(state: &str) -> &'static str {
    match state {
        "completed" => "completed",
        "failed" => "failed",
        "interrupted" | "cancelled" => "interrupted",
        "closed" => "closed",
        "unknown" => "unknown",
        _ => "incomplete",
    }
}

/// Read compact child summaries in native activity order.
pub(crate) fn summaries(connection: &Connection, exchange: i64) -> Result<Vec<ChildSummary>> {
    let mut statement = connection.prepare_cached(
        "SELECT id, coalesce(nickname, definition, native_id), model_id, reasoning_effort,
                state, started_at_ms, finished_at_ms, failure_json, tool_count, tool_success_count,
                tool_denial_count, tool_duration_ms, input_tokens, cached_input_tokens, output_tokens,
                file_changed_count, definition, file_added_line_count, file_deleted_line_count
         FROM agent WHERE exchange_id = ?1 ORDER BY started_at_ms, id")?;
    let mut rows = statement.query([exchange])?;
    let mut children = Vec::new();
    while let Some(row) = rows.next()? {
        children.push(read_child(row)?);
    }
    Ok(children)
}

fn read_child(row: &Row<'_>) -> Result<ChildSummary> {
    let model = match (
        row.get::<_, Option<String>>(2)?,
        row.get::<_, Option<String>>(3)?,
    ) {
        (Some(model), Some(effort)) => Some(format!("{model} · {effort}")),
        (model, effort) => model.or(effort),
    };
    Ok(ChildSummary {
        key: row.get(0)?,
        native_id: None,
        name: task_label(&row.get::<_, String>(1)?).to_owned(),
        profile: row.get(16)?,
        profile_pending: false,
        model,
        state: read_state(row)?,
        started: row.get(5)?,
        finished: row.get(6)?,
        totals: AgentTotals {
            agent_tool_count: row.get(8)?,
            agent_tool_success_count: row.get(9)?,
            agent_tool_denial_count: row.get(10)?,
            agent_tool_duration_ms: row.get(11)?,
            agent_token_input_count: row.get(12)?,
            agent_token_cached_input_count: row.get(13)?,
            agent_token_output_count: row.get(14)?,
            agent_file_changed_count: row.get(15)?,
            ..Default::default()
        },
        line_counts: row.get::<_, Option<u64>>(17)?.zip(row.get(18)?),
        has_plan_edits: false,
    })
}

fn read_state(row: &Row<'_>) -> Result<AgentState> {
    use AgentState::{Finished, Unknown};

    Ok(match row.get::<_, String>(4)?.as_str() {
        "completed" => Finished(AgentOutcome::Completed),
        "closed" => Finished(AgentOutcome::Closed),
        "interrupted" | "cancelled" => Finished(AgentOutcome::Interrupted),
        "failed" => serde_json::from_str(&row.get::<_, String>(7)?)?,
        "unknown" => Unknown,
        _ => match row.get::<_, Option<String>>(7)? {
            Some(detail) => serde_json::from_str(&detail)?,
            None => Unknown,
        },
    })
}
