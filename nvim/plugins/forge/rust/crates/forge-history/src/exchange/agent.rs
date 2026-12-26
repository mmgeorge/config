//! Save native child summaries and activity with their original parent exchange.

use forge_exchange::{
    Exchange,
    agent::{AgentState, ChildHistoryKey, ChildSummary},
    turn::{Turn, TurnItem, TurnState},
};
use forge_provider_api::{
    BindingId, ItemId, ThreadId,
    agent::{AgentDescription, AgentId, AgentOutcome},
};
use rusqlite::{Connection, OptionalExtension, params};

use crate::{
    Result,
    activity::write as activity,
    ensure, message,
    tool::ToolKey,
    turn::{TurnKey, record::Lifecycle},
};

/// Borrow a child's latest state and retained turns for its parent's settlement.
pub struct AgentRecord<'a> {
    /// History key, lifecycle and measured totals.
    pub summary: &'a ChildSummary,
    /// Parent agent's history key when the provider identifies a nested child.
    pub parent_key: Option<ChildHistoryKey>,
    /// Row of the root turn that admitted the child.
    pub origin_turn_id: i64,
    /// Provider binding that originally emitted the child.
    pub binding_id: &'a BindingId,
    /// Native child identity.
    pub native_id: &'a AgentId,
    /// Native thread identity when known.
    pub thread_id: Option<&'a ThreadId>,
    /// Encoded child identity and latest event.
    pub identity_json: String,
    /// Latest provider metadata for display and turn attribution.
    pub description: &'a AgentDescription,
    /// Exchanges the provider attributed to this child.
    pub exchanges: &'a [Exchange],
    /// Time of the latest child update.
    pub updated_at_ms: i64,
}

/// Save a child and its retained turns inside the parent exchange's transaction.
pub fn save(
    tx: &Connection,
    root: &Exchange,
    exchange_row_id: i64,
    agent: &AgentRecord<'_>,
) -> Result<()> {
    ensure!(
        !tx.is_autocommit(),
        "child history requires a settlement transaction"
    );
    save_summary(tx, exchange_row_id, agent)?;
    for record in agent.exchanges {
        let Some(turn) = record.turn.first() else {
            continue;
        };
        let turn_row_id = admit_turn(tx, exchange_row_id, agent, turn)?;
        let turn_id = turn_row_id.to_string();
        save_items(
            tx,
            record,
            turn,
            TurnKey {
                session_id: &root.session_id,
                exchange_id: &root.id,
                turn_id: &turn_id,
            },
            activity::TurnRowIds {
                exchange_id: exchange_row_id,
                turn_id: turn_row_id,
            },
            agent.updated_at_ms,
        )?;
        save_turn_result(
            tx,
            record,
            turn,
            exchange_row_id,
            turn_row_id,
            agent.summary,
        )?;
    }
    Ok(())
}

fn save_summary(tx: &Connection, exchange_row_id: i64, agent: &AgentRecord<'_>) -> Result<()> {
    let summary = agent.summary;
    let description = agent.description;
    let state = match summary.state {
        AgentState::Finished(AgentOutcome::Completed) => "completed",
        AgentState::Finished(AgentOutcome::Failed(_)) => "failed",
        AgentState::Finished(AgentOutcome::Interrupted) => "interrupted",
        AgentState::Finished(AgentOutcome::Closed) => "closed",
        AgentState::Active(_) => "active",
        AgentState::Unknown | AgentState::Finished(AgentOutcome::Unknown) => "incomplete",
    };
    let totals = &summary.totals;
    let (additions, deletions) = summary.line_counts.unzip();
    tx.execute(
        "INSERT INTO agent(exchange_id,id,parent_id,origin_turn_id,invocation_key,native_id,
           native_thread_id,identity_json,ancillary_json,nickname,definition,task,model_id,reasoning_effort,
           state,started_at_ms,finished_at_ms,failure_json,tool_count,tool_success_count,tool_denial_count,
           tool_duration_ms,input_tokens,cached_input_tokens,output_tokens,file_changed_count,
           file_added_line_count,file_deleted_line_count)
         VALUES (?1,?2,?3,?4,?5,?6,?7,?8,?9,?10,?11,?12,?13,?14,?15,?16,?17,?18,?19,?20,?21,?22,?23,?24,?25,?26,?27,?28)
         ON CONFLICT(exchange_id,id) DO UPDATE SET
            native_thread_id=excluded.native_thread_id,identity_json=excluded.identity_json,
            ancillary_json=excluded.ancillary_json,nickname=excluded.nickname,definition=excluded.definition,
            task=excluded.task,model_id=excluded.model_id,reasoning_effort=excluded.reasoning_effort,
            state=excluded.state,finished_at_ms=excluded.finished_at_ms,failure_json=excluded.failure_json,
            tool_count=excluded.tool_count,tool_success_count=excluded.tool_success_count,
            tool_denial_count=excluded.tool_denial_count,tool_duration_ms=excluded.tool_duration_ms,
            input_tokens=excluded.input_tokens,cached_input_tokens=excluded.cached_input_tokens,
            output_tokens=excluded.output_tokens,file_changed_count=excluded.file_changed_count,
            file_added_line_count=excluded.file_added_line_count,
            file_deleted_line_count=excluded.file_deleted_line_count",
        params![
            exchange_row_id,
            summary.key,
            agent.parent_key.as_ref().map(|key| key.0.as_str()),
            agent.origin_turn_id,
            serde_json::to_string(agent.binding_id)?,
            agent.native_id.as_str(),
            agent.thread_id.map(|id| id.as_str()),
            agent.identity_json,
            Option::<&str>::None,
            description.nickname,
            description.definition.as_deref(),
            description.task,
            description.model,
            description.reasoning_effort,
            state,
            summary.started,
            summary.finished,
            matches!(summary.state, AgentState::Finished(AgentOutcome::Failed(_) | AgentOutcome::Unknown))
                .then(|| serde_json::to_string(&summary.state))
                .transpose()?,
            totals.agent_tool_count,
            totals.agent_tool_success_count,
            totals.agent_tool_denial_count,
            totals.agent_tool_duration_ms,
            totals.agent_token_input_count,
            totals.agent_token_cached_input_count,
            totals.agent_token_output_count,
            totals.agent_file_changed_count,
            additions,
            deletions,
        ],
    )?;
    Ok(())
}

fn admit_turn(
    tx: &Connection,
    exchange_row_id: i64,
    agent: &AgentRecord<'_>,
    turn: &Turn,
) -> Result<i64> {
    let summary = agent.summary;
    let native = &turn.provider().turn_id;
    let turn_row_id = match tx
        .query_row(
            "SELECT id FROM turn WHERE exchange_id = ?1 AND agent_id = ?2 AND native_turn_id = ?3",
            params![exchange_row_id, summary.key, native.as_str()],
            |row| row.get::<_, i64>(0),
        )
        .optional()?
    {
        Some(existing) => existing,
        None => {
            let admitted = tx.execute(
                "INSERT INTO turn(exchange_id, agent_id, native_turn_id, agent_address_json,
                    provider, model_id, reasoning_effort, state, requested_at_ms, started_at_ms)
                 SELECT ?1, ?2, ?3, ?4, provider, ?5, ?6, 1, ?7, ?7 FROM turn
                 WHERE id = ?8 AND exchange_id = ?1 AND agent_id IS NULL",
                params![
                    exchange_row_id,
                    summary.key,
                    native.as_str(),
                    serde_json::to_string(turn.provider())?,
                    agent.description.model,
                    agent.description.reasoning_effort,
                    turn.started_at_ms(),
                    agent.origin_turn_id,
                ],
            )?;
            ensure!(admitted == 1, "native child turn has no root invocation");
            tx.last_insert_rowid()
        }
    };
    Ok(turn_row_id)
}

fn save_items(
    tx: &Connection,
    record: &Exchange,
    turn: &Turn,
    turn_key: TurnKey<'_>,
    turn_rows: activity::TurnRowIds,
    updated_at_ms: i64,
) -> Result<()> {
    let mut last_display_at_ms = turn.started_at_ms();
    let mut last_was_tool = false;
    for item in turn.items() {
        match item {
            TurnItem::Message { id } => {
                let Some(message) = turn.message(id) else {
                    continue;
                };
                let mut display_at_ms = message.opened_at_ms().max(last_display_at_ms);
                if last_was_tool && display_at_ms == last_display_at_ms {
                    display_at_ms += 1;
                }
                last_display_at_ms = display_at_ms;
                last_was_tool = false;
                message::save_child(tx, turn_rows, message, display_at_ms, updated_at_ms)?;
            }
            TurnItem::Tool { id } => {
                let Ok(item_id) = ItemId::new(id.clone()) else {
                    continue;
                };
                let (Some(tool), Some(execution)) = (
                    record.tool(turn.id(), &item_id),
                    record.tool_execution(turn.id(), id),
                ) else {
                    continue;
                };
                let display_at_ms = tool
                    .started_at_ms
                    .unwrap_or(last_display_at_ms)
                    .max(last_display_at_ms);
                last_display_at_ms = display_at_ms;
                last_was_tool = true;
                ToolKey {
                    turn: turn_key,
                    item_id: id,
                }
                .save_child(
                    tx,
                    tool,
                    execution,
                    record,
                    display_at_ms,
                    updated_at_ms,
                )?;
            }
        }
    }
    Ok(())
}

fn save_turn_result(
    tx: &Connection,
    record: &Exchange,
    turn: &Turn,
    exchange_row_id: i64,
    turn_row_id: i64,
    summary: &ChildSummary,
) -> Result<()> {
    if !record.host_file_changes.is_empty() || !record.approval_resolution.is_empty() {
        tx.execute(
            "UPDATE turn SET agent_effects_json = ?2 WHERE id = ?1 AND agent_id = ?3",
            params![
                turn_row_id,
                serde_json::to_string(&(&record.approval_resolution, &record.host_file_changes))?,
                summary.key,
            ],
        )?;
    }
    if let Some(result) = turn.completed() {
        crate::usage::commit_child_usage(tx, exchange_row_id, turn_row_id, &summary.key, record)?;
        let state = crate::state_code::StateCode(Lifecycle::from(result.result().outcome()));
        tx.execute(
            "UPDATE turn SET state = ?2, finished_at_ms = ?3, agent_completion_json = ?4
             WHERE id = ?1 AND agent_id = ?5",
            params![
                turn_row_id,
                state,
                turn.completed_at_ms(),
                serde_json::to_string(result)?,
                summary.key,
            ],
        )?;
    } else if let TurnState::Finished { outcome } = turn.state() {
        let state = crate::state_code::StateCode(Lifecycle::from(outcome));
        tx.execute(
            "UPDATE turn SET state = ?2, finished_at_ms = ?3
             WHERE id = ?1 AND agent_id = ?4",
            params![turn_row_id, state, turn.completed_at_ms(), summary.key],
        )?;
    }
    Ok(())
}
