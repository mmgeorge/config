//! Native observation history belongs to the delegating exchange. Saved identities grant no authority.
use crate::error::{Context, Result, ensure};
use crate::session::agents::{ObservedAgent, ObservedAgentState, summary::ChildSummary};
use crate::session::provider::ScopeOwner;
use crate::session::{Exchange, ExchangeOpening, ExchangeOutcome, ExchangeState};
use forge_history::identity::row_id;
use forge_provider_api::{ProviderEvent, TurnAddress, agent::AgentOutcome, turn::TurnOutcome};
use rusqlite::{Connection, params};

fn offline(state: &str) -> &'static str {
    match state {
        "completed" => "completed",
        "failed" => "failed",
        "interrupted" | "cancelled" => "interrupted",
        "closed" => "closed",
        "unknown" => "unknown",
        _ => "incomplete",
    }
}

/// Read compact child headers for the expanded Agents and Thought sections.
pub(crate) fn observed_summaries(
    connection: &Connection,
    exchange: i64,
) -> Result<Vec<ChildSummary>> {
    let mut statement = connection.prepare_cached(
        "SELECT id, coalesce(nickname, definition, native_id), model_id, reasoning_effort,
                state, started_at_ms, finished_at_ms, failure_json, tool_count, tool_success_count,
                tool_denial_count, tool_duration_ms, input_tokens, cached_input_tokens, output_tokens,
                file_changed_count, definition, file_added_line_count, file_deleted_line_count
         FROM agent WHERE exchange_id = ?1 ORDER BY started_at_ms, id")?;
    let mut rows = statement.query([exchange])?;
    let mut children = Vec::new();
    while let Some(row) = rows.next()? {
        let state = match offline(&row.get::<_, String>(4)?) {
            "completed" => ObservedAgentState::Finished(AgentOutcome::Completed),
            "closed" => ObservedAgentState::Finished(AgentOutcome::Closed),
            "interrupted" => ObservedAgentState::Finished(AgentOutcome::Interrupted),
            "failed" => serde_json::from_str(&row.get::<_, String>(7)?)?,
            "incomplete" => match row.get::<_, Option<String>>(7)? {
                Some(state) => serde_json::from_str(&state)?,
                None => ObservedAgentState::NotObserved,
            },
            _ => ObservedAgentState::NotObserved,
        };
        let model: Option<String> = row.get(2)?;
        let effort: Option<String> = row.get(3)?;
        let name: String = row.get(1)?;
        children.push(ChildSummary {
            key: row.get(0)?,
            native_id: None,
            name: crate::session::agents::observed::task_label(&name).to_owned(),
            profile: row.get(16)?,
            profile_pending: false,
            state,
            has_plan_edits: false,
            model: match (model, effort) {
                (Some(model), Some(effort)) => Some(format!("{model} · {effort}")),
                (model, effort) => model.or(effort),
            },
            started: row.get(5)?,
            finished: row.get(6)?,
            line_counts: row.get::<_, Option<u64>>(17)?.zip(row.get(18)?),
            totals: forge_exchange::agent::AgentTotals {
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
        });
    }
    Ok(children)
}

impl super::SqliteStore {
    pub(crate) fn observed_destinations(
        &self,
        session: &str,
    ) -> Result<Vec<crate::session::agents::observed::ObservedTimeline>> {
        let inherited =
            forge_history::fork_lineage::inherited_exchange_ids(&self.connection, session)?;
        let mut statement = self.connection.prepare_cached(
            "WITH visible(id) AS (
                 SELECT id FROM exchange WHERE session_id = ?1 AND history_disposition = 0 AND retracted_at_ms IS NULL
                 UNION ALL SELECT value FROM json_each(?2)
             )
             SELECT a.id, a.exchange_id, a.started_at_ms, coalesce(a.nickname, a.definition, a.native_id),
                    CASE WHEN a.state = 'incomplete' AND a.failure_json IS NOT NULL
                         THEN 'unknown' ELSE a.state END
             FROM visible v JOIN agent a ON a.exchange_id = v.id ORDER BY a.started_at_ms, a.exchange_id, a.id")?;
        let mut rows = statement.query(params![session, serde_json::to_string(&inherited)?])?;
        let mut destinations = Vec::new();
        while let Some(row) = rows.next()? {
            destinations.push(crate::session::agents::observed::ObservedTimeline {
                id: row.get(0)?,
                parent_exchange: forge_history::identity::read_id(row, 1)?,
                created_at_ms: row.get(2)?,
                nickname: row.get(3)?,
                state: offline(&row.get::<_, String>(4)?),
            });
        }
        Ok(destinations)
    }

    /// Resolve the selected owner and all its scoped rows in one read snapshot.
    pub(crate) fn observed_child(
        &self,
        viewer: &str,
        key: &str,
        exchange: &str,
    ) -> Result<ObservedAgent> {
        let tx = self.connection.unchecked_transaction()?;
        let id = row_id(exchange)?;
        let (visible, identity): (bool, String) = tx.query_row(
            "SELECT e.session_id=?3 AND e.history_disposition=0 AND e.retracted_at_ms IS NULL,
             a.identity_json FROM agent a JOIN exchange e ON e.id=a.exchange_id
             WHERE a.exchange_id=?1 AND a.id=?2",
            params![id, key, viewer],
            |r| Ok((r.get(0)?, r.get(1)?)),
        )?;
        ensure!(
            visible
                || forge_history::fork_lineage::inherited_exchange_ids(&tx, viewer)?.contains(&id),
            "native child is outside the selected history"
        );
        let head: crate::session::agents::observed::ObservedAgentHead =
            serde_json::from_str(&identity)?;
        ensure!(head.storage_id() == key, "native child changed identity");
        let mut records = Vec::new();
        let mut positions = std::collections::HashMap::new();
        let mut finishes = Vec::new();
        {
            let mut statement=tx.prepare_cached("SELECT id,agent_address_json,started_at_ms,agent_completion_json,agent_effects_json
                FROM turn WHERE exchange_id=?1 AND agent_id=?2 ORDER BY id")?;
            let mut rows = statement.query(params![id, key])?;
            while let Some(row) = rows.next()? {
                let address: TurnAddress = serde_json::from_str(&row.get::<_, String>(1)?)?;
                let owner = address.scope.owner();
                let started = row.get(2)?;
                let name = head.exchange_id(&address.turn_id);
                let mut record = Exchange::retained_root(
                    name.clone(),
                    owner.session_id().to_string(),
                    u64::try_from(records.len())? + 1,
                    String::new(),
                    ExchangeOpening::NativeAgent,
                    ExchangeState::Running,
                    started,
                )?;
                record.agent_id = owner.agent_id().to_string();
                record.turn.push(forge_exchange::turn::Turn::new(
                    format!("{name}:turn:1"),
                    address,
                    started,
                ));
                record.index_turns();
                positions.insert(row.get::<_, i64>(0)?, records.len());
                finishes.push((
                    row.get::<_, Option<String>>(3)?,
                    row.get::<_, Option<String>>(4)?,
                ));
                records.push(record);
            }
        }
        let messages = forge_history::message::entity::read_scope(&tx, id, Some(key))?;
        let tools = forge_history::tool::runtime::saved_for_scope(&tx, id, true, Some(key))?;
        tx.commit()?;
        let mut items = Vec::new();
        for row in messages {
            items.push((
                row.message.opened_at_ms(),
                0,
                row.id,
                row.turn_id,
                Some(row.message),
                None,
            ));
        }
        for row in tools {
            items.push((row.display_at_ms, 1, row.id, row.turn_id, None, Some(row)));
        }
        items.sort_by_key(|item| (item.0, item.1, item.2));
        for (_, _, _, turn, message, tool) in items {
            let record = &mut records[*positions.get(&turn).context("unowned child item")?];
            if let Some(message) = message {
                record.restore_saved_message(0, message)?;
            }
            if let Some(tool) = tool
                && let Some(snapshot) = tool.snapshot
            {
                record.restore_saved_tool(0, &tool.item_id, snapshot.tool, snapshot.execution)?;
            }
        }
        for (record, (finish, effects)) in records.iter_mut().zip(finishes) {
            if let Some(json) = effects {
                let (approvals, files): (
                    Vec<forge_exchange::approval::PermissionApprovalEvent>,
                    Vec<forge_exchange::HostFileChange>,
                ) = serde_json::from_str(&json)?;
                for event in approvals {
                    record.retain_approval_terminal(&event)?;
                }
                for file in files {
                    record.record_host_file_change(&file)?;
                }
            }
            let Some(json) = finish else { continue };
            let completed: forge_provider_api::CompletedTurn = serde_json::from_str(&json)?;
            let outcome = match completed.result().outcome() {
                TurnOutcome::Completed { .. } => ExchangeOutcome::Complete,
                TurnOutcome::Failed { .. } => ExchangeOutcome::Failed,
                TurnOutcome::Interrupted => ExchangeOutcome::Interrupted,
                TurnOutcome::Unknown => ExchangeOutcome::Unknown,
            };
            let at = completed.result().completed_at_ms();
            let address = record.turn[0].provider().clone();
            let event = ProviderEvent::Turn {
                thread_id: address.thread_id,
                turn_id: address.turn_id,
                event: forge_provider_api::TurnEvent::Completed(completed),
            };
            record.observe_provider_evidence(&address.scope.into(), &event, at, Vec::new())?;
            record.finish(outcome, at)?;
        }
        let mut agent = ObservedAgent::from_parts(head, records)?;
        ensure!(
            agent.parent_scope().exchange_id.as_str() == exchange,
            "native child crossed its original invocation"
        );
        agent.retire();
        Ok(agent)
    }
}

pub(crate) fn turn_id(event: &ProviderEvent) -> Option<&forge_provider_api::TurnId> {
    match event {
        ProviderEvent::Turn { turn_id, .. } | ProviderEvent::Item { turn_id, .. } => Some(turn_id),
        _ => None,
    }
}
