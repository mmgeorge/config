//! Rebuild the selected child's exchanges from saved rows.

use crate::error::{Context, Result, ensure};
use crate::session::Exchange;
use crate::session::agents::agent::{Agent, AgentInfo, finish_child_exchange};
use forge_history::timeline::children::{self, AgentDestination, SavedChildTurn};
use forge_provider_api::CompletedTurn;
use std::collections::HashMap;

impl super::HistoryStore {
    /// List the saved child destinations visible to this session.
    pub(crate) fn child_destinations(&self, session: &str) -> Result<Vec<AgentDestination>> {
        Ok(children::destinations(&self.connection, session)?)
    }

    /// Load the selected child without attaching to its provider.
    pub(crate) fn load_child(&self, viewer: &str, key: &str, exchange: &str) -> Result<Agent> {
        let saved = children::load(&self.connection, viewer, key, exchange)?;
        let info: AgentInfo = serde_json::from_str(&saved.identity_json)?;
        ensure!(info.storage_id() == key, "native child changed identity");

        let mut exchanges = Vec::with_capacity(saved.turns.len());
        let mut positions = HashMap::with_capacity(saved.turns.len());
        let mut terminal = Vec::with_capacity(saved.turns.len());
        for SavedChildTurn { id, address, started_at_ms, result_json, host_changes_json } in saved.turns {
            let position = exchanges.len();
            exchanges.push(info.open_turn_exchange(address, u64::try_from(position)? + 1, started_at_ms)?);
            positions.insert(id, position);
            terminal.push((result_json, host_changes_json));
        }
        restore_items(&mut exchanges, &positions, saved.messages, saved.tools)?;
        for (exchange, (result, host_changes)) in exchanges.iter_mut().zip(terminal) {
            restore_terminal(exchange, result.as_deref(), host_changes.as_deref())?;
        }

        let mut agent = Agent::from_parts(info, exchanges)?;
        ensure!(
            agent.parent_scope().exchange_id.as_str() == exchange,
            "native child crossed its original invocation"
        );
        agent.retire();
        Ok(agent)
    }
}

fn restore_items(
    exchanges: &mut [Exchange],
    positions: &HashMap<i64, usize>,
    messages: Vec<forge_history::message::SavedMessageRow>,
    tools: Vec<forge_history::tool::runtime::SavedTool>,
) -> Result<()> {
    let mut messages = messages.into_iter().peekable();
    for tool in tools {
        // Both queries sort by display time and row ID. Messages come first on ties.
        while messages
            .peek()
            .is_some_and(|row| row.message.opened_at_ms() <= tool.display_at_ms)
        {
            let row = messages.next().expect("message was peeked");
            let position = positions.get(&row.turn_id).context("saved message has no child turn")?;
            exchanges[*position].restore_saved_message(0, row.message)?;
        }
        let position = positions.get(&tool.turn_id).context("saved tool has no child turn")?;
        if let Some(snapshot) = tool.snapshot {
            exchanges[*position].restore_saved_tool(0, &tool.item_id, snapshot.tool, snapshot.execution)?;
        }
    }
    for row in messages {
        let position = positions.get(&row.turn_id).context("saved message has no child turn")?;
        exchanges[*position].restore_saved_message(0, row.message)?;
    }
    Ok(())
}

fn restore_terminal(
    exchange: &mut Exchange,
    result: Option<&str>,
    host_changes: Option<&str>,
) -> Result<()> {
    if let Some(json) = host_changes {
        let (approvals, files): (
            Vec<forge_exchange::approval::PermissionApprovalEvent>,
            Vec<forge_exchange::HostFileChange>,
        ) = serde_json::from_str(json)?;
        for event in approvals {
            exchange.retain_approval_terminal(&event)?;
        }
        for file in files {
            exchange.record_host_file_change(&file)?;
        }
    }
    if let Some(json) = result {
        let completed: CompletedTurn = serde_json::from_str(json)?;
        let address = exchange.turn[0].provider().clone();
        finish_child_exchange(exchange, &address, &completed, completed.result().completed_at_ms())?;
    }
    Ok(())
}
