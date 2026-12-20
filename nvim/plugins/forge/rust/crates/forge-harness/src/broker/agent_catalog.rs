//! Resident measurements for the managed-agent catalog.

use std::collections::HashMap;

use forge_transcript::heading::{ToolTally, tool_count_label};
use serde::{Deserialize, Serialize};

use crate::{
    agent::Agent,
    exchange::{Exchange, ExchangeState, ToolCounter},
    provider::TurnAddress,
    turn::TurnState,
};

/// Project the latest exchange state when one exists, otherwise the agent's own lifecycle.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(untagged)]
pub enum AgentSummaryState {
    /// Preserve the identity's opening or closing state before its first assignment.
    Agent(crate::agent::AgentState),
    /// Show the most recent assignment's lifecycle.
    Exchange(ExchangeState),
}

/// Publish the latest assignment and cumulative tool usage for a managed child.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct AgentSummary {
    pub state: AgentSummaryState,
    pub elapsed_ms: u64,
    pub running_since_ms: Option<i64>,
    pub tool_label: Option<String>,
    pub run_tool_label: Option<String>,
    pub target: Option<TurnAddress>,
    pub exchange_count: usize,
    pub latest_exchange_id: Option<String>,
}

struct AgentExchangeFacts {
    id: String,
    state: ExchangeState,
    elapsed_ms: u64,
    running_since_ms: Option<i64>,
    tools: ToolCounter,
    target: Option<TurnAddress>,
}

/// Build summaries for an independent saved session view.
pub(super) fn agent_summaries(
    runs: &[Agent],
    exchanges: &[Exchange],
) -> HashMap<String, AgentSummary> {
    runs.iter()
        .map(|run| {
            let owned = exchanges
                .iter()
                .filter(|exchange| crate::timeline::agent_owns_exchange(run, exchange))
                .map(AgentExchangeFacts::capture)
                .collect::<Vec<_>>();
            (
                run.id.clone(),
                summarize(run, &owned.iter().collect::<Vec<_>>()),
            )
        })
        .collect()
}

impl AgentExchangeFacts {
    fn capture(exchange: &Exchange) -> Self {
        let state = exchange.state();
        Self {
            id: exchange.id.clone(),
            state,
            elapsed_ms: exchange.duration_ms(),
            running_since_ms: exchange
                .execution_started_at_ms()
                .filter(|_| state == ExchangeState::Running),
            tools: exchange.tool_counter,
            target: exchange
                .turn
                .iter()
                .rev()
                .find(|turn| turn.state() == TurnState::Running)
                .map(|turn| turn.provider().clone()),
        }
    }
}

fn summarize(run: &Agent, owned: &[&AgentExchangeFacts]) -> AgentSummary {
    let latest = owned
        .iter()
        .rev()
        .find(|exchange| exchange.state == ExchangeState::Running)
        .or_else(|| owned.last());
    let tool_label = latest.and_then(|exchange| tool_count_label(exchange.tools.into(), None));
    let run_tool_label = (owned.len() > 1)
        .then(|| {
            owned
                .iter()
                .fold(ToolTally::default(), |tally, exchange| ToolTally {
                    successful: tally.successful + exchange.tools.completed,
                    denied: tally.denied + exchange.tools.denied,
                    total: tally.total + exchange.tools.total,
                })
        })
        .and_then(|tally| tool_count_label(tally, None));
    AgentSummary {
        state: latest.map_or(AgentSummaryState::Agent(run.state), |exchange| {
            AgentSummaryState::Exchange(exchange.state)
        }),
        elapsed_ms: latest.map_or(0, |exchange| exchange.elapsed_ms),
        running_since_ms: latest.and_then(|exchange| exchange.running_since_ms),
        tool_label,
        run_tool_label,
        target: latest.and_then(|exchange| exchange.target.clone()),
        exchange_count: owned.len(),
        latest_exchange_id: latest.map(|exchange| exchange.id.clone()),
    }
}
