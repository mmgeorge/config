//! Resident measurements for the managed-agent catalog.

use std::collections::HashMap;

use crate::protocol::input::{AgentSummary, AgentSummaryState};
use forge_transcript::heading::{ToolTally, tool_count_label};

use crate::session::agents::Agent;
use crate::session::provider::TurnAddress;
use crate::session::{Exchange, ExchangeState, ToolCounter};
use forge_exchange::turn::TurnState;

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
                .filter(|exchange| crate::session::updates::agent_owns_exchange(run, exchange))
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
