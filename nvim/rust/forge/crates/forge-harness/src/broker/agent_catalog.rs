//! Resident measurements for the managed-agent catalog.

use std::collections::HashMap;

use forge_transcript::heading::{ToolTally, tool_count_label};
use serde::{Deserialize, Serialize};

use crate::{
    agent::{Agent, AgentTask},
    exchange::{Exchange, ExchangeState, ToolCounter},
    provider::TurnAddress,
    turn::TurnState,
};

use super::ChildExchangeRuntime;

/// Publish a child tool receipt without copying the conversation or assignment.
#[derive(Serialize)]
#[serde(tag = "status", rename_all = "snake_case")]
pub enum AgentReply {
    Admitted {
        agent: Box<Agent>,
        task: Box<AgentTask>,
        #[serde(flatten)]
        admission: AdmissionSource,
    },
    Interrupting {
        #[serde(skip_serializing_if = "Option::is_none")]
        target: Option<String>,
    },
    #[serde(untagged)]
    Message(crate::agent::AgentMessage),
    #[serde(untagged)]
    Listing { agents: Vec<AgentEntry> },
    #[serde(untagged)]
    Activity(Box<crate::agent::AgentActivity>),
    #[serde(untagged)]
    ToolOutput {
        call_ref: String,
        status: &'static str,
        failed: bool,
        output: String,
        offset: usize,
        next_offset: Option<usize>,
        total_chars: usize,
    },
}

/// Only fresh admissions carry a warning. Replays never re-read profile settings.
#[derive(Serialize)]
#[serde(untagged)]
pub enum AdmissionSource {
    New { warning: Option<String> },
    Replay { replayed: bool },
}

#[derive(Serialize)]
pub struct AgentEntry {
    agent: Agent,
    latest_task: Option<AgentTask>,
}

impl super::HarnessBroker {
    /// Include the parent only when the same prefix would select its root path.
    pub(super) fn list_managed_agents(
        &self,
        prefix: Option<&str>,
    ) -> crate::error::Result<AgentReply> {
        let mut agents = Vec::new();
        if prefix.is_none_or(|prefix| "/root".starts_with(prefix)) {
            agents.push(AgentEntry {
                agent: Agent::primary(&self.session.id, self.session.created_at_ms),
                latest_task: None,
            });
        }
        agents.extend(
            self.agent_coordinator
                .snapshot(prefix)
                .into_iter()
                .map(|(agent, latest_task)| AgentEntry { agent, latest_task }),
        );
        Ok(AgentReply::Listing { agents })
    }
}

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

/// Retain display facts for child exchanges after their execution is released.
#[derive(Default)]
pub(super) struct AgentExchangeCatalog {
    by_session: HashMap<String, Vec<AgentExchangeFacts>>,
}

struct AgentExchangeFacts {
    id: String,
    created_at_ms: i64,
    state: ExchangeState,
    elapsed_ms: u64,
    running_since_ms: Option<i64>,
    tools: ToolCounter,
    target: Option<TurnAddress>,
}

impl AgentExchangeCatalog {
    pub(super) fn from_saved(exchanges: &[Exchange]) -> Self {
        let mut catalog = Self::default();
        for exchange in exchanges {
            catalog.retain(exchange);
        }
        catalog
    }

    /// Record the committed opening of a child that can still be queued for dispatch.
    pub(super) fn admit(&mut self, task: &AgentTask) {
        self.record(
            &task.agent_id,
            AgentExchangeFacts {
                id: task.id.clone(),
                created_at_ms: task.created_at_ms,
                state: ExchangeState::Queued,
                elapsed_ms: 0,
                running_since_ms: None,
                tools: ToolCounter::default(),
                target: None,
            },
        );
    }

    /// Update the catalog after a committed close.
    pub(super) fn retain(&mut self, exchange: &Exchange) {
        self.record(&exchange.session_id, AgentExchangeFacts::capture(exchange));
    }

    fn record(&mut self, session_id: &str, facts: AgentExchangeFacts) {
        let entries = self.by_session.entry(session_id.to_owned()).or_default();
        if let Some(previous) = entries.iter_mut().find(|previous| previous.id == facts.id) {
            *previous = facts;
        } else {
            let position =
                entries.partition_point(|entry| entry.created_at_ms <= facts.created_at_ms);
            entries.insert(position, facts);
        }
    }

    /// Overlay each child's active exchange on its saved assignments before producing the packet.
    pub(super) fn summaries(
        &self,
        runs: &[Agent],
        active: &HashMap<String, ChildExchangeRuntime>,
    ) -> HashMap<String, AgentSummary> {
        runs.iter()
            .map(|run| {
                let mut facts = self
                    .by_session
                    .get(&run.id)
                    .into_iter()
                    .flatten()
                    .collect::<Vec<_>>();
                let live = active
                    .get(&run.id)
                    .map(|runtime| AgentExchangeFacts::capture(&runtime.exchange));
                if let Some(live) = &live {
                    if let Some(previous) = facts.iter_mut().find(|previous| previous.id == live.id)
                    {
                        *previous = live;
                    } else {
                        let position = facts
                            .partition_point(|entry| entry.created_at_ms <= live.created_at_ms);
                        facts.insert(position, live);
                    }
                }
                (run.id.clone(), summarize(run, &facts))
            })
            .collect()
    }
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
            created_at_ms: exchange.created_at_ms,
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
