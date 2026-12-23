//! Running child agents projected for the status area.
//!
//! Live children belong to status rather than transcript history: the transcript records only
//! compact child summaries. The status therefore carries one snapshot per unfinished observed
//! child exchange, with that exchange's own clock and tool accounting so the elapsed and
//! tool-time labels keep advancing between timeline updates.

use std::collections::{HashMap, HashSet};

use serde::Serialize;

use crate::session::agents::{
    ObservedAgent, ObservedAgentAvailability, ObservedAgentKey, ObservedAgentState,
};
use crate::session::provider::ScopeOwner;
use crate::session::{Exchange, ExchangeClock, ToolTiming};

/// One unfinished child exchange as the status area renders it.
#[derive(Clone, Debug, Eq, PartialEq, Serialize)]
pub struct StatusAgent {
    /// Child exchange identity, unique across the session's delegation tree.
    pub exchange_id: String,
    /// Nesting below the root session: zero for a root's direct child.
    pub depth: usize,
    /// Stable identity of the delegating agent, absent for children of the root session.
    pub parent_id: Option<String>,
    /// Child task name.
    pub label: String,
    /// Child profile reported by the provider.
    pub profile: Option<String>,
    /// Profile lookup still in progress.
    #[serde(skip)]
    pub(crate) profile_pending: bool,
    /// Child model and reasoning effort when known.
    pub model_label: Option<String>,
    /// Whether the child exchange is still waiting to start.
    pub starting: bool,
    /// The child exchange's active execution clock.
    pub(crate) clock: ExchangeClock,
    /// The child exchange's tool interval accounting.
    pub(crate) tool_timing: ToolTiming,
    /// Successfully completed tool calls in the child exchange.
    pub tool_completed: usize,
    /// Every tool call in the child exchange, including running and failed calls.
    pub tool_total: usize,
    /// Newest readable reasoning summary of the child's running turn, when shown.
    pub reasoning_summary: Option<String>,
}

impl StatusAgent {
    /// Return the child's active execution time at `now_ms`.
    pub fn elapsed_ms(&self, now_ms: i64) -> u64 {
        if self.starting {
            0
        } else {
            self.clock.elapsed(now_ms)
        }
    }

    /// Return the union of the child's tool execution intervals at `now_ms`.
    pub fn tool_ms(&self, now_ms: i64) -> Option<u64> {
        self.tool_timing.elapsed(self.elapsed_ms(now_ms))
    }
}

struct StatusCollector<'a> {
    records: Vec<&'a ObservedAgent>,
    children_of: Vec<Vec<usize>>,
    status_thoughts: bool,
    seen: HashSet<String>,
    visited: Vec<bool>,
    result: Vec<StatusAgent>,
}

impl StatusCollector<'_> {
    fn collect(&mut self, index: usize, depth: usize, parent_id: Option<&str>) {
        if self.visited[index] {
            return;
        }
        self.visited[index] = true;
        self.collect_agent(self.records[index], depth, parent_id);

        if !self.children_of[index].is_empty() {
            let id = self.records[index].storage_id();
            for child in 0..self.children_of[index].len() {
                self.collect(self.children_of[index][child], depth + 1, Some(&id));
            }
        }
    }

    fn collect_agent(&mut self, agent: &ObservedAgent, depth: usize, parent_id: Option<&str>) {
        if agent.availability() != ObservedAgentAvailability::Available
            || matches!(agent.state(), ObservedAgentState::Finished(_))
        {
            return;
        }
        if agent.exchanges().is_empty()
            && let ObservedAgentState::Active(state) = agent.state()
        {
            let id = agent.storage_id();
            if self.seen.insert(id.clone()) {
                self.result.push(StatusAgent {
                    exchange_id: id,
                    depth,
                    parent_id: parent_id.map(str::to_owned),
                    label: agent.task_label().to_owned(),
                    profile: profile_label(agent),
                    profile_pending: agent.description().definition.is_pending(),
                    model_label: agent.model_label_for(None, " · "),
                    starting: state == forge_provider_api::agent::AgentActiveState::Starting,
                    clock: ExchangeClock::Running {
                        elapsed_ms: 0,
                        started_at_ms: agent.created_at_ms(),
                    },
                    tool_timing: crate::session::ExchangeMetrics::default().tool_timing(),
                    tool_completed: 0,
                    tool_total: 0,
                    reasoning_summary: None,
                });
            }
        }
        for exchange in agent
            .exchanges()
            .iter()
            .filter(|exchange| !exchange.is_finished())
        {
            if self.seen.insert(exchange.id.clone()) {
                self.result.push(exchange_status(
                    agent,
                    exchange,
                    depth,
                    parent_id,
                    self.status_thoughts,
                ));
            }
        }
    }
}

/// Collect every unfinished observed child exchange from the flat store in creation order.
pub(crate) fn running_agents<'source>(
    agents: impl IntoIterator<Item = &'source ObservedAgent>,
    status_thoughts: bool,
) -> Vec<StatusAgent> {
    let mut records = agents.into_iter().collect::<Vec<_>>();
    records.sort_by_cached_key(|agent| (agent.created_at_ms(), agent.storage_id()));
    let mut by_key = HashMap::with_capacity(records.len());
    let mut by_thread = HashMap::with_capacity(records.len());
    for (index, agent) in records.iter().enumerate() {
        by_key.insert(agent.key(), index);
        if let Some(thread) = agent.thread_id() {
            by_thread.insert((agent.key().binding_id(), thread), index);
        }
    }
    let mut children_of = vec![Vec::new(); records.len()];
    let mut roots = Vec::new();
    for (index, agent) in records.iter().enumerate() {
        let parent = agent
            .parent_agent_id()
            .and_then(|parent_id| {
                let parent_key =
                    ObservedAgentKey::new(agent.key().binding_id().clone(), parent_id.clone());
                by_key.get(&parent_key).copied()
            })
            .or_else(|| {
                let owner = agent.parent_scope().owner();
                (!owner.is_root())
                    .then(|| {
                        let thread = owner.thread_id();
                        by_thread.get(&(agent.key().binding_id(), &thread)).copied()
                    })
                    .flatten()
            })
            .filter(|&parent| parent != index);
        match parent {
            Some(parent) => children_of[parent].push(index),
            None => roots.push(index),
        }
    }
    let mut collector = StatusCollector {
        visited: vec![false; records.len()],
        records,
        children_of,
        status_thoughts,
        seen: HashSet::new(),
        result: Vec::new(),
    };
    for root in roots {
        collector.collect(root, 0, None);
    }
    collector.result
}

fn exchange_status(
    agent: &ObservedAgent,
    exchange: &Exchange,
    depth: usize,
    parent_id: Option<&str>,
    status_thoughts: bool,
) -> StatusAgent {
    let resolved_model = exchange.turn.last().and_then(|turn| turn.resolved_model());
    StatusAgent {
        exchange_id: exchange.id.clone(),
        depth,
        parent_id: parent_id.map(str::to_owned),
        label: agent.task_label().to_owned(),
        profile: profile_label(agent),
        profile_pending: agent.description().definition.is_pending(),
        model_label: agent
            .model_label_for(resolved_model.map(|model| model.model_id.as_str()), " · "),
        starting: false,
        clock: exchange.clock,
        tool_timing: exchange.metrics.tool_timing(),
        tool_completed: exchange.tool_counter.completed,
        tool_total: exchange.tool_counter.total,
        reasoning_summary: status_thoughts
            .then(|| exchange.latest_reasoning_summary().map(str::to_owned))
            .flatten(),
    }
}

fn profile_label(agent: &ObservedAgent) -> Option<String> {
    agent
        .description()
        .definition
        .as_deref()
        .map(str::trim)
        .filter(|profile| !profile.is_empty())
        .map(str::to_owned)
}
