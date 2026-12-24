//! Collect running child agents for the status area.
//!
//! Live children belong to status rather than transcript history: the transcript records only
//! compact child summaries. The status therefore carries one snapshot per unfinished
//! child exchange, with that exchange's own clock and tool accounting so the elapsed and
//! tool-time labels keep advancing between timeline updates.

use std::collections::{HashMap, HashSet};

use crate::session::agents::{
    Agent, AgentAvailability, AgentKey, AgentState,
};
use crate::session::provider::ThreadScope;
use crate::session::{Exchange, ExchangeClock};
pub use forge_transcript::status::StatusAgent;

struct StatusCollector<'a> {
    records: Vec<&'a Agent>,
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

    fn collect_agent(&mut self, agent: &Agent, depth: usize, parent_id: Option<&str>) {
        if agent.availability() != AgentAvailability::Available
            || matches!(agent.state(), AgentState::Finished(_))
        {
            return;
        }
        if agent.exchanges().is_empty()
            && let AgentState::Active(state) = agent.state()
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

/// Collect unfinished child exchanges in creation order within each delegation group.
pub(crate) fn running_agents<'source>(
    agents: impl IntoIterator<Item = &'source Agent>,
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
                    AgentKey::new(agent.key().binding_id().clone(), parent_id.clone());
                by_key.get(&parent_key).copied()
            })
            .or_else(|| {
                let parent_thread = agent.parent_scope().thread();
                (!parent_thread.is_root())
                    .then(|| {
                        let thread_id = parent_thread.thread_id();
                        by_thread.get(&(agent.key().binding_id(), &thread_id)).copied()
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
    agent: &Agent,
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

fn profile_label(agent: &Agent) -> Option<String> {
    agent
        .description()
        .definition
        .as_deref()
        .map(str::trim)
        .filter(|profile| !profile.is_empty())
        .map(str::to_owned)
}
