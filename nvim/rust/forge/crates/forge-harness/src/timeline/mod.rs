use crate::agent::Agent;
use crate::error::{Context, Result};
use crate::exchange::Exchange;
use crate::plan::{
    PlanAudit, PlanDeviation, PlanExecutionRecord, PlanFileStore, PlanLifecycleRecord, PlanRecord,
    PlanResolutionRecord,
};
use crate::session::state_machine::SessionPhase;
use serde::{Deserialize, Serialize};
use std::collections::{BTreeMap, HashMap, HashSet};

pub(crate) use forge_exchange::timeline::order;
pub(crate) mod ownership;
mod planning;
pub(crate) use planning::execution_event;
mod status_agent;
pub mod stream;
pub use ownership::{TimelineEvent, TimelineOwner};
pub use status_agent::StatusAgent;
pub(crate) use status_agent::running_agents;

pub use forge_exchange::timeline::{SessionEventKind, SessionEventRecord};

/// Owns one projected timeline entry and the exchanges placed beneath it.
/// Live patches identify this entry so the renderer can borrow it from its owner.
#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum TimelineEntry {
    /// Retains a fork-time view without admitting its source exchanges as child execution state.
    Inherited {
        captured_at_ms: i64,
        entry: Box<TimelineEntry>,
    },
    Exchange {
        id: String,
        created_at_ms: i64,
        exchange: Box<Exchange>,
        agent_by_id: HashMap<String, TimelineEntry>,
    },
    AgentLifecycle {
        id: String,
        created_at_ms: i64,
        run: Box<Agent>,
        exchange: Vec<Exchange>,
        agent: Vec<TimelineEntry>,
    },
    /// Present provider-observed work without managed AgentTask controls or ownership.
    ObservedAgent {
        id: String,
        created_at_ms: i64,
        agent: Box<crate::agent::ObservedAgent>,
        children: Vec<TimelineEntry>,
    },
    SessionEvent {
        id: String,
        created_at_ms: i64,
        event: SessionEventRecord,
    },
    Checks {
        id: String,
        created_at_ms: i64,
        run: Box<crate::checks::CheckRun>,
    },
    #[serde(skip_deserializing)]
    Status {
        id: String,
        created_at_ms: i64,
        status: SessionPhase,
        /// Controls the status preview independently of retained thought messages.
        status_thoughts: bool,
        /// Unfinished managed child exchanges across the root session, independent of its phase.
        agents: Vec<StatusAgent>,
        /// Active checks independent of the main workflow phase.
        checks: Option<crate::checks::CheckStatus>,
    },
}

struct ExchangeLocation {
    entry: usize,
    route: Box<[AgentBranch]>,
    slot: ExchangeSlot,
}

#[derive(Clone)]
enum AgentBranch {
    Delegation(std::sync::Arc<str>),
    Managed(usize),
    Observed(usize),
}

#[derive(Clone, Copy)]
enum ExchangeSlot {
    Root,
    Managed(usize),
    Observed(usize),
}

impl ExchangeLocation {
    fn exchange<'entry>(
        &self,
        mut entry: &'entry TimelineEntry,
        id: &str,
    ) -> Option<&'entry Exchange> {
        for branch in &self.route {
            entry = match (entry, branch) {
                (TimelineEntry::Exchange { agent_by_id, .. }, AgentBranch::Delegation(key)) => {
                    agent_by_id.get(key.as_ref())?
                }
                (TimelineEntry::AgentLifecycle { agent, .. }, AgentBranch::Managed(position)) => {
                    agent.get(*position)?
                }
                (
                    TimelineEntry::ObservedAgent { children, .. },
                    AgentBranch::Observed(position),
                ) => children.get(*position)?,
                _ => return None,
            };
        }
        let exchange = match (entry, self.slot) {
            (TimelineEntry::Exchange { exchange, .. }, ExchangeSlot::Root) => exchange.as_ref(),
            (TimelineEntry::AgentLifecycle { exchange, .. }, ExchangeSlot::Managed(position)) => {
                exchange.get(position)?
            }
            (TimelineEntry::ObservedAgent { agent, .. }, ExchangeSlot::Observed(position)) => {
                agent.exchanges().get(position)?.as_ref()
            }
            _ => return None,
        };
        (exchange.id == id).then_some(exchange)
    }

    fn target_entry_mut<'entry>(
        &self,
        entry: &'entry mut TimelineEntry,
    ) -> Option<&'entry mut TimelineEntry> {
        target_agent_entry_mut(entry, &self.route)
    }

    fn exchange_mut<'entry>(
        &self,
        entry: &'entry mut TimelineEntry,
        id: &str,
    ) -> Option<&'entry mut Exchange> {
        let exchange = match (self.target_entry_mut(entry)?, self.slot) {
            (TimelineEntry::Exchange { exchange, .. }, ExchangeSlot::Root) => exchange.as_mut(),
            (TimelineEntry::AgentLifecycle { exchange, .. }, ExchangeSlot::Managed(position)) => {
                exchange.get_mut(position)?
            }
            (TimelineEntry::ObservedAgent { agent, .. }, ExchangeSlot::Observed(position)) => {
                agent.exchange_at_mut(position)?
            }
            _ => return None,
        };
        (exchange.id == id).then_some(exchange)
    }

    fn replace_exchange(
        &self,
        entry: &mut TimelineEntry,
        replacement: Exchange,
        questions: &mut Option<crate::question::QuestionRows>,
    ) -> Result<Option<bool>> {
        if let ExchangeSlot::Observed(_) = self.slot {
            let Some(TimelineEntry::ObservedAgent { agent, .. }) = self.target_entry_mut(entry)
            else {
                return Ok(None);
            };
            return Ok(agent.replace_exchange(replacement, questions)?);
        }
        self.exchange_mut(entry, &replacement.id)
            .map(|current| project_replacement(current, replacement, questions.take()))
            .transpose()
    }
}

fn target_agent_entry_mut<'entry>(
    mut entry: &'entry mut TimelineEntry,
    route: &[AgentBranch],
) -> Option<&'entry mut TimelineEntry> {
    for branch in route {
        entry = match (entry, branch) {
            (TimelineEntry::Exchange { agent_by_id, .. }, AgentBranch::Delegation(key)) => {
                agent_by_id.get_mut(key.as_ref())?
            }
            (TimelineEntry::AgentLifecycle { agent, .. }, AgentBranch::Managed(position)) => {
                agent.get_mut(*position)?
            }
            (TimelineEntry::ObservedAgent { children, .. }, AgentBranch::Observed(position)) => {
                children.get_mut(*position)?
            }
            _ => return None,
        };
    }
    Some(entry)
}

impl TimelineEntry {
    /// Return the stable identity used by incremental timeline reconciliation.
    pub fn id(&self) -> String {
        self.id_ref().to_owned()
    }

    fn id_ref(&self) -> &str {
        match self {
            Self::Inherited { entry, .. } => entry.id_ref(),
            Self::Exchange { id, .. }
            | Self::AgentLifecycle { id, .. }
            | Self::ObservedAgent { id, .. }
            | Self::SessionEvent { id, .. }
            | Self::Checks { id, .. }
            | Self::Status { id, .. } => id,
        }
    }

    /// Attach a provider-owned child beneath its proven immediate parent.
    pub(crate) fn attach_observed(&mut self, record: &crate::agent::ObservedAgent) -> bool {
        use crate::provider::ScopeOwner;
        let make_entry = || Self::ObservedAgent {
            id: record.storage_id(),
            created_at_ms: record.created_at_ms(),
            agent: Box::new(record.clone()),
            children: Vec::new(),
        };
        let parent = record.parent_scope().owner();
        match self {
            Self::Exchange {
                exchange,
                agent_by_id,
                ..
            } => {
                if exchange.id != record.parent_scope().exchange_id.as_str()
                    || exchange.session_id != parent.session_id().as_str()
                {
                    return false;
                }
                if parent.is_root()
                    && record
                        .parent_agent_id()
                        .is_none_or(|id| id == parent.agent_id())
                {
                    let entry = agent_by_id
                        .entry(record.storage_id())
                        .or_insert_with(make_entry);
                    return entry.attach_observed(record);
                }
                agent_by_id
                    .values_mut()
                    .any(|entry| entry.attach_observed(record))
            }
            Self::ObservedAgent {
                agent, children, ..
            } => {
                if agent.key() == record.key() {
                    **agent = record.clone();
                    return true;
                }
                if agent.key().binding_id() != record.key().binding_id() {
                    return false;
                }
                if children
                    .iter_mut()
                    .any(|entry| entry.attach_observed(record))
                {
                    return true;
                }
                if record.parent_agent_id().map_or_else(
                    || agent.thread_id() == Some(&parent.thread_id()),
                    |id| agent.key().agent_id() == id,
                ) {
                    children.push(make_entry());
                    return true;
                }
                false
            }
            _ => false,
        }
    }

    /// Locate a child only inside the exchange that originally delegated its work.
    pub(crate) fn observed_child(
        &self,
        key: &str,
        exchange: &str,
    ) -> Option<&crate::agent::ObservedAgent> {
        match self {
            Self::Exchange {
                exchange: root,
                agent_by_id,
                ..
            } if root.id == exchange => agent_by_id
                .values()
                .find_map(|entry| entry.observed_child(key, exchange)),
            Self::ObservedAgent {
                agent, children, ..
            } => {
                if agent.history_key() == key
                    && agent.parent_scope().exchange_id.as_str() == exchange
                {
                    Some(agent)
                } else {
                    children
                        .iter()
                        .find_map(|entry| entry.observed_child(key, exchange))
                }
            }
            _ => None,
        }
    }

    /// Read a parent-first snapshot without consulting any live provider.
    pub(crate) fn collect_observed(&self, result: &mut Vec<crate::agent::ObservedAgent>) {
        match self {
            Self::Exchange { agent_by_id, .. } => {
                for child in agent_by_id.values() {
                    child.collect_observed(result);
                }
            }
            Self::ObservedAgent {
                agent, children, ..
            } => {
                result.push((**agent).clone());
                for child in children {
                    child.collect_observed(result);
                }
            }
            _ => {}
        }
    }

    /// Index each contained exchange by its retained top-level presentation owner.
    fn index_exchanges(&self, owner: usize, index: &mut HashMap<String, ExchangeLocation>) {
        self.index_exchange_paths(owner, &mut Vec::new(), index);
    }

    fn index_exchange_paths(
        &self,
        owner: usize,
        route: &mut Vec<AgentBranch>,
        index: &mut HashMap<String, ExchangeLocation>,
    ) {
        let insert = |index: &mut HashMap<String, ExchangeLocation>,
                      exchange: &Exchange,
                      route: &[AgentBranch],
                      slot| {
            index.insert(
                exchange.id.clone(),
                ExchangeLocation {
                    entry: owner,
                    route: route.into(),
                    slot,
                },
            );
        };
        match self {
            Self::Exchange {
                exchange,
                agent_by_id,
                ..
            } => {
                insert(index, exchange, route, ExchangeSlot::Root);
                for (key, agent) in agent_by_id {
                    route.push(AgentBranch::Delegation(key.as_str().into()));
                    agent.index_exchange_paths(owner, route, index);
                    route.pop();
                }
            }
            Self::AgentLifecycle {
                exchange, agent, ..
            } => {
                for (position, exchange) in exchange.iter().enumerate() {
                    insert(index, exchange, route, ExchangeSlot::Managed(position));
                }
                for (position, agent) in agent.iter().enumerate() {
                    route.push(AgentBranch::Managed(position));
                    agent.index_exchange_paths(owner, route, index);
                    route.pop();
                }
            }
            Self::ObservedAgent {
                agent, children, ..
            } => {
                for (position, exchange) in agent.exchanges().iter().enumerate() {
                    insert(index, exchange, route, ExchangeSlot::Observed(position));
                }
                for (position, agent) in children.iter().enumerate() {
                    route.push(AgentBranch::Observed(position));
                    agent.index_exchange_paths(owner, route, index);
                    route.pop();
                }
            }
            _ => {}
        }
    }

    fn visit_exchanges(&self, visit: &mut impl FnMut(&Exchange)) {
        match self {
            Self::Exchange {
                exchange,
                agent_by_id,
                ..
            } => {
                visit(exchange);
                for agent in agent_by_id.values() {
                    agent.visit_exchanges(visit);
                }
            }
            Self::AgentLifecycle {
                exchange, agent, ..
            } => {
                for exchange in exchange {
                    visit(exchange);
                }
                for agent in agent {
                    agent.visit_exchanges(visit);
                }
            }
            Self::ObservedAgent {
                agent, children, ..
            } => {
                for exchange in agent.exchanges() {
                    visit(exchange);
                }
                for child in children {
                    child.visit_exchanges(visit);
                }
            }
            _ => {}
        }
    }

    fn index_managed_agents(&self, index: &mut HashMap<String, Vec<(u64, String)>>) {
        match self {
            Self::Exchange { agent_by_id, .. } => {
                for entry in agent_by_id.values() {
                    entry.index_managed_agents(index);
                }
            }
            Self::AgentLifecycle {
                run,
                exchange,
                agent,
                ..
            } => {
                index.entry(run.id.clone()).or_default().extend(
                    exchange
                        .iter()
                        .map(|exchange| (exchange.ordinal, exchange.id.clone())),
                );
                for entry in agent {
                    entry.index_managed_agents(index);
                }
            }
            _ => {}
        }
    }

    fn created_at_ms(&self) -> i64 {
        match self {
            Self::Inherited { entry, .. } => entry.created_at_ms(),
            Self::Exchange { created_at_ms, .. }
            | Self::AgentLifecycle { created_at_ms, .. }
            | Self::ObservedAgent { created_at_ms, .. }
            | Self::SessionEvent { created_at_ms, .. }
            | Self::Checks { created_at_ms, .. }
            | Self::Status { created_at_ms, .. } => *created_at_ms,
        }
    }

    pub(crate) fn active_comparison(
        &self,
    ) -> Option<&crate::session::state_machine::ExecutionStatus> {
        use crate::session::state_machine::WorkflowActivity;

        match self {
            Self::Status {
                status:
                    SessionPhase::Working {
                        execution: Some(execution),
                        activity: WorkflowActivity::Implementing,
                        ..
                    },
                ..
            } if execution.has_comparison() => Some(execution),
            _ => None,
        }
    }

    pub(crate) fn display_order(&self) -> Option<order::DisplayOrder> {
        use order::{DisplayKind, DisplayOrder};
        let kind = match self {
            Self::Inherited { entry, .. } => return entry.display_order(),
            Self::Exchange { .. } => DisplayKind::Exchange,
            Self::Checks { .. } | Self::SessionEvent { .. } => DisplayKind::Notice,
            Self::AgentLifecycle { .. } | Self::ObservedAgent { .. } => DisplayKind::Tool,
            Self::Status { .. } => return None,
        };
        let id = self.id_ref().rsplit(':').next()?.parse().ok()?;
        Some(DisplayOrder(self.created_at_ms(), kind, id))
    }

    fn order_key(&self) -> (i64, Option<order::DisplayOrder>, &str) {
        // Synthetic exchanges without a database ID retain admission order on ties.
        let fallback = match self {
            Self::Inherited { entry, .. } => return entry.order_key(),
            Self::Exchange { .. } => "",
            _ => self.id_ref(),
        };
        (self.created_at_ms(), self.display_order(), fallback)
    }
}

fn project_replacement(
    current: &mut Exchange,
    incoming: Exchange,
    questions: Option<crate::question::QuestionRows>,
) -> Result<bool> {
    let replacement = crate::plan::event::replacement_exchange(current, incoming, questions)?;
    if *current == replacement {
        current.metrics.user_wait_resume = replacement.metrics.user_wait_resume;
        return Ok(false);
    }
    *current = replacement;
    Ok(true)
}

/// Resolves durable records into one ordered session presentation.
pub struct TimelineProjector;

/// Owns one complete set of durable inputs for canonical timeline projection.
pub struct TimelineProjection<'a> {
    pub interaction_list: Vec<Exchange>,
    pub plan_list: &'a [PlanRecord],
    pub lifecycle_list: Vec<PlanLifecycleRecord>,
    pub execution_list: Vec<PlanExecutionRecord>,
    pub deviation_list: Vec<PlanDeviation>,
    pub audit_list: Vec<PlanAudit>,
    pub resolution_list: Vec<PlanResolutionRecord>,
    pub agent_run_list: Vec<Agent>,
    pub agent_exchange_list: Vec<Exchange>,
    pub session_event_list: Vec<SessionEventRecord>,
    pub plan_file: &'a PlanFileStore,
}

impl TimelineProjector {
    /// Merges durable check groups with plan-owned groups while preserving one identity per run.
    pub(crate) fn with_checks(
        mut timeline: Vec<TimelineEntry>,
        runs: Vec<crate::checks::CheckRun>,
    ) -> Result<Vec<TimelineEntry>> {
        let mut exchanges = HashMap::new();
        let mut entry_id = HashSet::new();
        for (index, entry) in timeline.iter().enumerate() {
            entry.index_exchanges(index, &mut exchanges);
            entry_id.insert(entry.id());
        }
        for run in runs
            .into_iter()
            .filter(|run| run.state != crate::checks::CheckState::Running)
        {
            if let Some(owner) = run.owner.exchange_id() {
                let exchange = exchanges
                    .get(owner)
                    .and_then(|location| {
                        location.exchange_mut(&mut timeline[location.entry], owner)
                    })
                    .with_context(|| {
                        format!("check event owner is absent from the timeline: {}", run.id)
                    })?;
                exchange.record_check(run)?;
                continue;
            }
            if entry_id.insert(run.id.clone()) {
                timeline.push(TimelineEntry::Checks {
                    id: run.id.clone(),

                    created_at_ms: run.started_at_ms,
                    run: run.into(),
                });
            }
        }
        timeline.sort_by(|left, right| left.order_key().cmp(&right.order_key()));
        Ok(timeline)
    }

    pub(crate) fn with_history(
        timeline: Vec<TimelineEntry>,
        runs: Vec<crate::checks::CheckRun>,
        retired: &HashSet<String>,
    ) -> Result<Vec<TimelineEntry>> {
        Self::with_checks(
            timeline,
            runs.into_iter()
                .filter(|run| {
                    run.owner
                        .exchange_id()
                        .is_none_or(|owner| !retired.contains(owner))
                })
                .collect(),
        )
    }

    /// Capture the IDs whose independently stored events should stay retired.
    pub(crate) fn retired_exchange_ids<'exchange>(
        exchanges: impl IntoIterator<Item = &'exchange Exchange>,
    ) -> HashSet<String> {
        exchanges
            .into_iter()
            .filter(|exchange| {
                exchange.disposition() != crate::exchange::HistoryDisposition::Current
            })
            .map(|exchange| exchange.id.clone())
            .collect()
    }
    /// Build one stable session timeline from interactions and plan lifecycle records.
    pub fn build(projection: TimelineProjection<'_>) -> Result<Vec<TimelineEntry>> {
        let TimelineProjection {
            interaction_list,
            plan_list,
            lifecycle_list,
            execution_list,
            deviation_list,
            audit_list,
            resolution_list,
            agent_run_list,
            agent_exchange_list,
            session_event_list,
            plan_file,
        } = projection;
        let retired =
            Self::retired_exchange_ids(interaction_list.iter().chain(&agent_exchange_list));
        let mut interaction_list = interaction_list;
        for exchange in &mut interaction_list {
            restore_exchange_reports(exchange, plan_file)?;
        }

        planning::attach(
            &mut interaction_list,
            plan_list,
            lifecycle_list,
            execution_list,
            resolution_list,
            &deviation_list,
            &audit_list,
        );
        let mut result = interaction_list
            .into_iter()
            .map(|exchange| TimelineEntry::Exchange {
                id: exchange.id.clone(),

                created_at_ms: exchange.created_at_ms,
                exchange: exchange.into(),

                agent_by_id: HashMap::new(),
            })
            .collect::<Vec<_>>();
        project_agent_tree(&mut result, agent_run_list, agent_exchange_list);
        let mut anchored_events = BTreeMap::<String, Vec<_>>::new();
        for event in session_event_list {
            if event
                .owner
                .exchange_id()
                .is_some_and(|owner| retired.contains(owner))
            {
                continue;
            }
            if matches!(&event.detail, SessionEventKind::Configuration { state, .. }
                if !matches!(state.as_str(), "failed" | "cancelled" | "interrupted"))
            {
                continue;
            }
            if matches!(&event.detail, SessionEventKind::Renamed { .. }) {
                continue;
            }
            if matches!(&event.detail, SessionEventKind::Compaction { compaction }
                if compaction.state == crate::provider::CompactionState::Running)
            {
                continue;
            }
            if let Some(owner) = event.owner.exchange_id() {
                anchored_events
                    .entry(owner.to_owned())
                    .or_default()
                    .push(std::sync::Arc::new(TimelineEvent::Session {
                        event: Box::new(event),
                    }));
                continue;
            }
            result.push(TimelineEntry::SessionEvent {
                id: event.id.clone(),
                created_at_ms: event.created_at_ms,
                event,
            });
        }
        if !anchored_events.is_empty() {
            let mut exchanges = HashMap::new();
            for (index, entry) in result.iter().enumerate() {
                entry.index_exchanges(index, &mut exchanges);
            }
            for (owner, events) in anchored_events {
                let exchange = exchanges
                    .get(&owner)
                    .and_then(|location| location.exchange_mut(&mut result[location.entry], &owner))
                    .with_context(|| {
                        format!(
                            "session event owner is absent from the timeline: {}",
                            events[0].id()
                        )
                    })?;
                ownership::insert_session_events(exchange, events)?;
            }
        }
        result.retain(|entry| {
            !matches!(entry, TimelineEntry::Exchange { exchange, .. }
            if exchange.disposition() != crate::exchange::HistoryDisposition::Current)
        });
        result.sort_by(|left, right| left.order_key().cmp(&right.order_key()));
        Ok(result)
    }
}

pub(crate) fn restore_exchange_reports(
    exchange: &mut Exchange,
    plan_file: &PlanFileStore,
) -> Result<()> {
    let mut failure: Option<crate::error::HarnessError> = None;
    exchange.node_list.visit_mut(|node| {
        if let crate::exchange::ExchangeNode::ImplementationReport {
            reference, report, ..
        } = node
        {
            match plan_file.implementation_report(reference) {
                Ok(loaded) => *report = Some(loaded),
                Err(error) => {
                    failure = Some(match failure.take() {
                        Some(primary) => primary.with_secondary(error),
                        None => error,
                    });
                }
            }
        }
    });
    match failure {
        Some(error) => Err(error),
        None => Ok(()),
    }
}

/// Match a catalog run to metadata retained by that run or its independent child session.
pub(crate) fn agent_owns_exchange(run: &Agent, exchange: &Exchange) -> bool {
    exchange.agent_id == run.id
        || (exchange.session_id == run.id
            && exchange.agent_id == forge_thread_identity::primary_agent_id(&run.id))
}

fn project_agent_tree(
    result: &mut Vec<TimelineEntry>,
    agent_run_list: Vec<Agent>,
    agent_exchange_list: Vec<Exchange>,
) {
    let run_by_id: HashMap<_, _> = agent_run_list
        .iter()
        .map(|run| (run.id.as_str(), run))
        .collect();
    let mut delegated_agent = HashSet::new();
    let mut attached_exchange = HashSet::new();
    for exchange in &agent_exchange_list {
        for delegation in delegations(exchange) {
            delegated_agent.insert(delegation.child_agent_id.clone());
            attached_exchange.insert(delegation.child_exchange_id.clone());
        }
    }
    let mut placement = HashMap::<String, BTreeMap<usize, Vec<String>>>::new();
    for (index, entry) in result.iter().enumerate() {
        if let TimelineEntry::Exchange { exchange, .. } = entry {
            for delegation in delegations(exchange) {
                placement
                    .entry(delegation.child_agent_id.clone())
                    .or_default()
                    .entry(index)
                    .or_default()
                    .push(delegation.child_exchange_id.clone());
                attached_exchange.insert(delegation.child_exchange_id.clone());
            }
        }
    }
    let mut exchange_by_id = HashMap::new();
    let mut unattached_by_run = HashMap::<String, Vec<String>>::new();
    for exchange in agent_exchange_list {
        if exchange.disposition() != crate::exchange::HistoryDisposition::Current {
            continue;
        }
        if !attached_exchange.contains(&exchange.id)
            && let Some(run) = run_by_id.get(exchange.agent_id.as_str()).or_else(|| {
                run_by_id
                    .get(exchange.session_id.as_str())
                    .filter(|run| agent_owns_exchange(run, &exchange))
            })
        {
            unattached_by_run
                .entry(run.id.clone())
                .or_default()
                .push(exchange.id.clone());
        }
        exchange_by_id.insert(exchange.id.clone(), exchange);
    }
    for run in &agent_run_list {
        let mut unattached = unattached_by_run.remove(&run.id).unwrap_or_default();
        if let Some(parents) = placement.remove(&run.id) {
            for (index, mut exchanges) in parents {
                exchanges.append(&mut unattached);
                let entry = build_agent_entry(run, &exchanges, &run_by_id, &mut exchange_by_id);
                let TimelineEntry::Exchange { agent_by_id, .. } = &mut result[index] else {
                    unreachable!("managed child placement references a root exchange");
                };
                agent_by_id.insert(run.id.clone(), entry);
            }
        } else if !delegated_agent.contains(&run.id) {
            result.push(build_agent_entry(
                run,
                &unattached,
                &run_by_id,
                &mut exchange_by_id,
            ));
        }
    }
}

fn delegations(exchange: &Exchange) -> impl Iterator<Item = &crate::agent::Delegation> {
    exchange.node_list.iter().filter_map(|node| match node {
        crate::exchange::ExchangeNode::AgentReference { agent } => Some(agent),
        _ => None,
    })
}

/// Move the exchanges belonging to each delegation edge into that edge's entry.
fn build_agent_entry(
    run: &Agent,
    exchange_id: &[String],
    run_by_id: &HashMap<&str, &Agent>,
    exchange_by_id: &mut HashMap<String, Exchange>,
) -> TimelineEntry {
    let mut interaction: Vec<_> = exchange_id
        .iter()
        .filter_map(|id| {
            if exchange_by_id
                .get(id)
                .is_some_and(|exchange| agent_owns_exchange(run, exchange))
            {
                exchange_by_id.remove(id)
            } else {
                None
            }
        })
        .collect();
    interaction.sort_by_key(|exchange| exchange.ordinal);
    let mut agent = Vec::new();
    for exchange in &interaction {
        for delegation in delegations(exchange) {
            if let Some(run) = run_by_id.get(delegation.child_agent_id.as_str()) {
                let mut child = build_agent_entry(
                    run,
                    std::slice::from_ref(&delegation.child_exchange_id),
                    run_by_id,
                    exchange_by_id,
                );
                if let TimelineEntry::AgentLifecycle { id, .. } = &mut child {
                    *id = delegation.id.clone();
                }
                agent.push(child);
            }
        }
    }
    TimelineEntry::AgentLifecycle {
        id: run.id.clone(),

        created_at_ms: run.created_at_ms,

        exchange: interaction,
        run: Box::new(run.clone()),

        agent,
    }
}
