use crate::error::{Context, Result};
use crate::session::Exchange;
use crate::session::agents::Agent;
use crate::session::planning::{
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

/// Live session status owned separately from ordered transcript entries.
#[derive(Clone, Debug, PartialEq)]
pub struct StatusState {
    pub id: String,
    pub status: SessionPhase,
    /// Controls the status preview independently of retained thought messages.
    pub status_thoughts: bool,
    /// Unfinished observed child exchanges across the root session, independent of its phase.
    pub agents: Vec<StatusAgent>,
    /// Active checks independent of the main workflow phase.
    pub checks: Option<crate::session::checks::CheckStatus>,
}

impl StatusState {
    pub(crate) fn idle(session_id: &str, status_thoughts: bool) -> Self {
        Self {
            id: format!("{session_id}:status"),
            status: SessionPhase::Idle,
            status_thoughts,
            agents: Vec::new(),
            checks: None,
        }
    }

    pub(crate) fn active_comparison(
        &self,
    ) -> Option<&crate::session::state_machine::ExecutionStatus> {
        use crate::session::state_machine::WorkflowActivity;

        match &self.status {
            SessionPhase::Working {
                execution: Some(execution),
                activity: WorkflowActivity::Implementing,
                ..
            } if execution.has_comparison() && execution.progress.is_some() => Some(execution),
            _ => None,
        }
    }
}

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
        #[serde(default)]
        agent_summaries: Vec<crate::session::agents::summary::ChildSummary>,
    },
    SessionEvent {
        id: String,
        created_at_ms: i64,
        event: SessionEventRecord,
    },
    Checks {
        id: String,
        created_at_ms: i64,
        run: Box<crate::session::checks::CheckRun>,
    },
}

impl TimelineEntry {
    /// Return the stable identity used by incremental timeline reconciliation.
    pub fn id(&self) -> String {
        self.id_ref().to_owned()
    }

    fn id_ref(&self) -> &str {
        match self {
            Self::Inherited { entry, .. } => entry.id_ref(),
            Self::Exchange { id, .. } | Self::SessionEvent { id, .. } | Self::Checks { id, .. } => {
                id
            }
        }
    }

    pub(crate) fn exchange(&self) -> Option<&Exchange> {
        match self {
            Self::Exchange { exchange, .. } => Some(exchange.as_ref()),
            _ => None,
        }
    }

    pub(crate) fn exchange_mut(&mut self) -> Option<&mut Exchange> {
        match self {
            Self::Exchange { exchange, .. } => Some(exchange.as_mut()),
            _ => None,
        }
    }

    /// Replace an existing root exchange snapshot in place.
    fn replace_exchange(
        &mut self,
        replacement: Exchange,
        questions: &mut Option<crate::session::questions::QuestionRows>,
    ) -> Result<Option<bool>> {
        self.exchange_mut()
            .filter(|current| current.id == replacement.id)
            .map(|current| project_replacement(current, replacement, questions.take()))
            .transpose()
    }

    fn created_at_ms(&self) -> i64 {
        match self {
            Self::Inherited { entry, .. } => entry.created_at_ms(),
            Self::Exchange { created_at_ms, .. }
            | Self::SessionEvent { created_at_ms, .. }
            | Self::Checks { created_at_ms, .. } => *created_at_ms,
        }
    }

    pub(crate) fn display_order(&self) -> Option<order::DisplayOrder> {
        use order::{DisplayKind, DisplayOrder};
        let kind = match self {
            Self::Inherited { entry, .. } => return entry.display_order(),
            Self::Exchange { .. } => DisplayKind::Exchange,
            Self::Checks { .. } | Self::SessionEvent { .. } => DisplayKind::Notice,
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
    questions: Option<crate::session::questions::QuestionRows>,
) -> Result<bool> {
    let replacement =
        crate::session::planning::event::replacement_exchange(current, incoming, questions)?;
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
    pub session_event_list: Vec<SessionEventRecord>,
    pub plan_file: &'a PlanFileStore,
}

impl TimelineProjector {
    /// Merges durable check groups with plan-owned groups while preserving one identity per run.
    pub(crate) fn with_checks(
        mut timeline: Vec<TimelineEntry>,
        runs: Vec<crate::session::checks::CheckRun>,
    ) -> Result<Vec<TimelineEntry>> {
        let mut exchanges = HashMap::new();
        let mut entry_id = HashSet::new();
        for (index, entry) in timeline.iter().enumerate() {
            if let Some(exchange) = entry.exchange() {
                exchanges.insert(exchange.id.clone(), index);
            }
            entry_id.insert(entry.id());
        }
        for run in runs
            .into_iter()
            .filter(|run| run.state != crate::session::checks::CheckState::Running)
        {
            if let Some(owner) = run.owner.exchange_id() {
                let exchange = exchanges
                    .get(owner)
                    .and_then(|&index| timeline[index].exchange_mut())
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
        runs: Vec<crate::session::checks::CheckRun>,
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
                exchange.disposition() != crate::session::HistoryDisposition::Current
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
            session_event_list,
            plan_file,
        } = projection;
        let retired = Self::retired_exchange_ids(&interaction_list);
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
                agent_summaries: Vec::new(),
            })
            .collect::<Vec<_>>();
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
                if compaction.state == crate::session::provider::CompactionState::Running)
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
                if let Some(exchange) = entry.exchange() {
                    exchanges.insert(exchange.id.clone(), index);
                }
            }
            for (owner, events) in anchored_events {
                let exchange = exchanges
                    .get(&owner)
                    .and_then(|&index| result[index].exchange_mut())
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
            if exchange.disposition() != crate::session::HistoryDisposition::Current)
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
        if let crate::session::ExchangeNode::ImplementationReport {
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
