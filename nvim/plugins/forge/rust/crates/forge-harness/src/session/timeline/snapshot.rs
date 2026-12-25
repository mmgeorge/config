use std::collections::{BTreeMap, BTreeSet, HashMap, HashSet};
use std::sync::{Arc, Mutex};

use crate::error::Result;
use crate::history::HistoryStore;
use crate::history::session_cache::TaskNoticeSnapshot;
use crate::session::agents::Agent;
use crate::session::checks::{CheckRun, CheckState};
use crate::session::questions::{self, QuestionSnapshot};
use crate::session::timeline::{events, planning};
use crate::session::{
    Exchange, ExchangeState, HistoryDisposition, PlanFileStore, PlanRecord, SessionEventKind, SessionEventRecord,
    SessionTimeline, TimelineEntry,
};

/// Exchanges selected for a timeline read and the store that supplies their notices.
pub(in crate::session) struct TimelineExchanges<'a> {
    store: &'a HistoryStore,
    session_id: &'a str,
    exchanges: Vec<Exchange>,
}

impl<'a> TimelineExchanges<'a> {
    /// Load retained roots and the current compaction without replaying summarized history.
    pub(in crate::session) fn read(
        store: &'a HistoryStore,
        session_id: &'a str,
        retained: &[String],
        timeline: &Mutex<SessionTimeline>,
        questions: &QuestionSnapshot,
    ) -> Result<Self> {
        let mut exchanges = Vec::new();
        // A settled root is represented by its durable summary.
        for id in retained {
            if store.is_root_exchange(session_id, id)?
                && !store.has_exchange_summary(session_id, id)?
            {
                exchanges.extend(load_exchange(store, timeline, id)?);
            }
        }
        if let Some(id) = compaction_root(store, session_id)?
            && !exchanges.iter().any(|exchange| exchange.id == id)
            && let Some(exchange) = load_exchange(store, timeline, &id)?
        {
            exchanges.push(exchange);
            exchanges.sort_unstable_by_key(|exchange| exchange.ordinal);
        }
        questions::attach_rows(&mut exchanges, questions)?;
        Ok(Self {
            store,
            session_id,
            exchanges,
        })
    }

    /// Borrow the root exchanges loaded for this timeline.
    pub(in crate::session) fn exchanges(&self) -> &[Exchange] {
        &self.exchanges
    }

    /// Build timeline entries with sampled checks and children in creation and storage ID order.
    pub(in crate::session) fn into_entries(
        mut self,
        plan_file: &PlanFileStore,
        plan_list: &[PlanRecord],
        checks: Vec<CheckRun>,
        task_notices: Option<TaskNoticeSnapshot>,
        children: &[Arc<Agent>],
    ) -> Result<(Vec<TimelineEntry>, Option<Arc<BTreeSet<i64>>>)> {
        let (session_events, mut exchange_notices, retired) = match task_notices {
            Some(notices) => (notices.standalone, notices.by_exchange, Some(notices.retired)),
            None => (self.store.list_session_event(self.session_id)?, HashMap::new(), None),
        };
        self.attach_plans(plan_file, plan_list)?;

        let mut entries = Vec::with_capacity(self.exchanges.len());
        for mut exchange in self.exchanges {
            if exchange.disposition() != HistoryDisposition::Current {
                continue;
            }
            if let Some(notices) = exchange_notices.remove(&exchange.id) {
                events::insert_session_events(
                    &mut exchange,
                    notices.into_values().map(events::session_event),
                )?;
            }
            entries.push(TimelineEntry::Exchange {
                id: exchange.id.clone(),
                created_at_ms: exchange.created_at_ms,
                exchange: exchange.into(),
                agent_summaries: Vec::new(),
            });
        }

        if !session_events.is_empty() || !checks.is_empty() || !children.is_empty() {
            let exchanges = entries.iter().enumerate()
                .map(|(index, entry)| (entry.id(), index))
                .collect();
            append_session_events(&mut entries, &exchanges, session_events)?;
            append_checks(&mut entries, &exchanges, checks)?;
            attach_agents(&mut entries, &exchanges, children);
        }
        entries.sort_by(|left, right| left.order_key().cmp(&right.order_key()));
        Ok((entries, retired))
    }

    fn attach_plans(&mut self, plan_file: &PlanFileStore, plans: &[PlanRecord]) -> Result<()> {
        if self.exchanges.is_empty() {
            return Ok(());
        }
        let store = self.store;
        let session = self.session_id;
        let lifecycle = store.list_plan_lifecycle(session)?;
        let executions = store.list_plan_execution(session)?;
        let deviations = store.list_plan_deviation(session)?;
        let audits = store.list_plan_audit(session)?;
        let resolutions = store.list_plan_resolution(session)?;
        for exchange in &mut self.exchanges {
            restore_exchange_reports(exchange, plan_file)?;
        }
        planning::attach(
            &mut self.exchanges, plans, lifecycle, executions, resolutions, &deviations, &audits,
        );
        Ok(())
    }
}

fn append_session_events(
    entries: &mut Vec<TimelineEntry>,
    exchanges: &HashMap<String, usize>,
    notices: Vec<SessionEventRecord>,
) -> Result<()> {
    let mut anchored = BTreeMap::<_, Vec<_>>::new();
    for event in notices {
        if !show_notice(&event.detail) {
            continue;
        }
        if let Some(id) = event.placement.exchange_id() {
            if let Some((id, &index)) = exchanges.get_key_value(id) {
                anchored.entry((id, index)).or_default().push(events::session_event(event));
            }
            continue;
        }
        entries.push(TimelineEntry::SessionEvent {
            id: event.id.clone(),
            created_at_ms: event.created_at_ms,
            event,
        });
    }
    for ((_, index), events) in anchored {
        let exchange = entries[index].exchange_mut().expect("index contains only exchanges");
        events::insert_session_events(exchange, events)?;
    }
    Ok(())
}

fn show_notice(kind: &SessionEventKind) -> bool {
    match kind {
        SessionEventKind::Configuration { state, .. } => {
            matches!(state.as_str(), "failed" | "cancelled" | "interrupted")
        }
        SessionEventKind::Renamed { .. } => false,
        SessionEventKind::Compaction { compaction } => {
            compaction.state != crate::session::provider::CompactionState::Running
        }
        _ => true,
    }
}

fn append_checks(
    entries: &mut Vec<TimelineEntry>,
    exchanges: &HashMap<String, usize>,
    checks: Vec<CheckRun>,
) -> Result<()> {
    if checks.is_empty() {
        return Ok(());
    }
    let mut entry_ids: HashSet<_> = entries.iter().map(TimelineEntry::id).collect();
    for run in checks {
        if run.state == CheckState::Running {
            continue;
        }
        if let Some(id) = run.placement.exchange_id() {
            // Indexed pages carry checks for roots outside this live entry list.
            if let Some(&index) = exchanges.get(id) {
                entries[index].exchange_mut().expect("index contains only exchanges")
                    .record_check(run)?;
            }
            continue;
        }
        if entry_ids.insert(run.id.clone()) {
            entries.push(TimelineEntry::Checks {
                id: run.id.clone(),
                created_at_ms: run.started_at_ms,
                run: run.into(),
            });
        }
    }
    Ok(())
}

fn attach_agents(
    entries: &mut [TimelineEntry],
    exchanges: &HashMap<String, usize>,
    children: &[Arc<Agent>],
) {
    for agent in children {
        let Some(&index) = exchanges.get(agent.parent_scope().exchange_id.as_str()) else {
            continue;
        };
        let TimelineEntry::Exchange { agent_summaries, .. } = &mut entries[index] else {
            unreachable!("index contains only exchanges");
        };
        agent_summaries.push(agent.summary());
    }
}

fn load_exchange(
    store: &HistoryStore,
    timeline: &Mutex<SessionTimeline>,
    id: &str,
) -> Result<Option<Exchange>> {
    {
        let timeline = SessionTimeline::lock(timeline)?;
        if let Some(exchange) = current_exchange(&timeline, id) {
            return Ok(Some(exchange.clone()));
        }
    }
    store.load_exchange(id)
}

fn restore_exchange_reports(exchange: &mut Exchange, plan_file: &PlanFileStore) -> Result<()> {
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

pub(super) fn current_exchange<'a>(timeline: &'a SessionTimeline, id: &str) -> Option<&'a Exchange> {
    timeline.exchange(id).filter(|exchange| {
        !exchange.is_finished()
            || (exchange.cancellation_requested && exchange.state() == ExchangeState::Cancelled)
    })
}

pub(in crate::session) fn compaction_root(store: &HistoryStore, session_id: &str) -> Result<Option<String>> {
    Ok(store
        .compaction_status_root(session_id)?
        .filter(|(_, state)| matches!(state, ExchangeState::Running | ExchangeState::Finalizing))
        .map(|(id, _)| id))
}
