use std::collections::HashMap;
use std::sync::{Arc, Mutex};

use crate::error::Result;
use crate::history::HistoryStore;
use crate::history::session_cache::TaskNoticeSnapshot;
use crate::session::agents::Agent;
use crate::session::checks::{CheckRun, CheckState};
use crate::session::questions::{self, QuestionSnapshot};
use crate::session::timeline::{events, planning};
use crate::session::{
    Exchange, ExchangeState, HistoryDisposition, PlanFileStore, PlanRecord, SessionTimeline,
    TimelineEntry,
};

/// Load retained roots and the current status root without replaying summarized history.
pub(in crate::session) fn load_exchanges(
    store: &HistoryStore,
    session_id: &str,
    retained: &[String],
    timeline: &Mutex<SessionTimeline>,
    questions: &QuestionSnapshot,
) -> Result<Vec<Exchange>> {
    let mut exchanges = Vec::new();
    // A settled root is represented by its durable summary.
    for id in retained {
        if store.is_root_exchange(session_id, id)? && !store.has_exchange_summary(session_id, id)? {
            exchanges.extend(load_exchange(store, timeline, id)?);
        }
    }
    if let Some(id) = status_root(store, session_id)?
        && !exchanges.iter().any(|exchange| exchange.id == id)
        && let Some(exchange) = load_exchange(store, timeline, &id)?
    {
        exchanges.push(exchange);
        exchanges.sort_unstable_by_key(|exchange| exchange.ordinal);
    }
    questions::attach_rows(&mut exchanges, questions)?;
    Ok(exchanges)
}

/// Restore plan reports and place plan events at their source positions.
pub(in crate::session) fn attach_plans(
    store: &HistoryStore,
    session_id: &str,
    exchanges: &mut [Exchange],
    plan_file: &PlanFileStore,
    plans: &[PlanRecord],
) -> Result<()> {
    if exchanges.is_empty() {
        return Ok(());
    }
    let lifecycle = store.list_plan_lifecycle(session_id)?;
    let executions = store.list_plan_execution(session_id)?;
    for exchange in exchanges.iter_mut() {
        restore_exchange_reports(exchange, plan_file)?;
    }
    planning::attach(exchanges, plans, lifecycle, executions);
    Ok(())
}

/// Build timeline entries with sampled checks and children in creation and storage ID order.
pub(in crate::session) fn build_entries(
    exchanges: Vec<Exchange>,
    checks: Vec<CheckRun>,
    mut notices: TaskNoticeSnapshot,
    children: &[Arc<Agent>],
) -> Result<Vec<TimelineEntry>> {
    let mut entries = Vec::with_capacity(exchanges.len());
    for mut exchange in exchanges {
        if exchange.disposition() != HistoryDisposition::Current {
            continue;
        }
        if let Some(notices) = notices.by_exchange.remove(&exchange.id) {
            events::insert_session_events(&mut exchange, notices.into_values().map(Arc::new))?;
        }
        entries.push(TimelineEntry::Exchange {
            id: exchange.id.clone(),
            created_at_ms: exchange.created_at_ms,
            exchange: exchange.into(),
            agent_summaries: Vec::new(),
        });
    }
    let positions = entries
        .iter()
        .enumerate()
        .map(|(index, entry)| (entry.id(), index))
        .collect();
    attach_agents(&mut entries, &positions, children);
    append_checks(&mut entries, &positions, checks)?;
    entries.extend(
        notices
            .standalone
            .into_iter()
            .map(|event| TimelineEntry::SessionEvent {
                id: event.id.clone(),
                created_at_ms: event.created_at_ms,
                event,
            }),
    );
    entries.sort_by(|left, right| left.order_key().cmp(&right.order_key()));
    Ok(entries)
}

fn append_checks(
    entries: &mut Vec<TimelineEntry>,
    exchanges: &HashMap<String, usize>,
    checks: Vec<CheckRun>,
) -> Result<()> {
    for run in checks {
        if run.state == CheckState::Running {
            continue;
        }
        if let Some(id) = run.placement.exchange_id() {
            // Indexed pages carry checks for roots outside this live entry list.
            if let Some(&index) = exchanges.get(id) {
                entries[index]
                    .exchange_mut()
                    .expect("index contains only exchanges")
                    .record_check(run)?;
            }
            continue;
        }
        entries.push(TimelineEntry::Checks {
            id: run.id.clone(),
            created_at_ms: run.started_at_ms,
            run: run.into(),
        });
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
        let TimelineEntry::Exchange {
            agent_summaries, ..
        } = &mut entries[index]
        else {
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

pub(super) fn current_exchange<'a>(
    timeline: &'a SessionTimeline,
    id: &str,
) -> Option<&'a Exchange> {
    timeline.exchange(id).filter(|exchange| {
        !exchange.is_finished()
            || (exchange.cancellation_requested && exchange.state() == ExchangeState::Cancelled)
    })
}

/// Get the running or finalizing exchange that decides the session status.
pub(in crate::session) fn status_root(
    store: &HistoryStore,
    session_id: &str,
) -> Result<Option<String>> {
    Ok(crate::history::compaction::status_root(&store, session_id)?
        .filter(|(_, state)| matches!(state, ExchangeState::Running | ExchangeState::Finalizing))
        .map(|(id, _)| id))
}
