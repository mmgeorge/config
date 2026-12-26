use std::collections::HashMap;

use crate::plan::{
    ExchangePlanEvent, PlanEventContent, PlanExecutionRecord, PlanLifecycleRecord, PlanRecord,
};
use crate::session::Exchange;

/// Attach plan events to exchange positions before constructing the timeline.
pub(in crate::session) fn attach(
    exchanges: &mut [Exchange],
    plans: &[PlanRecord],
    lifecycle: Vec<PlanLifecycleRecord>,
    executions: Vec<PlanExecutionRecord>,
) {
    let mut pending: HashMap<String, Vec<(i64, ExchangePlanEvent)>> = HashMap::new();
    for record in lifecycle {
        let Some(plan) = plans.iter().find(|plan| plan.id == record.plan_id) else {
            continue;
        };
        let created_at_ms = record.created_at_ms;
        if let Some((exchange_id, event)) = lifecycle_event(record, &plan.title) {
            pending
                .entry(exchange_id)
                .or_default()
                .push((created_at_ms, event));
        }
    }
    for execution in executions {
        for record in execution.lifecycle {
            let time = record.occurred_at_ms;
            if let Some((exchange_id, event)) = execution_event(&execution.id, record) {
                pending.entry(exchange_id).or_default().push((time, event));
            }
        }
    }
    for exchange in exchanges {
        if let Some(mut events) = pending.remove(&exchange.id) {
            events.sort_by_key(|(time, _)| *time);
            let events = events.into_iter().map(|(_, event)| event.into()).collect();
            super::events::insert_plan_events(exchange, events);
        }
    }
}

/// Materialize an anchored execution lifecycle with its durable row identity.
pub(crate) fn execution_event(
    execution_id: &str,
    record: forge_plan::PlanExecutionLifecycleRecord,
) -> Option<(String, ExchangePlanEvent)> {
    let anchor = record.anchor?;
    Some((
        anchor.exchange_id,
        ExchangePlanEvent {
            id: format!("{execution_id}:lifecycle:{}", record.sequence),
            node_count: anchor.node_count,
            occurred_at_ms: Some(record.occurred_at_ms),
            content: PlanEventContent::Execution {
                event: record.event,
            },
        },
    ))
}

/// Convert a durable lifecycle record to the exchange-owned row shared by both views.
pub(crate) fn lifecycle_event(
    record: PlanLifecycleRecord,
    plan_title: &str,
) -> Option<(String, ExchangePlanEvent)> {
    let anchor = record.anchor.as_ref()?;
    let title = if record.title.is_empty() {
        plan_title.to_owned()
    } else {
        record.title.clone()
    };
    Some((
        anchor.exchange_id.clone(),
        ExchangePlanEvent {
            id: record.id.clone(),
            node_count: anchor.node_count,
            occurred_at_ms: Some(record.created_at_ms),
            content: PlanEventContent::Lifecycle {
                title,
                lifecycle: record,
            },
        },
    ))
}
