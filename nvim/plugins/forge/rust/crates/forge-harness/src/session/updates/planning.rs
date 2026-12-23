use std::collections::HashMap;

use crate::session::planning::{
    ExchangePlanEvent, PlanAudit, PlanDeviation, PlanEventContent, PlanExecutionRecord,
    PlanLifecycleKind, PlanLifecycleRecord, PlanRecord, PlanResolutionRecord,
};
use crate::session::{Exchange, ExchangeNode};

/// Attach plan audit content to exchange positions before constructing the timeline.
pub(super) fn attach(
    exchanges: &mut [Exchange],
    plans: &[PlanRecord],
    lifecycle: Vec<PlanLifecycleRecord>,
    executions: Vec<PlanExecutionRecord>,
    resolutions: Vec<PlanResolutionRecord>,
    deviations: &[PlanDeviation],
    audits: &[PlanAudit],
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
    for resolution in resolutions {
        let anchor = resolution.anchor.clone();
        if let Some(anchor) = anchor {
            let deviation = deviations
                .iter()
                .filter(|record| resolution.deviation_ids.contains(&record.id))
                .cloned()
                .collect();
            let audit = audits
                .iter()
                .find(|record| record.id == resolution.audit_id)
                .cloned();
            pending.entry(anchor.exchange_id).or_default().push((
                resolution.resolved_at_ms,
                ExchangePlanEvent {
                    id: resolution.id.clone(),
                    node_count: anchor.node_count,
                    occurred_at_ms: Some(resolution.resolved_at_ms),
                    content: PlanEventContent::Resolution {
                        resolution,
                        deviation,
                        audit,
                    },
                },
            ));
        }
    }
    for exchange in exchanges {
        if let Some(mut events) = pending.remove(&exchange.id) {
            events.sort_by_key(|(time, _)| *time);
            let events = pair_questions(events).into_iter().map(Into::into).collect();
            crate::session::planning::event::insert_events(exchange, events);
        }
        // The timeline snapshot carries current selections without changing the durable plan owner.
        if let Some(elicitation) = plans.iter()
            .filter_map(|plan| plan.elicitation.as_ref())
            .find(|elicitation| exchange.node_list.iter().any(|node| matches!(node,
                ExchangeNode::PlanEvent { event } if matches!(&event.content,
                    PlanEventContent::Lifecycle { lifecycle, .. }
                    if lifecycle.kind == PlanLifecycleKind::QuestionAsked
                        && lifecycle.question.as_ref().is_some_and(|question| question.id == elicitation.question_set.id)))))
        {
            exchange.set_elicitation(Some(elicitation.clone()));
        }
    }
}

/// Materialize an anchored execution lifecycle with its durable row identity.
pub(crate) fn execution_event(
    execution_id: &str,
    record: crate::session::planning::execution::PlanExecutionLifecycleRecord,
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

/// Convert a durable lifecycle record to the exchange-owned row shared by both projections.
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

/// Retain question position and attach recorded answers without consuming the answer event.
fn pair_questions(events: Vec<(i64, ExchangePlanEvent)>) -> Vec<ExchangePlanEvent> {
    let mut paired: Vec<ExchangePlanEvent> = Vec::new();
    for (_, event) in events {
        if let PlanEventContent::Lifecycle { lifecycle, .. } = &event.content
            && matches!(
                lifecycle.kind,
                PlanLifecycleKind::QuestionAnswered | PlanLifecycleKind::QuestionWithdrawn
            )
                && let Some(question) = &lifecycle.question
                    && let Some(prior) = paired.iter_mut().rev().find(|prior| matches!(&prior.content,
                        PlanEventContent::Lifecycle { lifecycle: asked, .. }
                        if asked.kind == PlanLifecycleKind::QuestionAsked && asked.question.as_ref().is_some_and(|asked|
                            asked.questions.iter().map(|question| &question.id).eq(question.questions.iter().map(|question| &question.id)))))
                        && let PlanEventContent::Lifecycle { lifecycle: asked, .. } = &mut prior.content {
                            asked.answer = lifecycle.answer.clone();
                        }
        paired.push(event);
    }
    paired
}
