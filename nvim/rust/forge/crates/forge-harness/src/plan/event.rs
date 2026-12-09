use std::{
    collections::{HashMap, HashSet},
    sync::Arc,
};

use serde::{Deserialize, Serialize};

use super::{
    PlanAudit, PlanDeviation, PlanExecutionLifecycleEvent, PlanLifecycleRecord,
    PlanResolutionRecord,
};
use crate::exchange::{Exchange, ExchangeNode};

#[derive(Clone, Debug, Deserialize, Serialize)]
/// Identifies a boundary in an exchange's append-only source node sequence.
pub struct ExchangeAnchor {
    /// Durable exchange identity created by admission.
    pub exchange_id: String,
    /// Number of source nodes preceding the event, excluding derived plan content.
    pub node_count: usize,
}

impl ExchangeAnchor {
    /// Capture the next insertion position without counting derived planning nodes.
    pub fn capture(exchange: &Exchange) -> Self {
        Self {
            exchange_id: exchange.id.clone(),
            node_count: exchange.source_node_count(),
        }
    }
}

#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
/// Supplies planning content at an exchange-owned timeline position.
pub enum PlanEventContent {
    /// Plan review or question audit content with its recorded title.
    Lifecycle {
        title: String,
        lifecycle: PlanLifecycleRecord,
    },
    /// Scheduler transition or deviation emitted by execution.
    Execution { event: PlanExecutionLifecycleEvent },
    /// Terminal execution evidence and its audit references.
    Resolution {
        resolution: PlanResolutionRecord,
        deviation: Vec<PlanDeviation>,
        audit: Option<PlanAudit>,
    },
}

#[derive(Clone, Debug, Deserialize, Serialize)]
/// Retains a stable event identity while the owning exchange streams new content.
pub struct ExchangePlanEvent {
    /// Stable audit identity reused for folds and live replacement.
    pub id: String,
    /// Source boundary captured when the event was recorded.
    pub node_count: usize,
    /// When the event happened, from its durable record. The source boundary cannot tell a
    /// result the turn produced from a decision recorded after the turn ended, because both
    /// follow the turn's last node; the time can.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub occurred_at_ms: Option<i64>,
    /// Resolved content for the exchange's renderer.
    pub content: PlanEventContent,
}

/// Merge derived planning content without moving it when provider nodes are appended.
pub(crate) fn insert_events(exchange: &mut Exchange, mut events: Vec<Arc<ExchangePlanEvent>>) {
    exchange
        .node_list
        .retain(|node| !matches!(node, ExchangeNode::PlanEvent { .. }));
    events.sort_by_key(|event| event.node_count);
    let source = std::mem::take(&mut exchange.node_list);
    let source_count = source.len();
    let mut ordered = Vec::with_capacity(source_count + events.len());
    let mut events = events.into_iter().peekable();
    let mut position = 0;
    for node in source {
        while let Some(event) = events.next_if(|event| event.node_count <= position) {
            ordered.push(ExchangeNode::PlanEvent { event });
        }
        position += usize::from(!node.is_derived());
        ordered.push(node);
    }
    ordered.extend(events.map(|event| ExchangeNode::PlanEvent { event }));
    exchange.node_list = ordered.into();
    exchange.reanchor_content();
}

/// Preserve derived events when live provider updates replace the exchange's source state.
///
/// Keep previously projected and newly committed planning events at their recorded anchors.
/// Use authoritative question rows when supplied, otherwise carry each question after the
/// source node it followed in the previous projection.
/// Share retained question payloads and check evidence until replacement commits.
pub(crate) fn replacement_exchange(
    current: &Exchange,
    mut replacement: Exchange,
    questions: Option<crate::question::QuestionRows>,
) -> anyhow::Result<Exchange> {
    let mut seen = HashSet::new();
    let events = current
        .node_list
        .iter()
        .chain(replacement.node_list.iter())
        .filter_map(|node| match node {
            ExchangeNode::PlanEvent { event } if seen.insert(event.id.clone()) => {
                Some(Arc::clone(event))
            }
            _ => None,
        })
        .collect();
    if let Some(questions) = questions {
        questions.apply(&mut replacement);
    } else {
        carry_projected_questions(current, &mut replacement);
    }
    insert_events(&mut replacement, events);
    for run in current.check_records() {
        replacement.record_check(Arc::clone(run))?;
    }
    let mut timeline_events = Vec::new();
    for node in &current.node_list {
        if let ExchangeNode::TimelineEvent { event } = node {
            match event.as_ref() {
                crate::timeline::TimelineEvent::Check { run } => {
                    replacement.record_check(Arc::clone(run))?;
                }
                crate::timeline::TimelineEvent::Session { .. } => {
                    timeline_events.push(Arc::clone(event));
                }
            }
        }
    }
    crate::timeline::ownership::insert_session_events(&mut replacement, timeline_events)?;
    Ok(replacement)
}

/// Place each question row `current` projected after the stored node it followed there.
///
/// A row whose preceding stored node the replacement lacks goes last, where a snapshot puts a
/// question whose asking call it cannot find.
fn carry_projected_questions(current: &Exchange, replacement: &mut Exchange) {
    if !current
        .node_list
        .iter()
        .any(ExchangeNode::is_projected_question)
    {
        return;
    }
    let mut source_position = HashMap::with_capacity(replacement.node_list.len());
    for (position, node) in replacement.node_list.iter().enumerate() {
        source_position.entry(node.id()).or_insert(position + 1);
    }
    let mut after = HashMap::<usize, Vec<&ExchangeNode>>::new();
    let mut unanchored = Vec::new();
    let mut question_count = 0;
    let mut preceding = None;
    for node in &current.node_list {
        if node.is_projected_question() {
            if source_position.contains_key(node.id()) {
                continue;
            }
            let position = preceding.map_or(Some(0), |id| source_position.get(id).copied());
            match position {
                Some(position) => after.entry(position).or_default().push(node),
                None => unanchored.push(node),
            }
            question_count += 1;
        } else if !node.is_derived() {
            preceding = Some(node.id());
        }
    }
    if question_count == 0 {
        return;
    }
    let source = std::mem::take(&mut replacement.node_list);
    let mut placed = Vec::with_capacity(source.len() + question_count);
    placed.extend(after.remove(&0).into_iter().flatten().cloned());
    for (position, node) in source.into_iter().enumerate() {
        placed.push(node);
        placed.extend(after.remove(&(position + 1)).into_iter().flatten().cloned());
    }
    placed.extend(unanchored.into_iter().cloned());
    replacement.node_list = placed.into();
}

#[cfg(test)]
mod tests {
    use std::sync::Arc;

    use super::{ExchangePlanEvent, PlanEventContent, insert_events, replacement_exchange};
    use crate::exchange::{Exchange, ExchangeNode};
    use crate::plan::PlanExecutionLifecycleEvent;
    use crate::timeline::{SessionEventKind, SessionEventRecord, TimelineEvent, TimelineOwner};

    fn source_node(id: &str) -> ExchangeNode {
        serde_json::from_value(serde_json::json!({
            "kind":"turn_content","id":id,"turn_id":"turn","item":{"kind":"tool","id":id}
        }))
        .expect("fixture node is valid")
    }

    fn node_ids(exchange: &Exchange) -> Vec<&str> {
        exchange.node_list.iter().map(ExchangeNode::id).collect()
    }

    fn projected_question(id: &str) -> ExchangeNode {
        ExchangeNode::projected_question(
            id,
            serde_json::from_value(serde_json::json!({"id":id,"questions":[]}))
                .expect("fixture question is valid"),
            None,
        )
    }

    /// A snapshot projects an answered question after the call that asked it, and a live update
    /// rebuilds the exchange from its in-memory record, which holds no projected question. Both
    /// must place a plan event at the source position its anchor counted, and the live update
    /// keeps the projected question, so the transcript keeps one order between the two paths.
    #[test]
    fn projected_questions_keep_plan_events_at_their_anchor() {
        let fixture = || {
            let mut source = crate::storage::test::running_exchange("exchange");
            source.node_list = vec![
                source_node("ask"),
                source_node("artifact"),
                source_node("response"),
            ]
            .into();
            source
        };
        let event = ExchangePlanEvent {
            id: "submitted".into(),
            node_count: 2,
            occurred_at_ms: None,
            content: PlanEventContent::Execution {
                event: PlanExecutionLifecycleEvent::Completed {
                    title: "Plan".into(),
                },
            },
        };
        let mut snapshot = fixture();
        snapshot.node_list.insert(1, projected_question("asked"));
        insert_events(&mut snapshot, vec![Arc::new(event)]);
        assert_eq!(
            node_ids(&snapshot),
            ["ask", "question:asked", "artifact", "submitted", "response"]
        );
        let mut live = fixture();
        live.node_list.push(source_node("next"));
        let replaced = replacement_exchange(&snapshot, live, None).expect("replacement succeeds");
        assert_eq!(
            node_ids(&replaced),
            [
                "ask",
                "question:asked",
                "artifact",
                "submitted",
                "response",
                "next"
            ]
        );
    }

    #[test]
    fn replacement_shares_session_events_and_preserves_question_order() {
        let mut source = crate::storage::test::running_exchange("exchange");
        let mut snapshot = crate::storage::test::running_exchange("exchange");
        snapshot.node_list = vec![
            projected_question("leading"),
            source_node("ask"),
            projected_question("first"),
            projected_question("second"),
            source_node("removed"),
            projected_question("unanchored"),
        ]
        .into();
        snapshot.reanchor_content();
        let event = |id: &str, created_at_ms| {
            Arc::new(TimelineEvent::Session {
                event: Box::new(SessionEventRecord {
                    id: id.into(),
                    session_id: source.session_id.clone(),
                    owner: TimelineOwner::Exchange {
                        session_id: source.session_id.clone(),
                        exchange_id: source.id.clone(),
                        node_count: 1,
                    },
                    created_at_ms,
                    detail: SessionEventKind::TaskAdvancement { message: id.into() },
                }),
            })
        };
        let earlier = event("earlier", 1);
        let later = event("later", 2);
        crate::timeline::ownership::insert_session_events(
            &mut snapshot,
            [Arc::clone(&later), Arc::clone(&earlier)],
        )
        .expect("events attach at their anchor");
        source.node_list = vec![
            source_node("ask"),
            projected_question("second"),
            source_node("next"),
        ]
        .into();

        let replaced = replacement_exchange(&snapshot, source, None).expect("replacement succeeds");
        assert_eq!(
            node_ids(&replaced),
            [
                "question:leading",
                "ask",
                "earlier",
                "later",
                "question:first",
                "question:second",
                "next",
                "question:unanchored"
            ]
        );
        let ExchangeNode::TimelineEvent { event } = &replaced.node_list[2] else {
            panic!("expected anchored session event");
        };
        assert!(Arc::ptr_eq(event, &earlier));
        let (
            ExchangeNode::QuestionPresented {
                question: previous, ..
            },
            ExchangeNode::QuestionPresented {
                question: carried, ..
            },
        ) = (&snapshot.node_list[0], &replaced.node_list[0])
        else {
            panic!("expected the carried leading question");
        };
        assert!(Arc::ptr_eq(previous, carried));
    }
}
