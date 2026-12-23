use std::{
    collections::{HashMap, HashSet},
    sync::Arc,
};

use crate::session::{Exchange, ExchangeNode};
pub use forge_plan::event::*;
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
    questions: Option<crate::session::questions::QuestionRows>,
) -> crate::error::Result<Exchange> {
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
                crate::session::updates::TimelineEvent::Check { run } => {
                    replacement.record_check(Arc::clone(run))?;
                }
                crate::session::updates::TimelineEvent::Session { .. } => {
                    timeline_events.push(Arc::clone(event));
                }
            }
        }
    }
    crate::session::updates::ownership::insert_session_events(&mut replacement, timeline_events)?;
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

    use super::replacement_exchange;
    use crate::session::updates::{
        SessionEventKind, SessionEventRecord, TimelineEvent, TimelineOwner,
    };
    use crate::session::{Exchange, ExchangeNode};

    fn source_node(id: &str) -> ExchangeNode {
        ExchangeNode::TurnContent {
            id: id.into(),
            turn_id: "turn".into(),
            item: forge_exchange::turn::TurnItem::Tool { id: id.into() },
        }
    }

    fn node_ids(exchange: &Exchange) -> Vec<&str> {
        exchange.node_list.iter().map(ExchangeNode::id).collect()
    }

    fn projected_question(id: &str) -> ExchangeNode {
        ExchangeNode::projected_question(
            id,
            forge_plan::PlanQuestionSet {
                id: id.into(),
                questions: Vec::new(),
            },
            None,
        )
    }

    #[test]
    fn replacement_shares_session_events_and_preserves_question_order() {
        let mut source = crate::history::test::running_exchange("exchange");
        let mut snapshot = crate::history::test::running_exchange("exchange");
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
        crate::session::updates::ownership::insert_session_events(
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
    }
}
