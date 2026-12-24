//! Keep session notices, plan events and questions at their positions among provider messages.

use std::collections::{HashMap, HashSet};
use std::sync::Arc;

use crate::error::{Result, ensure};
use crate::session::{Exchange, ExchangeNode, questions::QuestionRows};
use forge_exchange::timeline::SessionEventRecord;
pub use forge_exchange::timeline::{TimelineEvent, TimelinePlacement};
use forge_plan::ExchangePlanEvent;

/// Keep rows that arrived while a provider operation was changing the exchange.
/// Prefer current answers and preserve the position of each question relative to its source.
pub(in crate::session) fn merge_rows(
    current: &Exchange,
    replacement: &mut Exchange,
    questions: Option<QuestionRows>,
) -> Result<()> {
    let mut seen = HashSet::new();
    let plans: Vec<_> = current
        .node_list
        .iter()
        .chain(replacement.node_list.iter())
        .filter_map(|node| match node {
            ExchangeNode::PlanEvent { event } if seen.insert(event.id.as_str()) => {
                Some(Arc::clone(event))
            }
            _ => None,
        })
        .collect();
    questions
        .unwrap_or_else(|| QuestionRows::from_current(current, replacement))
        .apply(replacement);
    if !plans.is_empty() {
        insert_plan_events(replacement, plans);
    }
    for run in current.check_records() {
        replacement.record_check(Arc::clone(run))?;
    }
    let notices = current.node_list.iter().filter_map(|node| match node {
        ExchangeNode::TimelineEvent { event } if matches!(event.as_ref(), TimelineEvent::Session { .. }) => {
            Some(Arc::clone(event))
        }
        _ => None,
    });
    insert_session_events(replacement, notices)
}

pub(super) fn insert_plan_events(exchange: &mut Exchange, mut events: Vec<Arc<ExchangePlanEvent>>) {
    exchange.node_list.retain(|node| !matches!(node, ExchangeNode::PlanEvent { .. }));
    events.sort_by_key(|event| event.node_count);
    let rows = events.into_iter().map(|event| (event.node_count, ExchangeNode::PlanEvent { event }));
    insert_rows(exchange, rows);
}

/// Attach an exchange's committed task notices at their captured anchors.
pub(in crate::session) fn insert_task_notices(
    exchange: &mut Exchange,
    notices: Vec<SessionEventRecord>,
) -> Result<()> {
    insert_session_events(exchange, notices.into_iter().map(session_event))
}

/// Wrap a session record for insertion into the exchange's ordered nodes.
pub(in crate::session) fn session_event(event: SessionEventRecord) -> Arc<TimelineEvent> {
    Arc::new(TimelineEvent::Session { event: Box::new(event) })
}

/// Merge notices by ID and retain their original order at each source position.
pub(in crate::session) fn insert_session_events(
    exchange: &mut Exchange,
    incoming: impl IntoIterator<Item = Arc<TimelineEvent>>,
) -> Result<()> {
    let mut incoming = incoming.into_iter().peekable();
    if incoming.peek().is_none() {
        return Ok(());
    }
    let mut events = HashMap::new();
    for node in &exchange.node_list {
        if let ExchangeNode::TimelineEvent { event } = node {
            let position = event.placement().validate_exchange(exchange)?;
            events.insert(event.id().to_owned(), (position, Arc::clone(event)));
        }
    }
    for event in incoming {
        ensure!(
            matches!(event.as_ref(), TimelineEvent::Session { .. }),
            "checks must be attached to commentary"
        );
        let position = event.placement().validate_exchange(exchange)?;
        if let Some((previous, _)) = events.insert(event.id().to_owned(), (position, event)) {
            ensure!(previous == position, "timeline event placement cannot change");
        }
    }
    exchange
        .node_list
        .retain(|node| !matches!(node, ExchangeNode::TimelineEvent { .. }));
    let mut events: Vec<_> = events.into_values().collect();
    events.sort_unstable_by(|(left_position, left), (right_position, right)| {
        left_position.cmp(right_position)
            .then_with(|| left.created_at_ms().cmp(&right.created_at_ms()))
            .then_with(|| left.id().cmp(right.id()))
    });
    let rows = events.into_iter().map(|(position, event)| (position, ExchangeNode::TimelineEvent { event }));
    insert_rows(exchange, rows);
    Ok(())
}

/// Count provider nodes only. A derived row never shifts a later event's source position.
fn insert_rows(exchange: &mut Exchange, rows: impl ExactSizeIterator<Item = (usize, ExchangeNode)>) {
    let mut rows = rows.peekable();
    let mut result = Vec::with_capacity(exchange.node_list.len() + rows.len());
    let mut position = 0;
    for node in std::mem::take(&mut exchange.node_list) {
        while let Some((_, row)) = rows.next_if(|(at, _)| *at <= position) {
            result.push(row);
        }
        position += usize::from(!node.is_derived());
        result.push(node);
    }
    result.extend(rows.map(|(_, row)| row));
    exchange.node_list = result.into();
    exchange.reanchor_content();
}

#[cfg(test)]
mod tests {
    use std::sync::Arc;

    use super::{insert_session_events, merge_rows};
    use crate::session::timeline::{
        SessionEventKind, SessionEventRecord, TimelineEvent, TimelinePlacement,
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

    fn question_row(id: &str) -> ExchangeNode {
        ExchangeNode::question_row(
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
            question_row("leading"),
            source_node("ask"),
            question_row("first"),
            question_row("second"),
            source_node("removed"),
            question_row("unanchored"),
        ]
        .into();
        if let ExchangeNode::QuestionPresented { answer, .. } = &mut snapshot.node_list[3] {
            *answer = Some("Trail B".into());
        }
        snapshot.reanchor_content();
        let event = |id: &str, created_at_ms| {
            Arc::new(TimelineEvent::Session {
                event: Box::new(SessionEventRecord {
                    id: id.into(),
                    session_id: source.session_id.clone(),
                    placement: TimelinePlacement::Exchange {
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
        insert_session_events(
            &mut snapshot,
            [Arc::clone(&later), Arc::clone(&earlier)],
        )
        .expect("events attach at their anchor");
        source.node_list = vec![
            source_node("ask"),
            question_row("second"),
            question_row("withdrawn"),
            source_node("next"),
        ]
        .into();

        source.reanchor_content();
        merge_rows(&snapshot, &mut source, None).expect("replacement succeeds");
        assert!(matches!(
            &source.node_list[5],
            ExchangeNode::QuestionPresented { answer: Some(answer), .. } if answer.as_ref() == "Trail B"
        ));
        assert_eq!(
            node_ids(&source),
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
