use std::{collections::HashMap, sync::Arc};

use crate::error::{Result, ensure};
pub use forge_exchange::timeline::{TimelineEvent, TimelineOwner};

use crate::exchange::{Exchange, ExchangeNode};

/// Report a node the exchange record stores, which is what event anchors count.
pub(crate) fn source_node(node: &ExchangeNode) -> bool {
    !node.is_derived()
}

struct AnchoredEvent {
    event: Arc<TimelineEvent>,
    position: usize,
}

impl AnchoredEvent {
    fn new(exchange: &Exchange, event: Arc<TimelineEvent>) -> Result<Self> {
        event.owner().validate_exchange(exchange)?;
        let position = match event.owner() {
            TimelineOwner::Exchange { node_count, .. } => *node_count,
            TimelineOwner::Session { .. } => {
                crate::error::bail!("a session event cannot be attached to an exchange")
            }
        };
        Ok(Self { event, position })
    }
}

/// Rebuilds event positions from immutable source anchors without moving provider nodes.
pub(crate) fn insert_event(exchange: &mut Exchange, event: TimelineEvent) -> Result<()> {
    if let TimelineEvent::Check { run } = event {
        return exchange
            .record_check(run)
            .map(drop)
            .map_err(crate::HarnessError::from);
    }
    let event = AnchoredEvent::new(exchange, Arc::new(event))?;
    let append = event.position == exchange.source_node_count()
        && exchange.node_list.last().is_none_or(|node| match node {
            ExchangeNode::TimelineEvent { event: previous } => {
                (previous.created_at_ms(), previous.id())
                    <= (event.event.created_at_ms(), event.event.id())
            }
            _ => source_node(node),
        });
    if append && exchange.append_projected_timeline_event(Arc::clone(&event.event)) {
        return Ok(());
    }
    insert_session_events(exchange, [event.event])
}

/// Merges exchange-owned session records in one pass. Checks use commentary ownership.
pub(crate) fn insert_session_events(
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
            events.insert(
                event.id().to_owned(),
                AnchoredEvent::new(exchange, Arc::clone(event))?,
            );
        }
    }
    for event in incoming {
        ensure!(
            matches!(event.as_ref(), TimelineEvent::Session { .. }),
            "checks must be attached to commentary"
        );
        let event = AnchoredEvent::new(exchange, event)?;
        let id = event.event.id();
        if let Some(existing) = events.get(id) {
            ensure!(
                existing.event.owner() == event.event.owner(),
                "timeline event ownership cannot change"
            );
        }
        events.insert(id.to_owned(), event);
    }
    exchange
        .node_list
        .retain(|node| !matches!(node, ExchangeNode::TimelineEvent { .. }));
    let mut events: Vec<_> = events.into_values().collect();
    events.sort_unstable_by(|left, right| {
        left.position
            .cmp(&right.position)
            .then_with(|| left.event.created_at_ms().cmp(&right.event.created_at_ms()))
            .then_with(|| left.event.id().cmp(right.event.id()))
    });
    let mut events = events.into_iter().peekable();
    let mut result = Vec::with_capacity(exchange.node_list.len() + events.len());
    let mut position = 0;
    for node in std::mem::take(&mut exchange.node_list) {
        while let Some(event) = events.next_if(|event| event.position <= position) {
            result.push(ExchangeNode::TimelineEvent { event: event.event });
        }
        position += usize::from(source_node(&node));
        result.push(node);
    }
    result.extend(events.map(|event| ExchangeNode::TimelineEvent { event: event.event }));
    exchange.node_list = result.into();
    exchange.reanchor_content();
    Ok(())
}
