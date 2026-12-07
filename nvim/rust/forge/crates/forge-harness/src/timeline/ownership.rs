use std::{collections::HashMap, sync::Arc};

use anyhow::{Result, ensure};
use serde::{Deserialize, Serialize};

use crate::exchange::{Exchange, ExchangeNode};

/// Records the destination selected by a producer before work starts.
#[derive(Clone, Debug, Eq, PartialEq, Deserialize, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case", deny_unknown_fields)]
pub enum TimelineOwner {
    Session {
        session_id: String,
    },
    Exchange {
        session_id: String,
        exchange_id: String,
        node_count: usize,
    },
}

impl TimelineOwner {
    pub fn session(session_id: &str) -> Self {
        Self::Session {
            session_id: session_id.into(),
        }
    }

    pub fn exchange(exchange: &Exchange) -> Self {
        Self::Exchange {
            session_id: exchange.session_id.clone(),
            exchange_id: exchange.id.clone(),
            node_count: exchange.source_node_count(),
        }
    }

    pub fn session_id(&self) -> &str {
        match self {
            Self::Session { session_id } | Self::Exchange { session_id, .. } => session_id,
        }
    }

    pub fn exchange_id(&self) -> Option<&str> {
        match self {
            Self::Session { .. } => None,
            Self::Exchange { exchange_id, .. } => Some(exchange_id),
        }
    }

    pub(crate) fn validate_exchange(&self, exchange: &Exchange) -> Result<()> {
        let Self::Exchange {
            session_id,
            exchange_id,
            node_count,
        } = self
        else {
            anyhow::bail!("a session event cannot be attached to an exchange");
        };
        ensure!(
            session_id == &exchange.session_id && exchange_id == &exchange.id,
            "timeline event has a different exchange owner"
        );
        ensure!(
            *node_count <= exchange.source_node_count(),
            "timeline event references an unavailable source position"
        );
        Ok(())
    }
}

/// Carries owned side effects in the same ordered sequence as provider content.
/// Retained views share the event through `Arc`.
#[derive(Debug, Deserialize, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum TimelineEvent {
    Check {
        run: Arc<crate::checks::CheckRun>,
    },
    Session {
        event: Box<super::SessionEventRecord>,
    },
}

impl TimelineEvent {
    pub fn id(&self) -> &str {
        match self {
            Self::Check { run } => &run.id,
            Self::Session { event } => &event.id,
        }
    }

    pub fn owner(&self) -> &TimelineOwner {
        match self {
            Self::Check { run } => &run.owner,
            Self::Session { event } => &event.owner,
        }
    }

    fn created_at_ms(&self) -> i64 {
        match self {
            Self::Check { run } => run.started_at_ms,
            Self::Session { event } => event.created_at_ms,
        }
    }
}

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
                anyhow::bail!("a session event cannot be attached to an exchange")
            }
        };
        Ok(Self { event, position })
    }
}

/// Rebuilds event positions from immutable source anchors without moving provider nodes.
pub(crate) fn insert_event(exchange: &mut Exchange, event: TimelineEvent) -> Result<()> {
    if let TimelineEvent::Check { run } = event {
        return exchange.record_check(run).map(drop);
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
