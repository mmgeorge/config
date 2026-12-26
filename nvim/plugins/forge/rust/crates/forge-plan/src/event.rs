use super::*;
use serde::{Deserialize, Serialize};
/// Defines one durable event in a reviewed plan lifecycle.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum PlanLifecycleKind {
    Created,
    ChangesRequested,
    RevisionCreated,
    Accepted,
    Cancelled,
    /// A revision ended without a submission, so the plan returned to review.
    RevisionStopped,
}

/// Represents one immutable plan lifecycle event in the session timeline.
#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
pub struct PlanLifecycleRecord {
    pub title: String,
    pub anchor: Option<ExchangeAnchor>,
    pub id: String,
    pub session_id: String,
    pub plan_id: String,
    pub kind: PlanLifecycleKind,
    pub model_revision: u32,
    pub user_revision: u32,
    pub overall_comment: Option<String>,
    pub annotation: Vec<PlanAnnotation>,
    pub created_at_ms: i64,
}
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
/// Identifies a boundary in an exchange's append-only source node sequence.
pub struct ExchangeAnchor {
    /// Durable exchange identity created by admission.
    pub exchange_id: String,
    /// Number of source nodes preceding the event, excluding derived plan content.
    pub node_count: usize,
}

/// Read the insertion point of a live exchange without retaining the owner.
pub trait ExchangeBoundary {
    /// Get the durable identity assigned on admission.
    fn exchange_id(&self) -> &str;
    /// Count source nodes, excluding derived plan events.
    fn source_node_count(&self) -> usize;
}
impl ExchangeAnchor {
    /// Capture the next insertion position without counting derived planning nodes.
    pub fn capture(exchange: &impl ExchangeBoundary) -> Self {
        Self {
            exchange_id: exchange.exchange_id().to_owned(),
            node_count: exchange.source_node_count(),
        }
    }
}

#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
#[serde(tag = "kind", rename_all = "snake_case")]
/// Supplies planning content at an exchange-owned timeline position.
pub enum PlanEventContent {
    /// Plan review content with its recorded title.
    Lifecycle {
        title: String,
        lifecycle: PlanLifecycleRecord,
    },
    /// Scheduler transition or deviation emitted by execution.
    Execution { event: PlanExecutionLifecycleEvent },
}

#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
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
