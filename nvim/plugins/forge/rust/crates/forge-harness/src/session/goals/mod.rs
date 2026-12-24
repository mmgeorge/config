use serde::{Deserialize, Serialize};

use crate::session::continuation::ContinuationBudget;

/// Tracks continuation limits and progress evidence for one goal.
#[derive(Clone, Debug, Deserialize, Serialize, Eq, PartialEq)]
pub struct GoalRecord {
    pub id: String,
    pub session_id: String,
    pub objective: String,
    pub state: GoalState,
    #[serde(flatten)]
    pub continuation: ContinuationBudget,
    pub created_at_ms: i64,
    pub updated_at_ms: i64,
}

/// Track the Harness-owned lifecycle of one durable goal.
///
/// Harness applies total-turn and no-progress limits through [`ContinuationBudget`].
/// Provider execution failures pause the task through the ordinary failure path;
/// adapters do not publish native goal states or token-budget transitions.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum GoalState {
    /// Continue while progress and turn limits permit.
    Active,
    /// Await an explicit user resume request.
    Paused,
    /// Retain a goal whose completion gates passed.
    Complete,
    /// Await resolution of a reported constraint.
    Blocked,
    /// Await intervention after progress or continuation limits stop work.
    Stalled,
    /// Retain history after the user clears the goal.
    Cleared,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq, Deserialize, Serialize)]
pub(crate) enum GoalTermination {
    Complete,
    Blocked,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub(crate) struct GoalControl {
    pub request_id: String,
    pub permit: crate::session::tasks::TaskPermit,
    pub termination: GoalTermination,
    pub message: String,
    /// Why Harness declined this request after the turn ended. The goal then stays active, and
    /// its next turn carries the reason to the model. Never persisted with the request itself.
    #[serde(skip)]
    pub refusal: Option<String>,
}

/// Represents the session state action selected after a goal turn ends.
#[derive(Clone, Copy, Debug, Eq, PartialEq, Deserialize, Serialize)]
pub enum ContinuationDecision {
    Continue,
    RetryNoProgress,
    Complete,
    Blocked,
    Stalled,
    Stop,
}

impl GoalRecord {
    /// Resume goal execution with a fresh continuation budget.
    pub fn resume(&mut self, now_ms: i64) {
        self.state = GoalState::Active;
        self.continuation.reset();
        self.updated_at_ms = now_ms;
    }
}

pub(crate) fn observe(
    state: &mut GoalState,
    continuation: &mut ContinuationBudget,
    workspace_changed: bool,
) -> ContinuationDecision {
    if *state != GoalState::Active {
        return ContinuationDecision::Stop;
    }
    let may_continue = continuation.observe(workspace_changed);
    if !may_continue {
        *state = GoalState::Stalled;
        return ContinuationDecision::Stalled;
    }
    if workspace_changed {
        return ContinuationDecision::Continue;
    }
    ContinuationDecision::RetryNoProgress
}
