use serde::{Deserialize, Serialize};

use super::{TurnBudget, TaskPermit};

/// Track turn limits and progress for one goal.
#[derive(Clone, Debug, Deserialize, Serialize, Eq, PartialEq)]
pub struct GoalRecord {
    pub id: String,
    pub session_id: String,
    pub objective: String,
    pub state: GoalState,
    #[serde(flatten)]
    pub budget: TurnBudget,
    pub created_at_ms: i64,
    pub updated_at_ms: i64,
}

/// Track the Harness-owned lifecycle of one durable goal.
///
/// Harness applies total-turn and no-progress limits through [`TurnBudget`].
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
    /// Wait for the user after a turn limit stops the goal.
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
pub(crate) struct GoalRequest {
    pub request_id: String,
    pub permit: TaskPermit,
    pub termination: GoalTermination,
    pub message: String,
    /// Why Harness declined this request after the turn ended. The goal then stays active, and
    /// its next turn carries the reason to the model. Never persisted with the request itself.
    #[serde(skip)]
    pub refusal: Option<String>,
}

/// Decide whether to request another turn or stop the goal.
#[derive(Clone, Copy, Debug, Eq, PartialEq, Deserialize, Serialize)]
pub enum GoalDecision {
    Continue,
    RetryNoProgress,
    Complete,
    Blocked,
    Stalled,
    Stop,
}

impl GoalRecord {
    /// Resume the goal with a fresh turn budget.
    pub fn resume(&mut self, now_ms: i64) {
        self.state = GoalState::Active;
        self.budget.reset();
        self.updated_at_ms = now_ms;
    }
}

pub(crate) fn finish_goal_turn(
    state: &mut GoalState,
    budget: &mut TurnBudget,
    workspace_changed: bool,
) -> GoalDecision {
    if *state != GoalState::Active {
        return GoalDecision::Stop;
    }
    let may_continue = budget.record_turn(workspace_changed);
    if !may_continue {
        *state = GoalState::Stalled;
        return GoalDecision::Stalled;
    }
    if workspace_changed {
        return GoalDecision::Continue;
    }
    GoalDecision::RetryNoProgress
}
