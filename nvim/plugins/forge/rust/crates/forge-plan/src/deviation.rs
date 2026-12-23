use super::edit::PlanMutation;
use schemars::JsonSchema;
use serde::{Deserialize, Serialize};

/// Defines whether one divergence changes accepted scope.
#[derive(Clone, Copy, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum PlanDeviationKind {
    Informational,
    Scope,
}

/// Defines the final review disposition of one deviation.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum PlanDeviationDisposition {
    Recorded,
    Pending,
    AutoApproved,
    UserApproved,
    Rejected,
}

/// Represents one execution-time divergence from accepted intent.
#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
pub struct PlanDeviation {
    pub id: String,
    pub plan_id: String,
    pub execution_id: String,
    pub kind: PlanDeviationKind,
    pub disposition: PlanDeviationDisposition,
    pub summary: String,
    pub reason: String,
    pub task_path: Option<String>,
    pub subtask_path: Option<String>,
    #[serde(default)]
    pub affected_paths: Vec<String>,
    #[serde(default)]
    pub proposed_changes: PlanMutation,
    pub created_at_ms: i64,
    pub resolved_at_ms: Option<i64>,
}
