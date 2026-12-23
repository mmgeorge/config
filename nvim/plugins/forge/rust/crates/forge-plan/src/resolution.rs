use serde::{Deserialize, Serialize};

/// Defines one durable terminal outcome for an accepted plan execution.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum PlanResolutionKind {
    Completed,
    Blocked,
    Cancelled,
}

/// Summarizes task completion for one terminal timeline event.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct PlanTaskSummary {
    pub completed: u32,
    pub blocked: u32,
    pub total: u32,
}

/// Summarizes verification outcomes for one terminal timeline event.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct PlanTestSummary {
    pub passed: u32,
    pub failed: u32,
    pub skipped: u32,
    pub not_run: u32,
}

/// Represents one chronological terminal plan event and its audit references.
#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
pub struct PlanResolutionRecord {
    #[serde(default)]
    pub anchor: Option<super::ExchangeAnchor>,
    pub id: String,
    pub session_id: String,
    pub plan_id: String,
    pub execution_id: String,
    pub accepted_revision: u32,
    pub kind: PlanResolutionKind,
    pub task_summary: PlanTaskSummary,
    pub test_summary: PlanTestSummary,
    pub deviation_ids: Vec<String>,
    pub audit_id: String,
    pub resolved_at_ms: i64,
}
