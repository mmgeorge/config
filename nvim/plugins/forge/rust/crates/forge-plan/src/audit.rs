use serde::{Deserialize, Serialize};

/// Execution state recorded for a task in the plan audit.
#[derive(Clone, Copy, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum PlanTaskState {
    #[default]
    Pending,
    Active,
    Complete,
    Blocked,
}

/// Reports one planned or changed source path missing from its opposite set.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct PlanAuditPathDifference {
    pub path: String,
    pub reason: String,
}

/// Reports the final execution state and evidence of one planned task.
#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
pub struct PlanAuditTask {
    pub task_id: String,
    pub label: String,
    pub plan_version: u64,
    pub task_path: String,
    pub state: PlanTaskState,
    pub completed_subtask_paths: Vec<String>,
    pub completed_entity_paths: Vec<String>,
    pub changed_paths: Vec<String>,
}

/// Owns the final comparison between accepted intent and execution evidence.
#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
pub struct PlanAudit {
    pub id: String,
    pub plan_id: String,
    pub execution_id: String,
    pub task: Vec<PlanAuditTask>,
    pub deviation_ids: Vec<String>,
    pub unplanned_paths: Vec<PlanAuditPathDifference>,
    pub unchanged_planned_paths: Vec<PlanAuditPathDifference>,
    pub passed_tests: u32,
    pub failed_tests: u32,
    pub skipped_tests: u32,
    pub unrun_tests: u32,
    pub created_at_ms: i64,
}
