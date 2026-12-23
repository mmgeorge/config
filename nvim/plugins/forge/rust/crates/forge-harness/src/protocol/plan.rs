//! Selection and review of a saved plan revision.
use crate::session::planning::PlanRecord;
pub use crate::session::tasks::command::{ExecuteSelection, PlanReviewRequest, TaskReceipt};
use forge_protocol::{RpcRequest, checks::Invocation};
use serde::{Deserialize, Serialize};

impl ExecuteSelection {
    pub fn for_plan(plan: &PlanRecord) -> Self {
        Self {
            plan_id: Some(plan.id.clone()),
            digest: plan.review_digest.clone(),
            ..Self::default()
        }
    }
}

/// Submit the comments from a specific open review against its saved source.
#[derive(Serialize, Deserialize)]
pub struct RequestPlanChanges {
    pub operation_id: String,
    pub review: forge_buffer::input::DocumentInput,
    pub draft_source_digest: String,
    pub draft_annotation: Vec<crate::session::planning::ReviewAnnotation>,
}

impl RpcRequest for RequestPlanChanges {
    const METHOD: &'static str = "session.active.plan.changes.request";
    type Response = TaskReceipt;
}

impl RpcRequest for ExecuteSelection {
    const METHOD: &'static str = "session.active.plan.accept";
    type Response = TaskReceipt;
}

impl PlanReviewRequest {
    pub fn comment(plan: &PlanRecord, comment: impl Into<String>) -> Self {
        Self {
            plan_id: Some(plan.id.clone()),
            comment: Some(comment.into()),
            ..Self::default()
        }
    }
}

#[derive(Clone, Serialize, Deserialize)]
pub struct PlanFreshness {
    pub plan_id: String,
    pub digest: String,
}

#[derive(Serialize, Deserialize)]
pub struct StalePaths {
    pub paths: Vec<String>,
}

impl RpcRequest for PlanFreshness {
    const METHOD: &'static str = "session.active.plan.freshness";
    type Response = StalePaths;
}

#[derive(Serialize)]
pub struct CancelPlan {
    pub plan_id: String,
    pub digest: Option<String>,
}

impl RpcRequest for CancelPlan {
    const METHOD: &'static str = "session.active.plan.cancel";
    type Response = TaskReceipt;
}

#[derive(Serialize)]
pub struct UpdatePlanChecks {
    pub plan_id: String,
    pub digest: Option<String>,
    pub expected_version: u64,
    pub invocations: Vec<Invocation>,
}

#[derive(Deserialize)]
pub struct UpdatedPlan {
    pub plan: PlanRecord,
}

impl RpcRequest for UpdatePlanChecks {
    const METHOD: &'static str = "session.active.plan.check.update";
    type Response = UpdatedPlan;
}
