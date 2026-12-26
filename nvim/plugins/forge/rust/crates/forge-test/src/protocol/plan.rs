//! Review and cancellation of a saved plan revision.
use forge_buffer::input::DocumentInput;
use forge_harness::plan::{PlanRecord, ReviewAnnotation};
use forge_harness::protocol::{
    TaskReceipt,
    plan::{ExecuteSelection, PlanReviewRequest},
};
use forge_protocol::RpcRequest;
use serde::{Deserialize, Serialize};

/// Select the plan's submitted revision for execution.
pub fn plan_acceptance(plan: &PlanRecord) -> ExecuteSelection {
    ExecuteSelection {
        plan_id: Some(plan.id.clone()),
        digest: plan.review_digest.clone(),
        ..ExecuteSelection::default()
    }
}

/// Address a review comment to the plan.
pub fn plan_comment(plan: &PlanRecord, comment: impl Into<String>) -> PlanReviewRequest {
    PlanReviewRequest {
        plan_id: Some(plan.id.clone()),
        comment: Some(comment.into()),
        ..PlanReviewRequest::default()
    }
}

/// Submit the comments from an open review against its saved source.
#[derive(Serialize)]
pub struct RequestPlanChanges {
    pub operation_id: String,
    pub review: DocumentInput,
    pub draft_source_digest: String,
    pub draft_annotation: Vec<ReviewAnnotation>,
}

impl RpcRequest for RequestPlanChanges {
    const METHOD: &'static str = "session.active.plan.changes.request";
    type Response = TaskReceipt;
}

/// Rename a declaration the plan introduces.
#[derive(Serialize)]
pub struct RenamePlanSymbol {
    pub plan_id: String,
    pub digest: Option<String>,
    pub expected_version: u64,
    pub symbol: String,
    pub name: String,
}

impl RpcRequest for RenamePlanSymbol {
    const METHOD: &'static str = "session.active.plan.entity.rename";
    type Response = EditedPlan;
}

/// The plan record a review edit committed.
#[derive(Deserialize)]
pub struct EditedPlan {
    pub plan: PlanRecord,
}

/// Reject the submitted revision.
#[derive(Serialize)]
pub struct CancelPlan {
    pub plan_id: String,
    pub digest: Option<String>,
}

impl RpcRequest for CancelPlan {
    const METHOD: &'static str = "session.active.plan.cancel";
    type Response = TaskReceipt;
}
