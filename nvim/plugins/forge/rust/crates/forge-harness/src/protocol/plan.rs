//! Selection and review of a saved plan revision.
pub use crate::session::tasks::command::PlanReviewRequest;
pub use crate::session::tasks::command::TaskReceipt;
pub use crate::task::ExecuteSelection;
use forge_protocol::{RpcRequest, checks::Invocation};
use serde::{Deserialize, Serialize};

impl RpcRequest for ExecuteSelection {
    const METHOD: &'static str = "session.active.plan.accept";
    type Response = TaskReceipt;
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
pub struct UpdatePlanChecks {
    pub plan_id: String,
    pub digest: Option<String>,
    pub expected_version: u64,
    pub invocations: Vec<Invocation>,
}

impl RpcRequest for UpdatePlanChecks {
    const METHOD: &'static str = "session.active.plan.check.update";
    type Response = serde::de::IgnoredAny;
}
