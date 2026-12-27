//! Selection and review of a saved plan revision.
pub use crate::{
  session::tasks::command::{PlanReviewRequest, TaskReceipt},
  task::ExecuteSelection,
};
use {
  forge_protocol::{RpcRequest, checks::Invocation},
  serde::{Deserialize, Serialize},
};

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
  type Response = StalePaths;

  const METHOD: &'static str = "session.active.plan.freshness";
}

#[derive(Serialize)]
pub struct UpdatePlanChecks {
  pub plan_id: String,
  pub digest: Option<String>,
  pub expected_version: u64,
  pub invocations: Vec<Invocation>,
}

impl RpcRequest for UpdatePlanChecks {
  type Response = serde::de::IgnoredAny;

  const METHOD: &'static str = "session.active.plan.check.update";
}
