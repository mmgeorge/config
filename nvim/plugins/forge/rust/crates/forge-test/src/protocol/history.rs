//! Saved history and provider usage queries.
use {
  forge_harness::{protocol::history::PlanChoice, session::ExchangeState},
  forge_history::performance::ModelPerformance,
  forge_protocol::RpcRequest,
  serde::{Deserialize, Serialize},
};

/// Read the median timings for models used in the session.
#[derive(Serialize)]
pub struct SessionPerformance {}

impl RpcRequest for SessionPerformance {
  type Response = Vec<ModelPerformance>;

  const METHOD: &'static str = "session.performance.get";
}

/// List visible exchange boundaries for the undo picker.
#[derive(Serialize)]
pub struct ListExchanges {}

impl RpcRequest for ListExchanges {
  type Response = Vec<ExchangeChoice>;

  const METHOD: &'static str = "session.exchange.list";
}

/// Identity and recovery state of a selectable exchange.
#[derive(Debug, Deserialize)]
pub struct ExchangeChoice {
  pub id: String,
  pub state: ExchangeState,
  pub prompt: String,
  pub task_command: Option<String>,
}

/// List plans in the saved conversation.
#[derive(Serialize)]
pub struct ListPlans {}

impl RpcRequest for ListPlans {
  type Response = Vec<PlanChoice>;

  const METHOD: &'static str = "session.plan.list";
}

/// Read usage reported by the active provider.
#[derive(Serialize)]
pub struct ProviderUsage {}

impl RpcRequest for ProviderUsage {
  type Response = Option<forge_provider_api::usage::ProviderUsage>;

  const METHOD: &'static str = "session.active.provider.usage.get";
}

/// Read the context panel for the active session.
#[derive(Serialize)]
#[serde(tag = "kind", rename = "snapshot")]
pub struct InspectContext {}

impl RpcRequest for InspectContext {
  type Response = ContextIdentity;

  const METHOD: &'static str = "session.active.provider.context.get";
}

/// Session that owns the inspected context.
#[derive(Deserialize)]
pub struct ContextIdentity {
  pub session_id: String,
}
