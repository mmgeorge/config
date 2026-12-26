//! Saved history and provider usage queries.
use forge_harness::protocol::history::PlanChoice;
use forge_harness::session::ExchangeState;
use forge_history::performance::ModelPerformance;
use forge_protocol::RpcRequest;
use serde::{Deserialize, Serialize};

/// Read the median timings for models used in the session.
#[derive(Serialize)]
pub struct SessionPerformance {}

impl RpcRequest for SessionPerformance {
    const METHOD: &'static str = "session.performance.get";
    type Response = Vec<ModelPerformance>;
}

/// List visible exchange boundaries for the undo picker.
#[derive(Serialize)]
pub struct ListExchanges {}

impl RpcRequest for ListExchanges {
    const METHOD: &'static str = "session.exchange.list";
    type Response = Vec<ExchangeChoice>;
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
    const METHOD: &'static str = "session.plan.list";
    type Response = Vec<PlanChoice>;
}

/// Read usage reported by the active provider.
#[derive(Serialize)]
pub struct ProviderUsage {}

impl RpcRequest for ProviderUsage {
    const METHOD: &'static str = "session.active.provider.usage.get";
    type Response = Option<forge_provider_api::usage::ProviderUsage>;
}

/// Read the context panel for the active session.
#[derive(Serialize)]
#[serde(tag = "kind", rename = "snapshot")]
pub struct InspectContext {}

impl RpcRequest for InspectContext {
    const METHOD: &'static str = "session.active.provider.context.get";
    type Response = ContextIdentity;
}

/// Session that owns the inspected context.
#[derive(Deserialize)]
pub struct ContextIdentity {
    pub session_id: String,
}
