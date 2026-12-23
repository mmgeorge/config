//! Session history queries available without activating a conversation owner.

use crate::history::{SavedTranscriptDetail, SavedTranscriptTarget};
use forge_buffer::{identity::BlockId, patch::BufferSnapshot, width::WidthProfile};
use forge_protocol::RpcRequest;
use serde::{Deserialize, Serialize};

/// Select the grouping for the saved usage report.
#[derive(Clone, Copy, Deserialize, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum UsageView {
    Overview,
    Model,
    Profile,
    TokenType,
}

/// Read the saved timeline, optionally focused on a particular stream.
#[derive(Default, Deserialize, Serialize)]
pub struct TranscriptRequest {
    #[serde(default)]
    pub width: WidthProfile,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub focus: Option<TranscriptFocus>,
}

impl RpcRequest for TranscriptRequest {
    const METHOD: &'static str = "session.transcript.get";
    type Response = TranscriptResponse;
}

/// Locate the original stream in the exchange that produced it.
#[derive(Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct TranscriptFocus {
    pub exchange_id: String,
    pub stream_id: String,
}

/// Read one expandable section or another page of a saved body.
#[derive(Deserialize, Serialize)]
pub struct DetailRequest {
    #[serde(default)]
    pub width: WidthProfile,
    pub target: SavedTranscriptTarget,
}

impl RpcRequest for DetailRequest {
    const METHOD: &'static str = "session.transcript.detail.get";
    type Response = SavedTranscriptDetail;
}

/// Carry the document snapshot and the addresses needed for subsequent reads.
#[derive(Serialize, Deserialize)]
pub struct TranscriptResponse {
    #[serde(flatten)]
    pub snapshot: BufferSnapshot,
    pub session: crate::session::HarnessSession,
    pub show_transcript_guides: bool,
    pub show_exchange_timestamps: bool,
    pub show_sticky_prompt: bool,
    pub target: Vec<SavedTranscriptTarget>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub focus_block: Option<BlockId>,
}

/// Read spending grouped by the selected dimension.
#[derive(Deserialize, Serialize)]
pub struct UsageBreakdown {
    pub view: UsageView,
}

impl RpcRequest for UsageBreakdown {
    const METHOD: &'static str = "session.usage.breakdown.get";
    type Response = crate::harness::sessions::UsageReport;
}

/// Read exact decimal token counts from persisted turns.
#[derive(Serialize, Deserialize)]
pub struct TokenUsage {}

impl RpcRequest for TokenUsage {
    const METHOD: &'static str = "session.usage.tokens.get";
    type Response = forge_history::usage::SessionTokenReport;
}

/// Read the median timings for models used in this session.
#[derive(Serialize, Deserialize)]
pub struct SessionPerformance {}

impl RpcRequest for SessionPerformance {
    const METHOD: &'static str = "session.performance.get";
    type Response = Vec<forge_history::performance::ModelPerformance>;
}

/// List visible exchange boundaries for the undo picker.
#[derive(Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct ListExchanges {}

impl RpcRequest for ListExchanges {
    const METHOD: &'static str = "session.exchange.list";
    type Response = Vec<ExchangeChoice>;
}

/// Project the identity and recovery state needed to choose an exchange.
#[derive(Debug, Deserialize)]
pub struct ExchangeChoice {
    pub id: String,
    pub state: crate::session::ExchangeState,
    pub prompt: String,
    pub task_command: Option<String>,
}

/// Read plans available in the saved conversation.
#[derive(Serialize, Deserialize)]
pub struct ListPlans {}

impl RpcRequest for ListPlans {
    const METHOD: &'static str = "session.plan.list";
    type Response = Vec<PlanChoice>;
}

/// Present one plan together with its revision and execution status.
#[derive(Serialize, Deserialize)]
pub struct PlanChoice {
    pub id: String,
    pub created_at_ms: i64,
    pub title: String,
    pub session_name: String,
    pub revision_count: u32,
    pub implemented: bool,
    pub state: crate::session::planning::PlanState,
    pub digest: Option<String>,
}

/// Inspect usage on the selected provider binding.
#[derive(serde::Serialize)]
pub struct ProviderUsage {}

impl RpcRequest for ProviderUsage {
    const METHOD: &'static str = "session.active.provider.usage.get";
    type Response = Option<forge_provider_api::usage::ProviderUsage>;
}

/// Read the context panel for the selected conversation.
#[derive(serde::Serialize)]
#[serde(tag = "kind", rename = "snapshot")]
pub struct InspectContext {}

impl RpcRequest for InspectContext {
    const METHOD: &'static str = "session.active.provider.context.get";
    type Response = ContextIdentity;
}

#[derive(serde::Deserialize)]
pub struct ContextIdentity {
    pub session_id: String,
}
