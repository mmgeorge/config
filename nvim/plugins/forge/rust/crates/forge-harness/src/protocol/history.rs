//! Session history queries available without activating a conversation owner.

use crate::protocol::session::Attachment;
use forge_history::usage::ReportedTokenAmount;
use forge_protocol::{HostRequest, RpcRequest};
use forge_provider_api::usage::CreditSubtotal;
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

/// Open a saved session read-only while another host holds its lease.
#[derive(Deserialize, Serialize)]
pub struct TranscriptRequest {
    pub attachment: Attachment,
}

impl HostRequest for TranscriptRequest {
    fn method(&self) -> &'static str {
        "session.transcript.get"
    }
}

/// Read spending grouped by the selected dimension.
#[derive(Deserialize, Serialize)]
pub struct UsageBreakdown {
    pub view: UsageView,
}

impl RpcRequest for UsageBreakdown {
    const METHOD: &'static str = "session.usage.breakdown.get";
    type Response = UsageReport;
}

/// Group one session's reported spending and token counts.
#[derive(Serialize, Deserialize)]
pub struct UsageReport {
    pub total: UsageRow,
    pub(crate) main: UsageRow,
    pub(crate) subagents: UsageRow,
    pub(crate) rows: Vec<UsageRow>,
    pub notices: Vec<String>,
    pub(crate) token_credits: Option<[f64; 3]>,
}

/// Report token counts and credits for one row of a usage breakdown.
#[derive(Serialize, Deserialize)]
pub struct UsageRow {
    pub name: String,
    pub(crate) tokens: [ReportedTokenAmount; 6],
    pub(crate) credits: CreditSubtotal,
    pub(crate) cache_writes: ReportedTokenAmount,
}

/// Read exact decimal token counts from persisted turns.
#[derive(Serialize, Deserialize)]
pub struct TokenUsage {}

impl RpcRequest for TokenUsage {
    const METHOD: &'static str = "session.usage.tokens.get";
    type Response = forge_history::usage::SessionTokenReport;
}

/// List visible exchange boundaries for the undo picker.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
pub struct ListExchanges {}

/// Present one plan with its revision and review state.
#[derive(Serialize, Deserialize)]
pub struct PlanChoice {
    pub id: String,
    pub(crate) title: String,
    pub(crate) revision_count: u32,
    pub state: crate::plan::PlanState,
    pub(crate) digest: Option<String>,
}
