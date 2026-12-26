//! Data captured for one editor update.
use super::agents::AgentDestination;
use super::{ActiveElicitation, ArtifactSummary, PlanRecord, ProviderCapability, SessionInfo};
use serde::{Deserialize, Serialize};
use std::sync::Arc;

/// Session and transcript details returned to the editor.
#[derive(Debug, Serialize)]
pub struct LiveSessionSnapshot {
    /// Latest activity recorded by the session, independent of request callbacks.
    pub(crate) activity: crate::session::ActivitySnapshot,
    pub(crate) questions: Arc<crate::session::questions::QuestionSnapshot>,
    pub(crate) ask_model: crate::settings::AskModel,
    /// Saved access choices before provider capability limits are applied.
    pub(crate) access_preference: crate::session::AccessPolicy,
    /// Explicit sandbox selection, omitted when inheriting the configured default.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) sandbox_override: Option<bool>,
    pub(crate) permission_state: crate::protocol::session::PermissionState,
    /// Confirmed access label computed by the authoritative filesystem policy.
    pub(crate) access_abbreviation: String,
    pub(crate) status_thoughts: bool,
    /// Explicit visibility of the exchange token-usage section, enabled when absent.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) show_token_usage: Option<bool>,
    /// Explicit visibility of the exchange context-growth section, disabled when absent.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) show_context_growth: Option<bool>,
    /// Effective visibility of top-level transcript gutter guides.
    pub(crate) show_transcript_guides: bool,
    pub(crate) show_exchange_timestamps: bool,
    pub(crate) show_sticky_prompt: bool,
    /// Whether live transcript windows follow updates at the bottom.
    pub(crate) auto_scroll_timeline: bool,
    pub(crate) check_editing: bool,
    /// Indicates whether reported tui-test commands are automatically approved.
    #[serde(skip_serializing_if = "std::ops::Not::not")]
    pub(crate) tui_test: bool,
    pub(crate) runtime_epoch: String,
    pub(crate) snapshot_revision: u64,
    pub(crate) active_check_run: Option<String>,
    pub session: SessionInfo,
    pub(crate) capability: ProviderCapability,
    pub(crate) no_checkpoint: bool,
    pub(crate) restore_recovery: Option<InterruptedRestore>,
    pub(crate) active_plan: Option<PlanRecord>,
    pub(crate) active_elicitation: Option<ActiveElicitation>,
    pub(crate) artifact: Vec<ArtifactSummary>,
    #[serde(skip)]
    pub(crate) check_status: Option<crate::session::checks::CheckStatus>,
    pub(crate) timeline_revision: u64,
    pub(crate) status: crate::session::phase::SessionPhase,
    pub(crate) agent: AgentSnapshot,
    pub(crate) approval: Vec<crate::session::provider::ApprovalRequestPresentation>,
}

/// Child timelines for one root session.
#[derive(Debug, Serialize)]
pub(crate) struct AgentSnapshot {
    pub(crate) children: Vec<AgentDestination>,
    /// Snapshot revision of the read that produced this list.
    ///
    /// The editor receives agent lists both in `agent_updated` events and in whole session
    /// snapshots, and a list read earlier can arrive after a later one. The editor keeps the list
    /// with the highest revision, so a stale list cannot show a settled child as running again.
    /// Revisions restart with each host run, which `runtime_epoch` names.
    pub(crate) revision: u64,
    pub(crate) runtime_epoch: String,
}

#[derive(Clone, Debug, Serialize, Deserialize)]
pub(crate) struct InterruptedRestore {
    pub(crate) applied: usize,
    pub(crate) files: usize,
}
