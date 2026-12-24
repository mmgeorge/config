//! Data captured for one editor update.
use super::{Exchange, SessionInfo, ProviderCapability, PlanRecord, ArtifactSummary, ActiveElicitation, TimelineEntry};
use super::agents::AgentDestination;
use crate::protocol::input::AgentSummary;
use serde::{Deserialize, Serialize};
use std::sync::Arc;

/// Owns the complete client-visible state until it is published.
#[derive(Debug, Serialize)]
pub struct LiveSessionSnapshot {
    /// Latest activity recorded by the session, independent of request callbacks.
    pub activity: crate::session::ActivitySnapshot,
    pub(crate) questions: Arc<crate::session::questions::QuestionSnapshot>,
    pub ask_model: crate::settings::AskModel,
    /// Saved access choices before provider capability limits are applied.
    pub access_preference: crate::session::AccessPolicy,
    /// Explicit sandbox selection, omitted when inheriting the configured default.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub sandbox_override: Option<bool>,
    pub permission_state: crate::protocol::session::PermissionState,
    /// Confirmed access label computed by the authoritative filesystem policy.
    pub access_abbreviation: String,
    pub status_thoughts: bool,
    /// Explicit visibility of the exchange token-usage section, enabled when absent.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub show_token_usage: Option<bool>,
    /// Explicit visibility of the exchange context-growth section, disabled when absent.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub show_context_growth: Option<bool>,
    /// Effective visibility of top-level transcript gutter guides.
    pub show_transcript_guides: bool,
    pub show_exchange_timestamps: bool,
    pub show_sticky_prompt: bool,
    /// Whether live transcript windows follow updates at the bottom.
    pub auto_scroll_timeline: bool,
    pub check_editing: bool,
    /// Indicates whether reported tui-test commands are automatically approved.
    #[serde(skip_serializing_if = "std::ops::Not::not")]
    pub tui_test: bool,
    pub runtime_epoch: String,
    pub snapshot_revision: u64,
    pub checks_running: bool,
    pub check_timing: crate::session::checks::CheckTiming,
    /// Effective completion-check enablement, independent of manual and plan checks.
    pub automatic_checks: bool,
    pub checks_deferred: bool,
    pub active_check_run: Option<String>,
    pub session: SessionInfo,
    pub capability: ProviderCapability,
    pub no_checkpoint: bool,
    pub restore_recovery: Option<InterruptedRestore>,
    pub active_plan: Option<PlanRecord>,
    pub active_elicitation: Option<ActiveElicitation>,
    pub artifact: Vec<ArtifactSummary>,
    #[serde(skip)]
    pub timeline: Vec<TimelineEntry>,
    #[serde(skip)]
    pub(crate) check_status: Option<crate::session::checks::CheckStatus>,
    #[serde(skip)]
    pub(crate) retired_task_notices: Option<Arc<std::collections::BTreeSet<i64>>>,
    pub timeline_revision: u64,
    pub status: crate::session::phase::SessionPhase,
    /// Advertise on-demand composer recall for this history backend.
    #[serde(skip_serializing_if = "std::ops::Not::not")]
    pub prompt_recall: bool,
    pub agent: AgentSnapshot,
    pub approval: Vec<crate::session::provider::ApprovalRequestPresentation>,
    /// Child records at the same revision as the root session.
    #[serde(rename = "observed_agents")]
    pub children: Vec<Arc<crate::session::agents::Agent>>,
}

impl LiveSessionSnapshot {
    /// Build the transcript status from the same revision as the session and its checks.
    pub(super) fn into_timeline(self) -> (Vec<TimelineEntry>, super::timeline::StatusState) {
        let status = super::timeline::StatusState {
            id: format!("{}:status", self.session.id),
            status: self.status,
            status_thoughts: self.status_thoughts,
            agents: super::timeline::running_agents(
                self.children.iter().map(Arc::as_ref),
                self.status_thoughts,
            ),
            checks: self.check_status,
        };
        (self.timeline, status)
    }

    /// Borrow the root exchanges in transcript order.
    pub fn root_exchanges(&self) -> impl DoubleEndedIterator<Item = &Exchange> {
        self.timeline.iter().filter_map(|entry| match entry {
            TimelineEntry::Exchange { exchange, .. } => Some(exchange.as_ref()),
            _ => None,
        })
    }
}

/// Child timelines for one root session.
#[derive(Debug)]
pub struct AgentSnapshot {
    pub children: Vec<AgentDestination>,
    /// Snapshot revision of the read that produced this list.
    ///
    /// The editor receives agent lists both in `agent_updated` events and in whole session
    /// snapshots, and a list read earlier can arrive after a later one. The editor keeps the list
    /// with the highest revision, so a stale list cannot show a settled child as running again.
    /// Revisions restart with each host run, which `runtime_epoch` names.
    pub revision: u64,
    pub runtime_epoch: String,
}

impl Serialize for AgentSnapshot {
    fn serialize<S: serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        use serde::ser::SerializeStruct;

        let mut snapshot = serializer.serialize_struct("AgentSnapshot", 5)?;
        snapshot.serialize_field("observed", &self.children)?;
        snapshot.serialize_field("revision", &self.revision)?;
        snapshot.serialize_field("runtime_epoch", &self.runtime_epoch)?;
        // Retain the empty managed-agent fields for existing clients.
        snapshot.serialize_field("run", &[(); 0])?;
        snapshot.serialize_field(
            "summary",
            &std::collections::BTreeMap::<String, AgentSummary>::new(),
        )?;
        snapshot.end()
    }
}

#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct InterruptedRestore {
    pub applied: usize,
    pub files: usize,
}
