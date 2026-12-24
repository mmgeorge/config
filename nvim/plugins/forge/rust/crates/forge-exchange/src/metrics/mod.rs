pub mod context;
pub mod timing;
#[cfg(test)]
use std::borrow::Cow;
use std::collections::{BTreeMap, BTreeSet, HashMap};
use std::ops::Bound;
use std::sync::{Arc, Mutex};

use serde::{Deserialize, Serialize};
use sha2::{Digest, Sha256};

use forge_provider_api::usage::TokenUsage;
use forge_provider_api::{
    ProviderChangeSet, TurnAddress, TurnResult, TurnUsageReport, UsageReportError,
};

use crate::change::{authoring_change, replay::ReportedEdits};

mod answer;
mod usage;
#[cfg(test)]
use usage::usage_totals;
pub use usage::{
    AccountingFingerprint, ThreadUsageBaseline, UsageBreakdown, TurnUsageUpdate, UsageMeasurements,
    UsageMutation,
};
use usage::{TurnDuration, UsageSample, cumulative_increment, merge_call_report};
mod ledger;
#[cfg(test)]
mod tests;
use ledger::{AccountingChange, AccountingIndex, UsageChanges};

/// Retain canonical accounting and the union of non-model activity intervals.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(try_from = "StoredExchangeMetrics")]
pub struct ExchangeMetrics {
    /// Accumulated active time, a lower bound after a runtime interruption.
    #[serde(rename = "observed_elapsed_ms")]
    pub elapsed_ms: u64,
    /// Model calls identified in accounting reports.
    pub request_count: u64,
    /// Accumulated tool, approval, and delegated wait occupancy in active execution milliseconds.
    pub blocked_duration_ms: u64,
    /// Active elapsed coordinate at which overlapping blocked activity began.
    pub blocked_started_ms: Option<u64>,
    /// Whether every finished tool had a corresponding start.
    pub timing_complete: bool,
    /// Tool-only wall time, counting concurrent calls once.
    pub tool_duration_ms: u64,
    /// Active elapsed coordinate at which tool occupancy began.
    pub tool_started_ms: Option<u64>,
    /// Canonical generated token expenditure after report and model-call deduplication, over the
    /// turns after the newest turn whose output count is unknown.
    pub reported_output_tokens: Option<u64>,
    /// Native measured duration of the same turns, unavailable when one turn's timing is unknown.
    pub reported_response_ms: Option<u64>,
    /// Whether the clock resumes when the last user wait ends. Resume intent belongs to the live
    /// owner and cannot survive a host restart.
    #[serde(skip)]
    pub user_wait_resume: bool,
    /// Published overlap-adjusted duration used by a hydrated settled exchange.
    #[serde(skip)]
    pub saved_model_active_ms: u64,
    /// Direct child measurements prepared by the owner for the terminal summary.
    #[serde(skip)]
    pub agent_totals: Option<Box<crate::agent::AgentTotals>>,
    /// Native children closed without a result.
    pub agent_closed_count: Option<u64>,
    /// Native children whose outcome could not be confirmed.
    pub agent_incomplete_count: Option<u64>,
    /// Revision of this exchange's child list.
    pub agent_revision: u64,
    /// Whether children contributed plan-authoring edits.
    #[serde(skip)]
    pub agent_has_plan_edits: bool,
    /// Plan and interaction question counts captured before settlement.
    /// The session adds task questions while closing the exchange.
    #[serde(skip)]
    pub question_counts: Option<crate::question::QuestionCounts>,
    /// Final comparison published atomically with the closing checkpoint.
    #[serde(skip)]
    pub reported_edits: Option<std::sync::Arc<crate::change::replay::ReportedEdits>>,
    /// Shared edits while child and host writes arrive.
    #[serde(skip)]
    pub live_edits: Option<LiveEdits>,
    /// Context measured by this exchange's running turns, for the live heading. A settled
    /// exchange shows its saved summary instead.
    #[serde(skip)]
    pub context: context::ExchangeContext,
    tool: BTreeSet<String>,
    blocker: BTreeSet<String>,
    reports: Vec<UsageSample>,
    #[serde(skip)]
    report_index: HashMap<TurnAddress, HashMap<forge_provider_api::UsageReportId, usize>>,
    #[serde(skip)]
    turn_owner: HashMap<forge_provider_api::TurnId, TurnAddress>,
    #[serde(skip)]
    accounting: AccountingIndex,
    #[serde(skip)]
    accounting_fingerprint: AccountingFingerprint,
    completed_timing: Vec<TurnDuration>,
    /// Cumulative totals the provider threads had reported before this exchange began.
    #[serde(skip_serializing_if = "Vec::is_empty")]
    usage_baseline: Vec<ThreadUsageBaseline>,
}

impl PartialEq for ExchangeMetrics {
    /// Compare serialized fields without comparing indexes.
    fn eq(&self, other: &Self) -> bool {
        let Self {
            elapsed_ms,
            request_count,
            blocked_duration_ms,
            blocked_started_ms,
            timing_complete,
            tool_duration_ms,
            tool_started_ms,
            reported_output_tokens,
            reported_response_ms,
            user_wait_resume: _,
            saved_model_active_ms: _,
            agent_totals: _,
            agent_closed_count: _,
            agent_incomplete_count: _,
            agent_revision: _,
            agent_has_plan_edits: _,
            question_counts: _,
            reported_edits: _,
            live_edits: _,
            context: _,
            tool,
            blocker,
            reports,
            report_index: _,
            turn_owner: _,
            accounting: _,
            accounting_fingerprint: _,
            completed_timing,
            usage_baseline,
        } = self;
        *elapsed_ms == other.elapsed_ms
            && *request_count == other.request_count
            && *blocked_duration_ms == other.blocked_duration_ms
            && *blocked_started_ms == other.blocked_started_ms
            && *timing_complete == other.timing_complete
            && *tool_duration_ms == other.tool_duration_ms
            && *tool_started_ms == other.tool_started_ms
            && *reported_output_tokens == other.reported_output_tokens
            && *reported_response_ms == other.reported_response_ms
            && *tool == other.tool
            && *blocker == other.blocker
            && *reports == other.reports
            && *completed_timing == other.completed_timing
            && *usage_baseline == other.usage_baseline
    }
}

/// Retain the activity clocks and blockers for a failed settlement.
pub(super) struct ActivityBeforeSettlement {
    elapsed_ms: u64,
    blocked_duration_ms: u64,
    blocked_started_ms: Option<u64>,
    tool_duration_ms: u64,
    tool_started_ms: Option<u64>,
    user_wait_resume: bool,
    tool: BTreeSet<String>,
    blocker: BTreeSet<String>,
}

/// The tool clock and completeness needed to draw a live duration.
#[derive(Clone, Copy, Debug, Eq, PartialEq, Serialize)]
pub struct ToolTiming {
    complete: bool,
    duration_ms: u64,
    started_ms: Option<u64>,
}

impl ToolTiming {
    pub fn elapsed(self, active_elapsed_ms: u64) -> Option<u64> {
        self.complete.then(|| {
            self.duration_ms.saturating_add(
                self.started_ms
                    .map_or(0, |started| active_elapsed_ms.saturating_sub(started)),
            )
        })
    }
}

/// Validate the retained accounting ledger before restoring persisted metrics.
#[derive(Deserialize)]
#[serde(default)]
struct StoredExchangeMetrics {
    #[serde(rename = "observed_elapsed_ms")]
    elapsed_ms: u64,
    request_count: u64,
    blocked_duration_ms: u64,
    blocked_started_ms: Option<u64>,
    timing_complete: bool,
    tool_duration_ms: u64,
    tool_started_ms: Option<u64>,
    reported_output_tokens: Option<u64>,
    reported_response_ms: Option<u64>,
    tool: BTreeSet<String>,
    blocker: BTreeSet<String>,
    reports: Vec<UsageSample>,
    completed_timing: Vec<TurnDuration>,
    usage_baseline: Vec<ThreadUsageBaseline>,
}

impl Default for StoredExchangeMetrics {
    /// Create empty persisted metrics with complete timing until native evidence says otherwise.
    fn default() -> Self {
        Self {
            elapsed_ms: 0,
            request_count: 0,
            blocked_duration_ms: 0,
            blocked_started_ms: None,
            timing_complete: true,
            tool_duration_ms: 0,
            tool_started_ms: None,
            reported_output_tokens: None,
            reported_response_ms: None,
            tool: Default::default(),
            blocker: Default::default(),
            reports: Vec::new(),
            completed_timing: Vec::new(),
            usage_baseline: Vec::new(),
        }
    }
}

impl TryFrom<StoredExchangeMetrics> for ExchangeMetrics {
    type Error = UsageReportError;

    /// Revalidate report ownership and complementary evidence before exposing restored aggregates.
    fn try_from(stored: StoredExchangeMetrics) -> Result<Self, Self::Error> {
        let StoredExchangeMetrics {
            elapsed_ms,
            request_count: _,
            blocked_duration_ms,
            blocked_started_ms,
            timing_complete,
            tool_duration_ms,
            tool_started_ms,
            reported_output_tokens: _,
            reported_response_ms: _,
            tool,
            blocker,
            reports,
            completed_timing,
            usage_baseline,
        } = stored;
        let accounting = AccountingIndex::new(&usage_baseline);
        let accounting_fingerprint = Self::baseline_fingerprint(&usage_baseline);
        let mut metrics = Self {
            elapsed_ms,
            request_count: 0,
            blocked_duration_ms,
            blocked_started_ms,
            timing_complete,
            tool_duration_ms,
            tool_started_ms,
            reported_output_tokens: None,
            reported_response_ms: None,
            user_wait_resume: false,
            tool,
            blocker,
            reports: Vec::new(),
            completed_timing: Vec::new(),
            usage_baseline,
            accounting,
            accounting_fingerprint,
            ..Self::default()
        };
        for sample in reports {
            metrics.validate_address(&sample.address)?;
            let updates = metrics.prepare_reports(&sample.address, &[sample.report])?;
            metrics.commit_reports(updates);
        }
        let change = metrics
            .accounting
            .prepare(&[], metrics.reports.iter().enumerate())?;
        metrics.accounting.commit(change, None);
        for timing in completed_timing {
            metrics.validate_address(&timing.address)?;
            if let Some(existing) = metrics.accounting.settled_turn_duration(&timing.address) {
                if existing != timing.reported_duration_ms {
                    return Err(UsageReportError::MeasurementConflict);
                }
            } else {
                metrics
                    .accounting
                    .commit(AccountingChange::default(), Some(&timing));
                metrics.record_turn_duration(timing);
            }
        }
        metrics.refresh_accounting();
        Ok(metrics)
    }
}

/// Name the user waits that suspend the exchange clock, by the blocker identity prefix each uses.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum UserWait {
    /// A permission request awaiting the user's decision.
    Approval,
    /// A question a running tool waits on for the user's answer.
    Answer,
}

impl UserWait {
    /// Return the blocker identity prefix that marks this kind of wait.
    pub const fn prefix(self) -> &'static str {
        match self {
            Self::Approval => "approval:",
            Self::Answer => "question:",
        }
    }

    /// Classify a blocker identity as a user wait, if it is one.
    pub fn of(blocker: &str) -> Option<Self> {
        [Self::Approval, Self::Answer]
            .into_iter()
            .find(|wait| blocker.starts_with(wait.prefix()))
    }

    /// Build the blocker identity for one wait of this kind.
    pub fn blocker(self, id: &str) -> String {
        format!("{}{id}", self.prefix())
    }
}

/// Share ordered edit results between the exchange, workers and open views.
#[derive(Clone, Debug, Default)]
pub struct LiveEdits(Arc<Mutex<LiveEditResults>>);

#[derive(Debug, Default)]
struct LiveEditResults {
    revision: usize,
    workspace: Option<Arc<ReportedEdits>>,
    workspace_changed: bool,
    plan: Vec<ProviderChangeSet>,
    plan_changed: bool,
}

impl LiveEdits {
    /// Queue the latest revision and retain the immutable plan operations it reported.
    pub fn enqueue(&self, revision: usize, changes: &ProviderChangeSet) {
        let has_plan_edits = changes.files().iter().any(authoring_change);
        let mut results = self.0.lock().expect("live edits");
        results.revision = revision;
        if has_plan_edits {
            results.plan.push(changes.clone());
            results.plan_changed = true;
        }
    }

    /// Make an ordered worker result available to transcript opens and child updates.
    pub fn publish(&self, view: Arc<ReportedEdits>) {
        self.0.lock().expect("live edits").set_workspace(&view);
    }

    /// Consume the newest result's redraw, returning whether its plan diff changed.
    /// An older result leaves the pending redraw for the latest revision.
    pub fn take_change(&self, revision: usize, workspace: &Arc<ReportedEdits>) -> Option<bool> {
        let mut results = self.0.lock().expect("live edits");
        if results.revision != revision {
            return None;
        }
        results.set_workspace(workspace);
        let workspace_changed = std::mem::take(&mut results.workspace_changed);
        let plan_changed = std::mem::take(&mut results.plan_changed);
        (workspace_changed || plan_changed).then_some(plan_changed)
    }

    /// Pin the plan operations present when the transcript renders the heading.
    pub fn plan_changes(&self) -> Option<LivePlanChanges> {
        let count = self.0.lock().expect("live edits").plan.len();
        (count != 0).then(|| LivePlanChanges {
            edits: self.clone(),
            count,
        })
    }
}

impl LiveEditResults {
    fn set_workspace(&mut self, view: &Arc<ReportedEdits>) {
        if self.workspace.as_ref() != Some(view) {
            self.workspace = Some(view.clone());
            self.workspace_changed = true;
        }
    }
}

/// A fixed prefix of the reported plan operations, captured by a live diff action.
#[derive(Clone, Debug)]
pub struct LivePlanChanges {
    edits: LiveEdits,
    count: usize,
}

impl LivePlanChanges {
    /// Copy shared handles to the pinned operations before processing the patch.
    pub fn operations(&self) -> Vec<ProviderChangeSet> {
        let results = self.edits.0.lock().expect("live edits");
        results.plan[..self.count].to_vec()
    }
}

impl PartialEq for LivePlanChanges {
    fn eq(&self, other: &Self) -> bool {
        self.count == other.count && Arc::ptr_eq(&self.edits.0, &other.edits.0)
    }
}

impl Eq for LivePlanChanges {}

impl ExchangeMetrics {
    /// Use the committed comparison once the exchange has settled.
    pub fn edit_view(&self) -> Option<Arc<ReportedEdits>> {
        self.reported_edits.clone().or_else(|| {
            self.live_edits
                .as_ref()?
                .0
                .lock()
                .expect("live edits")
                .workspace
                .clone()
        })
    }

    /// Reports whether any permission request still suspends this exchange.
    pub fn awaiting_approval(&self) -> bool {
        self.waits_for(UserWait::Approval).next().is_some()
    }

    /// Reports whether a running tool still waits for the user's answer to a question.
    pub fn awaiting_answer(&self) -> bool {
        self.waits_for(UserWait::Answer).next().is_some()
    }

    /// Reports whether any wait for the user, an approval or an answer, suspends this exchange.
    pub fn awaiting_user(&self) -> bool {
        self.awaiting_approval() || self.awaiting_answer()
    }

    /// Identify the questions whose answers this exchange currently waits for.
    pub(crate) fn awaited_questions(&self) -> impl Iterator<Item = &str> {
        self.waits_for(UserWait::Answer)
    }

    fn waits_for(&self, wait: UserWait) -> impl Iterator<Item = &str> {
        let prefix = wait.prefix();
        self.blocker
            .range::<str, _>((Bound::Included(prefix), Bound::Unbounded))
            .map_while(move |id| id.strip_prefix(prefix))
    }

    /// Reports a recorded parent wait for delegated execution.
    pub fn waiting_for_agent(&self) -> bool {
        self.blocker.contains("agent_wait")
    }

    pub(crate) fn has_blocker(&self, id: &str) -> bool {
        self.blocker.contains(id)
    }

    /// Retains the latest active elapsed coordinate without counting offline time.
    pub fn record_elapsed(&mut self, elapsed_ms: u64) {
        self.elapsed_ms = self.elapsed_ms.max(elapsed_ms);
    }

    pub fn tool_blocker_id(turn_id: &str, tool_id: &str) -> String {
        format!("tool:{turn_id}:{tool_id}")
    }

    /// Whether this tool still contributes to the current occupancy interval.
    pub fn active_tool_ids_for_turn(&self, turn: &str) -> impl Iterator<Item = &str> {
        let prefix = format!("tool:{turn}:");
        self.tool
            .range::<str, _>((Bound::Included(prefix.as_str()), Bound::Unbounded))
            .map_while(move |id| id.strip_prefix(&prefix))
    }

    /// Record one identified activity transition in the exchange's active elapsed coordinate.
    pub fn block(&mut self, id: String, running: bool, elapsed_ms: u64) {
        self.record_elapsed(elapsed_ms);
        if id.starts_with("tool:") {
            if running {
                if self.tool.insert(id.clone()) && self.tool_started_ms.is_none() {
                    self.tool_started_ms = Some(elapsed_ms);
                }
            } else if self.tool.remove(&id) && self.tool.is_empty() {
                self.close_tools(elapsed_ms);
            }
        }
        if running {
            if self.blocker.insert(id) && self.blocked_started_ms.is_none() {
                self.blocked_started_ms = Some(elapsed_ms);
            }
        } else if self.blocker.remove(&id) && self.blocker.is_empty() {
            self.close(elapsed_ms);
        }
    }

    /// Cap outstanding activity at an interruption or finalization boundary.
    pub fn settle(&mut self, elapsed_ms: u64) {
        self.record_elapsed(elapsed_ms);
        self.close(elapsed_ms);
        self.blocker.clear();
        self.close_tools(elapsed_ms);
        self.tool.clear();
        self.user_wait_resume = false;
    }

    pub(super) fn stage_settlement(&mut self, elapsed_ms: u64) -> ActivityBeforeSettlement {
        let previous = ActivityBeforeSettlement {
            elapsed_ms: self.elapsed_ms,
            blocked_duration_ms: self.blocked_duration_ms,
            blocked_started_ms: self.blocked_started_ms,
            tool_duration_ms: self.tool_duration_ms,
            tool_started_ms: self.tool_started_ms,
            user_wait_resume: self.user_wait_resume,
            tool: std::mem::take(&mut self.tool),
            blocker: std::mem::take(&mut self.blocker),
        };
        self.settle(elapsed_ms);
        previous
    }

    pub(super) fn restore_activity(&mut self, previous: ActivityBeforeSettlement) {
        self.elapsed_ms = previous.elapsed_ms;
        self.blocked_duration_ms = previous.blocked_duration_ms;
        self.blocked_started_ms = previous.blocked_started_ms;
        self.tool_duration_ms = previous.tool_duration_ms;
        self.tool_started_ms = previous.tool_started_ms;
        self.user_wait_resume = previous.user_wait_resume;
        self.tool = previous.tool;
        self.blocker = previous.blocker;
    }

    /// Returns tool occupancy including currently running calls, when timing is complete.
    pub fn tool_ms(&self, elapsed_ms: u64) -> Option<u64> {
        self.tool_timing().elapsed(elapsed_ms)
    }

    pub fn tool_timing(&self) -> ToolTiming {
        ToolTiming {
            complete: self.timing_complete,
            duration_ms: self.tool_duration_ms,
            started_ms: self.tool_started_ms,
        }
    }

    fn close_tools(&mut self, elapsed_ms: u64) {
        close_activity_interval(
            &mut self.tool_started_ms,
            &mut self.tool_duration_ms,
            elapsed_ms,
        );
    }

    /// Get host active time outside tool, approval, and delegated wait intervals.
    pub fn response_ms(&self, elapsed_ms: u64) -> Option<u64> {
        if !self.timing_complete {
            return None;
        }
        let pending = self
            .blocked_started_ms
            .map_or(0, |started| elapsed_ms.saturating_sub(started));
        Some(elapsed_ms.saturating_sub(self.blocked_duration_ms.saturating_add(pending)))
    }

    fn close(&mut self, elapsed_ms: u64) {
        close_activity_interval(
            &mut self.blocked_started_ms,
            &mut self.blocked_duration_ms,
            elapsed_ms,
        );
    }
}

pub fn close_activity_interval(start: &mut Option<u64>, duration: &mut u64, elapsed: u64) {
    if let Some(started) = start.take() {
        *duration = duration.saturating_add(elapsed.saturating_sub(started));
    }
}

impl Default for ExchangeMetrics {
    fn default() -> Self {
        Self {
            elapsed_ms: 0,
            request_count: 0,
            blocked_duration_ms: 0,
            blocked_started_ms: None,
            timing_complete: true,
            tool_duration_ms: 0,
            tool_started_ms: None,
            reported_output_tokens: None,
            reported_response_ms: None,
            user_wait_resume: false,
            saved_model_active_ms: 0,
            agent_totals: None,
            agent_closed_count: None,
            agent_incomplete_count: None,
            agent_revision: 0,
            agent_has_plan_edits: false,
            question_counts: None,
            reported_edits: None,
            live_edits: None,
            context: Default::default(),
            tool: BTreeSet::new(),
            blocker: BTreeSet::new(),
            reports: Vec::new(),
            report_index: HashMap::new(),
            turn_owner: HashMap::new(),
            accounting: AccountingIndex::default(),
            accounting_fingerprint: AccountingFingerprint::default(),
            completed_timing: Vec::new(),
            usage_baseline: Vec::new(),
        }
    }
}
