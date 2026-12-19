pub mod context;
pub mod timing;
use forge_thread_identity::ScopeOwner;
#[cfg(test)]
use std::borrow::Cow;
use std::collections::{BTreeMap, BTreeSet, HashMap};
use std::ops::Bound;

use serde::{Deserialize, Serialize};
use sha2::{Digest, Sha256};

use forge_provider_api::usage::TokenUsage;
use forge_provider_api::{TurnAddress, TurnResult, TurnUsageReport, UsageReportError};

mod answer;
mod usage;
#[cfg(test)]
use usage::usage_totals;
pub use usage::{
    AccountingFingerprint, ThreadUsageBaseline, UsageBreakdown, UsageCompletion, UsageMeasurements,
    UsageMutation,
};
use usage::{TurnDuration, UsageSample, cumulative_increment, merge_call_report};
mod ledger;
#[cfg(test)]
mod tests;
use ledger::{AccountingChange, AccountingIndex, UsageChanges};

/// Retain canonical accounting and the union of observed non-model activity intervals.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(try_from = "StoredExchangeMetrics")]
pub struct ExchangeMetrics {
    /// Lower bound on active execution time observed before a runtime interruption.
    pub observed_elapsed_ms: u64,
    /// Identified model calls observed through canonical accounting reports.
    pub request_count: u64,
    /// Accumulated tool, approval, and delegated wait occupancy in active execution milliseconds.
    pub blocked_duration_ms: u64,
    /// Active elapsed coordinate at which overlapping blocked activity began.
    pub blocked_started_ms: Option<u64>,
    /// Whether all observed tool completions had a corresponding start.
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
    /// Native children closed without a completion result.
    pub agent_closed_count: Option<u64>,
    /// Native children whose outcome could not be confirmed.
    pub agent_incomplete_count: Option<u64>,
    /// Revision of this exchange's observed child list.
    pub agent_revision: u64,
    /// Whether the observed children contributed plan-authoring edits.
    #[serde(skip)]
    pub agent_has_plan_edits: bool,
    /// Plan and interaction question counts captured before settlement.
    /// The workflow controller contributes its own counts under the closing writer lease.
    #[serde(skip)]
    pub question_counts: Option<crate::question::QuestionCounts>,
    /// Final comparison published atomically with the closing checkpoint.
    #[serde(skip)]
    pub reported_edits: Option<std::sync::Arc<crate::change::replay::ReportedEdits>>,
    /// Shared with the root's resident clones while child and host writes arrive.
    #[serde(skip)]
    pub live_edits: Option<LiveEdits>,
    /// Latest revision of plan operations published to the timeline replica.
    #[serde(skip)]
    pub projected_plan_edit_revision: Option<usize>,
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
    /// Compare published fields independently of resident state.
    fn eq(&self, other: &Self) -> bool {
        let Self {
            observed_elapsed_ms,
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
            projected_plan_edit_revision: _,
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
        *observed_elapsed_ms == other.observed_elapsed_ms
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

#[derive(Clone)]
pub struct ActivityBeforeSettlement {
    observed_elapsed_ms: u64,
    blocked_duration_ms: u64,
    blocked_started_ms: Option<u64>,
    tool_duration_ms: u64,
    tool_started_ms: Option<u64>,
    user_wait_resume: bool,
    tool: BTreeSet<String>,
    blocker: BTreeSet<String>,
}

/// Retain one tool's occupancy memberships and their scalar timing coordinates.
#[derive(Debug)]
pub struct ToolTimingPredecessor {
    id: String,
    tool: bool,
    blocker: bool,
    observed_elapsed_ms: u64,
    blocked_duration_ms: u64,
    blocked_started_ms: Option<u64>,
    tool_duration_ms: u64,
    tool_started_ms: Option<u64>,
    timing_complete: bool,
}

/// Retain an addressed blocker and the occupancy coordinates it can change.
#[derive(Clone, Copy)]
pub struct WaitBlockerState {
    pub waiting: bool,
    pub elapsed_ms: u64,
    pub blocked_duration_ms: u64,
    pub blocked_started_ms: Option<u64>,
    pub blocker_count: usize,
    pub user_wait_resume: bool,
}

impl ActivityBeforeSettlement {
    pub fn matches(&self, metrics: &ExchangeMetrics) -> bool {
        self.observed_elapsed_ms == metrics.observed_elapsed_ms
            && self.blocked_duration_ms == metrics.blocked_duration_ms
            && self.blocked_started_ms == metrics.blocked_started_ms
            && self.tool_duration_ms == metrics.tool_duration_ms
            && self.tool_started_ms == metrics.tool_started_ms
            && self.user_wait_resume == metrics.user_wait_resume
            && self.tool == metrics.tool
            && self.blocker == metrics.blocker
    }

    pub fn counts(&self) -> (usize, usize) {
        (self.tool.len(), self.blocker.len())
    }

    pub fn has_tool(&self, turn: &str, item: &str) -> bool {
        self.tool
            .contains(&ExchangeMetrics::tool_blocker_id(turn, item))
    }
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
    observed_elapsed_ms: u64,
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
            observed_elapsed_ms: 0,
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
            observed_elapsed_ms,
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
            observed_elapsed_ms,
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
            if let Some(existing) = metrics.accounting.completion(&timing.address) {
                if existing != timing.reported_duration_ms {
                    return Err(UsageReportError::MeasurementConflict);
                }
            } else {
                metrics
                    .accounting
                    .commit(AccountingChange::default(), Some(&timing));
                metrics.remember_completion(timing);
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

/// Only the latest ordered reconstruction is needed for a full reprojection.
#[derive(Clone, Debug, Default)]
pub struct LiveEdits(std::sync::Arc<LiveEditResults>);

#[derive(Debug, Default)]
struct LiveEditResults {
    workspace: std::sync::Mutex<Option<std::sync::Arc<crate::change::replay::ReportedEdits>>>,
    plan_revision: std::sync::atomic::AtomicUsize,
}

impl LiveEdits {
    pub fn publish(&self, view: std::sync::Arc<crate::change::replay::ReportedEdits>) {
        *self.0.workspace.lock().expect("resident edit snapshot") = Some(view);
    }

    /// Record that the addressed plan edit has committed.
    pub fn note_plan_edit(&self, revision: usize) {
        self.0
            .plan_revision
            .store(revision, std::sync::atomic::Ordering::Relaxed);
    }

    /// Get the latest committed plan edit revision, if any.
    pub fn plan_revision(&self) -> Option<usize> {
        let revision = self
            .0
            .plan_revision
            .load(std::sync::atomic::Ordering::Relaxed);
        (revision != 0).then_some(revision)
    }
}

impl ExchangeMetrics {
    /// Use the committed comparison once the exchange has settled.
    pub fn edit_view(&self) -> Option<std::sync::Arc<crate::change::replay::ReportedEdits>> {
        self.reported_edits.clone().or_else(|| {
            self.live_edits
                .as_ref()?
                .0
                .workspace
                .lock()
                .expect("resident edit snapshot")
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
    pub fn awaited_questions(&self) -> impl Iterator<Item = &str> {
        self.waits_for(UserWait::Answer)
    }

    /// Copy committed question waits and their elapsed coordinates into a live projection.
    pub fn project_question_waits(&mut self, source: &Self) -> bool {
        let changed = self.observed_elapsed_ms != source.observed_elapsed_ms
            || self.blocked_duration_ms != source.blocked_duration_ms
            || self.blocked_started_ms != source.blocked_started_ms
            || self.user_wait_resume != source.user_wait_resume
            || self.awaited_questions().ne(source.awaited_questions());
        if !changed {
            return false;
        }

        let previous = self
            .awaited_questions()
            .map(str::to_owned)
            .collect::<Vec<_>>();
        self.replace_question_waits(
            previous.iter().map(String::as_str),
            source.awaited_questions(),
        );
        self.observed_elapsed_ms = source.observed_elapsed_ms;
        self.blocked_duration_ms = source.blocked_duration_ms;
        self.blocked_started_ms = source.blocked_started_ms;
        self.user_wait_resume = source.user_wait_resume;
        true
    }

    pub fn replace_question_waits<'a, 'b>(
        &mut self,
        removed: impl Iterator<Item = &'a str>,
        inserted: impl Iterator<Item = &'b str>,
    ) {
        for question in removed {
            self.blocker.remove(&UserWait::Answer.blocker(question));
        }
        self.blocker
            .extend(inserted.map(|question| UserWait::Answer.blocker(question)));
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

    /// Capture the predecessor of an addressed child-wait edit.
    pub fn agent_wait_state(&self) -> WaitBlockerState {
        self.wait_blocker_state("agent_wait")
    }

    /// Capture the membership and scalar occupancy preceding one blocker edit.
    pub fn wait_blocker_state(&self, id: &str) -> WaitBlockerState {
        WaitBlockerState {
            waiting: self.blocker.contains(id),
            elapsed_ms: self.observed_elapsed_ms,
            blocked_duration_ms: self.blocked_duration_ms,
            blocked_started_ms: self.blocked_started_ms,
            blocker_count: self.blocker.len(),
            user_wait_resume: self.user_wait_resume,
        }
    }

    /// Install a committed wait on the matching retained predecessor.
    pub fn project_wait_blocker(
        &mut self,
        id: &str,
        previous: WaitBlockerState,
        next: WaitBlockerState,
    ) -> bool {
        let current = self.wait_blocker_state(id);
        if current.waiting != previous.waiting
            || current.blocker_count != previous.blocker_count
            || current.blocked_duration_ms != previous.blocked_duration_ms
            || current.blocked_started_ms != previous.blocked_started_ms
            || current.user_wait_resume != previous.user_wait_resume
            || current.elapsed_ms > next.elapsed_ms
        {
            return false;
        }
        self.restore_wait_blocker(id, next);
        true
    }

    pub fn restore_wait_blocker(&mut self, id: &str, state: WaitBlockerState) {
        if state.waiting {
            self.blocker.insert(id.into());
        } else {
            self.blocker.remove(id);
        }
        self.observed_elapsed_ms = state.elapsed_ms;
        self.blocked_duration_ms = state.blocked_duration_ms;
        self.blocked_started_ms = state.blocked_started_ms;
        self.user_wait_resume = state.user_wait_resume;
    }

    /// Retains the latest active elapsed coordinate without counting offline time.
    pub fn observe_elapsed(&mut self, elapsed_ms: u64) {
        self.observed_elapsed_ms = self.observed_elapsed_ms.max(elapsed_ms);
    }

    pub fn tool_blocker_id(turn_id: &str, tool_id: &str) -> String {
        format!("tool:{turn_id}:{tool_id}")
    }

    /// Capture one tool's timing before a staged write can change it.
    pub fn tool_timing_predecessor(&self, turn: &str, item: &str) -> ToolTimingPredecessor {
        let id = Self::tool_blocker_id(turn, item);
        ToolTimingPredecessor {
            tool: self.tool.contains(&id),
            blocker: self.blocker.contains(&id),
            id,
            observed_elapsed_ms: self.observed_elapsed_ms,
            blocked_duration_ms: self.blocked_duration_ms,
            blocked_started_ms: self.blocked_started_ms,
            tool_duration_ms: self.tool_duration_ms,
            tool_started_ms: self.tool_started_ms,
            timing_complete: self.timing_complete,
        }
    }

    /// Restore only the affected tool and the prior aggregate timing.
    pub fn restore_tool_timing(&mut self, previous: ToolTimingPredecessor) {
        if previous.tool {
            self.tool.insert(previous.id.clone());
        } else {
            self.tool.remove(&previous.id);
        }
        if previous.blocker {
            self.blocker.insert(previous.id);
        } else {
            self.blocker.remove(&previous.id);
        }
        self.observed_elapsed_ms = previous.observed_elapsed_ms;
        self.blocked_duration_ms = previous.blocked_duration_ms;
        self.blocked_started_ms = previous.blocked_started_ms;
        self.tool_duration_ms = previous.tool_duration_ms;
        self.tool_started_ms = previous.tool_started_ms;
        self.timing_complete = previous.timing_complete;
    }

    /// Whether this tool still contributes to the current occupancy interval.
    pub fn active_tool_ids_for_turn(&self, turn: &str) -> impl Iterator<Item = &str> {
        let prefix = format!("tool:{turn}:");
        self.tool
            .range::<str, _>((Bound::Included(prefix.as_str()), Bound::Unbounded))
            .map_while(move |id| id.strip_prefix(&prefix))
    }

    /// Retain the sizes of the occupancy sets for addressed durable transitions.
    pub fn activity_counts(&self) -> (usize, usize) {
        (self.tool.len(), self.blocker.len())
    }

    /// Record one identified activity transition in the exchange's active elapsed coordinate.
    pub fn block(&mut self, id: String, running: bool, elapsed_ms: u64) {
        self.observe_elapsed(elapsed_ms);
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
        self.observe_elapsed(elapsed_ms);
        self.close(elapsed_ms);
        self.blocker.clear();
        self.close_tools(elapsed_ms);
        self.tool.clear();
        self.user_wait_resume = false;
    }

    pub fn stage_settlement(&mut self, elapsed_ms: u64) -> ActivityBeforeSettlement {
        let previous = ActivityBeforeSettlement {
            observed_elapsed_ms: self.observed_elapsed_ms,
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

    pub fn restore_activity(&mut self, previous: ActivityBeforeSettlement) {
        self.observed_elapsed_ms = previous.observed_elapsed_ms;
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

    /// Get host active time outside observed tool, approval, and delegated wait intervals.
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
            observed_elapsed_ms: 0,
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
            projected_plan_edit_revision: None,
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
