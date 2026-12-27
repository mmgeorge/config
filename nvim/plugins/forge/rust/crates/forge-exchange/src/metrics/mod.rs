pub mod context;
pub mod timing;
#[cfg(test)]
use std::borrow::Cow;
use std::collections::{BTreeMap, BTreeSet, HashMap};
use std::ops::Bound;
use std::sync::{Arc, Mutex};

use serde::{Deserialize, Serialize};

use forge_provider_api::usage::TokenUsage;
use forge_provider_api::{
    ProviderChangeSet, TurnAddress, TurnResult, TurnUsageReport, UsageReportError,
};

use crate::change::{authoring_change, replay::Edits};

mod usage;
pub use usage::ThreadUsageBaseline;
pub(crate) use usage::TurnUsageUpdate;
pub use usage::UsageBreakdown;
#[cfg(test)]
use usage::usage_totals;
use usage::{UsageSample, cumulative_increment, merge_call_report};
mod ledger;
#[cfg(test)]
mod tests;
use ledger::{AccountingChange, AccountingIndex, UsageChanges};

/// Retain canonical accounting and the union of non-model activity intervals.
#[derive(Clone, Debug)]
pub struct ExchangeMetrics {
    /// Accumulated active time, a lower bound after a runtime interruption.
    pub elapsed_ms: u64,
    /// Accumulated tool, approval, and delegated wait occupancy in active execution milliseconds.
    pub(crate) blocked_duration_ms: u64,
    /// Active elapsed coordinate at which overlapping blocked activity began.
    pub(crate) blocked_started_ms: Option<u64>,
    /// Whether every finished tool had a corresponding start.
    pub timing_complete: bool,
    /// Tool-only wall time, counting concurrent calls once.
    pub tool_duration_ms: u64,
    /// Active elapsed coordinate at which tool occupancy began.
    pub(crate) tool_started_ms: Option<u64>,
    /// Canonical generated token expenditure after report and model-call deduplication, over the
    /// turns after the newest turn whose output count is unknown.
    pub reported_output_tokens: Option<u64>,
    /// Whether the clock resumes when the last user wait ends. Resume intent belongs to the live
    /// owner and cannot survive a host restart.
    pub user_wait_resume: bool,
    /// Published overlap-adjusted duration used by a hydrated settled exchange.
    pub saved_model_active_ms: u64,
    /// Direct child measurements prepared by the owner for the terminal summary.
    pub agent_totals: Option<Box<crate::agent::AgentTotals>>,
    /// Native children closed without a result.
    pub agent_closed_count: Option<u64>,
    /// Native children whose outcome could not be confirmed.
    pub agent_incomplete_count: Option<u64>,
    /// Revision of this exchange's child list.
    pub agent_revision: u64,
    /// Whether children contributed plan-authoring edits.
    pub agent_has_plan_edits: bool,
    /// Final comparison published atomically with the closing checkpoint.
    pub edits: Option<Arc<Edits>>,
    /// Shared edits while child and host writes arrive.
    pub live_edits: Option<LiveEdits>,
    /// Context measured by this exchange's running turns, for the live heading. A settled
    /// exchange shows its saved summary instead.
    pub context: context::ExchangeContext,
    tool: BTreeSet<String>,
    blocker: BTreeSet<String>,
    reports: Vec<UsageSample>,
    report_index: HashMap<TurnAddress, HashMap<forge_provider_api::UsageReportId, usize>>,
    turn_owner: HashMap<forge_provider_api::TurnId, TurnAddress>,
    accounting: AccountingIndex,
    /// Cumulative totals the provider threads had reported before this exchange began.
    usage_baseline: Vec<ThreadUsageBaseline>,
}

impl ExchangeMetrics {
    /// Use the committed comparison once the exchange has settled.
    pub fn edit_view(&self) -> Option<Arc<Edits>> {
        self.edits.clone().or_else(|| {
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

    pub(crate) fn has_blocker(&self, id: &str) -> bool {
        self.blocker.contains(id)
    }

    /// Retains the latest active elapsed coordinate without counting offline time.
    pub fn record_elapsed(&mut self, elapsed_ms: u64) {
        self.elapsed_ms = self.elapsed_ms.max(elapsed_ms);
    }

    pub(crate) fn tool_blocker_id(turn_id: &str, tool_id: &str) -> String {
        format!("tool:{turn_id}:{tool_id}")
    }

    /// Whether this tool still contributes to the current occupancy interval.
    pub(crate) fn active_tool_ids_for_turn(&self, turn: &str) -> impl Iterator<Item = &str> {
        let prefix = format!("tool:{turn}:");
        self.tool
            .range::<str, _>((Bound::Included(prefix.as_str()), Bound::Unbounded))
            .map_while(move |id| id.strip_prefix(&prefix))
    }

    /// Record one identified activity transition in the exchange's active elapsed coordinate.
    pub(crate) fn block(&mut self, id: String, running: bool, elapsed_ms: u64) {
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

    fn close_tools(&mut self, elapsed_ms: u64) {
        close_activity_interval(
            &mut self.tool_started_ms,
            &mut self.tool_duration_ms,
            elapsed_ms,
        );
    }

    fn close(&mut self, elapsed_ms: u64) {
        close_activity_interval(
            &mut self.blocked_started_ms,
            &mut self.blocked_duration_ms,
            elapsed_ms,
        );
    }

    /// Merge one report without charging a repeated measurement again.
    ///
    /// Get the report as retained and the turns whose totals changed, or `None` when the report
    /// adds nothing. A rejected report leaves the ledger unchanged.
    pub fn usage_report(
        &mut self,
        address: &TurnAddress,
        report: &TurnUsageReport,
    ) -> Result<Option<(TurnUsageReport, UsageChanges)>, UsageReportError> {
        self.validate_address(address)?;
        let update = self.prepare_accounting(address, std::slice::from_ref(report))?;
        let Some(retained) = update.reports.values().next() else {
            return Ok(None);
        };
        let retained = retained.report.clone();
        Ok(Some((retained, self.commit_accounting(update))))
    }

    /// Validate final reports before changing the running ledger.
    pub(crate) fn prepare_turn_usage(
        &self,
        address: &TurnAddress,
        result: &TurnResult,
    ) -> Result<TurnUsageUpdate, UsageReportError> {
        self.validate_address(address)?;
        self.prepare_accounting(address, result.final_usage())
    }

    /// Apply final reports prepared from this ledger.
    pub(crate) fn apply_turn_usage(&mut self, update: &TurnUsageUpdate) -> UsageChanges {
        self.commit_accounting(update.clone())
    }

    fn prepare_accounting(
        &self,
        address: &TurnAddress,
        incoming: &[TurnUsageReport],
    ) -> Result<TurnUsageUpdate, UsageReportError> {
        let reports = self.prepare_reports(address, incoming)?;
        let accounting = self.accounting.prepare(
            &self.reports,
            reports.iter().map(|(&position, report)| (position, report)),
        )?;
        Ok(TurnUsageUpdate {
            reports,
            accounting,
        })
    }

    /// Prepare only the retained reports the incoming evidence changes.
    fn prepare_reports(
        &self,
        address: &TurnAddress,
        incoming: &[TurnUsageReport],
    ) -> Result<BTreeMap<usize, UsageSample>, UsageReportError> {
        let mut updates = BTreeMap::<usize, UsageSample>::new();
        let mut staged = HashMap::new();
        let mut next = self.reports.len();
        for report in incoming {
            let id = report.report_id();
            if let Some(index) = staged.get(id) {
                updates
                    .get_mut(index)
                    .expect("staged usage report")
                    .report
                    .merge(report)?;
            } else if let Some(&index) = self
                .report_index
                .get(address)
                .and_then(|by_id| by_id.get(id))
            {
                let mut retained = self.reports[index].clone();
                if retained.report.merge(report)? {
                    updates.insert(index, retained);
                    staged.insert(id, index);
                }
            } else {
                updates.insert(
                    next,
                    UsageSample {
                        address: address.clone(),
                        report: report.clone(),
                    },
                );
                staged.insert(id, next);
                next += 1;
            }
        }
        Ok(updates)
    }

    fn commit_accounting(&mut self, update: TurnUsageUpdate) -> UsageChanges {
        let usage = self.accounting.commit(update.accounting);
        self.commit_reports(update.reports);
        self.reported_output_tokens = self.accounting.output();
        usage
    }

    fn commit_reports(&mut self, updates: BTreeMap<usize, UsageSample>) {
        for (index, sample) in updates {
            if index == self.reports.len() {
                self.remember_turn(&sample.address);
                self.report_index
                    .entry(sample.address.clone())
                    .or_default()
                    .insert(sample.report.report_id().clone(), index);
                self.reports.push(sample);
            } else {
                self.reports[index] = sample;
            }
        }
    }

    /// Sum canonical expenditure while retaining unavailable categories across distinct calls.
    pub fn usage(&self) -> TokenUsage {
        self.accounting.usage()
    }

    /// Iterate the accepted reports in stable admission order for a durability boundary.
    pub fn usage_records(&self) -> impl Iterator<Item = (usize, &TurnAddress, &TurnUsageReport)> {
        self.reports
            .iter()
            .enumerate()
            .map(|(position, sample)| (position, &sample.address, &sample.report))
    }

    /// Get the settled accounting breakdown for one addressed turn.
    pub fn turn_usage_breakdown(&self, address: &TurnAddress) -> UsageBreakdown {
        self.accounting
            .turn_breakdown(address)
            .map(ledger::MeasurementTotal::reported)
    }

    /// Read the canonical total for the turn whose evidence just changed.
    pub(crate) fn turn_usage(&self, address: &TurnAddress) -> Option<TokenUsage> {
        self.accounting.turn_usage(address)
    }

    /// Create the metrics of the exchange that follows `previous` on the same provider threads.
    ///
    /// The new exchange inherits each thread's latest cumulative total, including a total
    /// `previous` itself inherited and never superseded, so a provider's repeat of that total
    /// stays charged to the exchange that first received it.
    pub fn following(previous: &Self) -> Self {
        Self::from_usage_baseline(previous.following_usage_baseline())
    }

    /// Capture the cumulative provider counters inherited by the next exchange.
    pub fn following_usage_baseline(&self) -> Vec<ThreadUsageBaseline> {
        self.accounting.thread_totals(&self.usage_baseline)
    }

    pub fn usage_baseline(&self) -> &[ThreadUsageBaseline] {
        &self.usage_baseline
    }

    pub fn from_usage_baseline(usage_baseline: Vec<ThreadUsageBaseline>) -> Self {
        Self {
            accounting: AccountingIndex::new(&usage_baseline),
            usage_baseline,
            ..Self::default()
        }
    }

    /// Reject mismatched typed relationships before changing retained measurements.
    fn validate_address(&self, address: &TurnAddress) -> Result<(), UsageReportError> {
        if !address
            .scope
            .matches_turn(&address.thread_id, &address.turn_id)
            || self
                .turn_owner
                .get(&address.turn_id)
                .is_some_and(|turn| turn != address)
        {
            return Err(UsageReportError::IdentityConflict);
        }
        Ok(())
    }

    fn remember_turn(&mut self, address: &TurnAddress) {
        if !self.turn_owner.contains_key(&address.turn_id) {
            self.turn_owner
                .insert(address.turn_id.clone(), address.clone());
        }
    }
}

impl PartialEq for ExchangeMetrics {
    /// Compare serialized fields without comparing indexes.
    fn eq(&self, other: &Self) -> bool {
        let Self {
            elapsed_ms,
            blocked_duration_ms,
            blocked_started_ms,
            timing_complete,
            tool_duration_ms,
            tool_started_ms,
            reported_output_tokens,
            user_wait_resume: _,
            saved_model_active_ms: _,
            agent_totals: _,
            agent_closed_count: _,
            agent_incomplete_count: _,
            agent_revision: _,
            agent_has_plan_edits: _,
            edits: _,
            live_edits: _,
            context: _,
            tool,
            blocker,
            reports,
            report_index: _,
            turn_owner: _,
            accounting: _,
            usage_baseline,
        } = self;
        *elapsed_ms == other.elapsed_ms
            && *blocked_duration_ms == other.blocked_duration_ms
            && *blocked_started_ms == other.blocked_started_ms
            && *timing_complete == other.timing_complete
            && *tool_duration_ms == other.tool_duration_ms
            && *tool_started_ms == other.tool_started_ms
            && *reported_output_tokens == other.reported_output_tokens
            && *tool == other.tool
            && *blocker == other.blocker
            && *reports == other.reports
            && *usage_baseline == other.usage_baseline
    }
}

impl Default for ExchangeMetrics {
    fn default() -> Self {
        Self {
            elapsed_ms: 0,
            blocked_duration_ms: 0,
            blocked_started_ms: None,
            timing_complete: true,
            tool_duration_ms: 0,
            tool_started_ms: None,
            reported_output_tokens: None,
            user_wait_resume: false,
            saved_model_active_ms: 0,
            agent_totals: None,
            agent_closed_count: None,
            agent_incomplete_count: None,
            agent_revision: 0,
            agent_has_plan_edits: false,
            edits: None,
            live_edits: None,
            context: Default::default(),
            tool: BTreeSet::new(),
            blocker: BTreeSet::new(),
            reports: Vec::new(),
            report_index: HashMap::new(),
            turn_owner: HashMap::new(),
            accounting: AccountingIndex::default(),
            usage_baseline: Vec::new(),
        }
    }
}

/// Name the user waits that suspend the exchange clock, by the blocker identity prefix each uses.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) enum UserWait {
    /// A permission request awaiting the user's decision.
    Approval,
    /// A question a running tool waits on for the user's answer.
    Answer,
}

impl UserWait {
    /// Return the blocker identity prefix that marks this kind of wait.
    pub(crate) const fn prefix(self) -> &'static str {
        match self {
            Self::Approval => "approval:",
            Self::Answer => "question:",
        }
    }

    /// Build the blocker identity for one wait of this kind.
    pub(crate) fn blocker(self, id: &str) -> String {
        format!("{}{id}", self.prefix())
    }
}

/// Share ordered edit results between the exchange, workers and open views.
#[derive(Clone, Debug, Default)]
pub struct LiveEdits(Arc<Mutex<LiveEditResults>>);

#[derive(Debug, Default)]
struct LiveEditResults {
    revision: usize,
    workspace: Option<Arc<Edits>>,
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
    pub fn publish(&self, view: Arc<Edits>) {
        self.0.lock().expect("live edits").set_workspace(&view);
    }

    /// Consume the newest result's redraw, returning whether its plan diff changed.
    /// An older result leaves the pending redraw for the latest revision.
    pub fn take_change(&self, revision: usize, workspace: &Arc<Edits>) -> Option<bool> {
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
    fn set_workspace(&mut self, view: &Arc<Edits>) {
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

pub(crate) fn close_activity_interval(start: &mut Option<u64>, duration: &mut u64, elapsed: u64) {
    if let Some(started) = start.take() {
        *duration = duration.saturating_add(elapsed.saturating_sub(started));
    }
}
