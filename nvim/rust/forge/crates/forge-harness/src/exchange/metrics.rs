use crate::provider::ScopeOwner;
#[cfg(test)]
use std::borrow::Cow;
use std::collections::{BTreeMap, BTreeSet, HashMap};
use std::ops::Bound;

use serde::{Deserialize, Serialize};
use sha2::{Digest, Sha256};

use crate::provider::usage::TokenUsage;
use forge_provider_api::{TurnAddress, TurnResult, TurnUsageReport, UsageReportError};

mod answer;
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
    pub(crate) user_wait_resume: bool,
    /// Measurements selected from resident children before their assigning exchange closes.
    #[serde(skip)]
    pub(crate) settled_agents: SettledAgentMeasurements,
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

/// Roll up direct child outcomes without reading their saved timelines.
#[derive(Clone, Debug, Default)]
pub(crate) struct SettledAgentMeasurements {
    pub(crate) count: usize,
    pub(crate) completed_count: usize,
    pub(crate) tool_count: usize,
    pub(crate) tool_success_count: usize,
    pub(crate) tool_denial_count: usize,
    pub(crate) tool_ms: Option<u64>,
    pub(crate) usage: TokenUsage,
    first_started_at_ms: Option<i64>,
    last_finished_at_ms: Option<i64>,
    longest_elapsed_ms: u64,
}

impl SettledAgentMeasurements {
    /// Add the terminal measurements of one assigned child.
    pub(crate) fn record(&mut self, child: &super::Exchange) {
        let Some(finished_at_ms) = child.completed_at_ms() else {
            return;
        };
        let elapsed_ms = child.elapsed(finished_at_ms);
        let tool_ms = child.tool_duration(finished_at_ms);
        let usage = child.usage();
        if self.count == 0 {
            self.tool_ms = tool_ms;
            self.usage = usage;
        } else {
            self.tool_ms = self
                .tool_ms
                .zip(tool_ms)
                .and_then(|(previous, next)| previous.checked_add(next));
            self.usage.accumulate(&usage);
        }
        self.count += 1;
        self.completed_count += usize::from(child.state() == super::ExchangeState::Complete);
        self.tool_count += child.tool_counter.total;
        self.tool_success_count += child.tool_counter.completed;
        self.tool_denial_count += child.tool_counter.denied;
        self.first_started_at_ms = Some(
            self.first_started_at_ms
                .map_or(child.created_at_ms, |previous| {
                    previous.min(child.created_at_ms)
                }),
        );
        self.last_finished_at_ms = Some(
            self.last_finished_at_ms
                .map_or(finished_at_ms, |previous| previous.max(finished_at_ms)),
        );
        self.longest_elapsed_ms = self.longest_elapsed_ms.max(elapsed_ms);
    }

    /// Get elapsed wall time for overlapping child work.
    pub(crate) fn wall_ms(&self) -> Option<u64> {
        let (first, last) = self.first_started_at_ms.zip(self.last_finished_at_ms)?;
        let wall_ms = u64::try_from(last.saturating_sub(first)).unwrap_or_default();
        Some(wall_ms.max(self.longest_elapsed_ms))
    }
}

#[derive(Clone)]
pub(super) struct ActivityBeforeSettlement {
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
pub(super) struct ToolTimingPredecessor {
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
pub(crate) struct WaitBlockerState {
    pub(crate) waiting: bool,
    pub(crate) elapsed_ms: u64,
    pub(crate) blocked_duration_ms: u64,
    pub(crate) blocked_started_ms: Option<u64>,
    pub(crate) blocker_count: usize,
    pub(crate) user_wait_resume: bool,
}

impl ActivityBeforeSettlement {
    pub(super) fn matches(&self, metrics: &ExchangeMetrics) -> bool {
        self.observed_elapsed_ms == metrics.observed_elapsed_ms
            && self.blocked_duration_ms == metrics.blocked_duration_ms
            && self.blocked_started_ms == metrics.blocked_started_ms
            && self.tool_duration_ms == metrics.tool_duration_ms
            && self.tool_started_ms == metrics.tool_started_ms
            && self.user_wait_resume == metrics.user_wait_resume
            && self.tool == metrics.tool
            && self.blocker == metrics.blocker
    }

    pub(super) fn counts(&self) -> (usize, usize) {
        (self.tool.len(), self.blocker.len())
    }

    pub(super) fn has_tool(&self, turn: &str, item: &str) -> bool {
        self.tool
            .contains(&ExchangeMetrics::tool_blocker_id(turn, item))
    }
}

/// Accepted report edits and accounting changes for a compatible projected ledger.
#[derive(Clone, Debug)]
pub(crate) struct UsageMutation {
    base: AccountingFingerprint,
    reports: BTreeMap<usize, UsageSample>,
    accounting: AccountingChange,
    previous_report: Option<TurnUsageReport>,
}

/// The report amendments and native duration admitted together at turn completion.
#[derive(Debug)]
pub(crate) struct UsageCompletion {
    base: AccountingFingerprint,
    reports: BTreeMap<usize, UsageSample>,
    previous_reports: BTreeMap<usize, TurnUsageReport>,
    accounting: AccountingChange,
    timing: Option<(usize, TurnDuration)>,
}

/// Known subtotals and completeness for token categories and the matched cache-rate pair.
pub(crate) type UsageBreakdown = [(Option<u128>, bool); 6];

/// Scalar usage shown by the collapsed exchange after one accounting amendment.
pub(crate) struct UsageMeasurements {
    pub(crate) tokens: TokenUsage,
    pub(crate) response_tokens: Option<u64>,
    pub(crate) response_duration_ms: Option<u64>,
}

impl UsageCompletion {
    /// Get affected turn subtotals after applying the prepared completion.
    pub(crate) fn breakdowns(
        &self,
    ) -> impl Iterator<Item = (&forge_provider_api::TurnId, &UsageBreakdown)> {
        self.accounting.breakdowns()
    }

    pub(crate) fn records(
        &self,
    ) -> impl Iterator<Item = (usize, Option<&TurnUsageReport>, &TurnUsageReport)> {
        self.reports.iter().map(|(&position, sample)| {
            (
                position,
                self.previous_reports.get(&position),
                &sample.report,
            )
        })
    }

    pub(crate) fn duration(&self) -> Option<(usize, Option<u64>)> {
        self.timing
            .as_ref()
            .map(|(position, timing)| (*position, timing.reported_duration_ms))
    }
}

/// Fingerprint the ledger inputs independently of how the exchange entered memory.
#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub(crate) struct AccountingFingerprint([u8; 32]);

impl AccountingFingerprint {
    fn toggle(&mut self, domain: &str, position: usize, value: &impl Serialize) {
        let bytes = serde_json::to_vec(&(domain, position, value))
            .expect("accounting evidence serializes as a fixed record");
        for (total, byte) in self.0.iter_mut().zip(Sha256::digest(bytes)) {
            *total ^= byte;
        }
    }

    fn replace_report(
        &mut self,
        position: usize,
        previous: Option<&TurnUsageReport>,
        sample: &UsageSample,
    ) {
        if let Some(previous) = previous {
            #[derive(Serialize)]
            struct Report<'a> {
                address: &'a TurnAddress,
                report: &'a TurnUsageReport,
            }
            self.toggle(
                "report",
                position,
                &Report {
                    address: &sample.address,
                    report: previous,
                },
            );
        }
        self.toggle("report", position, sample);
    }
}

impl UsageMutation {
    /// Get affected turn subtotals after applying the prepared report.
    pub(crate) fn breakdowns(
        &self,
    ) -> impl Iterator<Item = (&forge_provider_api::TurnId, &UsageBreakdown)> {
        self.accounting.breakdowns()
    }

    pub(crate) fn address(&self) -> &TurnAddress {
        &self.sample().address
    }

    pub(crate) fn record(&self) -> (usize, Option<&TurnUsageReport>, &TurnUsageReport) {
        let (&position, sample) = self
            .reports
            .first_key_value()
            .expect("accepted usage report");
        (position, self.previous_report.as_ref(), &sample.report)
    }

    fn sample(&self) -> &UsageSample {
        self.reports.values().next().expect("accepted usage report")
    }
}

/// The tool clock and completeness needed to draw a live duration.
#[derive(Clone, Copy, Debug, Eq, PartialEq, Serialize)]
pub(crate) struct ToolTiming {
    complete: bool,
    duration_ms: u64,
    started_ms: Option<u64>,
}

impl ToolTiming {
    pub(crate) fn elapsed(self, active_elapsed_ms: u64) -> Option<u64> {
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

/// Retain one original accounting identity together with its complete turn ownership.
#[derive(Clone, Debug, Deserialize, Serialize)]
struct UsageSample {
    address: TurnAddress,
    report: TurnUsageReport,
}

/// Retain the latest cumulative token total one provider thread reported.
///
/// A provider that reports cumulative thread totals can repeat its latest total into a later
/// turn; Codex does so when a turn opens on a resumed thread. The exchange that first received
/// a total owns its tokens, so the next exchange inherits the total as a baseline and charges
/// nothing for a report that only repeats it. The baseline is durable because the repeat also
/// follows a host restart, when no process remembers the earlier total.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub(crate) struct ThreadUsageBaseline {
    thread_id: forge_provider_api::ThreadId,
    cumulative: TokenUsage,
    cumulative_total: Option<u64>,
}

/// Hold the accounting derived from one exchange's retained reports.
#[cfg(test)]
struct UsageLedger {
    request_count: u64,
    turn: Vec<TurnUsageTotal>,
    timing: Vec<TurnTimingTotal>,
    /// Latest cumulative total per thread, including totals inherited and never superseded.
    cumulative: Vec<ThreadUsageBaseline>,
}

/// Aggregate a positively identified model call across complementary native report IDs.
#[cfg(test)]
struct UsageCall<'sample> {
    address: &'sample TurnAddress,
    report: Cow<'sample, TurnUsageReport>,
}

/// Retain independently available token totals under one original normalized turn.
#[cfg(test)]
struct TurnUsageTotal {
    address: TurnAddress,
    usage: TokenUsage,
}

/// Preserve the optional native total supplied by the original canonical turn result.
#[derive(Clone, Debug, Deserialize, Serialize)]
struct TurnDuration {
    address: TurnAddress,
    reported_duration_ms: Option<u64>,
}

/// Accumulate measured call time without replacing missing native timing with host elapsed time.
#[cfg(test)]
struct TurnTimingTotal {
    address: TurnAddress,
    duration_ms: Option<u64>,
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

    /// Classify a blocker identity as a user wait, if it is one.
    pub(crate) fn of(blocker: &str) -> Option<Self> {
        [Self::Approval, Self::Answer]
            .into_iter()
            .find(|wait| blocker.starts_with(wait.prefix()))
    }

    /// Build the blocker identity for one wait of this kind.
    pub(crate) fn blocker(self, id: &str) -> String {
        format!("{}{id}", self.prefix())
    }
}

impl ExchangeMetrics {
    /// Reports whether any permission request still suspends this exchange.
    pub(crate) fn awaiting_approval(&self) -> bool {
        self.waits_for(UserWait::Approval).next().is_some()
    }

    /// Reports whether a running tool still waits for the user's answer to a question.
    pub(crate) fn awaiting_answer(&self) -> bool {
        self.waits_for(UserWait::Answer).next().is_some()
    }

    /// Reports whether any wait for the user, an approval or an answer, suspends this exchange.
    pub(crate) fn awaiting_user(&self) -> bool {
        self.awaiting_approval() || self.awaiting_answer()
    }

    /// Identify the questions whose answers this exchange currently waits for.
    pub(crate) fn awaited_questions(&self) -> impl Iterator<Item = &str> {
        self.waits_for(UserWait::Answer)
    }

    /// Copy committed question waits and their elapsed coordinates into a live projection.
    pub(crate) fn project_question_waits(&mut self, source: &Self) -> bool {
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

    pub(super) fn replace_question_waits<'a, 'b>(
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
    pub(crate) fn waiting_for_agent(&self) -> bool {
        self.blocker.contains("agent_wait")
    }

    /// Capture the predecessor of an addressed child-wait edit.
    pub(crate) fn agent_wait_state(&self) -> WaitBlockerState {
        self.wait_blocker_state("agent_wait")
    }

    /// Capture the membership and scalar occupancy preceding one blocker edit.
    pub(crate) fn wait_blocker_state(&self, id: &str) -> WaitBlockerState {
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
    pub(crate) fn project_wait_blocker(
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

    pub(super) fn restore_wait_blocker(&mut self, id: &str, state: WaitBlockerState) {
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
    pub(crate) fn observe_elapsed(&mut self, elapsed_ms: u64) {
        self.observed_elapsed_ms = self.observed_elapsed_ms.max(elapsed_ms);
    }

    pub(crate) fn tool_blocker_id(turn_id: &str, tool_id: &str) -> String {
        format!("tool:{turn_id}:{tool_id}")
    }

    /// Capture one tool's timing before a staged write can change it.
    pub(super) fn tool_timing_predecessor(&self, turn: &str, item: &str) -> ToolTimingPredecessor {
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
    pub(super) fn restore_tool_timing(&mut self, previous: ToolTimingPredecessor) {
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
    pub(super) fn active_tool_ids_for_turn(&self, turn: &str) -> impl Iterator<Item = &str> {
        let prefix = format!("tool:{turn}:");
        self.tool
            .range::<str, _>((Bound::Included(prefix.as_str()), Bound::Unbounded))
            .map_while(move |id| id.strip_prefix(&prefix))
    }

    /// Retain the sizes of the occupancy sets for addressed durable transitions.
    pub(crate) fn activity_counts(&self) -> (usize, usize) {
        (self.tool.len(), self.blocker.len())
    }

    /// Record one identified activity transition in the exchange's active elapsed coordinate.
    pub(crate) fn block(&mut self, id: String, running: bool, elapsed_ms: u64) {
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
    pub(crate) fn settle(&mut self, elapsed_ms: u64) {
        self.observe_elapsed(elapsed_ms);
        self.close(elapsed_ms);
        self.blocker.clear();
        self.close_tools(elapsed_ms);
        self.tool.clear();
        self.user_wait_resume = false;
    }

    pub(super) fn stage_settlement(&mut self, elapsed_ms: u64) -> ActivityBeforeSettlement {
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

    pub(super) fn restore_activity(&mut self, previous: ActivityBeforeSettlement) {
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

    pub(crate) fn tool_timing(&self) -> ToolTiming {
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

    /// Merge canonical accounting atomically, retaining complementary measurements without replay charges.
    pub(crate) fn usage_report(
        &mut self,
        address: &TurnAddress,
        report: &TurnUsageReport,
    ) -> Result<(UsageChanges, Option<UsageMutation>), UsageReportError> {
        let Some(mutation) = self.prepare_usage_report(address, report)? else {
            return Ok((Vec::new(), None));
        };
        let changes =
            self.commit_accounting(mutation.accounting.clone(), mutation.reports.clone(), None);
        Ok((changes, Some(mutation)))
    }

    /// Validate one report without changing the retained ledger.
    pub(crate) fn prepare_usage_report(
        &self,
        address: &TurnAddress,
        report: &TurnUsageReport,
    ) -> Result<Option<UsageMutation>, UsageReportError> {
        self.validate_address(address)?;
        let reports = self.prepare_reports(address, std::slice::from_ref(report))?;
        if reports.is_empty() {
            return Ok(None);
        }
        let accounting = self.accounting.prepare(
            &self.reports,
            reports.iter().map(|(&slot, report)| (slot, report)),
        )?;
        let (&position, _) = reports.first_key_value().expect("accepted usage report");
        Ok(Some(UsageMutation {
            base: self.accounting_fingerprint,
            reports,
            accounting,
            previous_report: self.reports.get(position).map(|entry| entry.report.clone()),
        }))
    }

    pub(crate) fn project_usage(
        &mut self,
        mutation: UsageMutation,
    ) -> Option<(TurnAddress, TurnUsageReport, UsageChanges)> {
        if self.accounting_fingerprint != mutation.base {
            return None;
        }
        let sample = mutation.sample().clone();
        let changes = self.commit_accounting(mutation.accounting, mutation.reports, None);
        Some((sample.address, sample.report, changes))
    }

    /// Validate final reports and the native duration before changing the running ledger.
    pub(crate) fn prepare_usage_completion(
        &self,
        address: &TurnAddress,
        result: &TurnResult,
    ) -> Result<UsageCompletion, UsageReportError> {
        self.validate_address(address)?;
        let updates = self.prepare_reports(address, result.final_usage())?;
        let duration = result.reported_duration_ms();
        let timing = if let Some(existing) = self.accounting.completion(address) {
            if existing != duration {
                return Err(UsageReportError::MeasurementConflict);
            }
            None
        } else {
            Some(TurnDuration {
                address: address.clone(),
                reported_duration_ms: duration,
            })
        };
        let accounting = self.accounting.prepare(
            &self.reports,
            updates.iter().map(|(&position, report)| (position, report)),
        )?;
        Ok(UsageCompletion {
            base: self.accounting_fingerprint,
            previous_reports: updates
                .keys()
                .filter_map(|&position| {
                    self.reports
                        .get(position)
                        .map(|sample| (position, sample.report.clone()))
                })
                .collect(),
            reports: updates,
            accounting,
            timing: timing.map(|duration| (self.completed_timing.len(), duration)),
        })
    }

    pub(crate) fn can_apply_usage_completion(&self, receipt: &UsageCompletion) -> bool {
        self.accounting_fingerprint == receipt.base
    }

    /// Get the amended totals without installing the receipt in the resident owner.
    pub(crate) fn completion_measurements(&self, receipt: &UsageCompletion) -> UsageMeasurements {
        debug_assert!(self.can_apply_usage_completion(receipt));
        self.accounting.amended_measurements(
            &receipt.accounting,
            receipt.timing.as_ref().map(|(_, timing)| timing),
        )
    }

    /// Apply terminal accounting only when its durable predecessor still matches.
    pub(crate) fn project_usage_completion(
        &mut self,
        receipt: &UsageCompletion,
    ) -> Option<UsageChanges> {
        if !self.can_apply_usage_completion(receipt) {
            return None;
        }
        if receipt.reports.is_empty() && receipt.timing.is_none() {
            return Some(Vec::new());
        }
        Some(self.commit_accounting(
            receipt.accounting.clone(),
            receipt.reports.clone(),
            receipt.timing.as_ref().map(|(_, timing)| timing.clone()),
        ))
    }

    /// Restore native accounting duration after reading exact retained turn facts.
    pub(crate) fn restore_usage_completion(
        &mut self,
        address: TurnAddress,
        reported_duration_ms: Option<u64>,
    ) {
        self.commit_accounting(
            AccountingChange::default(),
            BTreeMap::new(),
            Some(TurnDuration {
                address,
                reported_duration_ms,
            }),
        );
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

    fn commit_accounting(
        &mut self,
        change: AccountingChange,
        reports: BTreeMap<usize, UsageSample>,
        timing: Option<TurnDuration>,
    ) -> UsageChanges {
        let usage = self.accounting.commit(change, timing.as_ref());
        self.commit_reports(reports);
        if let Some(timing) = timing {
            self.remember_completion(timing);
        }
        self.refresh_accounting();
        usage
    }

    fn commit_reports(&mut self, updates: BTreeMap<usize, UsageSample>) {
        for (index, sample) in updates {
            let previous = self.reports.get(index).map(|entry| &entry.report);
            self.accounting_fingerprint
                .replace_report(index, previous, &sample);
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

    fn remember_completion(&mut self, timing: TurnDuration) {
        self.remember_turn(&timing.address);
        self.accounting_fingerprint
            .toggle("completion", self.completed_timing.len(), &timing);
        self.completed_timing.push(timing);
    }

    fn baseline_fingerprint(baseline: &[ThreadUsageBaseline]) -> AccountingFingerprint {
        let mut fingerprint = AccountingFingerprint::default();
        for (index, total) in baseline.iter().enumerate() {
            fingerprint.toggle("baseline", index, total);
        }
        fingerprint
    }

    /// Sum canonical expenditure while retaining unavailable categories across distinct calls.
    pub(crate) fn usage(&self) -> TokenUsage {
        self.accounting.usage()
    }

    /// Iterate the accepted reports in stable admission order for a durability boundary.
    pub(crate) fn usage_records(
        &self,
    ) -> impl Iterator<Item = (usize, &TurnAddress, &TurnUsageReport)> {
        self.reports
            .iter()
            .enumerate()
            .map(|(position, sample)| (position, &sample.address, &sample.report))
    }

    /// Get the settled accounting breakdown for one addressed turn.
    pub(crate) fn turn_usage_breakdown(&self, address: &TurnAddress) -> UsageBreakdown {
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
    pub(crate) fn following(previous: &Self) -> Self {
        Self::from_usage_baseline(previous.following_usage_baseline())
    }

    /// Capture the cumulative provider counters inherited by the next exchange.
    pub(crate) fn following_usage_baseline(&self) -> Vec<ThreadUsageBaseline> {
        self.accounting.thread_totals(&self.usage_baseline)
    }

    pub(crate) fn usage_baseline(&self) -> &[ThreadUsageBaseline] {
        &self.usage_baseline
    }

    pub(crate) fn from_usage_baseline(usage_baseline: Vec<ThreadUsageBaseline>) -> Self {
        Self {
            accounting: AccountingIndex::new(&usage_baseline),
            accounting_fingerprint: Self::baseline_fingerprint(&usage_baseline),
            usage_baseline,
            ..Self::default()
        }
    }

    /// Reject mismatched typed relationships before changing retained measurements.
    fn validate_address(&self, address: &TurnAddress) -> Result<(), UsageReportError> {
        if address.thread_id != address.scope.owner().thread_id()
            || address.scope.turn_id().as_ref() != Ok(&address.turn_id)
            || self
                .turn_owner
                .get(&address.turn_id)
                .is_some_and(|owner| owner != address)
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

    /// Refresh the elapsed figures projected by exchange status.
    fn refresh_accounting(&mut self) {
        self.request_count = self.accounting.request_count();
        self.reported_output_tokens = self.accounting.output();
        self.reported_response_ms = self.accounting.duration();
    }

    fn close(&mut self, elapsed_ms: u64) {
        close_activity_interval(
            &mut self.blocked_started_ms,
            &mut self.blocked_duration_ms,
            elapsed_ms,
        );
    }
}

pub(crate) fn close_activity_interval(start: &mut Option<u64>, duration: &mut u64, elapsed: u64) {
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
            settled_agents: SettledAgentMeasurements::default(),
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

/// Coalesce identified calls before deriving chronological cumulative increments.
///
/// `baseline` holds the totals earlier exchanges already charged. It only identifies a report
/// that repeats such a total: the native thread behind a Harness thread can be replaced between
/// exchanges, so a changed total is no evidence of what the new exchange spent, and its first
/// report keeps the provider's own per-call breakdown.
#[cfg(test)]
fn usage_totals<'sample>(
    baseline: &[ThreadUsageBaseline],
    samples: impl IntoIterator<Item = &'sample UsageSample>,
) -> Result<UsageLedger, UsageReportError> {
    let mut calls: Vec<UsageCall<'sample>> = Vec::new();
    let mut call_index = HashMap::new();
    let mut ordered = samples.into_iter().collect::<Vec<_>>();
    ordered.sort_by_key(|sample| *sample.report.observed_at_ms());
    for sample in ordered {
        let key = sample
            .report
            .model_call_id()
            .as_ref()
            .map(|call| (&sample.address, call.as_str()));
        let existing = key
            .and_then(|key| call_index.get(&key).copied())
            .and_then(|index: usize| calls.get_mut(index));
        if let Some(existing) = existing {
            merge_call_report(existing.report.to_mut(), &sample.report)?;
        } else {
            if let Some(key) = key {
                call_index.insert(key, calls.len());
            }
            calls.push(UsageCall {
                address: &sample.address,
                report: Cow::Borrowed(&sample.report),
            });
        }
    }
    calls.sort_by_key(|call| *call.report.observed_at_ms());
    let mut cursor: HashMap<forge_provider_api::ThreadId, (TokenUsage, Option<u64>)> =
        HashMap::new();
    let mut totals: Vec<TurnUsageTotal> = Vec::new();
    let mut total_index = HashMap::new();
    let mut request_count = 0_u64;
    let mut timings: Vec<TurnTimingTotal> = Vec::new();
    let mut timing_index = HashMap::new();
    for call in calls {
        let report = &call.report;
        let mut usage = report.usage().clone();
        let mut unchanged_snapshot = false;
        if let Some(cumulative) = report.cumulative() {
            if let Some((previous, previous_total)) = cursor.get(&call.address.thread_id) {
                unchanged_snapshot =
                    cumulative == previous && report.cumulative_total() == previous_total;
                let reset = previous_total
                    .zip(*report.cumulative_total())
                    .is_some_and(|(previous, current)| current < previous);
                if !unchanged_snapshot && !reset {
                    usage = Some(cumulative_increment(cumulative, previous, usage.as_ref()));
                }
            } else {
                unchanged_snapshot = baseline.iter().any(|inherited| {
                    inherited.thread_id == call.address.thread_id
                        && inherited.cumulative == *cumulative
                        && inherited.cumulative_total == *report.cumulative_total()
                });
            }
            cursor.insert(
                call.address.thread_id.clone(),
                (cumulative.clone(), *report.cumulative_total()),
            );
        }
        if unchanged_snapshot && report.model_call_id().is_none() {
            continue;
        }
        // One endpoint that no call identity, token count, or duration accompanies cannot be
        // attributed to a call. Counting it as a call without timing would erase the duration
        // of the call it actually ends, as Copilot's call-end event did.
        let identified_call = report.model_call_id().is_some()
            || report.reported_duration_ms().is_some()
            || (report.started_at_ms().is_some() && report.completed_at_ms().is_some())
            || (report.usage().is_some() && !unchanged_snapshot);
        if identified_call {
            request_count = request_count
                .checked_add(1)
                .ok_or(UsageReportError::MeasurementConflict)?;
            let duration = report.reported_duration_ms().or_else(|| {
                report
                    .started_at_ms()
                    .zip(*report.completed_at_ms())
                    .and_then(|(start, end)| {
                        u64::try_from(i128::from(end) - i128::from(start)).ok()
                    })
            });
            if let Some(timing) = timing_index
                .get(call.address)
                .and_then(|&index: &usize| timings.get_mut(index))
            {
                timing.duration_ms = timing
                    .duration_ms
                    .zip(duration)
                    .and_then(|(sum, duration)| sum.checked_add(duration));
            } else {
                timing_index.insert(call.address, timings.len());
                timings.push(TurnTimingTotal {
                    address: call.address.clone(),
                    duration_ms: duration,
                });
            }
        }
        // A merged model call without token evidence makes its categories unknown; a report
        // that measured only timing carries no token claim and leaves totals unchanged.
        if let Some(usage) =
            usage.or_else(|| report.model_call_id().is_some().then(TokenUsage::default))
        {
            if usage
                .cached_input
                .zip(usage.input)
                .is_some_and(|(cached, input)| cached > input)
                || usage
                    .reasoning
                    .zip(usage.output)
                    .is_some_and(|(reasoning, output)| reasoning > output)
            {
                return Err(UsageReportError::InvalidTokenBreakdown);
            }
            if let Some(total) = total_index
                .get(call.address)
                .and_then(|&index: &usize| totals.get_mut(index))
            {
                total.usage.accumulate(&usage);
            } else {
                total_index.insert(call.address, totals.len());
                totals.push(TurnUsageTotal {
                    address: call.address.clone(),
                    usage,
                });
            }
        }
    }
    let mut cumulative = baseline
        .iter()
        .filter(|inherited| !cursor.contains_key(&inherited.thread_id))
        .cloned()
        .collect::<Vec<_>>();
    cumulative.extend(
        cursor.into_iter().map(
            |(thread_id, (cumulative, cumulative_total))| ThreadUsageBaseline {
                thread_id,
                cumulative,
                cumulative_total,
            },
        ),
    );
    cumulative.sort_by(|left, right| left.thread_id.cmp(&right.thread_id));
    Ok(UsageLedger {
        request_count,
        turn: totals,
        timing: timings,
        cumulative,
    })
}

/// Preserve per-call observations when a cumulative category has no trustworthy monotonic baseline.
fn cumulative_increment(
    current: &TokenUsage,
    previous: &TokenUsage,
    fallback: Option<&TokenUsage>,
) -> TokenUsage {
    let increment = |current: Option<u64>, previous: Option<u64>, fallback: Option<u64>| {
        current
            .zip(previous)
            .and_then(|(current, previous)| current.checked_sub(previous))
            .or(fallback)
    };
    TokenUsage {
        input: increment(
            current.input,
            previous.input,
            fallback.and_then(|usage| usage.input),
        ),
        cached_input: increment(
            current.cached_input,
            previous.cached_input,
            fallback.and_then(|usage| usage.cached_input),
        ),
        reasoning: increment(
            current.reasoning,
            previous.reasoning,
            fallback.and_then(|usage| usage.reasoning),
        ),
        output: increment(
            current.output,
            previous.output,
            fallback.and_then(|usage| usage.output),
        ),
    }
}

/// Merge observations sharing a positive native call identity without treating report aliases as calls.
fn merge_call_report(
    retained: &mut TurnUsageReport,
    incoming: &TurnUsageReport,
) -> Result<(), UsageReportError> {
    let mut next = retained.clone();
    let id = retained.report_id().clone();
    let observed_at_ms = *incoming.observed_at_ms();
    let has_tokens = |usage: &TokenUsage| {
        usage.input.is_some()
            || usage.cached_input.is_some()
            || usage.reasoning.is_some()
            || usage.output.is_some()
    };
    if incoming.usage().as_ref().is_some_and(has_tokens)
        || incoming.cumulative().as_ref().is_some_and(has_tokens)
        || incoming.cumulative_total().is_some()
    {
        let report = TurnUsageReport::tokens(
            id.clone(),
            incoming.model_call_id().clone(),
            observed_at_ms,
            incoming.usage().clone(),
            incoming.cumulative().clone(),
            *incoming.cumulative_total(),
        )?;
        next.merge(&report)?;
    }
    if let Some(duration) = incoming.reported_duration_ms() {
        next.merge(&TurnUsageReport::accounting(
            id.clone(),
            observed_at_ms,
            None,
            Some(*duration),
        )?)?;
    }
    if incoming.started_at_ms().is_some() || incoming.completed_at_ms().is_some() {
        next.merge(&TurnUsageReport::interval(
            id,
            incoming.model_call_id().clone(),
            observed_at_ms,
            *incoming.started_at_ms(),
            *incoming.completed_at_ms(),
        )?)?;
    }
    *retained = next;
    Ok(())
}
