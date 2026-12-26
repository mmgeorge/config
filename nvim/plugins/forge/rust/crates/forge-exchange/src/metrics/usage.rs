//! Usage updates and cross-exchange baselines.

use super::*;

/// The report amendments and accounting changes admitted when the turn ends.
#[derive(Clone, Debug)]
pub(crate) struct TurnUsageUpdate {
    reports: BTreeMap<usize, UsageSample>,
    accounting: AccountingChange,
}

/// Known subtotals and completeness for token categories and the matched cache-rate pair.
pub type UsageBreakdown = [(Option<u128>, bool); 6];

/// Retain one original accounting identity together with its complete turn ownership.
#[derive(Clone, Debug, PartialEq)]
pub(super) struct UsageSample {
    pub(super) address: TurnAddress,
    pub(super) report: TurnUsageReport,
}

/// Retain the latest cumulative token total one provider thread reported.
///
/// A provider that reports cumulative thread totals can repeat its latest total into a later
/// turn; Codex does so when a turn opens on a resumed thread. The exchange that first received
/// a total owns its tokens, so the next exchange inherits the total as a baseline and charges
/// nothing for a report that only repeats it. The baseline is durable because the repeat also
/// follows a host restart, when no process remembers the earlier total.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct ThreadUsageBaseline {
    pub(super) thread_id: forge_provider_api::ThreadId,
    pub(super) cumulative: TokenUsage,
    pub(super) cumulative_total: Option<u64>,
}

/// Hold the accounting derived from one exchange's retained reports.
#[cfg(test)]
pub(super) struct UsageLedger {
    pub(super) turn: Vec<TurnUsageTotal>,
    /// Latest cumulative total per thread, including totals inherited and never superseded.
    pub(super) cumulative: Vec<ThreadUsageBaseline>,
}

/// Aggregate a positively identified model call across complementary native report IDs.
#[cfg(test)]
pub(super) struct UsageCall<'sample> {
    pub(super) address: &'sample TurnAddress,
    pub(super) report: Cow<'sample, TurnUsageReport>,
}

/// Retain independently available token totals under one original normalized turn.
#[cfg(test)]
pub(super) struct TurnUsageTotal {
    pub(super) address: TurnAddress,
    pub(super) usage: TokenUsage,
}

/// Coalesce identified calls before deriving chronological cumulative increments.
///
/// `baseline` holds the totals earlier exchanges already charged. It only identifies a report
/// that repeats such a total: the native thread behind a Harness thread can be replaced between
/// exchanges, so a changed total is no evidence of what the new exchange spent, and its first
/// report keeps the provider's own per-call breakdown.
#[cfg(test)]
pub(super) fn usage_totals<'sample>(
    baseline: &[ThreadUsageBaseline],
    samples: impl IntoIterator<Item = &'sample UsageSample>,
) -> Result<UsageLedger, UsageReportError> {
    let mut calls: Vec<UsageCall<'sample>> = Vec::new();
    let mut call_index = HashMap::new();
    let mut ordered = samples.into_iter().collect::<Vec<_>>();
    ordered.sort_by_key(|sample| *sample.report.reported_at_ms());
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
    calls.sort_by_key(|call| *call.report.reported_at_ms());
    let mut cursor: HashMap<forge_provider_api::ThreadId, (TokenUsage, Option<u64>)> =
        HashMap::new();
    let mut totals: Vec<TurnUsageTotal> = Vec::new();
    let mut total_index = HashMap::new();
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
        turn: totals,
        cumulative,
    })
}

/// Preserve per-call observations when a cumulative category has no trustworthy monotonic baseline.
pub(super) fn cumulative_increment(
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
pub(super) fn merge_call_report(
    retained: &mut TurnUsageReport,
    incoming: &TurnUsageReport,
) -> Result<(), UsageReportError> {
    let mut next = retained.clone();
    let id = retained.report_id().clone();
    let reported_at_ms = *incoming.reported_at_ms();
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
            reported_at_ms,
            incoming.usage().clone(),
            incoming.cumulative().clone(),
            *incoming.cumulative_total(),
        )?;
        next.merge(&report)?;
    }
    if let Some(duration) = incoming.reported_duration_ms() {
        next.merge(&TurnUsageReport::call(
            id.clone(),
            None,
            reported_at_ms,
            None,
            Some(*duration),
        )?)?;
    }
    if incoming.started_at_ms().is_some() || incoming.completed_at_ms().is_some() {
        next.merge(&TurnUsageReport::interval(
            id,
            incoming.model_call_id().clone(),
            reported_at_ms,
            *incoming.started_at_ms(),
            *incoming.completed_at_ms(),
        )?)?;
    }
    *retained = next;
    Ok(())
}

impl ExchangeMetrics {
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
    pub(super) fn prepare_reports(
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

    pub(super) fn commit_reports(&mut self, updates: BTreeMap<usize, UsageSample>) {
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
    pub(super) fn validate_address(&self, address: &TurnAddress) -> Result<(), UsageReportError> {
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
