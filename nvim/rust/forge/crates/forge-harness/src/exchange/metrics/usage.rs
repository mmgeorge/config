//! Usage mutations, completion receipts and cross-exchange baselines.

use super::*;

/// Accepted report edits and accounting changes for a compatible projected ledger.
#[derive(Clone, Debug)]
pub(crate) struct UsageMutation {
    pub(super) base: AccountingFingerprint,
    pub(super) reports: BTreeMap<usize, UsageSample>,
    pub(super) accounting: AccountingChange,
    pub(super) previous_report: Option<TurnUsageReport>,
}

/// The report amendments and native duration admitted together at turn completion.
#[derive(Debug)]
pub(crate) struct UsageCompletion {
    pub(super) base: AccountingFingerprint,
    pub(super) reports: BTreeMap<usize, UsageSample>,
    pub(super) previous_reports: BTreeMap<usize, TurnUsageReport>,
    pub(super) accounting: AccountingChange,
    pub(super) timing: Option<(usize, TurnDuration)>,
}

/// Known subtotals and completeness for token categories and the matched cache-rate pair.
pub(crate) type UsageBreakdown = [(Option<u128>, bool); 6];

/// Scalar usage shown by the collapsed exchange after one accounting amendment.
pub(crate) struct UsageMeasurements {
    pub(crate) tokens: TokenUsage,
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
    pub(super) fn toggle(&mut self, domain: &str, position: usize, value: &impl Serialize) {
        let bytes = serde_json::to_vec(&(domain, position, value))
            .expect("accounting evidence serializes as a fixed record");
        for (total, byte) in self.0.iter_mut().zip(Sha256::digest(bytes)) {
            *total ^= byte;
        }
    }

    pub(super) fn replace_report(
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

    pub(super) fn sample(&self) -> &UsageSample {
        self.reports.values().next().expect("accepted usage report")
    }
}

/// Retain one original accounting identity together with its complete turn ownership.
#[derive(Clone, Debug, Deserialize, Serialize)]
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
#[derive(Clone, Debug, Deserialize, Serialize)]
pub(crate) struct ThreadUsageBaseline {
    pub(super) thread_id: forge_provider_api::ThreadId,
    pub(super) cumulative: TokenUsage,
    pub(super) cumulative_total: Option<u64>,
}

/// Hold the accounting derived from one exchange's retained reports.
#[cfg(test)]
pub(super) struct UsageLedger {
    pub(super) request_count: u64,
    pub(super) turn: Vec<TurnUsageTotal>,
    pub(super) timing: Vec<TurnTimingTotal>,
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

/// Preserve the optional native total supplied by the original canonical turn result.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub(super) struct TurnDuration {
    pub(super) address: TurnAddress,
    pub(super) reported_duration_ms: Option<u64>,
}

/// Accumulate measured call time without replacing missing native timing with host elapsed time.
#[cfg(test)]
pub(super) struct TurnTimingTotal {
    pub(super) address: TurnAddress,
    pub(super) duration_ms: Option<u64>,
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

impl ExchangeMetrics {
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

    pub(super) fn commit_reports(&mut self, updates: BTreeMap<usize, UsageSample>) {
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

    pub(super) fn remember_completion(&mut self, timing: TurnDuration) {
        self.remember_turn(&timing.address);
        self.accounting_fingerprint
            .toggle("completion", self.completed_timing.len(), &timing);
        self.completed_timing.push(timing);
    }

    pub(super) fn baseline_fingerprint(baseline: &[ThreadUsageBaseline]) -> AccountingFingerprint {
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
    pub(super) fn validate_address(&self, address: &TurnAddress) -> Result<(), UsageReportError> {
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
    pub(super) fn refresh_accounting(&mut self) {
        self.request_count = self.accounting.request_count();
        self.reported_output_tokens = self.accounting.output();
        self.reported_response_ms = self.accounting.duration();
    }
}
