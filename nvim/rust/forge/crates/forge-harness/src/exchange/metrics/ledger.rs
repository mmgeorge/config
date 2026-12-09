use super::answer::{AnswerIndex, AnswerTotal};
use super::{
    ThreadUsageBaseline, TurnDuration, UsageBreakdown, UsageMeasurements, UsageSample,
    cumulative_increment, merge_call_report,
};
use crate::provider::usage::TokenUsage;
use forge_provider_api::{ModelCallId, ThreadId, TurnAddress, TurnUsageReport, UsageReportError};
use std::collections::{BTreeMap, BTreeSet, HashMap};
use std::ops::Bound::{Excluded, Unbounded};

/// The report's observed time and its stable admission order for equal timestamps.
pub(super) type ReportPosition = (i64, usize);
pub(super) type UsageChanges = Vec<(TurnAddress, Option<TokenUsage>)>;

/// Sum observations without losing missing values or overflowing the public u64 total.
#[derive(Clone, Copy, Debug, Default)]
pub(super) struct MeasurementTotal {
    sum: u128,
    count: usize,
    missing: usize,
}

impl MeasurementTotal {
    pub fn one(value: Option<u64>) -> Self {
        Self {
            sum: u128::from(value.unwrap_or_default()),
            count: 1,
            missing: usize::from(value.is_none()),
        }
    }

    pub fn plus(self, other: Self) -> Self {
        Self {
            sum: self.sum + other.sum,
            count: self.count + other.count,
            missing: self.missing + other.missing,
        }
    }

    fn without(self, other: Self) -> Self {
        Self {
            sum: self.sum - other.sum,
            count: self.count - other.count,
            missing: self.missing - other.missing,
        }
    }

    pub fn value(self) -> Option<u64> {
        (self.count != 0 && self.missing == 0)
            .then(|| u64::try_from(self.sum).ok())
            .flatten()
    }

    pub(super) fn reported(self) -> (Option<u128>, bool) {
        (
            (self.count > self.missing).then_some(self.sum),
            self.count == 0 || self.missing > 0,
        )
    }

    fn replace(&mut self, value: Option<u64>, add: bool) {
        let single = Self::one(value);
        *self = if add {
            self.plus(single)
        } else {
            self.without(single)
        };
    }
}

#[derive(Clone, Debug, Default)]
struct TokenTotal([MeasurementTotal; 4]);

impl TokenTotal {
    fn replace(&mut self, usage: &TokenUsage, add: bool) {
        for (total, value) in self.0.iter_mut().zip([
            usage.input,
            usage.cached_input,
            usage.reasoning,
            usage.output,
        ]) {
            total.replace(value, add);
        }
    }

    fn value(&self) -> TokenUsage {
        let [input, cached_input, reasoning, output] = self.0.map(MeasurementTotal::value);
        TokenUsage {
            input,
            cached_input,
            reasoning,
            output,
        }
    }
}

#[derive(Clone, Debug, Eq, Hash, PartialEq)]
struct CallKey {
    turn: TurnAddress,
    identity: CallIdentity,
}

#[derive(Clone, Debug, Eq, Hash, PartialEq)]
enum CallIdentity {
    Report(usize),
    Model(ModelCallId),
}

impl CallKey {
    fn new(sample: &UsageSample, slot: usize) -> Self {
        Self {
            turn: sample.address.clone(),
            identity: sample
                .report
                .model_call_id()
                .clone()
                .map_or(CallIdentity::Report(slot), CallIdentity::Model),
        }
    }
}

/// All aliases agree on the measured fields they supply. The earliest report establishes order.
#[derive(Clone, Debug)]
struct Call {
    position: ReportPosition,
    report: TurnUsageReport,
    first_usage: bool,
    first_cumulative: bool,
    supplied_usage: bool,
    supplied_cumulative: bool,
    contribution: Contribution,
}

impl Call {
    fn new(report: &TurnUsageReport, slot: usize) -> Self {
        let measured = has_token_measurement(report);
        Self {
            position: (*report.observed_at_ms(), slot),
            report: report.clone(),
            first_usage: report.usage().is_some(),
            first_cumulative: report.cumulative().is_some(),
            supplied_usage: measured && report.usage().is_some(),
            supplied_cumulative: measured && report.cumulative().is_some(),
            contribution: Contribution::default(),
        }
    }

    fn merge(&mut self, report: &TurnUsageReport, slot: usize) -> Result<(), UsageReportError> {
        merge_call_report(&mut self.report, report)?;
        let position = (*report.observed_at_ms(), slot);
        if position <= self.position {
            self.position = position;
            self.first_usage = report.usage().is_some();
            self.first_cumulative = report.cumulative().is_some();
        }
        // The earliest report retains empty token records. Aliases contribute those records
        // only alongside measured token evidence. Track both so a new earliest alias can
        // supersede an empty record without removing any known counts.
        let measured = has_token_measurement(report);
        self.supplied_usage |= measured && report.usage().is_some();
        self.supplied_cumulative |= measured && report.cumulative().is_some();
        Ok(())
    }

    fn cumulative(&self) -> Option<Cumulative> {
        if self.first_cumulative || self.supplied_cumulative {
            Some(Cumulative {
                tokens: self.report.cumulative().clone().unwrap_or_default(),
                total: *self.report.cumulative_total(),
            })
        } else {
            None
        }
    }

    fn compute(
        &self,
        previous: Option<&Cumulative>,
        baseline: &[Cumulative],
    ) -> Result<Contribution, UsageReportError> {
        let mut usage = if self.first_usage || self.supplied_usage {
            Some(self.report.usage().clone().unwrap_or_default())
        } else {
            None
        };
        let measured_usage = usage.is_some();
        let mut unchanged = false;
        if let Some(current) = self.cumulative() {
            if let Some(previous) = previous {
                unchanged = current == *previous;
                let reset = previous
                    .total
                    .zip(current.total)
                    .is_some_and(|(previous, current)| current < previous);
                if !unchanged && !reset {
                    usage = Some(cumulative_increment(
                        &current.tokens,
                        &previous.tokens,
                        usage.as_ref(),
                    ));
                }
            } else {
                unchanged = baseline.contains(&current);
            }
        }
        let identified = self.report.model_call_id().is_some();
        if unchanged && !identified {
            return Ok(Contribution::default());
        }
        let interval = self
            .report
            .started_at_ms()
            .zip(*self.report.completed_at_ms());
        let duration = if identified
            || self.report.reported_duration_ms().is_some()
            || interval.is_some()
            || measured_usage
        {
            Some(self.report.reported_duration_ms().or_else(|| {
                interval.and_then(|(start, end)| {
                    u64::try_from(i128::from(end) - i128::from(start)).ok()
                })
            }))
        } else {
            None
        };
        let usage = usage.or_else(|| identified.then(TokenUsage::default));
        if usage.as_ref().is_some_and(|usage| {
            usage
                .cached_input
                .zip(usage.input)
                .is_some_and(|(cached, input)| cached > input)
                || usage
                    .reasoning
                    .zip(usage.output)
                    .is_some_and(|(reasoning, output)| reasoning > output)
        }) {
            return Err(UsageReportError::InvalidTokenBreakdown);
        }
        Ok(Contribution { usage, duration })
    }
}

fn has_token_measurement(report: &TurnUsageReport) -> bool {
    let known = |usage: &TokenUsage| {
        [
            usage.input,
            usage.cached_input,
            usage.reasoning,
            usage.output,
        ]
        .iter()
        .any(Option::is_some)
    };
    report.usage().as_ref().is_some_and(known)
        || report.cumulative().as_ref().is_some_and(known)
        || report.cumulative_total().is_some()
}

#[derive(Clone, Debug, Default)]
struct Contribution {
    usage: Option<TokenUsage>,
    /// The outer option identifies a counted call whose duration may be unavailable.
    duration: Option<Option<u64>>,
}

#[derive(Clone, Debug, Eq, PartialEq)]
struct Cumulative {
    tokens: TokenUsage,
    total: Option<u64>,
}

#[derive(Clone, Debug)]
struct Snapshot {
    call: CallKey,
    cumulative: Cumulative,
}

#[derive(Clone, Debug, Default)]
struct SnapshotChange {
    removed: BTreeSet<ReportPosition>,
    inserted: BTreeMap<ReportPosition, Snapshot>,
}

impl SnapshotChange {
    fn predecessor<'index>(
        &'index self,
        retained: Option<&'index BTreeMap<ReportPosition, Snapshot>>,
        position: ReportPosition,
    ) -> Option<&'index Snapshot> {
        let retained = retained.and_then(|retained| {
            retained
                .range(..position)
                .rev()
                .find(|(key, _)| !self.removed.contains(key))
        });
        let inserted = self.inserted.range(..position).next_back();
        retained
            .into_iter()
            .chain(inserted)
            .max_by_key(|(key, _)| *key)
            .map(|(_, snapshot)| snapshot)
    }

    fn successor<'index>(
        &'index self,
        retained: Option<&'index BTreeMap<ReportPosition, Snapshot>>,
        position: ReportPosition,
    ) -> Option<&'index Snapshot> {
        let retained = retained.and_then(|retained| {
            retained
                .range((Excluded(position), Unbounded))
                .find(|(key, _)| !self.removed.contains(key))
        });
        let inserted = self.inserted.range((Excluded(position), Unbounded)).next();
        retained
            .into_iter()
            .chain(inserted)
            .min_by_key(|(key, _)| *key)
            .map(|(_, snapshot)| snapshot)
    }
}

#[derive(Clone, Debug, Default)]
struct TurnTotal {
    token: TurnTokens,
    usage_order: BTreeSet<ReportPosition>,
    call_time: MeasurementTotal,
    completed: Option<Option<u64>>,
}

#[derive(Clone, Debug, Default)]
struct TurnTokens {
    totals: TokenTotal,
    cache_pair: [MeasurementTotal; 2],
}

impl TurnTokens {
    fn update(&mut self, usage: &TokenUsage, add: bool) {
        self.totals.replace(usage, add);
        let pair = usage.input.zip(usage.cached_input);
        self.cache_pair[0].replace(pair.map(|(input, _)| input), add);
        self.cache_pair[1].replace(pair.map(|(_, cached)| cached), add);
    }

    fn breakdown(&self) -> [MeasurementTotal; 6] {
        let [input, cache, reasoning, output] = self.totals.0;
        [
            input,
            output,
            cache,
            reasoning,
            self.cache_pair[0],
            self.cache_pair[1],
        ]
    }
}

impl TurnTotal {
    fn update(&mut self, call: &Call, add: bool) {
        if let Some(usage) = &call.contribution.usage {
            self.token.update(usage, add);
            if add {
                self.usage_order.insert(call.position);
            } else {
                self.usage_order.remove(&call.position);
            }
        }
        if let Some(duration) = call.contribution.duration {
            self.call_time.replace(duration, add);
        }
    }

    fn summary(&self) -> TurnSummary {
        let position = self.usage_order.first().copied();
        let included = position.is_some() || self.call_time.count != 0 || self.completed.is_some();
        TurnSummary {
            usage: position.map(|position| (position, self.token.totals.value())),
            duration: included.then(|| self.completed.flatten().or_else(|| self.call_time.value())),
        }
    }
}

#[derive(Default)]
struct TurnSummary {
    usage: Option<(ReportPosition, TokenUsage)>,
    duration: Option<Option<u64>>,
}

struct AmendedTurn<'turn> {
    previous: Option<&'turn TurnTotal>,
    tokens: TokenTotal,
    call_time: MeasurementTotal,
    completed: Option<Option<u64>>,
    removed: BTreeSet<ReportPosition>,
    inserted: BTreeSet<ReportPosition>,
}

impl<'turn> AmendedTurn<'turn> {
    fn new(previous: Option<&'turn TurnTotal>) -> Self {
        Self {
            previous,
            tokens: previous.map_or_else(TokenTotal::default, |turn| turn.token.totals.clone()),
            call_time: previous.map_or_else(MeasurementTotal::default, |turn| turn.call_time),
            completed: previous.and_then(|turn| turn.completed),
            removed: BTreeSet::new(),
            inserted: BTreeSet::new(),
        }
    }

    fn update(&mut self, call: &Call, add: bool) {
        if let Some(usage) = &call.contribution.usage {
            self.tokens.replace(usage, add);
            if add {
                self.inserted.insert(call.position);
            } else {
                self.removed.insert(call.position);
            }
        }
        if let Some(duration) = call.contribution.duration {
            self.call_time.replace(duration, add);
        }
    }

    fn summary(&self) -> TurnSummary {
        let retained = self.previous.and_then(|turn| {
            turn.usage_order
                .iter()
                .find(|position| !self.removed.contains(position))
        });
        let first = retained
            .into_iter()
            .chain(self.inserted.first())
            .min()
            .copied();
        let included = first.is_some() || self.call_time.count != 0 || self.completed.is_some();
        TurnSummary {
            usage: first.map(|position| (position, self.tokens.value())),
            duration: included.then(|| self.completed.flatten().or_else(|| self.call_time.value())),
        }
    }
}

#[derive(Clone, Debug, Default)]
pub(super) struct AccountingChange {
    calls: HashMap<CallKey, Option<Call>>,
    snapshots: HashMap<ThreadId, SnapshotChange>,
    breakdowns: BTreeMap<forge_provider_api::TurnId, UsageBreakdown>,
}

impl AccountingChange {
    pub(super) fn breakdowns(
        &self,
    ) -> impl Iterator<Item = (&forge_provider_api::TurnId, &UsageBreakdown)> {
        self.breakdowns.iter()
    }
}

/// Derived accounting indexes. Publication reads cached totals and durable history stores the
/// accepted reports and completions from which this index is restored.
#[derive(Clone, Debug, Default)]
pub(super) struct AccountingIndex {
    calls: HashMap<CallKey, Call>,
    snapshots: HashMap<ThreadId, BTreeMap<ReportPosition, Snapshot>>,
    inherited: HashMap<ThreadId, Vec<Cumulative>>,
    turns: HashMap<TurnAddress, TurnTotal>,
    tokens: TokenTotal,
    duration: MeasurementTotal,
    answer: AnswerIndex,
    request_count: usize,
}

impl AccountingIndex {
    pub fn new(baseline: &[ThreadUsageBaseline]) -> Self {
        let mut inherited = HashMap::<_, Vec<_>>::new();
        for previous in baseline {
            inherited
                .entry(previous.thread_id.clone())
                .or_default()
                .push(Cumulative {
                    tokens: previous.cumulative.clone(),
                    total: previous.cumulative_total,
                });
        }
        Self {
            inherited,
            ..Self::default()
        }
    }

    /// Merge affected aliases and validate only their own and adjacent cumulative intervals.
    pub fn prepare<'sample>(
        &self,
        retained: &[UsageSample],
        reports: impl IntoIterator<Item = (usize, &'sample UsageSample)>,
    ) -> Result<AccountingChange, UsageReportError> {
        let mut calls = HashMap::new();
        for (slot, sample) in reports {
            let key = CallKey::new(sample, slot);
            if let Some(old) = retained.get(slot) {
                let old = CallKey::new(old, slot);
                if old != key {
                    calls.insert(old, None);
                }
            }
            let call = calls
                .entry(key)
                .or_insert_with_key(|key| self.calls.get(key).cloned());
            match call {
                Some(call) => call.merge(&sample.report, slot)?,
                None => *call = Some(Call::new(&sample.report, slot)),
            }
        }

        let mut snapshots = HashMap::<_, SnapshotChange>::new();
        for (key, call) in &calls {
            let prior = self
                .calls
                .get(key)
                .and_then(|call| call.cumulative().map(|value| (call.position, value)));
            let next = call
                .as_ref()
                .and_then(|call| call.cumulative().map(|value| (call.position, value)));
            if prior == next {
                continue;
            }
            let change = snapshots.entry(key.turn.thread_id.clone()).or_default();
            if let Some((position, _)) = prior {
                change.removed.insert(position);
            }
            if let Some((position, cumulative)) = next {
                change.inserted.insert(
                    position,
                    Snapshot {
                        call: key.clone(),
                        cumulative,
                    },
                );
            }
        }
        for (thread, change) in &snapshots {
            let retained = self.snapshots.get(thread);
            for &position in change.removed.iter().chain(change.inserted.keys()) {
                if let Some(next) = change.successor(retained, position) {
                    calls
                        .entry(next.call.clone())
                        .or_insert_with(|| self.calls.get(&next.call).cloned());
                }
            }
        }
        let unchanged = SnapshotChange::default();
        for (key, next) in &mut calls {
            if let Some(call) = next {
                let thread = &key.turn.thread_id;
                let previous = snapshots
                    .get(thread)
                    .unwrap_or(&unchanged)
                    .predecessor(self.snapshots.get(thread), call.position);
                let baseline = self.inherited.get(thread).map_or(&[][..], Vec::as_slice);
                call.contribution =
                    call.compute(previous.map(|snapshot| &snapshot.cumulative), baseline)?;
            }
        }
        let breakdowns = self.prepare_breakdowns(&calls);
        Ok(AccountingChange {
            calls,
            snapshots,
            breakdowns,
        })
    }

    fn prepare_breakdowns(
        &self,
        calls: &HashMap<CallKey, Option<Call>>,
    ) -> BTreeMap<forge_provider_api::TurnId, UsageBreakdown> {
        let mut turns = HashMap::new();
        for (key, next) in calls {
            let previous = self
                .calls
                .get(key)
                .and_then(|call| call.contribution.usage.as_ref());
            let next = next
                .as_ref()
                .and_then(|call| call.contribution.usage.as_ref());
            if previous == next {
                continue;
            }
            let tokens = turns.entry(&key.turn).or_insert_with(|| {
                self.turns
                    .get(&key.turn)
                    .map_or_else(TurnTokens::default, |turn| turn.token.clone())
            });
            if let Some(previous) = previous {
                tokens.update(previous, false);
            }
            if let Some(next) = next {
                tokens.update(next, true);
            }
        }
        turns
            .into_iter()
            .filter_map(|(turn, tokens)| {
                let next = tokens.breakdown().map(MeasurementTotal::reported);
                let previous = self.turn_breakdown(turn).map(MeasurementTotal::reported);
                (next != previous).then(|| (turn.turn_id.clone(), next))
            })
            .collect()
    }

    pub fn commit(
        &mut self,
        change: AccountingChange,
        completion: Option<&TurnDuration>,
    ) -> UsageChanges {
        let mut affected = HashMap::new();
        for turn in change
            .calls
            .keys()
            .map(|call| &call.turn)
            .chain(completion.map(|timing| &timing.address))
        {
            affected.entry(turn.clone()).or_insert_with(|| {
                self.turns
                    .get(turn)
                    .map_or_else(TurnSummary::default, TurnTotal::summary)
            });
        }
        for summary in affected.values() {
            self.aggregate(summary, false);
        }
        // An anonymous report can move into an identified call at the same position.
        // Retire all old contributions before installing their new order keys.
        for key in change.calls.keys() {
            if let Some(previous) = self.calls.remove(key) {
                let turn = self
                    .turns
                    .get_mut(&key.turn)
                    .expect("retained call has a turn");
                turn.update(&previous, false);
                self.request_count -= usize::from(previous.contribution.duration.is_some());
            }
        }
        for (key, call) in change.calls {
            if let Some(call) = call {
                let turn = self.turns.entry(key.turn.clone()).or_default();
                turn.update(&call, true);
                self.request_count += usize::from(call.contribution.duration.is_some());
                self.calls.insert(key, call);
            }
        }
        if let Some(timing) = completion {
            self.turns
                .entry(timing.address.clone())
                .or_default()
                .completed = Some(timing.reported_duration_ms);
        }
        for (thread, update) in change.snapshots {
            let retained = self.snapshots.entry(thread).or_default();
            for position in update.removed {
                retained.remove(&position);
            }
            retained.extend(update.inserted);
        }
        let mut updates = Vec::new();
        for (turn, previous) in affected {
            let next = self.turns[&turn].summary();
            self.aggregate(&next, true);
            if previous.usage.as_ref().map(|(_, usage)| usage)
                != next.usage.as_ref().map(|(_, usage)| usage)
            {
                updates.push((turn, next.usage.map(|(_, usage)| usage)));
            }
        }
        updates
    }

    /// Measure the affected turn contributions and reuse unchanged answer subtrees.
    pub(super) fn amended_measurements(
        &self,
        change: &AccountingChange,
        completion: Option<&TurnDuration>,
    ) -> UsageMeasurements {
        let mut amended = HashMap::new();
        for (key, next) in &change.calls {
            let turn = amended
                .entry(&key.turn)
                .or_insert_with(|| AmendedTurn::new(self.turns.get(&key.turn)));
            if let Some(previous) = self.calls.get(key) {
                turn.update(previous, false);
            }
            if let Some(next) = next {
                turn.update(next, true);
            }
        }
        if let Some(completion) = completion {
            amended
                .entry(&completion.address)
                .or_insert_with(|| AmendedTurn::new(self.turns.get(&completion.address)))
                .completed = Some(completion.reported_duration_ms);
        }

        let mut tokens = self.tokens.clone();
        let mut duration = self.duration;
        let mut answer_edits = BTreeMap::new();
        let mut next_summaries = Vec::with_capacity(amended.len());
        for turn in amended.into_values() {
            let previous = turn
                .previous
                .map_or_else(TurnSummary::default, TurnTotal::summary);
            if let Some((position, usage)) = previous.usage {
                tokens.replace(&usage, false);
                answer_edits.insert(position, None);
            }
            if let Some(previous_duration) = previous.duration {
                duration.replace(previous_duration, false);
            }
            next_summaries.push(turn.summary());
        }
        for next in next_summaries {
            if let Some((position, usage)) = next.usage {
                tokens.replace(&usage, true);
                answer_edits.insert(
                    position,
                    Some(AnswerTotal::turn(usage.output, next.duration.flatten())),
                );
            }
            if let Some(next_duration) = next.duration {
                duration.replace(next_duration, true);
            }
        }
        let edits = answer_edits.into_iter().collect::<Vec<_>>();
        let answer = self.answer.amended_total(&edits);
        UsageMeasurements {
            tokens: tokens.value(),
            response_tokens: answer.output.value(),
            response_duration_ms: if answer.unknown_boundary {
                answer.duration.value()
            } else {
                duration.value()
            },
        }
    }

    fn aggregate(&mut self, turn: &TurnSummary, add: bool) {
        if let Some((position, usage)) = &turn.usage {
            self.tokens.replace(usage, add);
            if add {
                self.answer.insert(
                    *position,
                    AnswerTotal::turn(usage.output, turn.duration.flatten()),
                );
            } else {
                self.answer.remove(*position);
            }
        }
        if let Some(duration) = turn.duration {
            self.duration.replace(duration, add);
        }
    }

    pub fn completion(&self, address: &TurnAddress) -> Option<Option<u64>> {
        self.turns.get(address)?.completed
    }

    pub fn request_count(&self) -> u64 {
        self.request_count as u64
    }

    pub fn output(&self) -> Option<u64> {
        self.answer.total().output.value()
    }

    pub fn duration(&self) -> Option<u64> {
        let answer = self.answer.total();
        if answer.unknown_boundary {
            answer.duration.value()
        } else {
            self.duration.value()
        }
    }

    pub fn usage(&self) -> TokenUsage {
        self.tokens.value()
    }

    /// Get retained token categories and the input/cache pair on calls that report both.
    pub(super) fn turn_breakdown(&self, address: &TurnAddress) -> [MeasurementTotal; 6] {
        let Some(turn) = self.turns.get(address) else {
            return Default::default();
        };
        turn.token.breakdown()
    }

    pub fn turn_usage(&self, address: &TurnAddress) -> Option<TokenUsage> {
        self.turns
            .get(address)?
            .summary()
            .usage
            .map(|(_, usage)| usage)
    }

    pub fn thread_totals(&self, baseline: &[ThreadUsageBaseline]) -> Vec<ThreadUsageBaseline> {
        let mut totals = baseline
            .iter()
            .filter(|previous| {
                self.snapshots
                    .get(&previous.thread_id)
                    .is_none_or(BTreeMap::is_empty)
            })
            .cloned()
            .collect::<Vec<_>>();
        totals.extend(self.snapshots.iter().filter_map(|(thread_id, snapshots)| {
            let cumulative = &snapshots.last_key_value()?.1.cumulative;
            Some(ThreadUsageBaseline {
                thread_id: thread_id.clone(),
                cumulative: cumulative.tokens.clone(),
                cumulative_total: cumulative.total,
            })
        }));
        totals.sort_by(|left, right| left.thread_id.cmp(&right.thread_id));
        totals
    }
}
