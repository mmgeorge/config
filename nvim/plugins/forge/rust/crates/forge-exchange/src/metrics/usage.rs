//! Usage updates and cross-exchange baselines.

use super::*;

/// The report amendments and accounting changes admitted when the turn ends.
#[derive(Clone, Debug)]
pub(crate) struct TurnUsageUpdate {
    pub(super) reports: BTreeMap<usize, UsageSample>,
    pub(super) accounting: AccountingChange,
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
