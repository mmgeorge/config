use super::*;
use forge_provider_api::InvocationScope;
use forge_thread_identity::ThreadOwner;

fn address(exchange_id: &str, turn_id: &str) -> TurnAddress {
    let owner = if exchange_id == "other" {
        ThreadOwner::new(
            "other".into(),
            forge_provider_api::AgentId::new("other-agent").unwrap(),
        )
        .unwrap()
    } else {
        ThreadOwner::root("accounting")
    };
    let scope = InvocationScope {
        thread_id: owner.thread_id(),
        exchange_id: exchange_id.into(),
        turn_id: forge_provider_api::TurnId::new(format!("{exchange_id}:invocation:{turn_id}"))
            .unwrap(),
    };
    TurnAddress {
        thread_id: scope.owner().thread_id(),
        turn_id: scope.turn_id().unwrap(),
        scope,
    }
}
use anyhow::Result;
use forge_provider_api::{ModelCallId, UsageReportId};
use std::collections::HashSet;

#[test]
fn out_of_order_accounting_updates_only_adjacent_cumulative_turns() -> Result<()> {
    let exchange = "accounting";
    let first = address(exchange, "first");
    let second = address(exchange, "second");
    let third = address(exchange, "third");
    let other = address("other", "other");
    let mut metrics = ExchangeMetrics::default();
    for (turn, id, time, cumulative) in [
        (&first, "first", 10, 10),
        (&third, "third", 30, 30),
        (&other, "other", 20, 20),
    ] {
        metrics.usage_report(turn, &cumulative_report(id, time, cumulative)?)?;
        assert_matches_full_reduction(&metrics)?;
    }
    let mut projected: ExchangeMetrics = serde_json::from_value(serde_json::to_value(&metrics)?)?;
    let (changes, mutation) =
        metrics.usage_report(&second, &cumulative_report("second", 20, 20)?)?;
    let (_, _, projected_changes) = projected.project_usage(mutation.unwrap()).unwrap();
    assert_eq!(
        serde_json::to_value(&projected)?,
        serde_json::to_value(&metrics)?
    );
    assert_eq!(
        projected_changes.into_iter().collect::<HashMap<_, _>>(),
        changes.iter().cloned().collect::<HashMap<_, _>>()
    );
    assert_eq!(
        changes
            .into_iter()
            .map(|(turn, _)| turn)
            .collect::<HashSet<_>>(),
        HashSet::from([second.clone(), third.clone()])
    );
    assert_eq!(metrics.turn_usage(&third).unwrap().output, Some(20));
    assert_matches_full_reduction(&metrics)?;
    for (turn, id, time, cumulative) in [
        (&third, "reset", 40, 3),
        (&third, "repeat", 50, 3),
        (&third, "after-reset", 60, 7),
    ] {
        metrics.usage_report(turn, &cumulative_report(id, time, cumulative)?)?;
        assert_matches_full_reduction(&metrics)?;
    }
    let next = ExchangeMetrics::following(&metrics);
    let restored: ExchangeMetrics = serde_json::from_value(serde_json::to_value(&metrics)?)?;
    assert_eq!(
        serde_json::to_value(&next.usage_baseline)?,
        serde_json::to_value(ExchangeMetrics::following(&restored).usage_baseline)?
    );
    assert_matches_full_reduction(&restored)?;
    Ok(())
}

#[test]
fn accounting_rejects_an_invalid_successor_before_committing_any_report() -> Result<()> {
    let exchange = "accounting";
    let first = address(exchange, "first");
    let middle = address(exchange, "middle");
    let last = address(exchange, "last");
    let cumulative = |id, time, input, cached| {
        TurnUsageReport::tokens(
            UsageReportId::new(id).unwrap(),
            None,
            time,
            None,
            Some(TokenUsage {
                input: Some(input),
                cached_input: Some(cached),
                ..TokenUsage::default()
            }),
            Some(input),
        )
    };
    let mut metrics = ExchangeMetrics::default();
    metrics.usage_report(&first, &cumulative("first", 10, 10, 10)?)?;
    metrics.usage_report(&last, &cumulative("last", 30, 16, 11)?)?;
    let before = serde_json::to_value(&metrics)?;
    let invalid_alone = cumulative("middle", 20, 15, 0)?;
    assert!(matches!(
        metrics.usage_report(&middle, &invalid_alone),
        Err(UsageReportError::InvalidTokenBreakdown)
    ));
    assert_eq!(serde_json::to_value(&metrics)?, before);
    assert!(metrics.turn_usage(&middle).is_none());
    let valid = cumulative("middle", 20, 15, 10)?;
    metrics.usage_report(&middle, &valid)?;
    assert_eq!(metrics.turn_usage(&last).unwrap().cached_input, Some(1));
    assert!(metrics.usage_report(&middle, &valid)?.1.is_none());
    assert_matches_full_reduction(&metrics)?;

    // This counter reset repairs the successor interval when admitted with the first report.
    let reset = TurnUsageReport::tokens(
        UsageReportId::new("reset")?,
        None,
        25,
        None,
        Some(TokenUsage {
            input: Some(15),
            cached_input: Some(10),
            ..TokenUsage::default()
        }),
        Some(12),
    )?;
    let mut batch: ExchangeMetrics = serde_json::from_value(before.clone())?;
    let mut projected: ExchangeMetrics = serde_json::from_value(before)?;
    let result = completion(Some(23), vec![invalid_alone, reset])?;
    let receipt = batch.prepare_usage_completion(&middle, &result)?;
    let totals = batch.completion_measurements(&receipt);
    assert_eq!(receipt.records().count(), 2);
    assert_eq!(receipt.duration(), Some((0, Some(23))));
    assert!(batch.turn_usage(&middle).is_none());
    assert!(projected.project_usage_completion(&receipt).is_some());
    assert!(projected.project_usage_completion(&receipt).is_none());
    assert!(batch.project_usage_completion(&receipt).is_some());
    assert_eq!(totals.tokens, batch.usage());
    assert_eq!(totals.response_duration_ms, batch.reported_response_ms);
    assert_eq!(
        serde_json::to_value(&projected)?,
        serde_json::to_value(&batch)?
    );
    assert_eq!(batch.turn_usage(&last).unwrap().cached_input, Some(1));
    let replay = batch.prepare_usage_completion(&middle, &result)?;
    assert!(batch.project_usage_completion(&replay).unwrap().is_empty());
    assert_matches_full_reduction(&batch)?;
    let reopened = serde_json::from_value(serde_json::to_value(&batch)?)?;
    assert_matches_full_reduction(&reopened)?;
    Ok(())
}

#[test]
fn accounting_rekeys_aliases_and_replaces_unknown_output_suffixes() -> Result<()> {
    let exchange = "accounting";
    let mut metrics = ExchangeMetrics::default();
    let timing_only = address(exchange, "timing-only");
    let receipt =
        metrics.prepare_usage_completion(&timing_only, &completion(Some(19), Vec::new())?)?;
    assert!(metrics.project_usage_completion(&receipt).is_some());
    for slot in 0_u32..31 {
        let number = (slot * 13) % 31;
        let turn = address(exchange, &format!("turn-{number}"));
        let identity = Some(ModelCallId::new("first")?);
        let report = TurnUsageReport::call(
            UsageReportId::new("call")?,
            identity,
            i64::from(number) * 10 + 1,
            (number % 5 != 0).then_some(TokenUsage {
                output: Some(u64::from(number)),
                ..TokenUsage::default()
            }),
            Some(2),
        )?;
        metrics.usage_report(&turn, &report)?;
        assert_matches_full_reduction(&metrics)?;
    }
    for number in (0..31).step_by(5).rev() {
        let turn = address(exchange, &format!("turn-{number}"));
        let alias = TurnUsageReport::call(
            UsageReportId::new("earlier-alias")?,
            Some(ModelCallId::new("first")?),
            -i64::from(number),
            Some(TokenUsage {
                output: Some(7),
                ..TokenUsage::default()
            }),
            None,
        )?;
        metrics.usage_report(&turn, &alias)?;
        assert_matches_full_reduction(&metrics)?;
    }
    assert!(metrics.reported_output_tokens.is_some());
    assert_eq!(metrics.reported_response_ms, Some(31 * 2 + 19));
    let restored: ExchangeMetrics = serde_json::from_value(serde_json::to_value(&metrics)?)?;
    assert_matches_full_reduction(&restored)?;
    Ok(())
}

#[test]
fn accounting_promotes_a_report_identity_and_keeps_overflow_unavailable() -> Result<()> {
    let exchange = "accounting";
    let turn = address(exchange, "turn");
    let first = TurnUsageReport::accounting(
        UsageReportId::new("first")?,
        10,
        Some(TokenUsage {
            output: Some(u64::MAX),
            ..TokenUsage::default()
        }),
        Some(u64::MAX),
    )?;
    let second = TurnUsageReport::call(
        UsageReportId::new("second")?,
        Some(ModelCallId::new("call-two")?),
        11,
        Some(TokenUsage {
            output: Some(1),
            ..TokenUsage::default()
        }),
        Some(1),
    )?;
    let mut metrics = ExchangeMetrics::default();
    for report in [first, second] {
        metrics.usage_report(&turn, &report)?;
        assert_matches_full_reduction(&metrics)?;
    }
    let alias = TurnUsageReport::call(
        UsageReportId::new("first")?,
        Some(ModelCallId::new("call-one")?),
        12,
        None,
        Some(u64::MAX),
    )?;
    metrics.usage_report(&turn, &alias)?;
    assert_eq!(metrics.request_count, 2);
    assert_eq!(metrics.turn_usage(&turn).unwrap().output, None);
    assert_eq!(metrics.reported_response_ms, None);
    assert_matches_full_reduction(&metrics)?;
    Ok(())
}

fn cumulative_report(id: &str, time: i64, count: u64) -> Result<TurnUsageReport> {
    Ok(TurnUsageReport::tokens(
        UsageReportId::new(id)?,
        None,
        time,
        Some(TokenUsage {
            output: Some(2),
            ..TokenUsage::default()
        }),
        Some(TokenUsage {
            output: Some(2 * count),
            ..TokenUsage::default()
        }),
        Some(2 * count),
    )?)
}

fn completion(duration: Option<u64>, reports: Vec<TurnUsageReport>) -> Result<TurnResult> {
    Ok(TurnResult::new(
        forge_provider_api::turn::TurnOutcome::Interrupted,
        100,
        duration,
        Vec::new(),
        reports,
        None,
    )?)
}

fn assert_matches_full_reduction(metrics: &ExchangeMetrics) -> Result<()> {
    let ledger = usage_totals(&metrics.usage_baseline, &metrics.reports)?;
    assert_eq!(metrics.request_count, ledger.request_count);
    assert_eq!(
        metrics.usage(),
        ledger
            .turn
            .iter()
            .map(|total| total.usage.clone())
            .reduce(|mut sum, usage| {
                sum.accumulate(&usage);
                sum
            })
            .unwrap_or_default()
    );
    for address in metrics.turn_owner.values() {
        let expected = ledger
            .turn
            .iter()
            .find(|turn| &turn.address == address)
            .map(|turn| &turn.usage);
        assert_eq!(metrics.turn_usage(address).as_ref(), expected);
    }
    let after_unknown = ledger
        .turn
        .iter()
        .rposition(|turn| turn.usage.output.is_none());
    let answer = &ledger.turn[after_unknown.map_or(0, |position| position + 1)..];
    let output = answer
        .iter()
        .map(|turn| turn.usage.output)
        .reduce(|left, right| {
            left.zip(right)
                .and_then(|(left, right)| left.checked_add(right))
        })
        .flatten();
    assert_eq!(metrics.reported_output_tokens, output);
    let mut timed: HashSet<_> = answer.iter().map(|turn| &turn.address).collect();
    if after_unknown.is_none() {
        timed.extend(ledger.timing.iter().map(|turn| &turn.address));
        timed.extend(metrics.completed_timing.iter().map(|turn| &turn.address));
    }
    let duration = (!timed.is_empty())
        .then(|| {
            timed.into_iter().try_fold(0_u64, |sum, address| {
                let duration = metrics
                    .completed_timing
                    .iter()
                    .find(|turn| &turn.address == address)
                    .and_then(|turn| turn.reported_duration_ms)
                    .or_else(|| {
                        ledger
                            .timing
                            .iter()
                            .find(|turn| &turn.address == address)
                            .and_then(|turn| turn.duration_ms)
                    })?;
                sum.checked_add(duration)
            })
        })
        .flatten();
    assert_eq!(metrics.reported_response_ms, duration);
    assert_eq!(
        serde_json::to_value(ExchangeMetrics::following(metrics).usage_baseline)?,
        serde_json::to_value(ledger.cumulative)?
    );
    Ok(())
}
