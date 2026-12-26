use super::*;
use forge_provider_api::InvocationScope;
use forge_thread_identity::ThreadIdentity;

fn address(exchange_id: &str, turn_id: &str) -> TurnAddress {
    let thread = if exchange_id == "other" {
        ThreadIdentity::new(
            "other".into(),
            forge_provider_api::AgentId::new("other-agent").unwrap(),
        )
        .unwrap()
    } else {
        ThreadIdentity::root("accounting")
    };
    let scope = InvocationScope {
        thread_id: thread.thread_id(),
        exchange_id: exchange_id.into(),
        turn_id: forge_provider_api::TurnId::new(format!("{exchange_id}:invocation:{turn_id}"))
            .unwrap(),
    };
    TurnAddress {
        thread_id: scope.thread_id.clone(),
        turn_id: scope.turn_id.clone(),
        scope,
    }
}
use crate::error::Result;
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
    let mut replayed = metrics.clone();
    let report = cumulative_report("second", 20, 20)?;
    let update = replayed.prepare_turn_usage(&second, &turn_result(vec![report.clone()])?)?;
    let (_, changes) = metrics.usage_report(&second, &report)?.unwrap();
    let replayed_changes = replayed.apply_turn_usage(&update);
    assert_eq!(replayed.usage(), metrics.usage());
    assert_matches_full_reduction(&replayed)?;
    assert_eq!(
        replayed_changes.into_iter().collect::<HashMap<_, _>>(),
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
    let before = metrics.clone();
    let invalid_alone = cumulative("middle", 20, 15, 0)?;
    assert!(matches!(
        metrics.usage_report(&middle, &invalid_alone),
        Err(UsageReportError::InvalidTokenBreakdown)
    ));
    assert_eq!(metrics.usage(), before.usage());
    assert_eq!(metrics.reports.len(), before.reports.len());
    assert_matches_full_reduction(&metrics)?;
    assert!(metrics.turn_usage(&middle).is_none());
    let valid = cumulative("middle", 20, 15, 10)?;
    metrics.usage_report(&middle, &valid)?;
    assert_eq!(metrics.turn_usage(&last).unwrap().cached_input, Some(1));
    assert!(metrics.usage_report(&middle, &valid)?.is_none());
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
    let mut batch = before;
    let result = turn_result(vec![invalid_alone, reset])?;
    let update = batch.prepare_turn_usage(&middle, &result)?;
    assert!(batch.turn_usage(&middle).is_none());
    batch.apply_turn_usage(&update);
    assert_eq!(batch.turn_usage(&last).unwrap().cached_input, Some(1));
    let replay = batch.prepare_turn_usage(&middle, &result)?;
    assert!(batch.apply_turn_usage(&replay).is_empty());
    assert_matches_full_reduction(&batch)?;
    Ok(())
}

#[test]
fn accounting_rekeys_aliases_and_replaces_unknown_output_suffixes() -> Result<()> {
    let exchange = "accounting";
    let mut metrics = ExchangeMetrics::default();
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
    Ok(())
}

#[test]
fn accounting_promotes_a_report_identity_and_keeps_overflow_unavailable() -> Result<()> {
    let exchange = "accounting";
    let turn = address(exchange, "turn");
    let first = TurnUsageReport::call(
        UsageReportId::new("first")?,
        None,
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
    assert_eq!(metrics.turn_usage(&turn).unwrap().output, None);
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

fn turn_result(reports: Vec<TurnUsageReport>) -> Result<TurnResult> {
    Ok(TurnResult::new(
        forge_provider_api::turn::TurnOutcome::Interrupted,
        100,
        None,
        Vec::new(),
        reports,
        None,
    )?)
}

fn assert_matches_full_reduction(metrics: &ExchangeMetrics) -> Result<()> {
    let ledger = usage_totals(&metrics.usage_baseline, &metrics.reports)?;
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
    assert_eq!(
        ExchangeMetrics::following(metrics).usage_baseline,
        ledger.cumulative
    );
    Ok(())
}
