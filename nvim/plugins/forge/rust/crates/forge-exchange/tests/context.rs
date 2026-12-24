use forge_exchange::metrics::context::*;

fn turn(id: &str) -> ContextTurn {
    ContextTurn {
        exchange_id: "1".into(),
        turn_id: id.into(),
    }
}

/// Measure successive readings with missing, repeated, and provider-reported compaction bounds.
#[test]
fn context_growth_retains_only_measurable_compaction() {
    use ContextObservation::{Compacted, Measured};
    let compact = Compacted { pre: None };
    for (before, observations, after, removed) in [
        (
            Some(40),
            vec![Measured(42), Measured(58)],
            Some(58),
            Some(0),
        ),
        (
            Some(30),
            vec![Measured(50), compact, compact, Measured(10), Measured(14)],
            Some(14),
            Some(40),
        ),
        (
            Some(150),
            vec![compact, Compacted { pre: Some(180) }, compact, Measured(55)],
            Some(55),
            Some(125),
        ),
        (Some(10), vec![Measured(20), compact], None, None),
        (None, vec![compact, Measured(30)], Some(30), None),
    ] {
        let mut growth = ContextGrowth::default();
        if let Some(before) = before {
            growth.observe(
                ContextTurn {
                    exchange_id: "0".into(),
                    turn_id: "0".into(),
                },
                None,
                Measured(before),
            );
        }
        let mut context = TurnContext::default();
        for observation in observations {
            context = growth.observe(turn("1"), None, observation);
        }
        assert_eq!((context.before, context.after), (before, after));
        if after.is_some() {
            assert_eq!(context.compacted, removed);
        }
    }
}

#[test]
fn a_turn_starts_only_from_its_direct_predecessor() {
    use ContextObservation::Measured;
    let mut growth = ContextGrowth::default();
    growth.observe(turn("1"), None, Measured(9));
    let next = growth.observe(turn("2"), Some("1"), Measured(12));
    assert_eq!(next.before, Some(9));
    // Turn 3 measured nothing, so turn 4 cannot start from turn 2's measurement.
    let skipped = growth.observe(turn("4"), Some("3"), Measured(20));
    assert_eq!(skipped.before, None);
    growth.invalidate();
    let after_rewind = growth.observe(turn("5"), Some("4"), Measured(25));
    assert_eq!(after_rewind.before, None);
}

#[test]
fn silent_turn_breaks_carry_within_and_across_exchanges() {
    for same_exchange in [true, false] {
        let mut tracker = ContextGrowth::default();
        tracker.observe(turn("1"), None, ContextObservation::Measured(100));
        let mut silent = turn("2");
        let mut next = turn("3");
        if !same_exchange {
            silent.exchange_id = "2".into();
            next.exchange_id = "3".into();
        }
        let exchange = forge_exchange::test_support::running_exchange(&silent.exchange_id);
        let address = forge_exchange::turn::test_support::address(&exchange, "2");
        let turns = [forge_exchange::turn::Turn::new("2".into(), address, 0)];
        tracker.start_exchange_turn(&silent.exchange_id, &turns);
        let actual = tracker.observe(
            next,
            same_exchange.then_some("2"),
            ContextObservation::Measured(150),
        );
        assert_eq!(actual.before, None);
        assert_eq!(actual.after, Some(150));
    }
}

#[test]
fn exchange_totals_follow_their_turns() {
    let mut exchange = ExchangeContext::default();
    assert_eq!(exchange.compacted(), None);
    let turn = |before, after, compacted| TurnContext {
        before,
        after,
        compacted,
    };
    exchange.apply("1", turn(Some(100), Some(140), Some(0)));
    exchange.apply("2", turn(Some(140), Some(60), Some(90)));
    assert_eq!(exchange.turn("1").unwrap().before, Some(100));
    assert_eq!(exchange.turn("2").unwrap().after, Some(60));
    assert_eq!(exchange.compacted(), Some(90));
    exchange.apply("2", turn(Some(140), None, None));
    assert_eq!(exchange.compacted(), None);
    assert_eq!(exchange.turns().count(), 2);
}

#[test]
fn only_the_current_running_turn_accepts_a_measurement() -> forge_exchange::error::Result<()> {
    use forge_exchange::{RunningTurn, test_support::running_exchange, turn::test_support};

    let mut record = running_exchange("context-owner");
    let address = test_support::address(&record, "1");
    let other = test_support::address(&record, "2");
    record.start_turn(address.clone(), 0)?;
    assert!(RunningTurn::current(&mut record, &other.scope, &address.thread_id).is_none());
    let foreign = forge_provider_api::ThreadId::new("other")?;
    assert!(RunningTurn::current(&mut record, &address.scope, &foreign).is_none());
    let mut tracker = ContextGrowth::default();
    let mut measure = || RunningTurn::current(&mut record, &address.scope, &address.thread_id)
        .unwrap()
        .observe_context(&mut tracker, ContextObservation::Measured(200));
    assert!(measure());
    assert!(!measure());
    assert_eq!(record.context_endpoints(), (None, Some(200)));
    record.cancellation_requested = true;
    assert!(RunningTurn::current(&mut record, &address.scope, &address.thread_id).is_none());
    Ok(())
}
