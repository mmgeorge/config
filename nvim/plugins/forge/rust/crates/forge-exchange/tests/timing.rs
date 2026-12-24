use std::time::Duration;

use forge_exchange::metrics::timing::{ModelActivity, duration_ms};
use forge_provider_api::ItemId;
use std::time::Instant;

#[test]
fn streaming_output_discards_only_waits_for_tools_still_running()
-> forge_exchange::error::Result<()> {
    let start = Instant::now();
    let at = |seconds| start + Duration::from_secs(seconds);
    let mut turn = ModelActivity::new(start);
    let [a, b, c, d] = ["a", "b", "c", "d"].map(ItemId::new);
    let (a, b, c, d) = (a?, b?, c?, d?);
    for item in [&a, &b, &c, &d] {
        turn.tool_started(item, at(5));
    }
    turn.tool_finished(&a, at(6));
    turn.tool_finished(&b, at(7));
    assert_eq!(duration_ms(turn.spans(at(8), true)), 5_000);
    turn.model_output();
    assert_eq!(duration_ms(turn.spans(at(8), true)), 6_000);
    turn.tool_finished(&c, at(10));
    turn.tool_finished(&d, at(12));
    turn.finish(at(14));
    let active = turn.spans(at(20), false);
    assert_eq!(active, [(at(0), at(5)), (at(7), at(14))]);
    assert_eq!(duration_ms(active.iter().copied()), 12_000);
    assert_eq!(
        duration_ms(active.into_iter().chain([(at(4), at(8))])),
        14_000
    );
    Ok(())
}

#[test]
fn background_tools_leave_only_the_wait_for_their_foreground_poll()
-> forge_exchange::error::Result<()> {
    let start = Instant::now();
    let at = |seconds| start + Duration::from_secs(seconds);
    let mut turn = ModelActivity::new(start);
    let command = ItemId::new("command")?;
    let poll = ItemId::new("poll")?;
    turn.tool_started(&command, at(2));
    turn.tool_backgrounded(&command);
    turn.tool_started(&poll, at(4));
    turn.tool_finished(&poll, at(7));
    turn.tool_finished(&command, at(9));
    turn.finish(at(10));
    assert_eq!(turn.spans(at(10), false), [(at(0), at(4)), (at(7), at(10))]);
    Ok(())
}

#[test]
fn exchange_rate_includes_only_normally_completed_turns() -> forge_exchange::error::Result<()> {
    use forge_exchange::{
        test_support::running_exchange,
        turn::{Turn, test_support},
    };
    use forge_provider_api::{
        error::{ProviderOperationError, ProviderErrorKind, ProviderOperation},
        turn::{RetryDecision, TurnEndReason, TurnOutcome},
    };

    let mut exchange = running_exchange("normal-model-activity");
    let start = Instant::now();
    let at = |seconds| start + Duration::from_secs(seconds);
    let completed = |stop_reason| Some(TurnOutcome::Completed { stop_reason });
    let failed = TurnOutcome::Failed {
        error: ProviderOperationError::new(ProviderOperation::TurnStart, ProviderErrorKind::Runtime),
        retry: RetryDecision::NotAllowed,
    };
    for (id, offset, tokens, outcome) in [
        ("normal", 0, 50, completed(TurnEndReason::Normal)),
        (
            "second-normal",
            1,
            70,
            completed(TurnEndReason::Normal),
        ),
        (
            "limited",
            2,
            120,
            completed(TurnEndReason::TokenLimit),
        ),
        ("interrupted", 3, 150, Some(TurnOutcome::Interrupted)),
        ("failed", 4, 250, Some(failed)),
        ("open", 4, 200, None),
    ] {
        let address = test_support::address(&exchange, id);
        let mut turn = Turn::new(id.to_owned(), address, 0);
        let mut activity = ModelActivity::new(at(offset));
        if let Some(outcome) = outcome {
            turn.finish(outcome, 5)?;
            activity.finish(at(offset + 2));
            turn.estimated_model_active_ms = 2_000;
        }
        if turn.completed_normally() {
            let wait = [(start, start + Duration::from_millis(500))];
            turn.native_model_active_spans = activity.native_spans(&wait);
        }
        turn.set_usage(Some(forge_provider_api::usage::TokenUsage {
            output: Some(tokens),
            ..Default::default()
        }));
        turn.model_activity = Some(activity);
        exchange.turn.push(turn);
    }
    assert_eq!(exchange.model_throughput_measurement(), (Some(120), 3000));
    assert_eq!(exchange.native_model_active_ms(), Some(2500));
    exchange.turn[1].native_model_active_spans = None;
    assert_eq!(exchange.native_model_active_ms(), None);
    Ok(())
}
