use forge_exchange::{
    RunningTurn,
    metrics::{
        context::{ContextGrowth, ContextObservation},
        timing::ModelActivity,
    },
    test_support::running_exchange,
    turn::{Turn, test_support},
};
use std::time::{Duration, Instant};

#[test]
fn only_the_current_running_turn_accepts_a_measurement() -> anyhow::Result<()> {
    let mut record = running_exchange("context-owner");
    let address = test_support::address(&record, "1");
    let other = test_support::address(&record, "2");
    record.start_turn(address.clone(), 0)?;
    assert!(RunningTurn::current(&mut record, &other.scope, &address.thread_id).is_none());
    let foreign = forge_provider_api::ThreadId::new("other")?;
    assert!(RunningTurn::current(&mut record, &address.scope, &foreign).is_none());
    let mut projection = record.clone();
    let mut tracker = ContextGrowth::default();
    let change = RunningTurn::current(&mut record, &address.scope, &address.thread_id)
        .unwrap()
        .observe_context(&mut tracker, ContextObservation::Measured(200))
        .unwrap();
    assert!(projection.project_context(&change));
    assert!(!projection.project_context(&change));
    assert_eq!(projection.context_endpoints(), (None, Some(200)));
    record.cancellation_requested = true;
    assert!(RunningTurn::current(&mut record, &address.scope, &address.thread_id).is_none());
    Ok(())
}

#[test]
fn exchange_rate_includes_only_normally_completed_turns() -> anyhow::Result<()> {
    use forge_provider_api::{
        error::{ProviderFailure, ProviderFailureKind, ProviderOperation},
        turn::{RetryDecision, TurnCompletionReason, TurnOutcome},
    };

    let mut exchange = running_exchange("normal-model-activity");
    let start = Instant::now();
    let at = |seconds| start + Duration::from_secs(seconds);
    for (id, offset, tokens, outcome) in [
        (
            "normal",
            0,
            50,
            Some(TurnOutcome::Completed {
                stop_reason: TurnCompletionReason::Normal,
            }),
        ),
        (
            "second-normal",
            1,
            70,
            Some(TurnOutcome::Completed {
                stop_reason: TurnCompletionReason::Normal,
            }),
        ),
        (
            "limited",
            2,
            120,
            Some(TurnOutcome::Completed {
                stop_reason: TurnCompletionReason::TokenLimit,
            }),
        ),
        ("interrupted", 3, 150, Some(TurnOutcome::Interrupted)),
        (
            "failed",
            4,
            250,
            Some(TurnOutcome::Failed {
                error: ProviderFailure::new(
                    ProviderOperation::TurnStart,
                    ProviderFailureKind::Runtime,
                ),
                retry: RetryDecision::NotAllowed,
            }),
        ),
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
