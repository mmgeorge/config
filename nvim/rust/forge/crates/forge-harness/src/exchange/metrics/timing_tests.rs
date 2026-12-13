use forge_exchange::metrics::timing::ModelActivity;
use std::time::{Duration, Instant};

#[test]
fn exchange_rate_includes_only_normally_completed_turns() -> anyhow::Result<()> {
    use forge_provider_api::{
        error::{ProviderFailure, ProviderFailureKind, ProviderOperation},
        turn::{RetryDecision, TurnCompletionReason, TurnOutcome},
    };

    let mut exchange = crate::storage::test::running_exchange("normal-model-activity");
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
        let address = crate::turn::test_support::address(&exchange, id);
        let mut turn = crate::turn::Turn::new(id.to_owned(), address, 0);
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
        turn.set_usage(Some(crate::provider::usage::TokenUsage {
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
