use forge_provider_api::turn::{TurnCompletionReason, TurnOutcome};

/// Native limits and refusal must never authorize another automatic response cycle.
#[test]
fn only_normal_completion_permits_automatic_continuation() {
    for reason in [
        TurnCompletionReason::Normal,
        TurnCompletionReason::TokenLimit,
        TurnCompletionReason::RequestLimit,
        TurnCompletionReason::Refusal,
    ] {
        assert_eq!(
            TurnOutcome::Completed {
                stop_reason: reason
            }
            .permits_automatic_continuation(),
            reason == TurnCompletionReason::Normal
        );
    }
    for outcome in [
        TurnOutcome::Failed {
            error: forge_provider_api::ProviderFailure::new(
                forge_provider_api::ProviderOperation::TurnStart,
                forge_provider_api::ProviderFailureKind::Unknown,
            )
            .at_phase(
                forge_provider_api::ProviderPhase::Observation,
                forge_provider_api::FailureDisposition::Uncertain,
            ),
            retry: forge_provider_api::turn::RetryDecision::NotAllowed,
        },
        TurnOutcome::Interrupted,
    ] {
        assert!(!outcome.permits_automatic_continuation());
    }
}
