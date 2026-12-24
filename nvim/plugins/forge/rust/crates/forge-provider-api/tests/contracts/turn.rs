use forge_provider_api::turn::{TurnEndReason, TurnOutcome};

/// Native limits and refusal must never authorize another automatic response cycle.
#[test]
fn only_normal_stop_permits_automatic_continuation() {
    for reason in [
        TurnEndReason::Normal,
        TurnEndReason::TokenLimit,
        TurnEndReason::RequestLimit,
        TurnEndReason::Refusal,
    ] {
        assert_eq!(
            TurnOutcome::Completed {
                stop_reason: reason
            }
            .permits_automatic_continuation(),
            reason == TurnEndReason::Normal
        );
    }
    for outcome in [
        TurnOutcome::Failed {
            error: forge_provider_api::ProviderOperationError::new(
                forge_provider_api::ProviderOperation::TurnStart,
                forge_provider_api::ProviderErrorKind::Unknown,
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
