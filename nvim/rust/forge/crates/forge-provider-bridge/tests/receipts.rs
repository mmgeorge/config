use forge_provider_api::{
    CoveredInput, DeliveryAttemptId, InvocationScope, SubmissionId, lifecycle::LifecycleError,
};
use forge_provider_bridge::session_execution::{DeliveryState, ExecutionReadiness, ExecutionState};
use forge_thread_identity::ThreadOwner;

/// Require a matching attempt for every member of an accepted recovery group.
#[test]
fn recovered_inputs_keep_their_own_attempts_until_acceptance() -> anyhow::Result<()> {
    let owner = ThreadOwner::root("recovery");
    let scope = InvocationScope::new(owner.clone(), "exchange");
    let mut state = ExecutionState::new(owner);
    let prompt = SubmissionId::try_from("prompt")?;
    let recovered = SubmissionId::try_from("recovered")?;
    let prompt_attempt = DeliveryAttemptId::new("prompt-attempt")?;
    let recovered_attempt = DeliveryAttemptId::new("recovered-attempt")?;
    state.admit_group(
        scope.clone(),
        prompt.clone(),
        prompt_attempt.clone(),
        &[CoveredInput::new(
            recovered.clone(),
            recovered_attempt.clone(),
        )],
    )?;
    state.delivery(&scope, &prompt, DeliveryState::Failed)?;
    assert!(matches!(
        state.readiness(&scope)?,
        ExecutionReadiness::InputFailed
    ));
    assert_eq!(
        state.validate_acceptance(&scope, &recovered, &recovered_attempt),
        Err(LifecycleError::DeliveryConflict(recovered.clone()))
    );
    state.delivery(&scope, &prompt, DeliveryState::Accepted)?;
    state.validate_acceptance(&scope, &prompt, &prompt_attempt)?;
    state.validate_acceptance(&scope, &recovered, &recovered_attempt)?;
    assert_eq!(
        state.validate_acceptance(&scope, &recovered, &prompt_attempt),
        Err(LifecycleError::DeliveryConflict(recovered))
    );
    assert!(matches!(
        state.readiness(&scope)?,
        ExecutionReadiness::Waiting
    ));
    Ok(())
}
