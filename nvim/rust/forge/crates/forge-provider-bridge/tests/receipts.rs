use forge_provider_api::{
    CoveredInput, DeliveryAttemptId, InvocationScope, SubmissionId, lifecycle::LifecycleError,
};
use forge_provider_bridge::session_execution::{DeliveryState, ExecutionReadiness, ExecutionState};
use forge_thread_identity::ThreadOwner;

#[derive(Debug, thiserror::Error)]
enum TestError {
    #[error(transparent)]
    Lifecycle(#[from] LifecycleError),
}

/// Require a matching attempt for every member of an accepted recovery group.
#[test]
fn recovered_inputs_keep_their_own_attempts_until_acceptance() -> Result<(), TestError> {
    let owner = ThreadOwner::root("recovery");
    let scope = InvocationScope::new(owner.clone(), "exchange");
    let mut state = ExecutionState::new(owner);
    let prompt = CoveredInput::new(
        SubmissionId::try_from("prompt")?,
        DeliveryAttemptId::new("prompt-attempt")?,
    );
    let recovered = CoveredInput::new(
        SubmissionId::try_from("recovered")?,
        DeliveryAttemptId::new("recovered-attempt")?,
    );
    state.admit_group(
        scope.clone(),
        prompt.submission_id().clone(),
        prompt.attempt_id().clone(),
        std::slice::from_ref(&recovered),
    )?;
    let prompt_id = prompt.submission_id();
    let recovered_id = recovered.submission_id();
    state.delivery(&scope, prompt_id, DeliveryState::Failed)?;
    assert!(matches!(
        state.readiness(&scope)?,
        ExecutionReadiness::InputFailed
    ));
    assert_eq!(
        state.validate_acceptance(&scope, recovered_id, recovered.attempt_id()),
        Err(LifecycleError::DeliveryConflict(recovered_id.clone()))
    );
    state.delivery(&scope, prompt_id, DeliveryState::Accepted)?;
    state.validate_acceptance(&scope, prompt_id, prompt.attempt_id())?;
    state.validate_acceptance(&scope, recovered_id, recovered.attempt_id())?;
    assert_eq!(
        state.validate_acceptance(&scope, recovered_id, prompt.attempt_id()),
        Err(LifecycleError::DeliveryConflict(recovered_id.clone()))
    );
    assert!(matches!(
        state.readiness(&scope)?,
        ExecutionReadiness::Waiting
    ));
    Ok(())
}
