use forge_provider_api::{
    CoveredInput, DeliveryAttemptId, InvocationScope, SubmissionId, lifecycle::LifecycleError,
};
use forge_provider_bindings::session_execution::{
    DeliveryState, ExecutionReadiness, ExecutionState,
};
use forge_thread_identity::ThreadOwner;

#[derive(Debug, thiserror::Error)]
enum TestError {
    #[error(transparent)]
    Lifecycle(#[from] LifecycleError),
}

/// A prompt's acceptance cannot acknowledge a separately admitted steer.
#[test]
fn acceptance_belongs_to_one_admitted_attempt() -> Result<(), TestError> {
    let owner = ThreadOwner::root("recovery");
    let scope = InvocationScope::new(owner.clone(), "exchange");
    let mut state = ExecutionState::new(owner);
    let prompt = CoveredInput::new(
        SubmissionId::try_from("prompt")?,
        DeliveryAttemptId::new("prompt-attempt")?,
    );
    let steering = CoveredInput::new(
        SubmissionId::try_from("steering")?,
        DeliveryAttemptId::new("steering-attempt")?,
    );
    state.admit(
        scope.clone(),
        prompt.submission_id().clone(),
        prompt.attempt_id().clone(),
    )?;
    state.admit(
        scope.clone(),
        steering.submission_id().clone(),
        steering.attempt_id().clone(),
    )?;
    let prompt_id = prompt.submission_id();
    let steering_id = steering.submission_id();
    state.delivery(&scope, prompt_id, DeliveryState::Failed)?;
    assert!(matches!(
        state.readiness(&scope)?,
        ExecutionReadiness::InputFailed
    ));
    assert_eq!(
        state.validate_acceptance(&scope, steering_id, steering.attempt_id()),
        Err(LifecycleError::DeliveryConflict(steering_id.clone()))
    );
    state.delivery(&scope, prompt_id, DeliveryState::Accepted)?;
    state.validate_acceptance(&scope, prompt_id, prompt.attempt_id())?;
    assert_eq!(
        state.validate_acceptance(&scope, steering_id, steering.attempt_id()),
        Err(LifecycleError::DeliveryConflict(steering_id.clone()))
    );
    state.delivery(&scope, steering_id, DeliveryState::Accepted)?;
    state.validate_acceptance(&scope, steering_id, steering.attempt_id())?;
    assert_eq!(
        state.validate_acceptance(&scope, steering_id, prompt.attempt_id()),
        Err(LifecycleError::DeliveryConflict(steering_id.clone()))
    );
    assert!(matches!(
        state.readiness(&scope)?,
        ExecutionReadiness::Waiting
    ));
    Ok(())
}
