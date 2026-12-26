use forge_provider_api::{
    CoveredInput, InvocationScope, SendAttemptId, SubmissionId, lifecycle::LifecycleError,
};
use forge_provider_bindings::invocations::{InvocationLedger, SendResult, SettlementStatus};
use forge_thread_identity::ThreadIdentity;

#[derive(Debug, thiserror::Error)]
enum TestError {
    #[error(transparent)]
    Lifecycle(#[from] LifecycleError),
}

/// A prompt's acceptance cannot acknowledge a separately admitted steer.
#[test]
fn acceptance_belongs_to_one_admitted_attempt() -> Result<(), TestError> {
    let owner = ThreadIdentity::root("recovery");
    let scope = InvocationScope::new(owner.clone(), "exchange");
    let mut state = InvocationLedger::new(owner);
    let prompt = CoveredInput::new(
        SubmissionId::try_from("prompt")?,
        SendAttemptId::new("prompt-attempt")?,
    );
    let steering = CoveredInput::new(
        SubmissionId::try_from("steering")?,
        SendAttemptId::new("steering-attempt")?,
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
    state.record_send(&scope, prompt_id, prompt.attempt_id(), SendResult::Failed)?;
    assert!(matches!(
        state.settlement_status(&scope)?,
        SettlementStatus::InputFailed
    ));
    assert_eq!(
        state.record_send(
            &scope,
            steering_id,
            prompt.attempt_id(),
            SendResult::Accepted
        ),
        Err(LifecycleError::SendConflict(steering_id.clone()))
    );
    state.record_send(&scope, prompt_id, prompt.attempt_id(), SendResult::Accepted)?;
    assert_eq!(
        state.record_send(
            &scope,
            steering_id,
            prompt.attempt_id(),
            SendResult::Accepted
        ),
        Err(LifecycleError::SendConflict(steering_id.clone()))
    );
    state.record_send(
        &scope,
        steering_id,
        steering.attempt_id(),
        SendResult::Accepted,
    )?;
    assert_eq!(
        state.record_send(
            &scope,
            steering_id,
            prompt.attempt_id(),
            SendResult::Accepted
        ),
        Err(LifecycleError::SendConflict(steering_id.clone()))
    );
    assert!(matches!(
        state.settlement_status(&scope)?,
        SettlementStatus::Waiting
    ));
    Ok(())
}

#[test]
fn a_start_for_another_thread_or_turn_leaves_the_prompt_unstarted() -> Result<(), TestError> {
    let owner = ThreadIdentity::root("garden");
    let scope = InvocationScope::new(owner.clone(), "planting");
    let other = InvocationScope::new(ThreadIdentity::root("orchard"), "pruning");
    let mut ledger = InvocationLedger::new(owner);
    ledger.admit(
        scope.clone(),
        SubmissionId::try_from("prompt")?,
        SendAttemptId::new("attempt")?,
    )?;
    for (thread, turn) in [
        (&other.thread_id, &scope.turn_id),
        (&scope.thread_id, &other.turn_id),
    ] {
        assert_eq!(
            ledger.started(&scope, thread, turn),
            Err(LifecycleError::OwnershipMismatch)
        );
    }
    assert!(ledger.cancel_unstarted(&scope)?);
    Ok(())
}
