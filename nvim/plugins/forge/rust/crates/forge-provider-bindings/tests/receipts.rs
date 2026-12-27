use forge_provider_api::{
    InvocationScope, SendAttemptId, SubmissionId, lifecycle::LifecycleError,
};
use forge_provider_bindings::invocations::{NativeInvocation, SendResult, SettlementStatus};
use forge_thread_identity::ThreadIdentity;

#[derive(Debug, thiserror::Error)]
enum TestError {
    #[error(transparent)]
    Lifecycle(#[from] LifecycleError),
}

#[test]
fn a_late_receipt_cannot_acknowledge_a_replacement_attempt() -> Result<(), TestError> {
    let owner = ThreadIdentity::root("garden");
    let original = InvocationScope::new(owner.clone(), "planting");
    let replacement = InvocationScope::new(owner, "planting");
    let submission = SubmissionId::try_from("seed-order")?;
    let first = SendAttemptId::new("first")?;
    let second = SendAttemptId::new("second")?;
    let mut turn = NativeInvocation::new(original.clone(), submission.clone(), first.clone());
    turn.record_send(&submission, &first, SendResult::NotConsumed)?;
    assert!(turn.cancel_unstarted());
    let receipt = turn.into_receipt();

    receipt.validate_send(&submission, &first, SendResult::NotConsumed)?;
    assert_eq!(
        receipt.validate_send(&submission, &second, SendResult::NotConsumed),
        Err(LifecycleError::SendConflict(submission.clone()))
    );
    assert_eq!(
        receipt.validate_turn(&replacement.thread_id, &replacement.turn_id, None),
        Err(LifecycleError::OwnershipMismatch)
    );
    assert_eq!(receipt.scope(), &original);
    Ok(())
}

/// A prompt's acceptance cannot acknowledge a separately admitted steer.
#[test]
fn acceptance_belongs_to_one_admitted_attempt() -> Result<(), TestError> {
    let scope = InvocationScope::new(ThreadIdentity::root("recovery"), "exchange");
    let prompt = SubmissionId::try_from("prompt")?;
    let steering = SubmissionId::try_from("steering")?;
    let first = SendAttemptId::new("prompt-attempt")?;
    let second = SendAttemptId::new("steering-attempt")?;
    let mut state = NativeInvocation::new(scope, prompt.clone(), first.clone());
    state.admit(steering.clone(), second.clone())?;
    let reject_wrong_attempt = |state: &mut NativeInvocation| {
        assert_eq!(
            state.record_send(&steering, &first, SendResult::Accepted),
            Err(LifecycleError::SendConflict(steering.clone()))
        );
    };
    state.record_send(&prompt, &first, SendResult::Failed)?;
    assert!(matches!(
        state.settlement_status(),
        SettlementStatus::InputFailed
    ));
    reject_wrong_attempt(&mut state);
    state.record_send(&prompt, &first, SendResult::Accepted)?;
    reject_wrong_attempt(&mut state);
    state.record_send(&steering, &second, SendResult::Accepted)?;
    reject_wrong_attempt(&mut state);
    assert!(matches!(
        state.settlement_status(),
        SettlementStatus::Waiting
    ));
    Ok(())
}

#[test]
fn a_start_for_another_thread_or_turn_leaves_the_prompt_unstarted() -> Result<(), TestError> {
    let scope = InvocationScope::new(ThreadIdentity::root("garden"), "planting");
    let other = InvocationScope::new(ThreadIdentity::root("orchard"), "pruning");
    let mut state = NativeInvocation::new(
        scope.clone(),
        SubmissionId::try_from("prompt")?,
        SendAttemptId::new("attempt")?,
    );
    for (thread, turn) in [
        (&other.thread_id, &scope.turn_id),
        (&scope.thread_id, &other.turn_id),
    ] {
        assert_eq!(
            state.started(thread, turn),
            Err(LifecycleError::OwnershipMismatch)
        );
    }
    assert!(state.cancel_unstarted());
    Ok(())
}
