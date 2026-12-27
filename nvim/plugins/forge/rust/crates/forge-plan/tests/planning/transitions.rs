use forge_plan::{PlanEvent as Event, PlanState as State};

#[test]
fn a_pending_amendment_blocks_completion_and_rejection_restores_the_contract() -> forge_plan::error::Result<()> {
    let document = forge_plan::test_fixture("delivery", "Pick a route");
    let mut execution = forge_plan::PlanExecutionRecord::start(
        "trip".into(), "dispatch".into(), 1, &document, None, 0,
    );
    execution.submit_amendment("Use a shorter route".into());
    assert!(execution.require_completion(State::AwaitingReview).is_err());
    assert_eq!(execution.revision, 1);
    assert!(execution.reject_amendment(2, 1)?);
    execution.require_completion(State::Accepted)?;
    assert_eq!(execution.revision, 1);
    assert_eq!(execution.revision_history[0].approval, "rejected");
    Ok(())
}

#[test]
fn unavailable_comparison_keeps_the_execution_open_until_a_verified_retry() -> forge_plan::error::Result<()> {
    let document = forge_plan::test_fixture("delivery", "Pick a route");
    let mut execution = forge_plan::PlanExecutionRecord::start(
        "trip".into(), "dispatch".into(), 1, &document, None, 0,
    );
    let progress = forge_plan::SemanticProgress {
        unverified: vec!["route.rs: missing evidence".into()],
        ..Default::default()
    };
    assert!(execution.stage_completion(progress, 1).is_err());
    assert_eq!(execution.findings, ["route.rs: missing evidence"]);
    assert_eq!(execution.completed_at_ms, None);
    execution.stage_completion(Default::default(), 2)?;
    assert!(execution.findings.is_empty());
    assert_eq!(execution.state, forge_plan::PlanExecutionState::Complete);
    Ok(())
}

#[test]
fn retry_resumes_the_right_revision() -> forge_plan::error::Result<()> {
    for (revision, next_state) in [(0, State::Generating), (2, State::Revising)] {
        assert_eq!(
            State::Failed.transition(Event::RetryRequested, revision, None)?,
            next_state
        );
    }
    Ok(())
}

#[test]
fn abandoning_a_revision_requires_a_submitted_review() -> forge_plan::error::Result<()> {
    let event = Event::RevisionAbandoned;
    assert!(State::Revising.transition(event, 0, Some("draft")).is_err());
    assert!(State::Revising.transition(event, 1, None).is_err());
    assert!(
        State::Generating
            .transition(event, 1, Some("review"))
            .is_err()
    );
    assert_eq!(
        State::Revising.transition(event, 1, Some("review"))?,
        State::AwaitingReview
    );
    Ok(())
}

#[test]
fn review_cycle_returns_to_review_after_changes() -> forge_plan::error::Result<()> {
    let mut state = State::ConfiguringChecks;
    let mut revision = 0;
    for (event, next_state) in [
        (Event::ChecksConfigured, State::Generating),
        (Event::PlanSubmitted, State::AwaitingReview),
        (Event::ChangesRequested, State::Revising),
        (Event::PlanSubmitted, State::AwaitingReview),
        (Event::PlanSubmitted, State::AwaitingReview),
        (Event::Accepted, State::Accepted),
    ] {
        state = state.transition(event, revision, None)?;
        assert_eq!(state, next_state);
        if event == Event::PlanSubmitted {
            revision += 1;
        }
    }
    Ok(())
}

#[test]
fn transition_failure_still_allows_cancellation() -> forge_plan::error::Result<()> {
    let failure = State::AwaitingReview.transition(Event::TransitionFailed, 1, None)?;
    assert_eq!(failure, State::Failed);
    assert_eq!(
        failure.transition(Event::Cancelled, 1, None)?,
        State::Cancelled
    );
    Ok(())
}

#[test]
fn terminal_decisions_cannot_reopen() {
    for state in [State::Accepted, State::Cancelled] {
        for event in [
            Event::ChecksConfigured,
            Event::PlanSubmitted,
            Event::ChangesRequested,
            Event::Accepted,
            Event::Cancelled,
            Event::RetryRequested,
            Event::TransitionFailed,
            Event::RevisionAbandoned,
        ] {
            let error = state.transition(event, 1, Some("review")).unwrap_err();
            assert_eq!(
                error.to_string(),
                format!("invalid plan transition: {state:?} + {event:?}")
            );
        }
    }
}
