use forge_plan::{PlanEvent as Event, PlanState as State, PlanTransition};

#[test]
fn feedback_and_retry_resume_the_right_revision() -> forge_plan::error::Result<()> {
    for (revision, next_state) in [(0, State::Generating), (2, State::Revising)] {
        assert_eq!(
            State::AwaitingInput.transition(Event::FeedbackConsumed, revision, None)?,
            PlanTransition {
                next_state,
                clear_elicitation: true
            }
        );
        assert_eq!(
            State::Failed.transition(Event::RetryRequested, revision, None)?,
            PlanTransition {
                next_state,
                clear_elicitation: false
            }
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
        PlanTransition {
            next_state: State::AwaitingReview,
            clear_elicitation: true
        }
    );
    Ok(())
}

#[test]
fn review_cycle_distinguishes_retained_and_consumed_questions() -> forge_plan::error::Result<()> {
    let mut state = State::ConfiguringChecks;
    let mut revision = 0;
    for (event, next_state, clear_elicitation) in [
        (Event::ChecksConfigured, State::Generating, false),
        (Event::QuestionAsked, State::AwaitingInput, false),
        (Event::QuestionAsked, State::AwaitingInput, false),
        (Event::FeedbackConsumed, State::Generating, true),
        (Event::PlanSubmitted, State::AwaitingReview, true),
        (Event::ChangesRequested, State::Revising, false),
        (Event::PlanSubmitted, State::AwaitingReview, true),
        (Event::PlanSubmitted, State::AwaitingReview, true),
        (Event::Accepted, State::Accepted, true),
    ] {
        let transition = state.transition(event, revision, None)?;
        assert_eq!(
            transition,
            PlanTransition {
                next_state,
                clear_elicitation
            }
        );
        state = transition.next_state;
        if event == Event::PlanSubmitted {
            revision += 1;
        }
    }
    Ok(())
}

#[test]
fn transition_failure_clears_questions_and_still_allows_cancellation() -> forge_plan::error::Result<()> {
    let failure = State::AwaitingInput.transition(Event::TransitionFailed, 1, None)?;
    assert_eq!(
        failure,
        PlanTransition {
            next_state: State::Failed,
            clear_elicitation: true
        }
    );
    assert_eq!(
        failure.next_state.transition(Event::Cancelled, 1, None)?,
        PlanTransition {
            next_state: State::Cancelled,
            clear_elicitation: true
        }
    );
    Ok(())
}

#[test]
fn terminal_decisions_cannot_reopen() {
    for state in [State::Accepted, State::Rejected, State::Cancelled] {
        for event in [
            Event::ChecksConfigured,
            Event::QuestionAsked,
            Event::FeedbackConsumed,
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
