//! Validate a review transition before the owner updates the plan record.

use anyhow::{Result, bail};
use serde::{Deserialize, Serialize};

/// Represents the review lifecycle of one model-authored plan.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum PlanState {
    /// Retains the original request until project checks have been saved and validated.
    ConfiguringChecks,
    Generating,
    AwaitingInput,
    AwaitingReview,
    Revising,
    Accepted,
    Rejected,
    Cancelled,
    Failed,
}

/// Represents one legal transition applied to a plan's review lifecycle.
#[derive(Clone, Copy, Debug, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum PlanEvent {
    /// Admits generation after the setup exchange publishes valid project checks.
    ChecksConfigured,
    QuestionAsked,
    FeedbackConsumed,
    PlanSubmitted,
    ChangesRequested,
    Accepted,
    Cancelled,
    RetryRequested,
    TransitionFailed,
    /// Resume review at the last submission when revision work ends without a new one.
    RevisionAbandoned,
}

/// Changes the owner applies together after validating a lifecycle event.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct PlanTransition {
    pub next_state: PlanState,
    pub clear_elicitation: bool,
}

impl PlanState {
    /// Resolve the next state and the fate of pending questions without changing the record.
    pub fn transition(
        self,
        event: PlanEvent,
        model_revision: u32,
        review_digest: Option<&str>,
    ) -> Result<PlanTransition> {
        let next_state = match (self, event) {
            (PlanState::ConfiguringChecks, PlanEvent::ChecksConfigured) => PlanState::Generating,
            (
                PlanState::Generating | PlanState::Revising | PlanState::AwaitingInput,
                PlanEvent::QuestionAsked,
            ) => PlanState::AwaitingInput,
            (PlanState::AwaitingInput, PlanEvent::FeedbackConsumed)
            | (PlanState::Failed, PlanEvent::RetryRequested) => {
                if model_revision > 0 {
                    PlanState::Revising
                } else {
                    PlanState::Generating
                }
            }
            (
                PlanState::Generating | PlanState::Revising | PlanState::AwaitingReview,
                PlanEvent::PlanSubmitted,
            ) => PlanState::AwaitingReview,
            (PlanState::AwaitingReview, PlanEvent::ChangesRequested) => PlanState::Revising,
            (PlanState::Revising, PlanEvent::RevisionAbandoned)
                if model_revision > 0 && review_digest.is_some() =>
            {
                PlanState::AwaitingReview
            }
            (PlanState::AwaitingReview, PlanEvent::Accepted) => PlanState::Accepted,
            (
                PlanState::ConfiguringChecks
                | PlanState::Generating
                | PlanState::AwaitingInput
                | PlanState::AwaitingReview
                | PlanState::Revising
                | PlanState::Failed,
                PlanEvent::Cancelled,
            ) => PlanState::Cancelled,
            (
                PlanState::ConfiguringChecks
                | PlanState::Generating
                | PlanState::AwaitingInput
                | PlanState::AwaitingReview
                | PlanState::Revising,
                PlanEvent::TransitionFailed,
            ) => PlanState::Failed,
            (state, event) => {
                bail!("invalid plan transition: {state:?} + {event:?}");
            }
        };
        let clear_elicitation = matches!(
            event,
            PlanEvent::FeedbackConsumed
                | PlanEvent::PlanSubmitted
                | PlanEvent::Accepted
                | PlanEvent::Cancelled
                | PlanEvent::TransitionFailed
                | PlanEvent::RevisionAbandoned
        );
        Ok(PlanTransition {
            next_state,
            clear_elicitation,
        })
    }
}

#[cfg(test)]
mod tests {
    use super::{PlanEvent as Event, PlanState as State, PlanTransition};

    #[test]
    fn feedback_and_retry_resume_the_right_revision() -> anyhow::Result<()> {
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
    fn abandoning_a_revision_requires_a_submitted_review() -> anyhow::Result<()> {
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
    fn review_cycle_distinguishes_retained_and_consumed_questions() -> anyhow::Result<()> {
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
    fn failure_allows_cancellation_but_terminal_decisions_cannot_reopen() -> anyhow::Result<()> {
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
        Ok(())
    }
}
