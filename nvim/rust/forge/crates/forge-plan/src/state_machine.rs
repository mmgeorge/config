//! Validate a review transition before the owner updates the plan record.

use crate::error::{Result, bail};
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
