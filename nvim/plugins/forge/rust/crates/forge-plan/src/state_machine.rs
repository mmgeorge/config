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
    AwaitingReview,
    Revising,
    Accepted,
    Cancelled,
    Failed,
}

/// Represents one legal transition applied to a plan's review lifecycle.
#[derive(Clone, Copy, Debug, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum PlanEvent {
    /// Admits generation after the setup exchange publishes valid project checks.
    ChecksConfigured,
    PlanSubmitted,
    ChangesRequested,
    Accepted,
    Cancelled,
    RetryRequested,
    TransitionFailed,
    /// Resume review at the last submission when revision work ends without a new one.
    RevisionAbandoned,
}

impl PlanState {
    /// Get the next state for an event, or reject an event this state does not allow.
    pub fn transition(
        self,
        event: PlanEvent,
        model_revision: u32,
        review_digest: Option<&str>,
    ) -> Result<PlanState> {
        Ok(match (self, event) {
            (PlanState::ConfiguringChecks, PlanEvent::ChecksConfigured) => PlanState::Generating,
            (PlanState::Failed, PlanEvent::RetryRequested) => {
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
                | PlanState::AwaitingReview
                | PlanState::Revising
                | PlanState::Failed,
                PlanEvent::Cancelled,
            ) => PlanState::Cancelled,
            (
                PlanState::ConfiguringChecks
                | PlanState::Generating
                | PlanState::AwaitingReview
                | PlanState::Revising,
                PlanEvent::TransitionFailed,
            ) => PlanState::Failed,
            (state, event) => {
                bail!("invalid plan transition: {state:?} + {event:?}");
            }
        })
    }
}
