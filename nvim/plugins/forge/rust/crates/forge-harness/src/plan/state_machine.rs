use super::{PlanRecord, PlanState};
use crate::error::Result;
pub use forge_plan::PlanEvent;

impl PlanRecord {
    /// Accept the current model revision under its submitted digest and retire its review.
    ///
    /// An accepted plan can be accepted again, which keeps its state.
    pub(crate) fn accept(&mut self, digest: String, now_ms: i64) -> Result<()> {
        if self.state != PlanState::Accepted {
            PlanStateMachine::apply(self, PlanEvent::Accepted, now_ms)?;
        }
        self.accepted_digest = Some(digest);
        self.accepted_revision = Some(self.model_revision);
        self.review = None;
        Ok(())
    }
}

/// Apply validated lifecycle changes to the session state's plan record.
pub struct PlanStateMachine;

impl PlanStateMachine {
    pub fn apply(plan: &mut PlanRecord, event: PlanEvent, now_ms: i64) -> Result<()> {
        plan.state =
            plan.state
                .transition(event, plan.model_revision, plan.review_digest.as_deref())?;
        plan.updated_at_ms = now_ms;
        Ok(())
    }
}
